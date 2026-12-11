test_that("build_pl_feature_matrix handles match-relative stats and missing cols cleanly", {
  df <- data.frame(
    match_id = c(rep("m1", 4), rep("m2", 4)),
    supercoach_score = c(140, 110, 90, 60, 130, 100, 80, 50),
    afl_fantasy_score = c(130, 105, 85, 55, 125, 95, 75, 45),
    rating_points = c(22, 16, 12, 6, 20, 14, 10, 5),
    coaches_votes = c(10, 6, 2, 0, 8, 8, 4, NA),
    team_out_scored_opposition = c(1, 1, 0, 0, 1, 0, 1, 0),
    career_avg_brownlow_votes_prior_seasons = c(0.9, 0.4, NA, 0.0, 0.7, 0.3, 0.1, 0.0)
  )

  X <- build_pl_feature_matrix(df)
  expect_true(is.matrix(X))
  expect_equal(nrow(X), 8L)
  expect_false(any(!is.finite(X)))
  expect_true(all(c("supercoach_score_mz", "cv_num", "cv_share", "cv_eq10", "prior_bv_mz", "won_x_cv") %in% colnames(X)))
  expect_equal(unname(X[1, "sc_gap_top"]), 0)
  expect_equal(unname(X[1, "cv_eq10"]), 1)
  expect_equal(unname(X[8, "cv_num"]), 0)

  # feature_names alignment enforces exact column order
  X_sub <- build_pl_feature_matrix(df, feature_names = colnames(X))
  expect_identical(colnames(X_sub), colnames(X))
})

test_that("add_pl_star_prominence_features is strictly causal across rounds and seasons", {
  df <- data.frame(
    season = c(2024L, 2024L, 2025L, 2025L, 2025L),
    date = as.Date(c("2024-03-15", "2024-03-22", "2025-03-15", "2025-03-22", "2025-03-29")),
    match_id = c("m1", "m2", "m3", "m4", "m5"),
    player_name = rep("Star Player", 5),
    team = rep("Collingwood", 5),
    coaches_votes = c(10, 8, 9, 10, 6),
    supercoach_score = c(140, 120, 150, 130, 110),
    disposals = c(35, 30, 38, 32, 28),
    clearances = c(8, 6, 9, 7, 5),
    brownlow_votes = c(3L, 2L, 3L, 3L, 1L)
  )

  out <- add_pl_star_prominence_features(df)

  # Debut season 2024 must have ZERO prior-season votes/coaches_votes
  expect_equal(out$prior_dec_bv_pg[1:2], c(0, 0))
  expect_equal(out$prior_dec_cv_pg[1:2], c(0, 0))
  expect_equal(out$prev1_bv_pg[1:2], c(0, 0))

  # Round 1 of 2024 has zero prior games in season -> std_cv_sum_log = 0
  expect_equal(out$szn_games_prior[1], 0)
  expect_equal(out$std_cv_sum_log[1], 0)
  # Round 2 of 2024 sees ONLY Round 1 (10 coaches votes), NOT Round 2 (8)
  expect_equal(out$szn_games_prior[2], 1)
  expect_equal(out$std_cv_sum_log[2], log1p(10))

  # 2025 prior_dec_bv_pg uses ONLY 2024 (5 votes / (2 + 6)), NEVER 2025 votes!
  expect_equal(out$prior_dec_bv_pg[3:5], rep(5 / 8, 3), tolerance = 1e-10)
  expect_equal(out$szn_games_prior[3:5], c(0, 1, 2))
  expect_equal(out$std_cv_sum_log[3:5], c(0, log1p(9), log1p(19)))

  # Mutating 2025 brownlow_votes must have ZERO effect on 2024 or 2025 features
  df_mut <- df
  df_mut$brownlow_votes[3:5] <- c(0L, 0L, 0L)
  out_mut <- add_pl_star_prominence_features(df_mut)
  expect_equal(out$prior_dec_bv_pg, out_mut$prior_dec_bv_pg)
  expect_equal(out$std_cv_eb, out_mut$std_cv_eb)
  expect_equal(out$prior_halo_bv_vs_cv, out_mut$prior_halo_bv_vs_cv)
})

test_that("fit_pl_model and predict_pl_probabilities recover 3-2-1 ordering and conserve 6 votes/match", {
  set.seed(123)
  n_matches <- 25L
  players_per_match <- 8L
  rows <- lapply(seq_len(n_matches), function(m) {
    sc <- seq(150, 50, length.out = players_per_match) + rnorm(players_per_match, 0, 5)
    ord <- order(sc, decreasing = TRUE)
    votes <- integer(players_per_match)
    # Deliberately leave match 1 vote-less (all zeros) to verify auto-exclusion
    if (m > 1L) {
      votes[ord[1]] <- 3L
      votes[ord[2]] <- 2L
      votes[ord[3]] <- 1L
    }
    data.frame(
      season = ifelse(m <= 12L, 2023L, 2024L),
      date = as.Date("2023-03-01") + m * 7L,
      match_id = sprintf("m_%02d", m),
      player_name = paste0("Player_", seq_len(players_per_match)),
      team = ifelse(seq_len(players_per_match) <= 4L, "TeamA", "TeamB"),
      supercoach_score = sc,
      afl_fantasy_score = sc * 0.9,
      rating_points = sc / 7,
      disposals = sc / 4,
      clearances = sc / 20,
      coaches_votes = c(10, 7, 4, 1, 0, 0, 0, 0)[rank(-sc)],
      team_out_scored_opposition = as.integer(seq_len(players_per_match) <= 4L),
      brownlow_votes = votes
    )
  })
  train_df <- do.call(rbind, rows)

  mod <- fit_pl_model(train_df, lam = 5.0, beta = 1.0, top_k = 8L)
  expect_s3_class(mod, "plackett_luce_model")
  expect_true(mod$weights[["supercoach_score_mz"]] > 0 || mod$weights[["cv_num"]] > 0)

  P <- predict_pl_probabilities(mod, train_df)
  expect_equal(dim(P), c(nrow(train_df), 4L))
  expect_identical(colnames(P), paste0("pl_prob_", 0:3))
  expect_true(all(P >= 0 & P <= 1))
  expect_true(max(abs(rowSums(P) - 1)) < 1e-6)

  ev <- as.numeric(P %*% c(0, 1, 2, 3))
  match_totals <- tapply(ev, train_df$match_id, sum)
  expect_true(max(abs(match_totals - 6)) < 1e-5)

  # Top supercoach/coaches_votes player in match 2 should have highest P(3 votes)
  m2 <- which(train_df$match_id == "m_02")
  expect_equal(which.max(P[m2, 4]), which.max(train_df$supercoach_score[m2]))

  # PL-v2 with star prominence + time-decay half_life = 3.0
  mod_v2 <- fit_pl_model(
    train_df, lam = 10.0, beta = 1.0, top_k = 8L,
    half_life = 3.0, include_star_prominence = TRUE
  )
  expect_true(mod_v2$include_star_prominence)
  expect_equal(mod_v2$half_life, 3.0)
  expect_true(all(c("std_cv_eb", "prior_dec_bv_pg", "won_x_std_cv_eb", "team_star_rank_inv") %in% mod_v2$feature_names))

  pred_v2 <- predict_pl_probabilities(mod_v2, train_df, return_scores = TRUE)
  expect_equal(dim(pred_v2$probs), c(nrow(train_df), 4L))
  expect_equal(length(pred_v2$scores), nrow(train_df))
  ev2 <- as.numeric(pred_v2$probs %*% c(0, 1, 2, 3))
  expect_true(max(abs(tapply(ev2, train_df$match_id, sum) - 6)) < 1e-5)
})

test_that("fit_meta_pl_model and predict_meta_pl_probabilities are leak-free and conserve 6 votes/match", {
  set.seed(42)
  n_matches <- 30L
  n_players <- 8L
  rows <- lapply(seq_len(n_matches), function(m) {
    # Player 1 is a persistent superstar with extra umpire halo
    base_s <- c(2.2, 1.5, 1.1, 0.6, 0.2, -0.3, -0.8, -1.2) + rnorm(n_players, 0, 0.4)
    P_base <- pl_prob_matrix(base_s, rep("m", n_players), beta = 1.0, top_k = 8L)
    true_s <- base_s + c(0.6, 0.2, 0, 0, 0, 0, 0, 0)
    ord <- order(true_s + rnorm(n_players, 0, 0.3), decreasing = TRUE)
    votes <- integer(n_players)
    votes[ord[1]] <- 3L; votes[ord[2]] <- 2L; votes[ord[3]] <- 1L
    data.frame(
      season = ifelse(m <= 15L, 2024L, 2025L),
      date = as.Date("2024-03-01") + m * 7L,
      match_id = sprintf("meta_m_%02d", m),
      player_name = paste0("P", seq_len(n_players)),
      team = ifelse(seq_len(n_players) <= 4L, "A", "B"),
      x0 = P_base[, 1], x1 = P_base[, 2], x2 = P_base[, 3], x3 = P_base[, 4],
      g0 = P_base[, 1], g1 = P_base[, 2], g2 = P_base[, 3], g3 = P_base[, 4],
      pl2_0 = P_base[, 1], pl2_1 = P_base[, 2], pl2_2 = P_base[, 3], pl2_3 = P_base[, 4],
      pl2_sc = base_s,
      team_won = as.integer(seq_len(n_players) <= 4L),
      prior_dec_bv_pg = c(1.2, 0.7, 0.3, 0.1, 0, 0, 0, 0),
      coaches_votes = c(10, 8, 6, 4, 2, 0, 0, 0)[rank(-true_s)],
      prior_dec_cv_pg = c(4.5, 2.8, 1.4, 0.6, 0.2, 0, 0, 0),
      prior_halo_bv_vs_cv = c(0.15, 0.05, 0, 0, 0, 0, 0, 0),
      actual = votes
    )
  })
  oos_df <- do.call(rbind, rows)

  for (inc_cv in c(FALSE, TRUE)) {
    for (pm in c("std", "both")) {
      meta_mod <- fit_meta_pl_model(
        oos_df, target_col = "actual", prominence_mode = pm,
        lam = 15.0, top_k = 8L, include_aflca = inc_cv
      )
      expect_s3_class(meta_mod, "meta_pl_model")
      expect_identical(meta_mod$include_aflca, inc_cv)
      if (inc_cv) {
        expect_true(all(c("cv_num", "cv_share", "cv_eq10", "prior_halo_cv", "std_cv_eb") %in% meta_mod$feature_names))
        if (pm == "both") {
          expect_true(all(c("lomo_cv_pg", "lomo_cv_sum_log", "won_x_lomo_cv") %in% meta_mod$feature_names))
        } else {
          expect_false("lomo_cv_pg" %in% meta_mod$feature_names)
        }
      } else {
        expect_false("cv_num" %in% meta_mod$feature_names)
      }

      P_m <- predict_meta_pl_probabilities(meta_mod, oos_df)
      expect_equal(dim(P_m), c(nrow(oos_df), 4L))
      expect_identical(colnames(P_m), paste0("meta_prob_", 0:3))
      expect_true(all(P_m >= 0 & P_m <= 1))
      expect_true(max(abs(rowSums(P_m) - 1)) < 1e-6)
      ev_m <- as.numeric(P_m %*% c(0, 1, 2, 3))
      expect_true(max(abs(tapply(ev_m, oos_df$match_id, sum) - 6)) < 1e-5)

      # Zero-leakage invariance: scrambling `actual` in newdata must NOT change predictions!
      oos_scrambled <- oos_df
      oos_scrambled$actual <- 0L
      P_scr <- predict_meta_pl_probabilities(meta_mod, oos_scrambled)
      expect_identical(P_m, P_scr)
    }
  }

  # Strict round causality of STD AFLCA features in build_meta_pl_feature_matrix
  X_std <- build_meta_pl_feature_matrix(oos_df, prominence_mode = "std", include_aflca = TRUE)
  p1_2024 <- which(oos_df$player_name == "P1" & oos_df$season == 2024L)
  expect_equal(unname(X_std[p1_2024[1], "std_cv_sum_log"]), 0)
  expect_equal(unname(X_std[p1_2024[2], "std_cv_sum_log"]), log1p(oos_df$coaches_votes[p1_2024[1]]))

  # Missing coaches_votes columns are handled cleanly without NA/Inf
  oos_nocv <- oos_df[, setdiff(names(oos_df), c("coaches_votes", "prior_dec_cv_pg", "prior_halo_bv_vs_cv"))]
  X_nocv <- build_meta_pl_feature_matrix(oos_nocv, prominence_mode = "both", include_aflca = TRUE)
  expect_false(any(!is.finite(X_nocv)))
  expect_true(all(X_nocv[, "cv_num"] == 0))
  # Unpublished-AFLCA matches neutralize cv_minus_ev3h to 0 (no -ev_3h distortion)
  expect_true(all(X_nocv[, "cv_minus_ev3h"] == 0))
})

test_that("predict_brownlow_meta_pl_live runs Meta-PL+AFLCA_BOTH with graceful AFLCA fallback and exact normalization", {
  set.seed(2027)
  n_matches <- 20L
  n_players <- 8L
  make_matches <- function(season_val, match_prefix, include_cv = TRUE) {
    rows <- lapply(seq_len(n_matches), function(m) {
      sc <- c(145, 125, 108, 92, 80, 70, 62, 55) + rnorm(n_players, 0, 6)
      ord <- order(sc, decreasing = TRUE)
      votes <- integer(n_players)
      votes[ord[1]] <- 3L; votes[ord[2]] <- 2L; votes[ord[3]] <- 1L
      cv <- if (include_cv) c(10L, 8L, 6L, 4L, 2L, 0L, 0L, 0L)[rank(-sc)] else rep(0L, n_players)
      data.frame(
        season = season_val,
        date = as.Date(sprintf("%d-03-01", season_val)) + m * 7L,
        match_round = as.integer(m),
        match_id = sprintf("%s_%02d", match_prefix, m),
        player_name = paste0("Player_", seq_len(n_players)),
        team = ifelse(seq_len(n_players) <= 4L, "Collingwood", "Carlton"),
        supercoach_score = sc,
        afl_fantasy_score = sc * 0.92,
        rating_points = sc / 7,
        disposals = sc / 4,
        clearances = sc / 18,
        coaches_votes = cv,
        team_out_scored_opposition = as.integer(seq_len(n_players) <= 4L),
        brownlow_votes = votes,
        stringsAsFactors = FALSE
      )
    })
    do.call(rbind, rows)
  }

  hist_df <- make_matches(2025L, "h25", include_cv = TRUE)
  live_df <- make_matches(2026L, "l26", include_cv = TRUE)

  # Fit PL-v2 and Stage-2 Meta-PL models (both with AFLCA and no-AFLCA fallback) on 2025
  hist_sp <- add_pl_star_prominence_features(hist_df)
  pl_mod <- fit_pl_model(hist_sp, lam = 10.0, top_k = 8L, include_star_prominence = TRUE)
  pl_tr <- predict_pl_probabilities(pl_mod, hist_sp, return_scores = TRUE)

  # Base XGB / GAM matrices for training & live scoring
  P_xgb_tr <- pl_prob_matrix(pl_tr$scores * 0.9 + rnorm(nrow(hist_sp), 0, 0.2), hist_sp$match_id, top_k = 8L)
  P_gam_tr <- pl_prob_matrix(pl_tr$scores * 0.8 + rnorm(nrow(hist_sp), 0, 0.25), hist_sp$match_id, top_k = 8L)
  oos_tr <- hist_sp
  oos_tr$x0 <- P_xgb_tr[, 1]; oos_tr$x1 <- P_xgb_tr[, 2]; oos_tr$x2 <- P_xgb_tr[, 3]; oos_tr$x3 <- P_xgb_tr[, 4]
  oos_tr$g0 <- P_gam_tr[, 1]; oos_tr$g1 <- P_gam_tr[, 2]; oos_tr$g2 <- P_gam_tr[, 3]; oos_tr$g3 <- P_gam_tr[, 4]
  oos_tr$pl2_0 <- pl_tr$probs[, 1]; oos_tr$pl2_1 <- pl_tr$probs[, 2]
  oos_tr$pl2_2 <- pl_tr$probs[, 3]; oos_tr$pl2_3 <- pl_tr$probs[, 4]
  oos_tr$pl2_sc <- pl_tr$scores
  oos_tr$actual <- hist_sp$brownlow_votes

  meta_aflca <- fit_meta_pl_model(oos_tr, target_col = "actual", prominence_mode = "both",
                                  lam = 25.0, top_k = 8L, include_aflca = TRUE)
  meta_no_aflca <- fit_meta_pl_model(oos_tr, target_col = "actual", prominence_mode = "both",
                                     lam = 25.0, top_k = 8L, include_aflca = FALSE)

  P_xgb_live <- pl_prob_matrix(live_df$supercoach_score / 30, live_df$match_id, top_k = 8L)
  P_gam_live <- pl_prob_matrix(live_df$afl_fantasy_score / 30, live_df$match_id, top_k = 8L)

  # 1. Full AFLCA available -> Meta-PL+AFLCA_BOTH active + version stamped
  res_full <- predict_brownlow_meta_pl_live(
    prediction_data = live_df,
    xgboost_probs = P_xgb_live,
    gam_probs = P_gam_live,
    pl_model = pl_mod,
    meta_pl_model = meta_aflca,
    prior_history = hist_df
  )
  expect_identical(res_full$model_version, "brownlow_meta_pl_aflca_2027")
  expect_identical(res_full$head_used, "meta_pl_aflca_both")
  expect_equal(res_full$aflca_coverage, 1.0)
  expect_equal(dim(res_full$ensemble_probs), c(nrow(live_df), 4L))
  expect_true(all(is.finite(res_full$ensemble_probs)))
  expect_true(all(res_full$ensemble_probs >= 0 & res_full$ensemble_probs <= 1))
  expect_true(max(abs(rowSums(res_full$ensemble_probs) - 1)) < 1e-6)
  ev_full <- as.numeric(res_full$ensemble_probs %*% c(0, 1, 2, 3))
  expect_true(max(abs(tapply(ev_full, live_df$match_id, sum) - 6)) < 1e-4)

  # Must differ from naive 2-head GAM+XGB blend
  P_2h <- 0.5 * P_xgb_live + 0.5 * P_gam_live
  expect_gt(max(abs(res_full$ensemble_probs - P_2h)), 1e-3)

  # 2. Graceful fallback when AFLCA votes are completely absent (unpublished round)
  live_no_cv <- live_df[, setdiff(names(live_df), "coaches_votes")]
  res_graceful <- predict_brownlow_meta_pl_live(
    prediction_data = live_no_cv,
    xgboost_probs = P_xgb_live,
    gam_probs = P_gam_live,
    pl_model = pl_mod,
    meta_pl_model = meta_aflca,
    prior_history = hist_df
  )
  expect_identical(res_graceful$head_used, "meta_pl_aflca_both_graceful_no_aflca")
  expect_equal(res_graceful$aflca_coverage, 0.0)
  expect_identical(res_graceful$model_version, BROWNLOW_MODEL_VERSION)
  expect_true(all(is.finite(res_graceful$ensemble_probs)))
  expect_true(max(abs(rowSums(res_graceful$ensemble_probs) - 1)) < 1e-6)
  ev_gr <- as.numeric(res_graceful$ensemble_probs %*% c(0, 1, 2, 3))
  expect_true(max(abs(tapply(ev_gr, live_df$match_id, sum) - 6)) < 1e-4)

  # 3. Partial AFLCA coverage with explicit fallback model (first half published, second half unpublished)
  live_partial <- live_df
  live_partial$coaches_votes[live_partial$match_round > 10L] <- 0L
  res_partial <- predict_brownlow_meta_pl_live(
    prediction_data = live_partial,
    xgboost_probs = P_xgb_live,
    gam_probs = P_gam_live,
    pl_model = pl_mod,
    meta_pl_model = meta_aflca,
    meta_pl_fallback_model = meta_no_aflca,
    prior_history = hist_df
  )
  expect_identical(res_partial$head_used, "meta_pl_aflca_both_partial_fallback")
  expect_equal(res_partial$aflca_coverage, 0.5)
  expect_equal(res_partial$aflca_available_matches, 10L)
  expect_true(max(abs(rowSums(res_partial$ensemble_probs) - 1)) < 1e-6)
  ev_pt <- as.numeric(res_partial$ensemble_probs %*% c(0, 1, 2, 3))
  expect_true(max(abs(tapply(ev_pt, live_partial$match_id, sum) - 6)) < 1e-4)

  # 4. AFLCA enrichment via aflca_votes argument without clobbering existing rounds
  aflca_r11 <- data.frame(
    season = 2026L,
    match_round = 11L,
    player_name = c("Player_1", "Player_2"),
    team = c("Collingwood", "Collingwood"),
    coaches_votes = c(10L, 8L),
    stringsAsFactors = FALSE
  )
  res_enriched <- predict_brownlow_meta_pl_live(
    prediction_data = live_partial,
    xgboost_probs = P_xgb_live,
    gam_probs = P_gam_live,
    pl_model = pl_mod,
    meta_pl_model = meta_aflca,
    aflca_votes = aflca_r11,
    prior_history = hist_df
  )
  expect_equal(res_enriched$aflca_available_matches, 11L)

  # 5. Fallback when meta_pl_model is NULL -> 3-head PL-v2, and when both NULL -> 2-head GAM+XGB
  res_3h <- predict_brownlow_meta_pl_live(
    prediction_data = live_df,
    xgboost_probs = P_xgb_live,
    gam_probs = P_gam_live,
    pl_model = pl_mod,
    meta_pl_model = NULL
  )
  expect_identical(res_3h$head_used, "3head_pl_v2_fallback")
  expect_true(max(abs(tapply(res_3h$expected_votes, live_df$match_id, sum) - 6)) < 1e-4)

  res_2h <- predict_brownlow_meta_pl_live(
    prediction_data = live_df,
    xgboost_probs = P_xgb_live,
    gam_probs = P_gam_live,
    pl_model = NULL,
    meta_pl_model = NULL
  )
  expect_identical(res_2h$head_used, "2head_gam_xgb_fallback")
  expect_true(max(abs(tapply(res_2h$expected_votes, live_df$match_id, sum) - 6)) < 1e-4)

  # 6. History export defaults to BROWNLOW_MODEL_VERSION
  sim_tbl <- data.frame(
    player_name = c("Player_1", "Player_2"),
    team = c("Collingwood", "Carlton"),
    win_probability = c(0.42, 0.28),
    mean_votes = c(28.5, 25.1),
    stringsAsFactors = FALSE
  )
  hist_fmt <- format_brownlow_history(sim_tbl, season = 2027L)
  expect_identical(unique(hist_fmt$model_version), "brownlow_meta_pl_aflca_2027")
})
