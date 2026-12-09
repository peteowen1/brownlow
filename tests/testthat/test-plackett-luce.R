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
      season = 2024L,
      match_id = sprintf("m_%02d", m),
      supercoach_score = sc,
      afl_fantasy_score = sc * 0.9,
      rating_points = sc / 7,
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
})
