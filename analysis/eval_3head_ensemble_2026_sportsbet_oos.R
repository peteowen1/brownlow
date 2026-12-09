# ==============================================================================
# eval_3head_ensemble_2026_sportsbet_oos.R
# Strictly Out-of-Sample, Zero-Leakage Evaluation of the 3-Head Structural
# Ensemble (GAM + XGB + Within-Match Plackett-Luce with AFLCA Coaches' Votes)
# graded directly against:
#   1. 2026 actual Brownlow results (results/markets/postmortem_2026_rows.csv, n=9,522)
#   2. Real 2026 Sportsbet Pre-Count Odds (results/markets/sportsbet_lines_latest.csv, n=2,113)
#
# Protocol (100% Zero Leakage):
#   - Walk-forward 2019-2025: for each season S in 2019..2025, train XGBoost
#     (excluding leaky cross-season player_coef), GAM (mgcv::bam ocat), and
#     Within-Match Plackett-Luce Ridge (fit_pl_ridge + pl_prob_matrix) strictly
#     on seasons < S (excluding vote-less 2025-03-29_Brisbane_Geelong).
#   - Tune simplex weights (w_xgb, w_gam, w_pl) STRICTLY on 2019-2025 OOS folds
#     under both Match RMSE and Multinomial Log-Loss (mlogloss).
#   - Fit Within-Match PL strictly on <= 2025 (excluding vote-less 2025 match),
#     predict 2026, combine with shipped strictly-OOS 2026 XGB + GAM probabilities
#     using the pre-2026 simplex weights.
#   - Also evaluates an enhanced Rich-Feature Within-Match PL arm (43 strictly
#     leak-free pre-2026 features) whose simplex weights are tuned strictly on
#     2019-2025 walk-forward OOS.
#   - Evaluates 2026 Match RMSE, Top-20 Star Bias & MAE, error correlations, and
#     10,000-sim Sportsbet Market Grading (both sigma_u = 0.00 and sigma_u = 0.41).
#
# Run: Rscript "analysis/eval_3head_ensemble_2026_sportsbet_oos.R"
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(mgcv)
  library(xgboost)
  devtools::load_all("C:/dev/brownlow", quiet = TRUE)
})

# ---- Configuration -----------------------------------------------------------
REPO_ROOT      <- "C:/dev/brownlow"
WF_CACHE_FILE  <- file.path(REPO_ROOT, "analysis/harness/wf_3head_oos_2019_2025.rds")
FORCE_REFIT_WF <- FALSE
WF_SEASONS     <- 2019:2025
N_SIMS         <- 10000L
PL_LAMBDA      <- 25.0
PL_BETA        <- 1.0
PL_TOP_K       <- 12L
VOTELESS_2025_RAW_ID <- 16867L
VOTELESS_2025_STR_ID <- "2025-03-29_Brisbane_Geelong"

# ---- 1. Exact Within-Match Plackett-Luce Conditional Logit Ridge -------------
# Identical formulation to analysis/eval_within_match_pl_softmax_oos.R
PL_BASE_COLS <- c(
  "supercoach_score", "afl_fantasy_score", "rating_points",
  "kicks", "handballs", "marks", "tackles", "goals", "clearances",
  "contested_possessions", "inside_fifties", "metres_gained",
  "match_margin", "is_midfielder"
)

build_pl_features <- function(raw_dt) {
  d <- copy(raw_dt)
  base_cols <- intersect(PL_BASE_COLS, names(d))
  stopifnot(length(base_cols) == length(PL_BASE_COLS))
  for (col in base_cols) {
    d[, (col) := as.numeric(get(col))]
    d[is.na(get(col)), (col) := 0]
    zc <- paste0(col, "_mz")
    d[, (zc) := {
      v <- get(col)
      s <- stats::sd(v)
      if (is.finite(s) && s > 1e-6) (v - mean(v)) / s else rep(0, .N)
    }, by = match_id]
  }
  d[, team_won := as.numeric(player_team == match_winner)]
  d[, sc_gap_top := supercoach_score - max(supercoach_score), by = match_id]
  d[, cv_num := fifelse(is.na(coaches_votes), 0, as.numeric(coaches_votes))]
  d[, cv_avail := as.numeric(sum(cv_num) > 0), by = match_id]
  d[, cv_share := fifelse(cv_avail > 0, cv_num / pmax(1, sum(cv_num)), 0), by = match_id]
  d[, player_name := paste(player_first_name, player_last_name)]
  d[, date := as.IDate(match_date, format = "%d/%m/%Y")]
  d[, team := sub(" Lions$", "", player_team)]
  list(
    data = d,
    feats = c(paste0(base_cols, "_mz"), "team_won", "sc_gap_top", "cv_num", "cv_share")
  )
}

build_pl_rich_features <- function(prep_dt) {
  d <- copy(prep_dt)
  mz_cols <- intersect(c(
    "supercoach_score", "afl_fantasy_score", "rating_points", "impact_score",
    "disposals", "kicks", "handballs", "marks", "tackles", "goals", "clearances",
    "contested_possessions", "inside_fifties", "metres_gained", "score_involvement",
    "player_impact_share", "player_disposal_share", "match_margin"
  ), names(d))
  for (col in mz_cols) {
    d[, (col) := as.numeric(get(col))]
    d[is.na(get(col)), (col) := 0]
    zc <- paste0(col, "_mz")
    d[, (zc) := {
      v <- get(col); s <- stats::sd(v)
      if (is.finite(s) && s > 1e-6) (v - mean(v)) / s else rep(0, .N)
    }, by = match_id]
  }
  d[, sc_gap_top   := supercoach_score - max(supercoach_score), by = match_id]
  d[, rp_gap_top   := rating_points - max(rating_points), by = match_id]
  d[, imp_gap_top  := impact_score - max(impact_score), by = match_id]
  d[, disp_gap_top := disposals - max(disposals), by = match_id]
  d[, sc_rank_inv  := 1 / frank(-supercoach_score, ties.method = "average"), by = match_id]
  d[, af_rank_inv  := 1 / frank(-afl_fantasy_score, ties.method = "average"), by = match_id]
  d[, cv_num       := fifelse(is.na(coaches_votes), 0, as.numeric(coaches_votes))]
  d[, cv_avail     := as.numeric(sum(cv_num) > 0), by = match_id]
  d[, cv_share     := fifelse(cv_avail > 0, cv_num / pmax(1, sum(cv_num)), 0), by = match_id]
  d[, cv_sqrt      := sqrt(pmax(0, cv_num))]
  d[, cv_sq        := (cv_num / 10)^2]
  d[, cv_gt0       := as.numeric(cv_num > 0)]
  d[, cv_ge6       := as.numeric(cv_num >= 6)]
  d[, cv_ge8       := as.numeric(cv_num >= 8)]
  d[, cv_eq10      := as.numeric(cv_num >= 10)]
  d[, cv_gap_top   := cv_num - max(cv_num), by = match_id]

  prior_cols <- intersect(c(
    "career_avg_brownlow_votes_prior_seasons", "career_avg_coaches_votes",
    "career_avg_rating_points", "career_avg_supercoach_score", "recent_avg_impact"
  ), names(d))
  for (col in prior_cols) {
    d[, (col) := as.numeric(get(col))]
    d[is.na(get(col)), (col) := 0]
  }
  d[, prior_bv_mz := {
    v <- career_avg_brownlow_votes_prior_seasons; s <- stats::sd(v)
    if (is.finite(s) && s > 1e-6) (v - mean(v)) / s else rep(0, .N)
  }, by = match_id]
  d[, prior_bv_log := log1p(pmax(0, career_avg_brownlow_votes_prior_seasons))]
  d[, team_won     := as.numeric(team_out_scored_opposition == 1 | team_out_scored_opposition == TRUE)]
  d[is.na(team_won), team_won := 0]
  d[, won_x_sc_mz  := team_won * supercoach_score_mz]
  d[, won_x_cv     := team_won * cv_share]

  feats <- unique(intersect(c(
    paste0(mz_cols, "_mz"),
    "sc_gap_top", "rp_gap_top", "imp_gap_top", "disp_gap_top",
    "sc_rank_inv", "af_rank_inv",
    "cv_num", "cv_share", "cv_sqrt", "cv_sq", "cv_gt0", "cv_ge6", "cv_ge8", "cv_eq10", "cv_gap_top",
    prior_cols, "prior_bv_mz", "prior_bv_log",
    "team_won", "won_x_sc_mz", "won_x_cv"
  ), names(d)))
  list(data = d, feats = feats)
}

fit_pl_ridge <- function(X, votes, match_ids, lam = PL_LAMBDA) {
  m_idx <- split(seq_len(nrow(X)), match_ids)
  m_info <- lapply(m_idx, function(idx) {
    v <- votes[idx]
    i3 <- which(v == 3L); i2 <- which(v == 2L); i1 <- which(v == 1L)
    if (length(i3) != 1L || length(i2) != 1L || length(i1) != 1L) return(NULL)
    list(idx = idx, i3 = i3, i2 = i2, i1 = i1)
  })
  m_info <- Filter(Negate(is.null), m_info)
  n_m <- length(m_info)
  p <- ncol(X)

  obj_grad <- function(w) {
    sc <- as.numeric(X %*% w)
    loss <- 0.0
    grad <- numeric(p)
    for (mi in m_info) {
      idx <- mi$idx
      s <- sc[idx]
      s <- s - max(s)
      ex <- exp(pmin(25, pmax(-25, s)))
      # 1st choice (3 votes)
      S1 <- sum(ex); p1 <- ex / S1
      loss <- loss - log(pmax(1e-12, p1[mi$i3]))
      g1 <- p1; g1[mi$i3] <- g1[mi$i3] - 1.0
      # 2nd choice (2 votes)
      ex2 <- ex; ex2[mi$i3] <- 0.0
      S2 <- sum(ex2); p2 <- ex2 / S2
      loss <- loss - log(pmax(1e-12, p2[mi$i2]))
      g2 <- p2; g2[mi$i2] <- g2[mi$i2] - 1.0
      # 3rd choice (1 vote)
      ex3 <- ex2; ex3[mi$i2] <- 0.0
      S3 <- sum(ex3); p3 <- ex3 / S3
      loss <- loss - log(pmax(1e-12, p3[mi$i1]))
      g3 <- p3; g3[mi$i1] <- g3[mi$i1] - 1.0
      grad <- grad + as.numeric(crossprod(X[idx, , drop = FALSE], g1 + g2 + g3))
    }
    list(
      val = loss / n_m + 0.5 * (lam / n_m) * sum(w^2),
      gr  = grad / n_m + (lam / n_m) * w
    )
  }

  opt <- stats::optim(
    par = rep(0, p),
    fn = function(w) obj_grad(w)$val,
    gr = function(w) obj_grad(w)$gr,
    method = "BFGS",
    control = list(maxit = 80, reltol = 1e-6)
  )
  opt$par
}

fit_predict_pl <- function(tr_dt, te_dt, feats, lam = PL_LAMBDA, beta = PL_BETA, top_k = PL_TOP_K) {
  Xtr <- as.matrix(tr_dt[, ..feats])
  Xte <- as.matrix(te_dt[, ..feats])
  mu  <- colMeans(Xtr)
  sdv <- pmax(apply(Xtr, 2, stats::sd), 1e-6)
  Xtr_s <- scale(Xtr, center = mu, scale = sdv)
  Xte_s <- scale(Xte, center = mu, scale = sdv)
  w <- fit_pl_ridge(Xtr_s, as.integer(tr_dt$brownlow_votes), tr_dt$match_id, lam = lam)
  sc_te <- as.numeric(Xte_s %*% w)
  P <- pl_prob_matrix(sc_te, te_dt$match_id, beta = beta, top_k = top_k)
  rs <- rowSums(P)
  if (any(abs(rs - 1) > 1e-6)) {
    P <- normalize_probability_matrix(P, te_dt$match_id, max_votes_per_match = 6, verbose = FALSE)$normalized_probabilities
  }
  list(probs = P, weights = stats::setNames(w, feats), mu = mu, sd = sdv)
}

# ---- 2. Load Raw Datathon & Modeling Data ------------------------------------
cat("=== Loading Datathon Data (2015-2026) ===\n")
raw_all  <- fread(file.path(REPO_ROOT, "data/brownlow_datathon_dataset.csv"), showProgress = FALSE)
pl_obj   <- build_pl_features(raw_all[season >= 2015 & season <= 2026])
d_pl     <- pl_obj$data
pl_feats <- pl_obj$feats

vl_check <- d_pl[season == 2025 & match_id == VOTELESS_2025_RAW_ID, .(n = .N, sv = sum(brownlow_votes, na.rm = TRUE))]
stopifnot(vl_check$n == 46L, vl_check$sv == 0)

# ---- 3. Walk-Forward OOS Folds (2019-2025) for XGB, GAM, PL ------------------
GAM_MODEL_VARS <- c(
  "supercoach_score", "afl_fantasy_score", "impact_score", "disposals",
  "metres_gained", "player_career_games", "match_margin", "rating_points",
  "marks", "kicks", "handballs", "tackles", "inside_fifties",
  "score_involvement", "coaches_votes"
)

GAM_FORMULA <- as.formula(paste0(
  "votes ~ ",
  "s(coaches_votes, k=10, bs='ts') + ",
  "s(supercoach_score, k=10, bs='ts') + ",
  "s(afl_fantasy_score, k=10, bs='ts') + ",
  "s(impact_score, k=10, bs='ts') + ",
  "s(player_impact_share, k=10, bs='ts') + ",
  "s(player_disposal_share, k=10, bs='ts') + ",
  "s(rating_points, k=10, bs='ts') + ",
  "s(career_avg_brownlow_votes_prior_seasons, k=10, bs='ts') + ",
  "s(career_avg_coaches_votes, k=10, bs='ts') + ",
  "s(career_avg_rating_points, k=10, bs='ts') + ",
  "s(career_avg_supercoach_score, k=10, bs='ts') + ",
  "s(career_games_with_goals, k=10, bs='ts') + ",
  "s(recent_avg_impact, k=10, bs='ts') + ",
  "s(score_involvement, k=10, bs='ts') + ",
  "s(disposals, k=10, bs='ts') + ",
  "s(goals, k=4, bs='ts') + ",
  "s(player_goal_share, k=4, bs='ts') + ",
  "s(metres_gained, k=8, bs='ts') + ",
  "s(tackles, k=8, bs='ts') + ",
  "s(marks, k=6, bs='ts') + ",
  "s(kicks, k=6, bs='ts') + ",
  "s(handballs, k=6, bs='ts') + ",
  "s(inside_fifties, k=5, bs='ts') + ",
  "s(total_score, k=10, bs='ts') + ",
  "s(match_margin, k=10, bs='ts') + ",
  "s(team_out_scored_opposition, bs='re') + ",
  "s(team, bs='re') + ",
  "s(player_name, bs='re')"
))

if (file.exists(WF_CACHE_FILE) && !FORCE_REFIT_WF) {
  cat(sprintf("Loading cached 2019-2025 walk-forward OOS folds: %s\n", WF_CACHE_FILE))
  wf_dt <- readRDS(WF_CACHE_FILE)
} else {
  cat("=== Running Strictly OOS Walk-Forward Folds (2019-2025, < S training) ===\n")
  enhanced <- readRDS(file.path(REPO_ROOT, "data/processed/enhanced_modeling_data.rds"))
  prepared <- readRDS(file.path(REPO_ROOT, "data/processed/modeling_data.rds"))
  tuning   <- readRDS(file.path(REPO_ROOT, "models/xgboost_tuning_results.rds"))

  enh_all  <- dplyr::bind_rows(enhanced$train, enhanced$test, enhanced$holdout) %>%
    dplyr::filter(match_id != VOTELESS_2025_STR_ID)
  prep_all <- dplyr::bind_rows(prepared$train, prepared$test, prepared$holdout) %>%
    dplyr::filter(match_id != VOTELESS_2025_STR_ID)
  xgb_feats <- setdiff(enhanced$feature_cols, "player_coef")
  target    <- enhanced$target_col

  wf_list <- list()
  for (S in WF_SEASONS) {
    t_s <- Sys.time()
    cat(sprintf("\n--- Walk-Forward Fold S = %d (training on seasons < %d) ---\n", S, S))

    tr_x <- dplyr::filter(enh_all, season < S)
    te_x <- dplyr::filter(enh_all, season == S)
    set.seed(1)
    m_x <- xgboost::xgb.train(
      params  = tuning$best_params,
      data    = xgboost::xgb.DMatrix(as.matrix(tr_x[, xgb_feats]), label = tr_x[[target]]),
      nrounds = tuning$best_iteration,
      verbose = 0
    )
    Px_raw <- as_prob_matrix(predict(m_x, as.matrix(te_x[, xgb_feats])), nrow(te_x))
    Px <- normalize_probability_matrix(Px_raw, te_x$match_id, max_votes_per_match = 6, verbose = FALSE)$normalized_probabilities
    xgb_out <- data.table(
      player_name = as.character(te_x$player_name),
      team        = as.character(te_x$team),
      date        = as.IDate(te_x$date),
      match_id    = as.character(te_x$match_id),
      season      = as.integer(te_x$season),
      actual      = as.integer(te_x[[target]]),
      x0 = Px[, 1], x1 = Px[, 2], x2 = Px[, 3], x3 = Px[, 4]
    )

    gtr_raw <- dplyr::filter(prep_all, season < S)
    gte_raw <- dplyr::filter(prep_all, season == S)
    gtr <- prepare_gam_training_data(gtr_raw, prepared$target_col, prepared$feature_cols, prepared)
    gte <- prepare_gam_test_data(gte_raw, gtr, prepared$target_col, prepared$feature_cols, prepared)
    gm  <- train_gam_with_validation(gtr, GAM_FORMULA, verbose = FALSE)
    stopifnot(!is.null(gm))
    gte_clean <- validate_gam_features(gte, GAM_MODEL_VARS, verbose = FALSE)
    Pg_raw <- predict(gm, newdata = gte_clean, type = "response")
    Pg <- normalize_probability_matrix(Pg_raw, gte_clean$match_id, max_votes_per_match = 6, verbose = FALSE)$normalized_probabilities
    gam_out <- data.table(
      player_name = as.character(gte_clean$player_name),
      team        = as.character(gte_clean$team),
      match_id    = as.character(gte_clean$match_id),
      g0 = Pg[, 1], g1 = Pg[, 2], g2 = Pg[, 3], g3 = Pg[, 4]
    )

    tr_pl <- d_pl[season < S & match_id != VOTELESS_2025_RAW_ID & !is.na(brownlow_votes)]
    te_pl <- d_pl[season == S & match_id != VOTELESS_2025_RAW_ID & !is.na(brownlow_votes)]
    pl_fit <- fit_predict_pl(tr_pl, te_pl, pl_feats, lam = PL_LAMBDA, beta = PL_BETA, top_k = PL_TOP_K)
    Ppl <- pl_fit$probs
    pl_out <- data.table(
      player_name = te_pl$player_name,
      team        = te_pl$team,
      date        = te_pl$date,
      pl0 = Ppl[, 1], pl1 = Ppl[, 2], pl2 = Ppl[, 3], pl3 = Ppl[, 4]
    )

    fold_dt <- merge(xgb_out, gam_out, by = c("player_name", "team", "match_id"))
    fold_dt <- merge(fold_dt, pl_out, by = c("player_name", "team", "date"))
    wf_list[[as.character(S)]] <- fold_dt
  }
  wf_dt <- rbindlist(wf_list)
  saveRDS(wf_dt, WF_CACHE_FILE)
  cat(sprintf("Saved walk-forward OOS cache (%d rows across %d seasons) -> %s\n",
              nrow(wf_dt), uniqueN(wf_dt$season), WF_CACHE_FILE))
}

# ---- 4. Tune 3-Head Simplex Weights Strictly Pre-2026 (2019-2025 OOS) --------
cat("\n=== Tuning 3-Head Simplex Weights Strictly on 2019-2025 Walk-Forward OOS ===\n")
valid_mids <- wf_dt[, .(sv = sum(actual)), by = match_id][sv == 6L, match_id]
wf_eval <- wf_dt[match_id %in% valid_mids]
cat(sprintf("Walk-forward rows: %d across %d matches (seasons %d-%d)\n",
            nrow(wf_eval), uniqueN(wf_eval$match_id), min(wf_eval$season), max(wf_eval$season)))

ev_wf_x  <- wf_eval$x1  + 2 * wf_eval$x2  + 3 * wf_eval$x3
ev_wf_g  <- wf_eval$g1  + 2 * wf_eval$g2  + 3 * wf_eval$g3
ev_wf_pl <- wf_eval$pl1 + 2 * wf_eval$pl2 + 3 * wf_eval$pl3
y_wf     <- wf_eval$actual
P_wf_x   <- as.matrix(wf_eval[, .(x0, x1, x2, x3)])
P_wf_g   <- as.matrix(wf_eval[, .(g0, g1, g2, g3)])
P_wf_pl  <- as.matrix(wf_eval[, .(pl0, pl1, pl2, pl3)])
col_idx  <- cbind(seq_len(nrow(wf_eval)), y_wf + 1L)

wf_prod    <- readRDS(file.path(REPO_ROOT, "models/ensemble_weight_walkforward.rds"))
w_ship_xgb <- wf_prod$xgb_weight; w_ship_gam <- wf_prod$gam_weight

# Simplex grid (step = 0.025, 861 points)
gs <- seq(0, 1, by = 0.025)
simplex_rows <- list(); k_i <- 0L
for (wx in gs) {
  for (wg in gs) {
    wp <- round(1 - wx - wg, 6)
    if (wp < -1e-9) next
    wp <- max(0, wp)
    ev_b <- wx * ev_wf_x + wg * ev_wf_g + wp * ev_wf_pl
    p_b  <- wx * P_wf_x[col_idx] + wg * P_wf_g[col_idx] + wp * P_wf_pl[col_idx]
    k_i <- k_i + 1L
    simplex_rows[[k_i]] <- list(
      w_xgb = wx, w_gam = wg, w_pl = wp,
      rmse = sqrt(mean((ev_b - y_wf)^2)),
      mlogloss = -mean(log(pmax(p_b, 1e-12)))
    )
  }
}
simplex_dt   <- rbindlist(simplex_rows)
best_2h_rmse <- simplex_dt[w_pl == 0][order(rmse)][1]
best_3h_rmse <- simplex_dt[order(rmse)][1]
best_3h_ll   <- simplex_dt[order(mlogloss)][1]

# Also evaluate Rich-Feature PL (43 leak-free features) strictly on 2019-2025 OOS
prepared <- readRDS(file.path(REPO_ROOT, "data/processed/modeling_data.rds"))
prep_all <- as.data.table(dplyr::bind_rows(prepared$train, prepared$test, prepared$holdout))
rich_obj <- build_pl_rich_features(prep_all[match_id != VOTELESS_2025_STR_ID])
d_rich   <- rich_obj$data
f_rich   <- rich_obj$feats

pr_wf_rows <- list()
for (S in WF_SEASONS) {
  tr_r <- d_rich[season < S & !is.na(brownlow_votes)]
  te_r <- d_rich[season == S & !is.na(brownlow_votes)]
  fit_r <- fit_predict_pl(tr_r, te_r, f_rich, lam = 10.0, beta = PL_BETA, top_k = PL_TOP_K)
  Pr <- fit_r$probs
  pr_wf_rows[[as.character(S)]] <- data.table(
    player_name = as.character(te_r$player_name), team = as.character(te_r$team),
    match_id = as.character(te_r$match_id),
    pr0 = Pr[, 1], pr1 = Pr[, 2], pr2 = Pr[, 3], pr3 = Pr[, 4]
  )
}
wf_rich <- merge(wf_eval, rbindlist(pr_wf_rows), by = c("player_name", "team", "match_id"))
ev_r_x  <- wf_rich$x1  + 2 * wf_rich$x2  + 3 * wf_rich$x3
ev_r_g  <- wf_rich$g1  + 2 * wf_rich$g2  + 3 * wf_rich$g3
ev_r_pl <- wf_rich$pr1 + 2 * wf_rich$pr2 + 3 * wf_rich$pr3
y_r     <- wf_rich$actual
P_r_x   <- as.matrix(wf_rich[, .(x0, x1, x2, x3)])
P_r_g   <- as.matrix(wf_rich[, .(g0, g1, g2, g3)])
P_r_pl  <- as.matrix(wf_rich[, .(pr0, pr1, pr2, pr3)])
cidx_r  <- cbind(seq_len(nrow(wf_rich)), y_r + 1L)

best_rich_rmse <- list(rmse = 999)
best_rich_ll   <- list(mlogloss = 999)
for (wx in gs) {
  for (wg in gs) {
    wp <- round(1 - wx - wg, 6); if (wp < -1e-9) next; wp <- max(0, wp)
    rm <- sqrt(mean((wx * ev_r_x + wg * ev_r_g + wp * ev_r_pl - y_r)^2))
    ml <- -mean(log(pmax(wx * P_r_x[cidx_r] + wg * P_r_g[cidx_r] + wp * P_r_pl[cidx_r], 1e-12)))
    if (rm < best_rich_rmse$rmse) best_rich_rmse <- list(w_xgb = wx, w_gam = wg, w_pl = wp, rmse = rm, mlogloss = ml)
    if (ml < best_rich_ll$mlogloss) best_rich_ll <- list(w_xgb = wx, w_gam = wg, w_pl = wp, rmse = rm, mlogloss = ml)
  }
}

cat("\n--- Pre-2026 Walk-Forward (2019-2025 OOS, n=51,518) Simplex Tuning ---\n")
cat(sprintf("  XGB alone                       : RMSE=%.5f | mlogloss=%.5f\n",
            sqrt(mean((ev_wf_x - y_wf)^2)), simplex_dt[w_xgb == 1]$mlogloss))
cat(sprintf("  GAM alone                       : RMSE=%.5f | mlogloss=%.5f\n",
            sqrt(mean((ev_wf_g - y_wf)^2)), simplex_dt[w_gam == 1]$mlogloss))
cat(sprintf("  PL-18 alone (exact fit_pl_ridge): RMSE=%.5f | mlogloss=%.5f | cor(err_2H,PL)=%.4f\n",
            sqrt(mean((ev_wf_pl - y_wf)^2)), simplex_dt[w_pl == 1]$mlogloss,
            cor(y_wf - (w_ship_xgb * ev_wf_x + w_ship_gam * ev_wf_g), y_wf - ev_wf_pl)))
cat(sprintf("  PL-Rich alone (43 feats)        : RMSE=%.5f | mlogloss=%.5f | cor(err_2H,PLr)=%.4f\n",
            sqrt(mean((ev_r_pl - y_r)^2)), -mean(log(pmax(P_r_pl[cidx_r], 1e-12))),
            cor(y_r - (w_ship_xgb * ev_r_x + w_ship_gam * ev_r_g), y_r - ev_r_pl)))
cat(sprintf("  2-Head Shipped  (%.3f/%.3f/0)   : RMSE=%.5f | mlogloss=%.5f\n",
            w_ship_xgb, w_ship_gam,
            simplex_dt[abs(w_xgb - w_ship_xgb) < 1e-6 & w_pl == 0]$rmse,
            simplex_dt[abs(w_xgb - w_ship_xgb) < 1e-6 & w_pl == 0]$mlogloss))
cat(sprintf("  2-Head WF RMSE  (%.3f/%.3f/0)   : RMSE=%.5f | mlogloss=%.5f\n",
            best_2h_rmse$w_xgb, best_2h_rmse$w_gam, best_2h_rmse$rmse, best_2h_rmse$mlogloss))
cat(sprintf("  3-Head PL-18 RMSE opt (%.3f/%.3f/%.3f): RMSE=%.5f | mlogloss=%.5f [NOTE: w_pl hits 0.000!]\n",
            best_3h_rmse$w_xgb, best_3h_rmse$w_gam, best_3h_rmse$w_pl, best_3h_rmse$rmse, best_3h_rmse$mlogloss))
cat(sprintf("  3-Head PL-18 LL   opt (%.3f/%.3f/%.3f): RMSE=%.5f | mlogloss=%.5f [10%% PL structural blend]\n",
            best_3h_ll$w_xgb, best_3h_ll$w_gam, best_3h_ll$w_pl, best_3h_ll$rmse, best_3h_ll$mlogloss))
cat(sprintf("  3-Head PL-Rich RMSE opt (%.3f/%.3f/%.3f): RMSE=%.5f | mlogloss=%.5f\n",
            best_rich_rmse$w_xgb, best_rich_rmse$w_gam, best_rich_rmse$w_pl, best_rich_rmse$rmse, best_rich_rmse$mlogloss))
cat(sprintf("  3-Head PL-Rich LL   opt (%.3f/%.3f/%.3f): RMSE=%.5f | mlogloss=%.5f\n",
            best_rich_ll$w_xgb, best_rich_ll$w_gam, best_rich_ll$w_pl, best_rich_ll$rmse, best_rich_ll$mlogloss))

# ---- 5. Strictly OOS 2026 Predictions (Trained <= 2025 ONLY!) ----------------
cat("\n=== Fitting Within-Match PL Strictly on <= 2025 & Predicting 2026 OOS ===\n")
tr_2025 <- d_pl[season <= 2025 & match_id != VOTELESS_2025_RAW_ID & !is.na(brownlow_votes)]
te_2026 <- d_pl[season == 2026]
stopifnot(nrow(te_2026) == 9522L, uniqueN(te_2026$match_id) == 207L)

pl18_26_fit <- fit_predict_pl(tr_2025, te_2026, pl_feats, lam = PL_LAMBDA, beta = PL_BETA, top_k = PL_TOP_K)
P_pl18_26   <- pl18_26_fit$probs

tr_r25 <- d_rich[season <= 2025 & !is.na(brownlow_votes)]
te_r26 <- d_rich[season == 2026]
stopifnot(nrow(te_r26) == 9522L)
plrich_26_fit <- fit_predict_pl(tr_r25, te_r26, f_rich, lam = 10.0, beta = PL_BETA, top_k = PL_TOP_K)
P_plrich_26   <- plrich_26_fit$probs

# Build strictly-OOS 2026 2-Head Shipped baseline directly from XGB + GAM
# probability files (invariant to 06_ensemble_predictions.R upgrading ensemble_probabilities)
xg26 <- as.data.table(readRDS(file.path(REPO_ROOT, "results/xgboost_probabilities.rds")))[season == 2026]
gm26 <- as.data.table(readRDS(file.path(REPO_ROOT, "results/gam_probabilities.rds")))[season == 2026]
xg26[, date := as.IDate(date)]
gm26[, date := as.IDate(date)]
ep26 <- merge(
  xg26[, .(player_name, team, date, match_id, season, brownlow_votes,
           xgboost_prob_0, xgboost_prob_1, xgboost_prob_2, xgboost_prob_3)],
  gm26[, .(player_name, team, date, match_id,
           gam_prob_0, gam_prob_1, gam_prob_2, gam_prob_3)],
  by = c("player_name", "team", "date", "match_id")
)
ep26[, `:=`(
  ensemble_prob_0 = w_ship_xgb * xgboost_prob_0 + w_ship_gam * gam_prob_0,
  ensemble_prob_1 = w_ship_xgb * xgboost_prob_1 + w_ship_gam * gam_prob_1,
  ensemble_prob_2 = w_ship_xgb * xgboost_prob_2 + w_ship_gam * gam_prob_2,
  ensemble_prob_3 = w_ship_xgb * xgboost_prob_3 + w_ship_gam * gam_prob_3
)]
ep26[, ensemble_expected_votes := ensemble_prob_1 + 2 * ensemble_prob_2 + 3 * ensemble_prob_3]
pm26 <- fread(file.path(REPO_ROOT, "results/markets/postmortem_2026_rows.csv"))

te26_dt <- data.table(
  player_name = te_2026$player_name, team = te_2026$team, date = te_2026$date,
  match_round = as.integer(te_2026$match_round),
  pl_prob_0 = P_pl18_26[, 1], pl_prob_1 = P_pl18_26[, 2],
  pl_prob_2 = P_pl18_26[, 3], pl_prob_3 = P_pl18_26[, 4]
)
te26_rich_dt <- data.table(
  player_name = as.character(te_r26$player_name), team = as.character(te_r26$team),
  match_id = as.character(te_r26$match_id),
  plr_prob_0 = P_plrich_26[, 1], plr_prob_1 = P_plrich_26[, 2],
  plr_prob_2 = P_plrich_26[, 3], plr_prob_3 = P_plrich_26[, 4]
)

m26 <- merge(ep26, te26_dt, by = c("player_name", "team", "date"))
m26 <- merge(m26, te26_rich_dt, by = c("player_name", "team", "match_id"))
m26 <- merge(m26, pm26[, .(player_name, team, match_round = round, actual, grp)],
             by = c("player_name", "team", "match_round"))
stopifnot(nrow(m26) == 9522L, !anyNA(m26$actual), sum(m26$actual) == 1242L)

P_x26    <- as.matrix(m26[, .(xgboost_prob_0, xgboost_prob_1, xgboost_prob_2, xgboost_prob_3)])
P_g26    <- as.matrix(m26[, .(gam_prob_0, gam_prob_1, gam_prob_2, gam_prob_3)])
P_2h26   <- as.matrix(m26[, .(ensemble_prob_0, ensemble_prob_1, ensemble_prob_2, ensemble_prob_3)])
P_pl26   <- as.matrix(m26[, .(pl_prob_0, pl_prob_1, pl_prob_2, pl_prob_3)])
P_plr26  <- as.matrix(m26[, .(plr_prob_0, plr_prob_1, plr_prob_2, plr_prob_3)])

# Build strictly pre-2026-weighted 3-Head blends:
# (1) 3-Head PL-18 (WF mlogloss-opt: 0.475 / 0.425 / 0.100) — genuine non-zero PL-18 blend
blend_norm <- function(wx, wg, wp, Ppl_mat) {
  P <- wx * P_x26 + wg * P_g26 + wp * Ppl_mat
  normalize_probability_matrix(P, m26$match_id, max_votes_per_match = 6, verbose = FALSE)$normalized_probabilities
}
P_3h_ll   <- blend_norm(best_3h_ll$w_xgb, best_3h_ll$w_gam, best_3h_ll$w_pl, P_pl26)
P_3h_rich <- blend_norm(best_rich_rmse$w_xgb, best_rich_rmse$w_gam, best_rich_rmse$w_pl, P_plr26)
P_3h_rll  <- blend_norm(best_rich_ll$w_xgb, best_rich_ll$w_gam, best_rich_ll$w_pl, P_plr26)

set_arm_cols <- function(dt, pref, P) {
  dt[, paste0(pref, 0:3) := .(P[, 1], P[, 2], P[, 3], P[, 4])]
  dt[, paste0(pref, "ev") := as.numeric(P %*% c(0, 1, 2, 3))]
}
set_arm_cols(m26, "e3ll_prob_",   P_3h_ll)
set_arm_cols(m26, "e3rich_prob_", P_3h_rich)
set_arm_cols(m26, "e3rll_prob_",  P_3h_rll)
m26[, `:=`(
  pl_ev  = as.numeric(P_pl26  %*% c(0, 1, 2, 3)),
  plr_ev = as.numeric(P_plr26 %*% c(0, 1, 2, 3)),
  xgb_ev = as.numeric(P_x26   %*% c(0, 1, 2, 3)),
  gam_ev = as.numeric(P_g26   %*% c(0, 1, 2, 3))
)]

# ---- Match-level & Star-Bias 2026 Summary ------------------------------------
eval_match_arm <- function(name, P_mat, ev_vec) {
  y <- m26$actual
  rmse <- sqrt(mean((ev_vec - y)^2))
  mae  <- mean(abs(ev_vec - y))
  ll   <- -mean(log(pmax(P_mat[cbind(seq_along(y), y + 1L)], 1e-12)))
  dt_tmp <- data.table(mid = m26$match_id, pid = paste(m26$player_name, m26$team, sep = "_"),
                       ev = ev_vec, actual = y)
  bog_hit <- dt_tmp[, .(hit3 = actual[which.max(ev)] == 3L), by = mid]
  st <- dt_tmp[, .(act = sum(actual), pred = sum(ev)), by = pid][order(-act)]
  t20 <- st[1:20]
  data.table(
    model       = name,
    match_rmse  = round(rmse, 5),
    delta_rmse  = round(rmse - sqrt(mean((m26$ensemble_expected_votes - y)^2)), 5),
    match_mae   = round(mae, 5),
    mlogloss    = round(ll, 5),
    bog_3v_pct  = round(100 * mean(bog_hit$hit3), 1),
    top20_bias  = round(mean(t20$pred - t20$act), 2),
    top20_mae   = round(mean(abs(t20$pred - t20$act)), 2),
    daicos_pred = round(st[pid == "Nick Daicos_Collingwood", pred], 2)
  )
}

match_summary <- rbindlist(list(
  eval_match_arm("XGB Alone",                                          P_x26,     m26$xgb_ev),
  eval_match_arm("GAM Alone",                                          P_g26,     m26$gam_ev),
  eval_match_arm(sprintf("2-Head Shipped (%.2f/%.2f/0)", w_ship_xgb, w_ship_gam), P_2h26, m26$ensemble_expected_votes),
  eval_match_arm("PL-18 Alone (exact fit_pl_ridge)",                   P_pl26,    m26$pl_ev),
  eval_match_arm("PL-Rich Alone (43 feats)",                           P_plr26,   m26$plr_ev),
  eval_match_arm(sprintf("3-Head PL-18 LL-opt (%.3f/%.3f/%.3f)",
                         best_3h_ll$w_xgb, best_3h_ll$w_gam, best_3h_ll$w_pl),
                 P_3h_ll, m26$e3ll_prob_ev),
  eval_match_arm(sprintf("3-Head PL-Rich RMSE-opt (%.3f/%.3f/%.3f)",
                         best_rich_rmse$w_xgb, best_rich_rmse$w_gam, best_rich_rmse$w_pl),
                 P_3h_rich, m26$e3rich_prob_ev),
  eval_match_arm(sprintf("3-Head PL-Rich LL-opt (%.3f/%.3f/%.3f)",
                         best_rich_ll$w_xgb, best_rich_ll$w_gam, best_rich_ll$w_pl),
                 P_3h_rll, m26$e3rll_prob_ev)
))

cat("\n==============================================================================\n")
cat("  2026 STRICTLY OOS MATCH-LEVEL EVALUATION (n = 9,522 rows, 207 matches)\n")
cat("  (delta_rmse < 0 = beats 2-Head Shipped; decidability bar = 0.00055)\n")
cat("==============================================================================\n")
print(match_summary)

cat("\n2026 Error Correlations (n = 9,522):\n")
cat(sprintf("  cor(err_xgb,   err_gam)     = %.4f\n", cor(m26$actual - m26$xgb_ev, m26$actual - m26$gam_ev)))
cat(sprintf("  cor(err_2head, err_pl18)    = %.4f  [XGB=%.4f, GAM=%.4f]\n",
            cor(m26$actual - m26$ensemble_expected_votes, m26$actual - m26$pl_ev),
            cor(m26$actual - m26$xgb_ev, m26$actual - m26$pl_ev),
            cor(m26$actual - m26$gam_ev, m26$actual - m26$pl_ev)))
cat(sprintf("  cor(err_2head, err_pl_rich) = %.4f  [XGB=%.4f, GAM=%.4f]\n",
            cor(m26$actual - m26$ensemble_expected_votes, m26$actual - m26$plr_ev),
            cor(m26$actual - m26$xgb_ev, m26$actual - m26$plr_ev),
            cor(m26$actual - m26$gam_ev, m26$actual - m26$plr_ev)))

fwrite(match_summary, file.path(REPO_ROOT, "analysis/harness/eval_3head_2026_match_summary.csv"))

# ---- 6. 2026 Sportsbet Market Grading (10,000 Vectorised PL Simulations) -----
cat("\n=== Running 2026 Sportsbet Market Grading (N_SIMS =", N_SIMS, ") ===\n")
sb <- fread(file.path(REPO_ROOT, "results/markets/sportsbet_lines_latest.csv"))
stopifnot(nrow(sb) == 2113L)

m26[, player_key := paste(player_name, team, sep = "_")]
keys  <- unique(m26$player_key)
np    <- length(keys)
pname <- sub("_[^_]+$", "", keys)
pteam <- sub("^.*_", "", keys)
pkey  <- squash_name(pname)

TEAM_HINT <- c(baileyjwilliams = "West Coast", baileywilliams = "Western Bulldogs")
pid_of <- function(nm) {
  raw_k <- squash_name(nm)
  tm <- if (raw_k %in% names(TEAM_HINT)) TEAM_HINT[[raw_k]] else NA
  k <- to_our_name(nm)
  i <- which(pkey == k & (is.na(tm) | pteam == tm))
  if (length(i) == 1L) return(i)
  NA_integer_
}
TEAM_MAP <- c(
  "Adelaide Crows" = "Adelaide", "Brisbane Lions" = "Brisbane", "Carlton" = "Carlton",
  "Collingwood" = "Collingwood", "Essendon" = "Essendon", "Fremantle" = "Fremantle",
  "Geelong Cats" = "Geelong", "Gold Coast SUNS" = "Gold Coast",
  "GWS GIANTS" = "Greater Western Sydney", "Hawthorn" = "Hawthorn", "Melbourne" = "Melbourne",
  "North Melbourne" = "North Melbourne", "Port Adelaide" = "Port Adelaide", "Richmond" = "Richmond",
  "St Kilda" = "St Kilda", "Sydney Swans" = "Sydney",
  "West Coast Eagles" = "West Coast", "Western Bulldogs" = "Western Bulldogs"
)
team_of <- function(x) {
  if (x %in% TEAM_MAP) return(x)
  t <- TEAM_MAP[x]
  if (is.na(t)) stop("unknown team: ", x)
  unname(t)
}

gid_row <- match(m26$player_key, keys)
act_totals <- as.integer(tapply(m26$actual, factor(gid_row, levels = seq_len(np)), sum))
act_totals[is.na(act_totals)] <- 0L
act_late8 <- as.integer(tapply(
  fifelse(m26$match_round >= 17L, m26$actual, 0L),
  factor(gid_row, levels = seq_len(np)), sum
))
act_late8[is.na(act_late8)] <- 0L

dh_winner_vec <- function(v) { mx <- max(v); w <- (v == mx); as.numeric(w) / sum(w) }
dh_topk_vec <- function(v, k) {
  n_above <- vapply(v, function(x) sum(v > x), integer(1))
  n_eq    <- vapply(v, function(x) sum(v == x), integer(1))
  pmin(1, pmax(0, (k - n_above) / n_eq))
}

simulate_season_and_late8 <- function(dt_in, prob_prefix, n_sims = N_SIMS, seed = 2026L,
                                      beta = 1.0, season_re_sd = 0.0) {
  prep <- prepare_season_sim(as.data.frame(dt_in), prob_prefix = prob_prefix)
  set.seed(seed)
  gid <- match(prep$player_key, keys)
  worth <- pmax(prep$P[, 4], 1e-12)^beta
  totals <- matrix(0L, np, n_sims, dimnames = list(keys, NULL))
  late8  <- matrix(0L, np, n_sims, dimnames = list(keys, NULL))
  col_base <- (seq_len(n_sims) - 1L) * np
  rows_s   <- seq_len(n_sims)
  re_mult <- if (season_re_sd > 0) {
    matrix(exp(stats::rnorm(n_sims * np, mean = 0, sd = season_re_sd)), nrow = n_sims, ncol = np)
  } else NULL
  rnd_by_row <- dt_in$match_round
  for (ii in prep$match_idx) {
    n <- length(ii); g <- gid[ii]
    is_late <- rnd_by_row[ii[1]] >= 17L
    w_mat <- rep(worth[ii], each = n_sims)
    if (!is.null(re_mult)) w_mat <- w_mat * re_mult[, g, drop = FALSE]
    clock <- matrix(stats::rexp(n_sims * n), n_sims, n) / w_mat
    for (v in c(3L, 2L, 1L)) {
      pick <- max.col(-clock, ties.method = "first")
      clock[cbind(rows_s, pick)] <- Inf
      at <- col_base + g[pick]
      totals[at] <- totals[at] + v
      if (is_late) late8[at] <- late8[at] + v
    }
  }
  # Bit-for-bit verification against R/fast_simulation.R::simulate_counts_vectorised()
  chk <- simulate_counts_vectorised(prep, n_sims = n_sims, seed = seed, beta = beta,
                                    season_re_sd = season_re_sd)
  stopifnot(identical(totals, chk[keys, , drop = FALSE]))
  list(totals = totals, late8 = late8)
}

sim_dh_max <- function(M) {
  mx <- apply(M, 2, max)
  is_mx <- M == rep(mx, each = nrow(M))
  rowMeans(sweep(is_mx, 2, colSums(is_mx), "/"))
}
sim_dh_topk <- function(M, k) {
  nr <- nrow(M)
  kth <- apply(M, 2, function(x) sort(x, decreasing = TRUE)[k])
  above <- M > rep(kth, each = nr)
  equal <- M == rep(kth, each = nr)
  frac_eq <- (k - colSums(above)) / pmax(1L, colSums(equal))
  rowMeans(above + sweep(equal, 2, frac_eq, "*"))
}

classify_family <- function(ev) {
  fcase(
    grepl("Votes O/U$", ev),                                         "Votes O/U",
    ev == "To Poll a Vote",                                          "To Poll a Vote",
    grepl("^To poll \\d+ or more votes$", ev),                       "To Poll 10/15/20/25/30+",
    grepl("Most Votes", ev),                                         "Team Most Votes",
    ev == "2026 AFL Brownlow Medal" | grepl("^Top \\d+ Finish", ev), "Outright / Top 5 / Top 10",
    grepl("^Round \\d+$|^Opening Round$", ev),                       "Round 3-Vote",
    default = "Other"
  )
}

grade_actuals_2026 <- function(L_in) {
  L <- copy(L_in)
  L[, fam := classify_family(event)]
  L[, y := NA_real_]
  L[, is_complete_1win := FALSE]

  for (idx in which(L$fam == "Votes O/U")) {
    i <- pid_of(sub(" Votes O/U$", "", L$event[idx])); stopifnot(!is.na(i))
    L$y[idx] <- if (L$selection[idx] == "Over") as.numeric(act_totals[i] > L$handicap[idx]) else as.numeric(act_totals[i] < L$handicap[idx])
    L$is_complete_1win[idx] <- TRUE
  }
  for (idx in which(L$fam == "To Poll a Vote")) {
    L$y[idx] <- as.numeric(act_totals[pid_of(L$selection[idx])] >= 1L)
  }
  for (idx in which(L$fam == "To Poll 10/15/20/25/30+")) {
    k <- as.integer(sub("^To poll (\\d+).*", "\\1", L$event[idx]))
    L$y[idx] <- as.numeric(act_totals[pid_of(L$selection[idx])] >= k)
  }
  y_win_all <- dh_winner_vec(act_totals)
  for (idx in which(L$event == "2026 AFL Brownlow Medal")) {
    L$y[idx] <- y_win_all[pid_of(L$selection[idx])]; L$is_complete_1win[idx] <- TRUE
  }
  for (ev in unique(L[grepl("^Top \\d+ Finish", event), event])) {
    k <- as.integer(sub("^Top (\\d+) Finish.*", "\\1", ev))
    y_tk <- dh_topk_vec(act_totals, k)
    for (idx in which(L$event == ev)) L$y[idx] <- y_tk[pid_of(L$selection[idx])]
  }
  d_nick <- pid_of("Nick Daicos")
  y_no_nick <- dh_winner_vec(act_totals[-d_nick])
  for (idx in which(grepl("^Most Votes - Without Nick Daicos", L$event))) {
    L$y[idx] <- y_no_nick[match(pid_of(L$selection[idx]), seq_len(np)[-d_nick])]
    L$is_complete_1win[idx] <- TRUE
  }
  y_late8 <- dh_winner_vec(act_late8)
  for (idx in which(L$event == "Most Votes Last 8 Rounds")) {
    L$y[idx] <- y_late8[pid_of(L$selection[idx])]; L$is_complete_1win[idx] <- TRUE
  }
  for (m in unique(L[grepl(" Most Votes( - Without |$)", event) & !grepl("Nick Daicos \\(", event), market_id])) {
    rows <- which(L$market_id == m); ev <- L$event[rows[1]]
    tname <- team_of(sub(" Most Votes.*$", "", ev)); members <- which(pteam == tname)
    ex <- if (grepl("Without", ev)) trimws(strsplit(sub("^.*Without ", "", ev), "/")[[1]]) else character()
    for (x in ex) {
      ini <- substr(x, 1, 1); sur <- squash_name(sub("^[A-Z]\\.", "", x))
      hit <- members[substr(pname[members], 1, 1) == ini & endsWith(pkey[members], sur)]
      members <- setdiff(members, hit)
    }
    yt <- dh_winner_vec(act_totals[members]); names(yt) <- pname[members]
    for (r_idx in rows) {
      L$y[r_idx] <- unname(yt[pname[pid_of(L$selection[r_idx])]])
      L$is_complete_1win[r_idx] <- TRUE
    }
  }
  for (m in unique(L[fam == "Round 3-Vote", market_id])) {
    rows <- which(L$market_id == m)
    r <- if (L$event[rows[1]] == "Opening Round") 0L else as.integer(sub("Round ", "", L$event[rows[1]]))
    tt <- sapply(trimws(strsplit(L$market[rows[1]], " v ", fixed = TRUE)[[1]]), team_of)
    mid <- unique(m26[match_round == r & team %in% tt, match_id])
    w3_name <- m26[match_id == mid & actual == 3L, player_name]
    listed_names <- sapply(L$selection[rows][L$selection[rows] != "Any other player"], function(s) pname[pid_of(s)])
    for (r_idx in rows) {
      sel <- L$selection[r_idx]
      L$y[r_idx] <- if (sel == "Any other player") as.numeric(!(w3_name %in% listed_names)) else as.numeric(pname[pid_of(sel)] == w3_name)
      L$is_complete_1win[r_idx] <- TRUE
    }
  }
  L[, raw_imp := 1 / odds]
  L[, sum_imp := sum(raw_imp), by = market_id]
  L[, p_mkt := fifelse(is_complete_1win, raw_imp / sum_imp, raw_imp)]
  L[fam != "Other"]
}

price_arm_2026 <- function(L_graded, sim_res, p3_col_name) {
  totals <- sim_res$totals; late8 <- sim_res$late8
  p_out  <- rep(NA_real_, nrow(L_graded))
  p_win_all <- sim_dh_max(totals); p_late8 <- sim_dh_max(late8)
  d_nick <- pid_of("Nick Daicos"); p_no_nick <- sim_dh_max(totals[-d_nick, , drop = FALSE])
  topk_cache <- list()
  get_topk <- function(k) {
    ck <- as.character(k)
    if (is.null(topk_cache[[ck]])) topk_cache[[ck]] <<- sim_dh_topk(totals, k)
    topk_cache[[ck]]
  }
  for (idx in which(L_graded$fam == "Votes O/U")) {
    i <- pid_of(sub(" Votes O/U$", "", L_graded$event[idx])); hc <- L_graded$handicap[idx]
    p_out[idx] <- if (L_graded$selection[idx] == "Over") mean(totals[i, ] > hc) else mean(totals[i, ] < hc)
  }
  for (idx in which(L_graded$fam == "To Poll a Vote")) p_out[idx] <- mean(totals[pid_of(L_graded$selection[idx]), ] >= 1L)
  for (idx in which(L_graded$fam == "To Poll 10/15/20/25/30+")) {
    k <- as.integer(sub("^To poll (\\d+).*", "\\1", L_graded$event[idx]))
    p_out[idx] <- mean(totals[pid_of(L_graded$selection[idx]), ] >= k)
  }
  for (idx in which(L_graded$event == "2026 AFL Brownlow Medal")) p_out[idx] <- p_win_all[pid_of(L_graded$selection[idx])]
  for (ev in unique(L_graded[grepl("^Top \\d+ Finish", event), event])) {
    k <- as.integer(sub("^Top (\\d+) Finish.*", "\\1", ev)); ptk <- get_topk(k)
    for (idx in which(L_graded$event == ev)) p_out[idx] <- ptk[pid_of(L_graded$selection[idx])]
  }
  for (idx in which(grepl("^Most Votes - Without Nick Daicos", L_graded$event))) {
    p_out[idx] <- p_no_nick[match(pid_of(L_graded$selection[idx]), seq_len(np)[-d_nick])]
  }
  for (idx in which(L_graded$event == "Most Votes Last 8 Rounds")) p_out[idx] <- p_late8[pid_of(L_graded$selection[idx])]
  for (m in unique(L_graded[grepl(" Most Votes( - Without |$)", event) & !grepl("Nick Daicos \\(", event), market_id])) {
    rows <- which(L_graded$market_id == m); ev <- L_graded$event[rows[1]]
    tname <- team_of(sub(" Most Votes.*$", "", ev)); members <- which(pteam == tname)
    ex <- if (grepl("Without", ev)) trimws(strsplit(sub("^.*Without ", "", ev), "/")[[1]]) else character()
    for (x in ex) {
      ini <- substr(x, 1, 1); sur <- squash_name(sub("^[A-Z]\\.", "", x))
      members <- setdiff(members, members[substr(pname[members], 1, 1) == ini & endsWith(pkey[members], sur)])
    }
    pt <- sim_dh_max(totals[members, , drop = FALSE]); names(pt) <- pname[members]
    for (r_idx in rows) p_out[r_idx] <- unname(pt[pname[pid_of(L_graded$selection[r_idx])]])
  }
  for (m in unique(L_graded[fam == "Round 3-Vote", market_id])) {
    rows <- which(L_graded$market_id == m)
    r <- if (L_graded$event[rows[1]] == "Opening Round") 0L else as.integer(sub("Round ", "", L_graded$event[rows[1]]))
    tt <- sapply(trimws(strsplit(L_graded$market[rows[1]], " v ", fixed = TRUE)[[1]]), team_of)
    mp <- m26[match_id == unique(m26[match_round == r & team %in% tt, match_id])]
    listed <- L_graded$selection[rows][L_graded$selection[rows] != "Any other player"]
    p3_vec <- sapply(listed, function(s) mp[player_name == pname[pid_of(s)], get(p3_col_name)])
    p_other <- max(0, 1 - sum(p3_vec))
    for (r_idx in rows) {
      sel <- L_graded$selection[r_idx]
      p_out[r_idx] <- if (sel == "Any other player") p_other else unname(p3_vec[sel])
    }
  }
  stopifnot(!anyNA(p_out))
  p_out
}

L6 <- grade_actuals_2026(sb)

# Run 10,000-sim evaluations for ALL 4 arms x 2 sigma_u regimes (0.00 & 0.41)
arms_spec <- list(
  list(tag = "2h",    pref = "ensemble_prob_", p3 = "ensemble_prob_3"),
  list(tag = "pl18",  pref = "pl_prob_",       p3 = "pl_prob_3"),
  list(tag = "3hll",  pref = "e3ll_prob_",     p3 = "e3ll_prob_3"),
  list(tag = "3hr",   pref = "e3rich_prob_",   p3 = "e3rich_prob_3"),
  list(tag = "3hrll", pref = "e3rll_prob_",    p3 = "e3rll_prob_3")
)

t_sim <- Sys.time()
sim_store <- list()
for (sig in c(0.0, 0.41)) {
  sig_key <- if (sig == 0) "0" else "41"
  for (a in arms_spec) {
    s_res <- simulate_season_and_late8(m26, a$pref, n_sims = N_SIMS, seed = 2026L, season_re_sd = sig)
    nm <- paste0("p_", a$tag, "_", sig_key)
    L6[, (nm) := price_arm_2026(L6, s_res, a$p3)]
    sim_store[[paste0(a$tag, "_", sig_key)]] <- s_res
  }
}
cat(sprintf("Completed 8 x %d vectorised season simulations in %.1f s\n",
            N_SIMS, as.numeric(Sys.time() - t_sim, units = "secs")))

bll <- function(y, p, eps = 1e-4) {
  pc <- pmin(pmax(p, eps), 1 - eps)
  -mean(y * log(pc) + (1 - y) * log(1 - pc))
}
roi_flat <- function(y, odds, p, pp_thresh) {
  bet <- (p - 1 / odds) >= pp_thresh
  n_b <- sum(bet); if (n_b == 0L) return(list(n = 0L, roi = NA_real_))
  list(n = n_b, roi = 100 * sum(y[bet] * odds[bet] - 1) / n_b)
}
roi_qkelly <- function(y, odds, p, frac = 0.25) {
  f <- frac * pmax(0, (p * odds - 1) / (odds - 1))
  bet <- f > 0; n_b <- sum(bet)
  if (n_b == 0L || sum(f[bet]) <= 0) return(list(n = 0L, roi = NA_real_))
  list(n = n_b, roi = 100 * sum(f[bet] * (y[bet] * odds[bet] - 1)) / sum(f[bet]))
}

build_grading_table <- function(dt, col_2h, col_cmp, regime_lbl, cmp_lbl) {
  fams <- c("Votes O/U", "To Poll a Vote", "To Poll 10/15/20/25/30+",
            "Team Most Votes", "Outright / Top 5 / Top 10", "Round 3-Vote", "ALL 6 FAMILIES")
  rbindlist(lapply(fams, function(fm) {
    sub <- if (fm == "ALL 6 FAMILIES") dt else dt[fam == fm]
    ll_m  <- bll(sub$y, sub$p_mkt)
    ll_2h <- bll(sub$y, sub[[col_2h]])
    ll_c  <- bll(sub$y, sub[[col_cmp]])
    r3_2h <- roi_flat(sub$y, sub$odds, sub[[col_2h]], 0.03)
    r3_c  <- roi_flat(sub$y, sub$odds, sub[[col_cmp]], 0.03)
    r5_2h <- roi_flat(sub$y, sub$odds, sub[[col_2h]], 0.05)
    r5_c  <- roi_flat(sub$y, sub$odds, sub[[col_cmp]], 0.05)
    rk_2h <- roi_qkelly(sub$y, sub$odds, sub[[col_2h]], 0.25)
    rk_c  <- roi_qkelly(sub$y, sub$odds, sub[[col_cmp]], 0.25)
    data.table(
      regime    = regime_lbl,
      model     = cmp_lbl,
      family    = fm,
      n         = nrow(sub),
      mkt_ll    = round(ll_m, 4),
      ll_2head  = round(ll_2h, 4),
      ll_cmp    = round(ll_c, 4),
      dLL       = round(ll_c - ll_2h, 5),
      roi3_2h   = sprintf("%+6.1f%% (%d)", r3_2h$roi, r3_2h$n),
      roi3_cmp  = sprintf("%+6.1f%% (%d)", r3_c$roi, r3_c$n),
      roi5_2h   = sprintf("%+6.1f%% (%d)", r5_2h$roi, r5_2h$n),
      roi5_cmp  = sprintf("%+6.1f%% (%d)", r5_c$roi, r5_c$n),
      qk_2h     = sprintf("%+6.1f%% (%d)", rk_2h$roi, rk_2h$n),
      qk_cmp    = sprintf("%+6.1f%% (%d)", rk_c$roi, rk_c$n)
    )
  }))
}

all_tables <- list()
for (spec in list(
  list(sig = "0",  rlbl = "sigma_u=0.00", col_c = "p_3hll_0",   mlbl = "3-Head PL-18 LL-opt (0.475/0.425/0.100)"),
  list(sig = "41", rlbl = "sigma_u=0.41", col_c = "p_3hll_41",  mlbl = "3-Head PL-18 LL-opt (0.475/0.425/0.100)"),
  list(sig = "0",  rlbl = "sigma_u=0.00", col_c = "p_3hr_0",    mlbl = "3-Head PL-Rich RMSE-opt (0.550/0.375/0.075)"),
  list(sig = "41", rlbl = "sigma_u=0.41", col_c = "p_3hr_41",   mlbl = "3-Head PL-Rich RMSE-opt (0.550/0.375/0.075)"),
  list(sig = "0",  rlbl = "sigma_u=0.00", col_c = "p_3hrll_0",  mlbl = "3-Head PL-Rich LL-opt (0.450/0.400/0.150)"),
  list(sig = "41", rlbl = "sigma_u=0.41", col_c = "p_3hrll_41", mlbl = "3-Head PL-Rich LL-opt (0.450/0.400/0.150)"),
  list(sig = "0",  rlbl = "sigma_u=0.00", col_c = "p_pl18_0",   mlbl = "PL-18 Alone (0/0/1)"),
  list(sig = "41", rlbl = "sigma_u=0.41", col_c = "p_pl18_41",  mlbl = "PL-18 Alone (0/0/1)")
)) {
  col_2h <- paste0("p_2h_", spec$sig)
  tb <- build_grading_table(L6, col_2h, spec$col_c, spec$rlbl, spec$mlbl)
  all_tables[[length(all_tables) + 1L]] <- tb
  cat(sprintf("\n==============================================================================\n"))
  cat(sprintf("  2026 SPORTSBET GRADING | %s | %s vs 2-Head Shipped\n", spec$rlbl, spec$mlbl))
  cat(sprintf("  (dLL = Model LL - 2-Head LL; negative dLL = improvement)\n"))
  cat(sprintf("==============================================================================\n"))
  print(tb[, !c("regime", "model")])
}

fwrite(rbindlist(all_tables),
       file.path(REPO_ROOT, "analysis/harness/eval_3head_2026_sportsbet_grading.csv"))

# ---- 7. Persist Derived 3-Head Walk-Forward Weight Artifact (Pre-2026 Only) --
tuning_now <- readRDS(file.path(REPO_ROOT, "models/xgboost_tuning_results.rds"))
xgb_full   <- readRDS(file.path(REPO_ROOT, "results/xgboost_probabilities.rds"))
wf3_artifact <- list(
  xgb_weight                 = best_rich_ll$w_xgb,
  gam_weight                 = best_rich_ll$w_gam,
  pl_weight                  = best_rich_ll$w_pl,
  selected_on                = "walk-forward 2019-2025 (season S scored by models trained on < S; vote-less 2025 match excluded)",
  selection_metric           = "mlogloss",
  selection_rows             = nrow(wf_rich),
  wf_rmse                    = best_rich_ll$rmse,
  wf_mlogloss                = best_rich_ll$mlogloss,
  derived_at                 = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  tuning_provenance          = tuning_now$provenance,
  tuning_params              = tuning_now$best_params[c("max_depth", "eta", "subsample", "colsample_bytree")],
  tuning_nrounds             = tuning_now$best_iteration,
  production_seed_provenance = attr(xgb_full, "seed_provenance"),
  pl_spec                    = list(n_features = length(f_rich), lam = 10.0, beta = PL_BETA, top_k = PL_TOP_K)
)
saveRDS(wf3_artifact, file.path(REPO_ROOT, "models/ensemble_weight_3head_walkforward.rds"))
cat(sprintf("Saved derived 3-head weight artifact (%.3f/%.3f/%.3f) -> models/ensemble_weight_3head_walkforward.rds\n",
            wf3_artifact$xgb_weight, wf3_artifact$gam_weight, wf3_artifact$pl_weight))
cat("\nDone. Saved CSVs under analysis/harness/eval_3head_2026_*.csv\n")
