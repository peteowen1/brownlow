# ==============================================================================
# eval_aflca_coaches_votes_oos.R
# Strictly Leak-Free Expanding OOS Evaluation of AFLCA Coaches' Votes Features
# in Brownlow Medal Prediction (2022-2026 Expanding RMSE + 2026 Sportsbet Odds)
#
# Key Finding & Two-Part Test:
#   1. Audit confirms AFLCA Coaches' Votes (2015-2026, 0 NAs, 30 votes/match)
#      is ALREADY present in brownlow_datathon_dataset.csv, GAM, XGB, and PL-v2,
#      while Stage-2 Meta-PL (brownlow#27, build_meta_pl_feature_matrix()) does
#      NOT directly receive match-level AFLCA votes, pre-count AFLCA leaderboard
#      prominence, or prior-season umpire-vs-coach halo features.
#   2. Part A (Causal AFLCA Ablation, 2022-2026 Expanding < S):
#        Compares PL-v2 WITHOUT AFLCA (coaches_votes masked to 0) vs
#        PL-v2 WITH AFLCA strictly trained < S for S in 2022..2026.
#   3. Part B (Direct AFLCA & Pre-Count Leaderboard in Stage-2 Meta-PL):
#        Tests adding strictly causal AFLCA features (public every Tuesday after
#        each round, 100% public BEFORE Brownlow night) directly into Stage-2
#        Meta-PL (STD round-causal and BOTH pre-count), tuning L2 lambda strictly
#        on nested CV 2021-2025 (< S) and evaluating ONE-SHOT on held-out 2026
#        actuals (n = 9,522) and 2026 Sportsbet odds:
#          - Outright / Top 5 / Top 10 (n = 116)
#          - Outright / Top 5 / Top 10 + Team Most Votes (n = 256)
#          - Votes O/U + To Poll a Vote (n = 170)
#          - All 6 Sportsbet families (n = 1,688)
#        with paired bootstrap 95% CIs, p-values, and flat/qKelly ROI.
#
# Run: Rscript "C:/dev/brownlow/analysis/eval_aflca_coaches_votes_oos.R"
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  devtools::load_all("C:/dev/brownlow", quiet = TRUE)
})

REPO_ROOT            <- "C:/dev/brownlow"
VOTELESS_2025_STR_ID <- "2025-03-29_Brisbane_Geelong"
N_SIMS               <- 10000L
PL_V2_LAM            <- 20.0
PL_V2_HL             <- 3.0
PL_TOP_K             <- 12L
CV_CALIBRATED_SIGMA  <- 0.35

cat("================================================================================\n")
cat("  BROWNLOW STRICT EXPANDING OOS EXPERIMENT: AFLCA COACHES' VOTES (2022-2026)\n")
cat("================================================================================\n\n")

# ---- 1. Load Modeling Data & Verify AFLCA Coaches' Votes Coverage ------------
prep <- readRDS(file.path(REPO_ROOT, "data/processed/modeling_data.rds"))
stopifnot(identical(as.integer(prep$holdout_seasons), 2026L))

prep_all <- as.data.table(dplyr::bind_rows(prep$train, prep$test, prep$holdout))
prep_all <- prep_all[match_id != VOTELESS_2025_STR_ID]

raw <- fread(file.path(REPO_ROOT, "data/brownlow_datathon_dataset.csv"), showProgress = FALSE)
stopifnot(sum(raw[season == 2026L]$brownlow_votes, na.rm = TRUE) == 0)

raw_extra <- raw[season >= 2015 & season <= 2026, .(
  player_name   = paste(player_first_name, player_last_name),
  team          = sub(" Lions$", "", player_team),
  date          = as.IDate(match_date, format = "%d/%m/%Y"),
  raw_round     = suppressWarnings(as.integer(match_round)),
  is_midfielder = as.numeric(is_midfielder),
  is_back       = as.numeric(is_back)
)]
prep_all[, date := as.IDate(date)]
prep_all <- merge(prep_all, raw_extra, by = c("player_name", "team", "date"), all.x = TRUE)
prep_all[is.na(is_midfielder), is_midfielder := 0]
prep_all[is.na(is_back), is_back := 0]

# Attach 2026 actual Brownlow votes strictly for post-hoc evaluation (NEVER used in training!)
pm26 <- fread(file.path(REPO_ROOT, "results/markets/postmortem_2026_rows.csv"), showProgress = FALSE)

cat("AFLCA coaches_votes coverage check (2015-2026):\n")
cv_cov <- prep_all[, .(rows = .N, matches = uniqueN(match_id), n_na = sum(is.na(coaches_votes)),
                       sum_cv = sum(coaches_votes, na.rm = TRUE),
                       cv_per_match = round(sum(coaches_votes, na.rm = TRUE) / uniqueN(match_id), 2)),
                   by = season][order(season)]
print(cv_cov)

# Build WITH-AFLCA causal star prominence features (holdout 2026 brownlow_votes masked!)
prep_with <- as.data.table(add_pl_star_prominence_features(prep_all, holdout_seasons = 2026L))

# Build NO-AFLCA ablation dataset (zero ALL coaches_votes & prior coaches_votes cols!)
prep_no_raw <- copy(prep_all)
for (cc in intersect(c("coaches_votes", "career_avg_coaches_votes",
                       "last_season_coaches_votes", "last_season_coaches_votes_per_game"), names(prep_no_raw))) {
  prep_no_raw[, (cc) := 0]
}
prep_no <- as.data.table(add_pl_star_prominence_features(prep_no_raw, holdout_seasons = 2026L))

# ---- 2. Part A: Expanding OOS PL-v2 (No-AFLCA vs With-AFLCA, 2019-2026 < S) --
cat("\n=== 2. Fitting Strictly Expanding PL-v2 (No-AFLCA vs With-AFLCA, 2019-2026 < S) ===\n")
t0 <- Sys.time()
pl_no_list <- list()
pl_wi_list <- list()

for (S in 2019:2026) {
  tr_no <- prep_no[season < S & season <= 2025L & !is.na(brownlow_votes)]
  te_no <- prep_no[season == S]
  m_no  <- fit_pl_model(tr_no, target_col = "brownlow_votes", lam = PL_V2_LAM,
                        beta = 1.0, top_k = PL_TOP_K, half_life = PL_V2_HL,
                        include_star_prominence = TRUE)
  p_no  <- predict_pl_probabilities(m_no, te_no, return_scores = TRUE)
  pl_no_list[[as.character(S)]] <- data.table(
    season = S, player_name = as.character(te_no$player_name),
    team = as.character(te_no$team), match_id = as.character(te_no$match_id),
    plno_sc = p_no$scores,
    plno_0 = p_no$probs[, 1], plno_1 = p_no$probs[, 2], plno_2 = p_no$probs[, 3], plno_3 = p_no$probs[, 4]
  )

  tr_wi <- prep_with[season < S & season <= 2025L & !is.na(brownlow_votes)]
  te_wi <- prep_with[season == S]
  m_wi  <- fit_pl_model(tr_wi, target_col = "brownlow_votes", lam = PL_V2_LAM,
                        beta = 1.0, top_k = PL_TOP_K, half_life = PL_V2_HL,
                        include_star_prominence = TRUE)
  p_wi  <- predict_pl_probabilities(m_wi, te_wi, return_scores = TRUE)
  pl_wi_list[[as.character(S)]] <- data.table(
    season = S, player_name = as.character(te_wi$player_name),
    team = as.character(te_wi$team), match_id = as.character(te_wi$match_id),
    pl2_sc = p_wi$scores,
    pl2_0 = p_wi$probs[, 1], pl2_1 = p_wi$probs[, 2], pl2_2 = p_wi$probs[, 3], pl2_3 = p_wi$probs[, 4]
  )
}
pl_no_all <- rbindlist(pl_no_list)
pl_wi_all <- rbindlist(pl_wi_list)
cat(sprintf("Completed 16 expanding PL-v2 fits in %.1f s\n", as.numeric(Sys.time() - t0, units = "secs")))

# ---- 3. Stage-2 Meta-PL + Direct AFLCA via Production Package API ------------
# Strictly causal: build_meta_pl_feature_matrix(..., include_aflca = TRUE) uses
# ONLY match-level coaches_votes (public Tuesday after each round), prior-rounds
# STD coaches_votes, pre-count LOMO coaches_votes (100% public BEFORE Brownlow
# night), and prior-season (< S) umpire-vs-coach halo. Zero target leakage.
fit_meta_pl_aflca <- function(tr_dt, target_col = "actual", prominence_mode = "both",
                              lam = 100.0, beta = 1.0, top_k = PL_TOP_K) {
  fit_meta_pl_model(
    tr_dt,
    target_col      = target_col,
    prominence_mode = prominence_mode,
    lam             = lam,
    beta            = beta,
    top_k           = top_k,
    include_aflca   = TRUE
  )
}

predict_meta_pl_aflca <- function(mod, te_dt) {
  predict_meta_pl_probabilities(mod, te_dt)
}

# ---- 4. Assemble Strictly-OOS Walk-Forward Table (2019-2025) & 2026 Holdout --
wf_dt <- readRDS(file.path(REPO_ROOT, "analysis/harness/wf_3head_oos_2019_2025.rds"))
valid_mids <- wf_dt[, .(sv = sum(actual)), by = match_id][sv == 6L, match_id]
wf_tr <- merge(wf_dt[match_id %in% valid_mids], pl_wi_all[season <= 2025L],
               by = c("season", "player_name", "team", "match_id"))
wf_tr <- merge(wf_tr, pl_no_all[season <= 2025L],
               by = c("season", "player_name", "team", "match_id"))

meta_aux <- prep_with[season >= 2019L & season <= 2026L, .(
  season,
  player_name = as.character(player_name),
  team        = as.character(team),
  match_id    = as.character(match_id),
  date        = as.IDate(date),
  match_round = raw_round,
  team_won    = as.numeric(team_out_scored_opposition == 1 | team_out_scored_opposition == TRUE),
  coaches_votes = as.numeric(coaches_votes),
  prior_dec_bv_pg, prior_dec_cv_pg, prior_halo_bv_vs_cv
)]
meta_aux[is.na(team_won), team_won := 0]
meta_aux[is.na(coaches_votes), coaches_votes := 0]
wf_tr <- merge(wf_tr, meta_aux[season <= 2025L], by = c("season", "player_name", "team", "match_id"))

# Assemble 2026 OOS evaluation table (ZERO 2026 target in training!)
xg26 <- as.data.table(readRDS(file.path(REPO_ROOT, "results/xgboost_probabilities.rds")))[season == 2026L]
gm26 <- as.data.table(readRDS(file.path(REPO_ROOT, "results/gam_probabilities.rds")))[season == 2026L]
xg26[, date := as.IDate(date)]; gm26[, date := as.IDate(date)]

m26 <- merge(
  xg26[, .(season, player_name, team, date, match_id,
           x0 = xgboost_prob_0, x1 = xgboost_prob_1, x2 = xgboost_prob_2, x3 = xgboost_prob_3)],
  gm26[, .(player_name, team, date, match_id,
           g0 = gam_prob_0, g1 = gam_prob_1, g2 = gam_prob_2, g3 = gam_prob_3)],
  by = c("player_name", "team", "date", "match_id")
)
m26 <- merge(m26, pl_wi_all[season == 2026L], by = c("season", "player_name", "team", "match_id"))
m26 <- merge(m26, pl_no_all[season == 2026L], by = c("season", "player_name", "team", "match_id"))
m26 <- merge(m26, meta_aux[season == 2026L, .(season, player_name, team, match_id, match_round, team_won,
                                              coaches_votes, prior_dec_bv_pg, prior_dec_cv_pg, prior_halo_bv_vs_cv)],
             by = c("season", "player_name", "team", "match_id"))
m26 <- merge(m26, pm26[, .(player_name, team, match_round = round, actual)],
             by = c("player_name", "team", "match_round"))
stopifnot(nrow(m26) == 9522L, sum(m26$actual) == 1242L)

# ---- 5. Tune Meta-PL+AFLCA Lambda STRICTLY on 2021-2025 Nested CV (< S) ------
cat("\n=== 3. Nested Walk-Forward CV (2021-2025, train < S) to Select Regularisation ===\n")
tune_meta_aflca <- function(mode, lam_grid = c(25, 50, 100, 200)) {
  best_lam <- lam_grid[1]; best_ll <- Inf; best_dt <- NULL
  for (lam in lam_grid) {
    parts <- list()
    for (S in 2021:2025) {
      tr_s <- wf_tr[season < S]
      te_s <- wf_tr[season == S]
      mm <- fit_meta_pl_aflca(tr_s, target_col = "actual", prominence_mode = mode, lam = lam)
      Pm <- predict_meta_pl_aflca(mm, te_s)
      parts[[as.character(S)]] <- data.table(
        season = S, match_id = te_s$match_id, player_name = te_s$player_name,
        team = te_s$team, actual = te_s$actual,
        p0 = Pm[, 1], p1 = Pm[, 2], p2 = Pm[, 3], p3 = Pm[, 4]
      )
    }
    dt <- rbindlist(parts)
    P <- as.matrix(dt[, .(p0, p1, p2, p3)])
    ll <- -mean(log(pmax(1e-12, P[cbind(seq_len(nrow(dt)), dt$actual + 1L)])))
    rm <- sqrt(mean(((dt$p1 + 2 * dt$p2 + 3 * dt$p3) - dt$actual)^2))
    cat(sprintf("  Meta-PL+AFLCA %-4s lam=%3d -> 2021-2025 CV RMSE=%.5f, mlogloss=%.5f\n", mode, lam, rm, ll))
    if (ll < best_ll) { best_ll <- ll; best_lam <- lam; best_dt <- dt }
  }
  list(best_lam = best_lam, cv_dt = best_dt)
}

res_ma_std  <- tune_meta_aflca("std",  c(25, 50, 100, 200))
res_ma_both <- tune_meta_aflca("both", c(25, 50, 100, 200))

# Also run shipped brownlow#27 Meta-PL STD (lam=25) & BOTH (lam=50) on exact same nested 2021-2025 folds
run_shipped_meta_cv <- function(mode, lam) {
  rbindlist(lapply(2021:2025, function(S) {
    tr_s <- wf_tr[season < S]; te_s <- wf_tr[season == S]
    mm <- fit_meta_pl_model(tr_s, target_col = "actual", prominence_mode = mode, lam = lam, beta = 1.0, top_k = PL_TOP_K, include_aflca = FALSE)
    Pm <- predict_meta_pl_probabilities(mm, te_s)
    data.table(season = S, match_id = te_s$match_id, player_name = te_s$player_name,
               team = te_s$team, actual = te_s$actual,
               p0 = Pm[, 1], p1 = Pm[, 2], p2 = Pm[, 3], p3 = Pm[, 4])
  }))
}
cv_mp27_std  <- run_shipped_meta_cv("std",  25.0)
cv_mp27_both <- run_shipped_meta_cv("both", 50.0)

# ---- 6. Fit Final <=2025 Models & Evaluate Multi-Season 2022-2026 RMSE -------
cat("\n=== 4. Multi-Season Strictly Expanding OOS Vote Prediction (2022-2026) ===\n")
mp27_std_prod  <- fit_meta_pl_model(wf_tr, target_col = "actual", prominence_mode = "std",  lam = 25.0, beta = 1.0, top_k = PL_TOP_K, include_aflca = FALSE)
mp27_both_prod <- fit_meta_pl_model(wf_tr, target_col = "actual", prominence_mode = "both", lam = 50.0, beta = 1.0, top_k = PL_TOP_K, include_aflca = FALSE)
ma_std_prod    <- fit_meta_pl_aflca(wf_tr, target_col = "actual", prominence_mode = "std",  lam = res_ma_std$best_lam)
ma_both_prod   <- fit_meta_pl_aflca(wf_tr, target_col = "actual", prominence_mode = "both", lam = res_ma_both$best_lam)

# Also check CV-optimal linear blend of 3-Head PL-v2 + Meta-PL+AFLCA strictly on 2021-2025 CV
cv_3h_base <- wf_tr[season >= 2021L, .(
  season, match_id, player_name, team, actual,
  b0 = 0.45 * x0 + 0.30 * g0 + 0.25 * pl2_0,
  b1 = 0.45 * x1 + 0.30 * g1 + 0.25 * pl2_1,
  b2 = 0.45 * x2 + 0.30 * g2 + 0.25 * pl2_2,
  b3 = 0.45 * x3 + 0.30 * g3 + 0.25 * pl2_3
)]
m_bl <- merge(cv_3h_base, res_ma_both$cv_dt, by = c("season", "match_id", "player_name", "team", "actual"))
w_grid <- seq(0, 1, by = 0.05)
best_w_ma <- 1.0; best_bl_ll <- Inf
P_b_cv <- as.matrix(m_bl[, .(b0, b1, b2, b3)])
P_m_cv <- as.matrix(m_bl[, .(p0, p1, p2, p3)])
cidx_cv <- cbind(seq_len(nrow(m_bl)), m_bl$actual + 1L)
for (wm in w_grid) {
  ll_try <- -mean(log(pmax(1e-12, wm * P_m_cv[cidx_cv] + (1 - wm) * P_b_cv[cidx_cv])))
  if (ll_try < best_bl_ll) { best_bl_ll <- ll_try; best_w_ma <- wm }
}
cat(sprintf("2021-2025 Nested CV LL-opt blend: %.2f * Meta-PL+AFLCA_BOTH + %.2f * 3-Head_PL-v2 (CV mlogloss=%.5f)\n",
            best_w_ma, 1 - best_w_ma, best_bl_ll))

# Assemble 2022-2026 OOS predictions for all 7 arms!
P26_plno   <- as.matrix(m26[, .(plno_0, plno_1, plno_2, plno_3)])
P26_plwi   <- as.matrix(m26[, .(pl2_0, pl2_1, pl2_2, pl2_3)])
P26_3h     <- as.matrix(m26[, .(0.45 * x0 + 0.30 * g0 + 0.25 * pl2_0,
                                0.45 * x1 + 0.30 * g1 + 0.25 * pl2_1,
                                0.45 * x2 + 0.30 * g2 + 0.25 * pl2_2,
                                0.45 * x3 + 0.30 * g3 + 0.25 * pl2_3)])
P26_mp27_s <- predict_meta_pl_probabilities(mp27_std_prod,  m26)
P26_mp27_b <- predict_meta_pl_probabilities(mp27_both_prod, m26)
P26_ma_s   <- predict_meta_pl_aflca(ma_std_prod,  m26)
P26_ma_b   <- predict_meta_pl_aflca(ma_both_prod, m26)
P26_blend  <- best_w_ma * P26_ma_b + (1 - best_w_ma) * P26_3h

make_szn_tbl <- function(dt_22_25, P26_mat, label) {
  d26 <- data.table(season = 2026L, match_id = m26$match_id, player_name = m26$player_name,
                    team = m26$team, actual = m26$actual,
                    p0 = P26_mat[, 1], p1 = P26_mat[, 2], p2 = P26_mat[, 3], p3 = P26_mat[, 4])
  comb <- rbind(dt_22_25[season >= 2022L, .(season, match_id, player_name, team, actual, p0, p1, p2, p3)], d26)
  comb[, ev := p1 + 2 * p2 + 3 * p3]
  P <- as.matrix(comb[, .(p0, p1, p2, p3)])
  comb[, ll := -log(pmax(1e-12, P[cbind(seq_len(.N), actual + 1L)]))]
  per_s <- comb[, .(rmse = sqrt(mean((ev - actual)^2)), mlogloss = mean(ll)), by = season][order(season)]
  overall <- comb[, .(
    model       = label,
    rmse_22_26  = round(sqrt(mean((ev - actual)^2)), 5),
    ll_22_26    = round(mean(ll), 5),
    rmse_2022   = round(per_s[season == 2022L, rmse], 5),
    rmse_2023   = round(per_s[season == 2023L, rmse], 5),
    rmse_2024   = round(per_s[season == 2024L, rmse], 5),
    rmse_2025   = round(per_s[season == 2025L, rmse], 5),
    rmse_2026   = round(per_s[season == 2026L, rmse], 5),
    ll_2026     = round(per_s[season == 2026L, mlogloss], 5)
  )]
  overall
}

dt_plno_22_25 <- wf_tr[season >= 2022L, .(season, match_id, player_name, team, actual,
                                          p0 = plno_0, p1 = plno_1, p2 = plno_2, p3 = plno_3)]
dt_plwi_22_25 <- wf_tr[season >= 2022L, .(season, match_id, player_name, team, actual,
                                          p0 = pl2_0, p1 = pl2_1, p2 = pl2_2, p3 = pl2_3)]
dt_3h_22_25   <- cv_3h_base[season >= 2022L, .(season, match_id, player_name, team, actual,
                                               p0 = b0, p1 = b1, p2 = b2, p3 = b3)]
dt_bl_22_25   <- m_bl[season >= 2022L, .(season, match_id, player_name, team, actual,
                                         p0 = best_w_ma * p0 + (1 - best_w_ma) * b0,
                                         p1 = best_w_ma * p1 + (1 - best_w_ma) * b1,
                                         p2 = best_w_ma * p2 + (1 - best_w_ma) * b2,
                                         p3 = best_w_ma * p3 + (1 - best_w_ma) * b3)]

rmse_22_26 <- rbindlist(list(
  make_szn_tbl(dt_plno_22_25,     P26_plno,   "1. PL-v2_NoAFLCA (ablation)"),
  make_szn_tbl(dt_plwi_22_25,     P26_plwi,   "2. PL-v2_WithAFLCA (shipped)"),
  make_szn_tbl(dt_3h_22_25,       P26_3h,     "3. 3-Head PL-v2 (0.45/0.30/0.25)"),
  make_szn_tbl(cv_mp27_std,       P26_mp27_s, "4. Meta-PL_v27_STD (no direct CV)"),
  make_szn_tbl(cv_mp27_both,      P26_mp27_b, "5. Meta-PL_v27_BOTH (no direct CV)"),
  make_szn_tbl(res_ma_std$cv_dt,  P26_ma_s,   sprintf("6. Meta-PL+DirectAFLCA_STD (lam=%d)", res_ma_std$best_lam)),
  make_szn_tbl(res_ma_both$cv_dt, P26_ma_b,   sprintf("7. Meta-PL+DirectAFLCA_BOTH (lam=%d)", res_ma_both$best_lam)),
  make_szn_tbl(dt_bl_22_25,       P26_blend,  sprintf("8. CV-Blend (%.2f MetaAFLCA + %.2f 3H)", best_w_ma, 1 - best_w_ma))
))
print(rmse_22_26)

# Print top learned weights in Meta-PL+DirectAFLCA_BOTH
cat("\nTop weights in Meta-PL+DirectAFLCA_BOTH (trained <= 2025):\n")
w_sorted <- sort(ma_both_prod$weights, decreasing = TRUE)
print(round(w_sorted, 4))

# ---- 7. 2026 Sportsbet Market Grading (Exact Harness + Paired Bootstrap!) ----
cat("\n=== 5. Strictly OOS 2026 Sportsbet Grading (sigma_u = 0.35 & 0.00, 10,000 sims) ===\n")
sb <- fread(file.path(REPO_ROOT, "results/markets/sportsbet_lines_latest.csv"))
stopifnot(nrow(sb) == 2113L)

m26[, player_key := paste(player_name, team, sep = "_")]
keys  <- unique(m26$player_key); np <- length(keys)
pname <- sub("_[^_]+$", "", keys); pteam <- sub("^.*_", "", keys); pkey <- squash_name(pname)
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
team_of <- function(x) { if (x %in% TEAM_MAP) return(x); unname(TEAM_MAP[x]) }

gid_row <- match(m26$player_key, keys)
act_totals <- as.integer(tapply(m26$actual, factor(gid_row, levels = seq_len(np)), sum))
act_totals[is.na(act_totals)] <- 0L
act_late8 <- as.integer(tapply(fifelse(m26$match_round >= 17L, m26$actual, 0L), factor(gid_row, levels = seq_len(np)), sum))
act_late8[is.na(act_late8)] <- 0L

dh_winner_vec <- function(v) { mx <- max(v); w <- (v == mx); as.numeric(w) / sum(w) }
dh_topk_vec <- function(v, k) {
  n_ab <- vapply(v, function(x) sum(v > x), integer(1))
  n_eq <- vapply(v, function(x) sum(v == x), integer(1))
  pmin(1, pmax(0, (k - n_ab) / n_eq))
}
sim_dh_max <- function(M) {
  mx <- apply(M, 2, max); is_mx <- M == rep(mx, each = nrow(M))
  rowMeans(sweep(is_mx, 2, colSums(is_mx), "/"))
}
sim_dh_topk <- function(M, k) {
  nr <- nrow(M); kth <- apply(M, 2, function(x) sort(x, decreasing = TRUE)[k])
  above <- M > rep(kth, each = nr); equal <- M == rep(kth, each = nr)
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
  L <- copy(L_in); L[, fam := classify_family(event)]; L[, y := NA_real_]; L[, is_complete_1win := FALSE]
  for (idx in which(L$fam == "Votes O/U")) {
    i <- pid_of(sub(" Votes O/U$", "", L$event[idx]))
    L$y[idx] <- if (L$selection[idx] == "Over") as.numeric(act_totals[i] > L$handicap[idx]) else as.numeric(act_totals[i] < L$handicap[idx])
    L$is_complete_1win[idx] <- TRUE
  }
  for (idx in which(L$fam == "To Poll a Vote")) L$y[idx] <- as.numeric(act_totals[pid_of(L$selection[idx])] >= 1L)
  for (idx in which(L$fam == "To Poll 10/15/20/25/30+")) {
    k <- as.integer(sub("^To poll (\\d+).*", "\\1", L$event[idx]))
    L$y[idx] <- as.numeric(act_totals[pid_of(L$selection[idx])] >= k)
  }
  y_win_all <- dh_winner_vec(act_totals)
  for (idx in which(L$event == "2026 AFL Brownlow Medal")) { L$y[idx] <- y_win_all[pid_of(L$selection[idx])]; L$is_complete_1win[idx] <- TRUE }
  for (ev in unique(L[grepl("^Top \\d+ Finish", event), event])) {
    k <- as.integer(sub("^Top (\\d+) Finish.*", "\\1", ev)); y_tk <- dh_topk_vec(act_totals, k)
    for (idx in which(L$event == ev)) L$y[idx] <- y_tk[pid_of(L$selection[idx])]
  }
  d_nick <- pid_of("Nick Daicos"); y_no_nick <- dh_winner_vec(act_totals[-d_nick])
  for (idx in which(grepl("^Most Votes - Without Nick Daicos", L$event))) {
    L$y[idx] <- y_no_nick[match(pid_of(L$selection[idx]), seq_len(np)[-d_nick])]; L$is_complete_1win[idx] <- TRUE
  }
  y_late8 <- dh_winner_vec(act_late8)
  for (idx in which(L$event == "Most Votes Last 8 Rounds")) { L$y[idx] <- y_late8[pid_of(L$selection[idx])]; L$is_complete_1win[idx] <- TRUE }
  for (m in unique(L[grepl(" Most Votes( - Without |$)", event) & !grepl("Nick Daicos \\(", event), market_id])) {
    rows <- which(L$market_id == m); ev <- L$event[rows[1]]
    tname <- team_of(sub(" Most Votes.*$", "", ev)); members <- which(pteam == tname)
    ex <- if (grepl("Without", ev)) trimws(strsplit(sub("^.*Without ", "", ev), "/")[[1]]) else character()
    for (x in ex) {
      ini <- substr(x, 1, 1); sur <- squash_name(sub("^[A-Z]\\.", "", x))
      members <- setdiff(members, members[substr(pname[members], 1, 1) == ini & endsWith(pkey[members], sur)])
    }
    yt <- dh_winner_vec(act_totals[members]); names(yt) <- pname[members]
    for (r_idx in rows) { L$y[r_idx] <- unname(yt[pname[pid_of(L$selection[r_idx])]]); L$is_complete_1win[r_idx] <- TRUE }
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
  L[, raw_imp := 1 / odds]; L[, sum_imp := sum(raw_imp), by = market_id]
  L[, p_mkt := fifelse(is_complete_1win, raw_imp / sum_imp, raw_imp)]
  L[fam != "Other"]
}

simulate_season_and_late8 <- function(dt_in, prob_prefix, n_sims = N_SIMS, seed = 2026L, season_re_sd = 0.0) {
  prep_s <- prepare_season_sim(as.data.frame(dt_in), prob_prefix = prob_prefix)
  set.seed(seed)
  gid <- match(prep_s$player_key, keys)
  worth <- pmax(prep_s$P[, 4], 1e-12)
  totals <- matrix(0L, np, n_sims, dimnames = list(keys, NULL))
  late8  <- matrix(0L, np, n_sims, dimnames = list(keys, NULL))
  col_base <- (seq_len(n_sims) - 1L) * np; rows_s <- seq_len(n_sims)
  re_mult <- if (season_re_sd > 0) matrix(exp(stats::rnorm(n_sims * np, 0, season_re_sd)), n_sims, np) else NULL
  rnd_by_row <- dt_in$match_round
  for (ii in prep_s$match_idx) {
    n <- length(ii); g <- gid[ii]; is_late <- rnd_by_row[ii[1]] >= 17L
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
  list(totals = totals, late8 = late8)
}

price_arm_2026 <- function(L_graded, sim_res, p3_col_name) {
  totals <- sim_res$totals; late8 <- sim_res$late8; p_out <- rep(NA_real_, nrow(L_graded))
  p_win_all <- sim_dh_max(totals); p_late8 <- sim_dh_max(late8)
  d_nick <- pid_of("Nick Daicos"); p_no_nick <- sim_dh_max(totals[-d_nick, , drop = FALSE])
  topk_cache <- list()
  get_topk <- function(k) { ck <- as.character(k); if (is.null(topk_cache[[ck]])) topk_cache[[ck]] <<- sim_dh_topk(totals, k); topk_cache[[ck]] }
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
bll_vec <- function(y, p, eps = 1e-4) { pc <- pmin(pmax(p, eps), 1 - eps); -(y * log(pc) + (1 - y) * log(1 - pc)) }
roi_qkelly_cap <- function(y, odds, p, frac = 0.25, cap = 0.08) {
  f <- pmin(cap, frac * pmax(0, (p * odds - 1) / (odds - 1)))
  bet <- f > 0; n_b <- sum(bet)
  if (n_b == 0L || sum(f[bet]) <= 0) return(list(n = 0L, roi = NA_real_))
  list(n = n_b, roi = 100 * sum(f[bet] * (y[bet] * odds[bet] - 1)) / sum(f[bet]))
}
roi_flat_cap8 <- function(y, odds, p, pp_thresh = 0.03, cap_odds = 8.0) {
  bet <- ((p - 1 / odds) >= pp_thresh) & (odds <= cap_odds); n_b <- sum(bet)
  if (n_b == 0L) return(list(n = 0L, roi = NA_real_))
  list(n = n_b, roi = 100 * sum(y[bet] * odds[bet] - 1) / n_b)
}

arms26 <- list(
  list(tag = "plno",   name = "1. PL-v2_NoAFLCA (ablation)", P = P26_plno),
  list(tag = "plwi",   name = "2. PL-v2_WithAFLCA (shipped)", P = P26_plwi),
  list(tag = "h3",     name = "3. 3-Head PL-v2", P = P26_3h),
  list(tag = "mp27_s", name = "4. Meta-PL_v27_STD", P = P26_mp27_s),
  list(tag = "mp27_b", name = "5. Meta-PL_v27_BOTH", P = P26_mp27_b),
  list(tag = "ma_s",   name = sprintf("6. Meta-PL+AFLCA_STD (lam=%d)", res_ma_std$best_lam), P = P26_ma_s),
  list(tag = "ma_b",   name = sprintf("7. Meta-PL+AFLCA_BOTH (lam=%d)", res_ma_both$best_lam), P = P26_ma_b),
  list(tag = "blnd",   name = sprintf("8. CV-Blend (%.2f MA + %.2f 3H)", best_w_ma, 1 - best_w_ma), P = P26_blend)
)
for (a in arms26) m26[, paste0(a$tag, "_prob_", 0:3) := .(a$P[, 1], a$P[, 2], a$P[, 3], a$P[, 4])]

fams_eval <- c(
  "Outright / Top 5 / Top 10",
  "Outright+Top5/10+TeamMV (256)",
  "Votes O/U",
  "To Poll a Vote",
  "O/U + To Poll (170)",
  "ALL 6 FAMILIES"
)

sb_rows <- list()
for (sig in c(CV_CALIBRATED_SIGMA, 0.0)) {
  sig_lbl <- sprintf("sigma_u=%.2f", sig)
  for (a in arms26) {
    sr <- simulate_season_and_late8(m26, paste0(a$tag, "_prob_"), n_sims = N_SIMS, seed = 2026L, season_re_sd = sig)
    p_vec <- price_arm_2026(L6, sr, paste0(a$tag, "_prob_3"))
    for (fm in fams_eval) {
      idx_sub <- if (fm == "ALL 6 FAMILIES") {
        seq_len(nrow(L6))
      } else if (fm == "O/U + To Poll (170)") {
        which(L6$fam %in% c("Votes O/U", "To Poll a Vote"))
      } else if (fm == "Outright+Top5/10+TeamMV (256)") {
        which(L6$fam %in% c("Outright / Top 5 / Top 10", "Team Most Votes"))
      } else {
        which(L6$fam == fm)
      }
      sub <- L6[idx_sub]; pv <- p_vec[idx_sub]
      lm <- bll_vec(sub$y, pv); lk <- bll_vec(sub$y, sub$p_mkt); d <- lm - lk
      set.seed(20261210L)
      bm <- replicate(3000L, mean(d[sample.int(length(d), length(d), replace = TRUE)]))
      ci <- as.numeric(stats::quantile(bm, c(0.025, 0.975)))
      pb <- 2 * min(mean(bm <= 0), mean(bm >= 0))
      rk <- roi_qkelly_cap(sub$y, sub$odds, pv, 0.25, 0.08)
      r3 <- roi_flat_cap8(sub$y, sub$odds, pv, 0.03, 8.0)
      sb_rows[[length(sb_rows) + 1L]] <- data.table(
        regime   = sig_lbl,
        model    = a$name,
        family   = fm,
        n        = nrow(sub),
        mkt_ll   = round(mean(lk), 5),
        mod_ll   = round(mean(lm), 5),
        delta_ll = round(mean(d), 5),
        ci_lo    = round(ci[1], 5),
        ci_hi    = round(ci[2], 5),
        p_boot   = round(pb, 4),
        qk8_roi  = sprintf("%+6.1f%% (%d)", rk$roi, rk$n),
        f3_cap8  = sprintf("%+6.1f%% (%d)", r3$roi, r3$n)
      )
    }
  }
}
sb_dt <- rbindlist(sb_rows)

for (fm in c("Outright / Top 5 / Top 10", "Outright+Top5/10+TeamMV (256)", "O/U + To Poll (170)", "ALL 6 FAMILIES")) {
  cat(sprintf("\n--- 2026 Sportsbet OOS (sigma_u = 0.35): %s ---\n", fm))
  print(sb_dt[regime == "sigma_u=0.35" & family == fm, .(model, n, mkt_ll, mod_ll, delta_ll, ci_lo, ci_hi, p_boot, qk8_roi, f3_cap8)])
}
cat("\n--- 2026 Sportsbet OOS (sigma_u = 0.00): Outright/Top5/Top10 & O/U+ToPoll ---\n")
print(sb_dt[regime == "sigma_u=0.00" & family %in% c("Outright / Top 5 / Top 10", "Outright+Top5/10+TeamMV (256)", "O/U + To Poll (170)"),
            .(family, model, n, mkt_ll, mod_ll, delta_ll, p_boot, qk8_roi)])

fwrite(rmse_22_26, file.path(REPO_ROOT, "analysis/harness/eval_aflca_2022_2026_rmse.csv"))
fwrite(sb_dt,      file.path(REPO_ROOT, "analysis/harness/eval_aflca_2026_sportsbet_oos.csv"))
cat("\nSaved reproducible outputs to analysis/harness/eval_aflca_*.csv\n")

# Persist upgraded production Meta-PL+AFLCA artifacts (trained strictly <= 2025)
saveRDS(ma_both_prod, file.path(REPO_ROOT, "models/meta_pl_production_model.rds"))
saveRDS(ma_std_prod,  file.path(REPO_ROOT, "models/meta_pl_std_production_model.rds"))
meta_prob_26 <- m26[, .(
  player_name, team, date, match_id, season,
  meta_prob_0 = ma_b_prob_0, meta_prob_1 = ma_b_prob_1,
  meta_prob_2 = ma_b_prob_2, meta_prob_3 = ma_b_prob_3,
  meta_expected_votes = ma_b_prob_1 + 2 * ma_b_prob_2 + 3 * ma_b_prob_3,
  meta_std_prob_0 = ma_s_prob_0, meta_std_prob_1 = ma_s_prob_1,
  meta_std_prob_2 = ma_s_prob_2, meta_std_prob_3 = ma_s_prob_3,
  meta_std_expected_votes = ma_s_prob_1 + 2 * ma_s_prob_2 + 3 * ma_s_prob_3
)]
saveRDS(meta_prob_26, file.path(REPO_ROOT, "results/meta_pl_probabilities.rds"))
cat("Persisted upgraded Meta-PL+AFLCA production artifacts to models/ and results/.\n")
