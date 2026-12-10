# ==============================================================================
# eval_meta_pl_star_bias_oos.R
# Strictly Out-of-Sample, Zero-Leakage Evaluation of:
#   1. PL-v2 (Within-Match Plackett-Luce with causal STD star prominence,
#      prior-season umpire halo, and exponential time-decay half_life = 3)
#   2. Stage-2 Stacked Within-Match Meta-PL (combining XGB + GAM + PL-v2
#      log-probabilities with causal star-prominence & winning-team interactions)
#   3. Walk-Forward Calibrated Hierarchical Season Random Effect (sigma_u = 0.35,
#      calibrated strictly on 2021-2025 nested CV where empirical/sim SD = 0.99)
#
# Protocol (100% Zero Leakage):
#   - Uses cached strictly-OOS 2019-2025 walk-forward base XGB + GAM folds
#     (analysis/harness/wf_3head_oos_2019_2025.rds, each season S trained < S).
#   - Fits PL-v2 walk-forward for 2019-2025 (< S) and <= 2025 -> 2026.
#   - Evaluates Meta-PL strictly nested on 2021-2025 (for season S, Meta-PL
#     trains ONLY on OOS folds 2019..(S-1) and predicts S) -> writes
#     analysis/harness/eval_meta_pl_cv_2021_2025.csv.
#   - Fits final Meta-PL strictly on 2019-2025 OOS (<= 2025 ONLY!) and scores
#     2026 OOS actuals (n = 9,522) and ALL 6 Sportsbet 2026 markets (n = 1,688)
#     -> writes analysis/harness/eval_meta_pl_2026_match_summary.csv &
#        analysis/harness/eval_meta_pl_2026_sportsbet_grading.csv.
#   - Persists production artifacts:
#       models/meta_pl_production_model.rds
#       results/meta_pl_probabilities.rds
#       models/ensemble_weight_3head_walkforward.rds (synced with PL-v2 spec)
#
# Run: Rscript "analysis/eval_meta_pl_star_bias_oos.R"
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

# ---- 1. Load & Prepare All Modeling Data (2015-2026, zero 2026 target use) ---
cat("=== 1. Loading Modeling Data & Building Causal Star-Prominence Features ===\n")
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

# Compute strictly causal star-prominence & prior-halo features via package fn
prep_all <- as.data.table(add_pl_star_prominence_features(
  prep_all,
  holdout_seasons = 2026L
))

# ---- 2. Walk-Forward PL-v2 (2019-2025 < S) & Production <= 2025 -> 2026 ------
cat("=== 2. Fitting Walk-Forward PL-v2 (2019-2025 < S) & Production (<= 2025 -> 2026) ===\n")
t0 <- Sys.time()
pl2_list <- list()
for (S in 2019:2026) {
  tr_df <- prep_all[season < S & season <= 2025L & !is.na(brownlow_votes)]
  te_df <- prep_all[season == S]
  m_pl2 <- fit_pl_model(
    train_data              = tr_df,
    target_col              = "brownlow_votes",
    lam                     = PL_V2_LAM,
    beta                    = 1.0,
    top_k                   = PL_TOP_K,
    half_life               = PL_V2_HL,
    include_star_prominence = TRUE
  )
  pr <- predict_pl_probabilities(m_pl2, te_df, return_scores = TRUE)
  P <- pr$probs
  pl2_list[[as.character(S)]] <- data.table(
    season      = S,
    player_name = as.character(te_df$player_name),
    team        = as.character(te_df$team),
    match_id    = as.character(te_df$match_id),
    pl2_sc      = pr$scores,
    pl2_0 = P[, 1], pl2_1 = P[, 2], pl2_2 = P[, 3], pl2_3 = P[, 4]
  )
}
pl2_all <- rbindlist(pl2_list)
cat(sprintf("Completed 8 PL-v2 fits (2019-2026) in %.1f s\n",
            as.numeric(Sys.time() - t0, units = "secs")))

# ---- 3. Assemble Strictly-OOS 2019-2025 Training Table & Nested CV -----------
wf_dt <- readRDS(file.path(REPO_ROOT, "analysis/harness/wf_3head_oos_2019_2025.rds"))
valid_mids <- wf_dt[, .(sv = sum(actual)), by = match_id][sv == 6L, match_id]
wf_tr <- merge(
  wf_dt[match_id %in% valid_mids],
  pl2_all[season <= 2025L],
  by = c("season", "player_name", "team", "match_id")
)
meta_aux <- prep_all[season >= 2019L & season <= 2026L, .(
  season,
  player_name = as.character(player_name),
  team        = as.character(team),
  match_id    = as.character(match_id),
  match_round = raw_round,
  team_won    = as.numeric(team_out_scored_opposition == 1 | team_out_scored_opposition == TRUE),
  prior_dec_bv_pg
)]
meta_aux[is.na(team_won), team_won := 0]
wf_tr <- merge(wf_tr, meta_aux[season <= 2025L], by = c("season", "player_name", "team", "match_id"))

# Derive 3-head PL-v2 simplex weights strictly on 2019-2025 OOS (for 06 sync)
gs <- seq(0, 1, by = 0.025)
y_wf <- wf_tr$actual
cidx <- cbind(seq_len(nrow(wf_tr)), y_wf + 1L)
ev_x <- wf_tr$x1 + 2 * wf_tr$x2 + 3 * wf_tr$x3
ev_g <- wf_tr$g1 + 2 * wf_tr$g2 + 3 * wf_tr$g3
ev_p <- wf_tr$pl2_1 + 2 * wf_tr$pl2_2 + 3 * wf_tr$pl2_3
Px_wf <- as.matrix(wf_tr[, .(x0, x1, x2, x3)])
Pg_wf <- as.matrix(wf_tr[, .(g0, g1, g2, g3)])
Pp_wf <- as.matrix(wf_tr[, .(pl2_0, pl2_1, pl2_2, pl2_3)])

best_3h_v2 <- list(mlogloss = 999)
for (wx in gs) {
  for (wg in gs) {
    wp <- round(1 - wx - wg, 6); if (wp < -1e-9) next; wp <- max(0, wp)
    ml <- -mean(log(pmax(1e-12, wx * Px_wf[cidx] + wg * Pg_wf[cidx] + wp * Pp_wf[cidx])))
    if (ml < best_3h_v2$mlogloss) {
      rm <- sqrt(mean((wx * ev_x + wg * ev_g + wp * ev_p - y_wf)^2))
      best_3h_v2 <- list(w_xgb = wx, w_gam = wg, w_pl = wp, rmse = rm, mlogloss = ml)
    }
  }
}
cat(sprintf("2019-2025 WF 3-Head PL-v2 LL-opt weights: XGB=%.3f / GAM=%.3f / PL-v2=%.3f (RMSE=%.5f, LL=%.5f)\n",
            best_3h_v2$w_xgb, best_3h_v2$w_gam, best_3h_v2$w_pl, best_3h_v2$rmse, best_3h_v2$mlogloss))

# Strictly Nested Walk-Forward CV on 2021-2025 (Meta-PL trained strictly < S!)
cat("\n=== 3. Running Strictly Nested Walk-Forward CV (2021-2025) ===\n")
run_nested_meta <- function(mode, lam) {
  out <- list()
  for (S in 2021:2025) {
    tr_s <- wf_tr[season < S]
    te_s <- wf_tr[season == S]
    mm <- fit_meta_pl_model(tr_s, target_col = "actual", prominence_mode = mode,
                            lam = lam, beta = 1.0, top_k = PL_TOP_K,
                            include_aflca = FALSE)
    Pm <- predict_meta_pl_probabilities(mm, te_s)
    out[[as.character(S)]] <- data.table(
      season = S, match_id = te_s$match_id,
      player_name = te_s$player_name, team = te_s$team, actual = te_s$actual,
      p0 = Pm[, 1], p1 = Pm[, 2], p2 = Pm[, 3], p3 = Pm[, 4]
    )
  }
  rbindlist(out)
}

cv_meta_std  <- run_nested_meta("std",  lam = 25.0)
cv_meta_both <- run_nested_meta("both", lam = 50.0)
cv_2h <- wf_tr[season >= 2021L, .(
  season, match_id, player_name, team, actual,
  p0 = 0.40 * x0 + 0.60 * g0, p1 = 0.40 * x1 + 0.60 * g1,
  p2 = 0.40 * x2 + 0.60 * g2, p3 = 0.40 * x3 + 0.60 * g3
)]
cv_3h_v2 <- wf_tr[season >= 2021L, .(
  season, match_id, player_name, team, actual,
  p0 = best_3h_v2$w_xgb * x0 + best_3h_v2$w_gam * g0 + best_3h_v2$w_pl * pl2_0,
  p1 = best_3h_v2$w_xgb * x1 + best_3h_v2$w_gam * g1 + best_3h_v2$w_pl * pl2_1,
  p2 = best_3h_v2$w_xgb * x2 + best_3h_v2$w_gam * g2 + best_3h_v2$w_pl * pl2_2,
  p3 = best_3h_v2$w_xgb * x3 + best_3h_v2$w_gam * g3 + best_3h_v2$w_pl * pl2_3
)]

score_cv <- function(dt, lbl) {
  d <- copy(dt)
  d[, ev := p1 + 2 * p2 + 3 * p3]
  P <- as.matrix(d[, .(p0, p1, p2, p3)])
  rmse <- sqrt(mean((d$ev - d$actual)^2))
  ll   <- -mean(log(pmax(1e-12, P[cbind(seq_len(nrow(d)), d$actual + 1L)])))
  st <- d[, .(act = sum(actual), pred = sum(ev),
              act_poll = as.integer(sum(actual) >= 1L),
              p_poll = 1 - prod(pmax(p0, 1e-12))), by = .(season, player_name, team)]
  pt10 <- st[order(season, -pred), .SD[1:10], by = season]
  pt20 <- st[order(season, -pred), .SD[1:20], by = season]
  at20 <- st[order(season, -act),  .SD[1:20], by = season]
  r23  <- st[season >= 2023L][order(season, -pred), .SD[1:20], by = season]
  poll_ll <- -mean(st$act_poll * log(pmax(1e-4, st$p_poll)) + (1 - st$act_poll) * log(pmax(1e-4, 1 - st$p_poll)))
  data.table(
    model         = lbl,
    match_rmse    = round(rmse, 5),
    mlogloss      = round(ll, 5),
    predT10_bias  = round(mean(pt10$pred - pt10$act), 2),
    predT20_bias  = round(mean(pt20$pred - pt20$act), 2),
    rec23_25_T20  = round(mean(r23$pred - r23$act), 2),
    actT20_bias   = round(mean(at20$pred - at20$act), 2),
    top20_mae     = round(mean(abs(pt20$pred - pt20$act)), 2),
    top20_rmse    = round(sqrt(mean((pt20$pred - pt20$act)^2)), 2),
    to_poll_ll    = round(poll_ll, 5)
  )
}

cv_summary <- rbindlist(list(
  score_cv(cv_2h,        "2-Head Shipped (0.40/0.60)"),
  score_cv(cv_3h_v2,     sprintf("3-Head PL-v2 (%.3f/%.3f/%.3f)", best_3h_v2$w_xgb, best_3h_v2$w_gam, best_3h_v2$w_pl)),
  score_cv(cv_meta_std,  "Meta-PL STD (lam=25, round-causal)"),
  score_cv(cv_meta_both, "Meta-PL BOTH (lam=50, pre-count)")
))
print(cv_summary)
fwrite(cv_summary, file.path(REPO_ROOT, "analysis/harness/eval_meta_pl_cv_2021_2025.csv"))

# ---- 4. Strictly OOS 2026 Evaluation (Trained <= 2025 ONLY!) -----------------
cat("\n=== 4. Evaluating Strictly OOS on 2026 Actuals & All 6 Sportsbet Markets ===\n")
meta_std_prod  <- fit_meta_pl_model(wf_tr, target_col = "actual", prominence_mode = "std",
                                    lam = 25.0, beta = 1.0, top_k = PL_TOP_K,
                                    include_aflca = FALSE)
meta_both_prod <- fit_meta_pl_model(wf_tr, target_col = "actual", prominence_mode = "both",
                                    lam = 50.0, beta = 1.0, top_k = PL_TOP_K,
                                    include_aflca = FALSE)

xg26 <- as.data.table(readRDS(file.path(REPO_ROOT, "results/xgboost_probabilities.rds")))[season == 2026L]
gm26 <- as.data.table(readRDS(file.path(REPO_ROOT, "results/gam_probabilities.rds")))[season == 2026L]
pm26 <- fread(file.path(REPO_ROOT, "results/markets/postmortem_2026_rows.csv"), showProgress = FALSE)
xg26[, date := as.IDate(date)]; gm26[, date := as.IDate(date)]

m26 <- merge(
  xg26[, .(season, player_name, team, date, match_id,
           x0 = xgboost_prob_0, x1 = xgboost_prob_1, x2 = xgboost_prob_2, x3 = xgboost_prob_3)],
  gm26[, .(player_name, team, date, match_id,
           g0 = gam_prob_0, g1 = gam_prob_1, g2 = gam_prob_2, g3 = gam_prob_3)],
  by = c("player_name", "team", "date", "match_id")
)
m26 <- merge(m26, pl2_all[season == 2026L], by = c("season", "player_name", "team", "match_id"))
m26 <- merge(m26, meta_aux[season == 2026L], by = c("season", "player_name", "team", "match_id"))
m26 <- merge(m26, pm26[, .(player_name, team, match_round = round, actual)],
             by = c("player_name", "team", "match_round"))
stopifnot(nrow(m26) == 9522L, sum(m26$actual) == 1242L)

P_2h <- as.matrix(m26[, .(0.40 * x0 + 0.60 * g0, 0.40 * x1 + 0.60 * g1,
                          0.40 * x2 + 0.60 * g2, 0.40 * x3 + 0.60 * g3)])
P_3h_v2 <- as.matrix(m26[, .(
  best_3h_v2$w_xgb * x0 + best_3h_v2$w_gam * g0 + best_3h_v2$w_pl * pl2_0,
  best_3h_v2$w_xgb * x1 + best_3h_v2$w_gam * g1 + best_3h_v2$w_pl * pl2_1,
  best_3h_v2$w_xgb * x2 + best_3h_v2$w_gam * g2 + best_3h_v2$w_pl * pl2_2,
  best_3h_v2$w_xgb * x3 + best_3h_v2$w_gam * g3 + best_3h_v2$w_pl * pl2_3
)])
P_pl2      <- as.matrix(m26[, .(pl2_0, pl2_1, pl2_2, pl2_3)])
P_meta_std <- predict_meta_pl_probabilities(meta_std_prod,  m26)
P_meta_bth <- predict_meta_pl_probabilities(meta_both_prod, m26)

arms <- list(
  list(tag = "2h",      name = "2-Head Shipped (0.40/0.60)", P = P_2h),
  list(tag = "pl2",     name = "PL-v2 Standalone (hl=3)",    P = P_pl2),
  list(tag = "3h_v2",   name = sprintf("3-Head PL-v2 (%.3f/%.3f/%.3f)", best_3h_v2$w_xgb, best_3h_v2$w_gam, best_3h_v2$w_pl), P = P_3h_v2),
  list(tag = "mp_std",  name = "Meta-PL STD (lam=25)",       P = P_meta_std),
  list(tag = "mp_both", name = "Meta-PL BOTH (lam=50)",      P = P_meta_bth)
)
for (a in arms) m26[, paste0(a$tag, "_prob_", 0:3) := .(a$P[, 1], a$P[, 2], a$P[, 3], a$P[, 4])]

rmse_2h_26 <- sqrt(mean((as.numeric(P_2h %*% c(0, 1, 2, 3)) - m26$actual)^2))
match_26 <- rbindlist(lapply(arms, function(a) {
  P <- a$P; y <- m26$actual; ev <- as.numeric(P %*% c(0, 1, 2, 3))
  rmse <- sqrt(mean((ev - y)^2))
  mae  <- mean(abs(ev - y))
  ll   <- -mean(log(pmax(1e-12, P[cbind(seq_along(y), y + 1L)])))
  tmp  <- data.table(mid = m26$match_id, pid = paste(m26$player_name, m26$team, sep = "_"), ev = ev, act = y)
  bog  <- tmp[, .(hit3 = act[which.max(ev)] == 3L), by = mid]
  st   <- tmp[, .(act = sum(act), pred = sum(ev)), by = pid]
  pt20 <- st[order(-pred)][1:20]
  at20 <- st[order(-act)][1:20]
  data.table(
    model        = a$name,
    match_rmse   = round(rmse, 5),
    delta_rmse   = round(rmse - rmse_2h_26, 5),
    match_mae    = round(mae, 5),
    mlogloss     = round(ll, 5),
    bog_3v_pct   = round(100 * mean(bog$hit3), 1),
    predT20_bias = round(mean(pt20$pred - pt20$act), 2),
    actT20_bias  = round(mean(at20$pred - at20$act), 2),
    top20_mae    = round(mean(abs(at20$pred - at20$act)), 2),
    daicos_pred  = round(st[pid == "Nick Daicos_Collingwood", pred], 2)
  )
}))
print(match_26)
fwrite(match_26, file.path(REPO_ROOT, "analysis/harness/eval_meta_pl_2026_match_summary.csv"))

# ---- 5. 2026 Sportsbet Grading Across All 6 Market Families ------------------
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
  chk <- simulate_counts_vectorised(prep_s, n_sims = n_sims, seed = seed, season_re_sd = season_re_sd)
  stopifnot(identical(totals, chk[keys, , drop = FALSE]))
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
bll <- function(y, p, eps = 1e-4) { pc <- pmin(pmax(p, eps), 1 - eps); -mean(y * log(pc) + (1 - y) * log(1 - pc)) }
brier <- function(y, p) mean((y - p)^2)
roi_flat <- function(y, odds, p, pp_thresh) {
  bet <- (p - 1 / odds) >= pp_thresh; n_b <- sum(bet)
  if (n_b == 0L) return(list(n = 0L, roi = NA_real_))
  list(n = n_b, roi = 100 * sum(y[bet] * odds[bet] - 1) / n_b)
}
roi_qkelly_cap <- function(y, odds, p, frac = 0.25, cap = 0.08) {
  f <- pmin(cap, frac * pmax(0, (p * odds - 1) / (odds - 1)))
  bet <- f > 0; n_b <- sum(bet)
  if (n_b == 0L || sum(f[bet]) <= 0) return(list(n = 0L, roi = NA_real_))
  list(n = n_b, roi = 100 * sum(f[bet] * (y[bet] * odds[bet] - 1)) / sum(f[bet]))
}

fams_show <- c("Votes O/U", "To Poll a Vote", "O/U + To Poll (170)",
               "To Poll 10/15/20/25/30+", "Team Most Votes",
               "Outright / Top 5 / Top 10", "Round 3-Vote", "ALL 6 FAMILIES")

grading_rows <- list()
for (sig in c(CV_CALIBRATED_SIGMA, 0.0, 0.41)) {
  sig_lbl <- sprintf("sigma_u=%.2f", sig)
  tags_use <- if (sig == CV_CALIBRATED_SIGMA) c("2h", "3h_v2", "mp_std", "mp_both") else c("2h", "mp_std", "mp_both")
  for (tg in tags_use) {
    sr <- simulate_season_and_late8(m26, paste0(tg, "_prob_"), n_sims = N_SIMS, seed = 2026L, season_re_sd = sig)
    p_vec <- price_arm_2026(L6, sr, paste0(tg, "_prob_3"))
    mlbl <- Filter(function(a) a$tag == tg, arms)[[1]]$name
    for (fm in fams_show) {
      idx_sub <- if (fm == "ALL 6 FAMILIES") seq_len(nrow(L6)) else if (fm == "O/U + To Poll (170)") which(L6$fam %in% c("Votes O/U", "To Poll a Vote")) else which(L6$fam == fm)
      sub <- L6[idx_sub]; pv <- p_vec[idx_sub]
      ll_m <- bll(sub$y, sub$p_mkt); ll_c <- bll(sub$y, pv)
      r3 <- roi_flat(sub$y, sub$odds, pv, 0.03)
      r5 <- roi_flat(sub$y, sub$odds, pv, 0.05)
      rk <- roi_qkelly_cap(sub$y, sub$odds, pv, 0.25, 0.08)
      grading_rows[[length(grading_rows) + 1L]] <- data.table(
        regime  = sig_lbl,
        model   = mlbl,
        family  = fm,
        n       = nrow(sub),
        mkt_ll  = round(ll_m, 4),
        mod_ll  = round(ll_c, 4),
        vs_mkt  = round(ll_c - ll_m, 4),
        brier_m = round(brier(sub$y, sub$p_mkt), 4),
        brier_c = round(brier(sub$y, pv), 4),
        roi3    = sprintf("%+6.1f%% (%d)", r3$roi, r3$n),
        roi5    = sprintf("%+6.1f%% (%d)", r5$roi, r5$n),
        qk8     = sprintf("%+6.1f%% (%d)", rk$roi, rk$n)
      )
    }
  }
}

grading_dt <- rbindlist(grading_rows)
fwrite(grading_dt, file.path(REPO_ROOT, "analysis/harness/eval_meta_pl_2026_sportsbet_grading.csv"))
cat("\n--- 2026 Sportsbet Grading (CV-Calibrated sigma_u = 0.35) ---\n")
print(grading_dt[regime == "sigma_u=0.35" & family %in% c("Votes O/U", "To Poll a Vote", "O/U + To Poll (170)", "ALL 6 FAMILIES")])

# ---- 6. Persist Derived Production Artifacts (Strictly Pre-2026 Trained!) ----
saveRDS(meta_both_prod, file.path(REPO_ROOT, "models/meta_pl_production_model.rds"))
saveRDS(meta_std_prod,  file.path(REPO_ROOT, "models/meta_pl_std_production_model.rds"))

meta_prob_26 <- m26[, .(
  player_name, team, date, match_id, season,
  meta_prob_0 = mp_both_prob_0, meta_prob_1 = mp_both_prob_1,
  meta_prob_2 = mp_both_prob_2, meta_prob_3 = mp_both_prob_3,
  meta_expected_votes = mp_both_prob_1 + 2 * mp_both_prob_2 + 3 * mp_both_prob_3,
  meta_std_prob_0 = mp_std_prob_0, meta_std_prob_1 = mp_std_prob_1,
  meta_std_prob_2 = mp_std_prob_2, meta_std_prob_3 = mp_std_prob_3,
  meta_std_expected_votes = mp_std_prob_1 + 2 * mp_std_prob_2 + 3 * mp_std_prob_3
)]
saveRDS(meta_prob_26, file.path(REPO_ROOT, "results/meta_pl_probabilities.rds"))

# Sync models/ensemble_weight_3head_walkforward.rds with PL-v2 spec
tuning_now <- readRDS(file.path(REPO_ROOT, "models/xgboost_tuning_results.rds"))
xgb_full   <- readRDS(file.path(REPO_ROOT, "results/xgboost_probabilities.rds"))
wf3_artifact <- list(
  xgb_weight                 = best_3h_v2$w_xgb,
  gam_weight                 = best_3h_v2$w_gam,
  pl_weight                  = best_3h_v2$w_pl,
  selected_on                = "walk-forward 2019-2025 (season S scored by models trained on < S; vote-less 2025 match excluded; PL-v2 with causal star prominence + half_life=3)",
  selection_metric           = "mlogloss",
  selection_rows             = nrow(wf_tr),
  wf_rmse                    = best_3h_v2$rmse,
  wf_mlogloss                = best_3h_v2$mlogloss,
  derived_at                 = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  tuning_provenance          = tuning_now$provenance,
  tuning_params              = tuning_now$best_params[c("max_depth", "eta", "subsample", "colsample_bytree")],
  tuning_nrounds             = tuning_now$best_iteration,
  production_seed_provenance = attr(xgb_full, "seed_provenance"),
  pl_spec                    = list(
    n_features              = 63L,
    lam                     = PL_V2_LAM,
    beta                    = 1.0,
    top_k                   = PL_TOP_K,
    half_life               = PL_V2_HL,
    include_star_prominence = TRUE
  )
)
saveRDS(wf3_artifact, file.path(REPO_ROOT, "models/ensemble_weight_3head_walkforward.rds"))
cat("✓ Saved Meta-PL production models, probabilities, and synced 3-head PL-v2 weight artifact.\n")
