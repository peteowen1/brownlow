# ==============================================================================
# eval_within_match_pl_softmax_oos.R
# Strictly Out-of-Sample Cross-Domain Transfer Test (Brownlow Medal, 2015-2025):
#   Applies the exact Within-Match Conditional-Logit Softmax + Plackett-Luce
#   head that broke through in Awards (Oscars/Globes) to AFL Brownlow 3-2-1 voting,
#   explicitly including `coaches_votes` (AFLCA) + game stats!
#
# Tests:
#   1. Independent Player Ridge vs Within-Match Plackett-Luce Conditional Logit
#      (exact sequential 1st/2nd/3rd choice log-likelihood inside each match!)
#   2. Impact of AFLCA `coaches_votes` on Top-20 Star Bias & Winner/Top-5 accuracy
#   3. Error correlation between Independent vs Within-Match Plackett-Luce heads
#      (directly targeting POSTMORTEM-2026's 0.975 GAM/XGB error-correlation bottleneck!)
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(Matrix)
})

source("C:/dev/brownlow/R/plackett_luce.R")

d <- fread("C:/dev/brownlow/data/brownlow_datathon_dataset.csv", showProgress = FALSE)
d <- d[!is.na(brownlow_votes) & !is.na(match_id) & season >= 2014 & season <= 2025]
cat(sprintf("Loaded %d player-match rows across %d matches (seasons %d-%d)\n",
            nrow(d), length(unique(d$match_id)), min(d$season), max(d$season)))

# Core match-level stat features (strictly known at end of match, zero leakage)
base_cols <- intersect(c(
  "supercoach_score", "afl_fantasy_score", "rating_points",
  "kicks", "handballs", "marks", "tackles", "goals", "clearances",
  "contested_possessions", "inside_fifties", "metres_gained",
  "match_margin", "is_midfielder"
), names(d))

# Build strictly within-match z-scored & rank features (match-relative dominance!)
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

cat(sprintf("AFLCA coaches_votes non-zero match coverage by season (recent):\n"))
print(d[, .(matches = length(unique(match_id)), cv_cov = round(mean(cv_avail), 3)), by = season][order(season)])

feats_no_cv <- c(paste0(base_cols, "_mz"), "team_won", "sc_gap_top")
feats_with_cv <- c(feats_no_cv, "cv_num", "cv_share")

# Exact Plackett-Luce (3-2-1 sequential choice) Ridge optimizer via BFGS
fit_pl_ridge <- function(X, votes, match_ids, lam = 25.0) {
  m_idx <- split(seq_len(nrow(X)), match_ids)
  # Keep matches with valid 3,2,1 winners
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
      # 2nd choice (2 votes, excluding 1st)
      ex2 <- ex; ex2[mi$i3] <- 0.0
      S2 <- sum(ex2); p2 <- ex2 / S2
      loss <- loss - log(pmax(1e-12, p2[mi$i2]))
      g2 <- p2; g2[mi$i2] <- g2[mi$i2] - 1.0
      # 3rd choice (1 vote, excluding 1st & 2nd)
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
    control = list(maxit = 60, reltol = 1e-6)
  )
  opt$par
}

# Expanding walk-forward evaluation across seasons 2019-2025!
eval_seasons <- sort(unique(d$season[d$season >= 2019]))
res_rows <- list()

for (szn in eval_seasons) {
  tr <- d[season < szn]
  te <- d[season == szn]
  if (nrow(tr) < 5000L || nrow(te) == 0L) next

  # 1. Independent Linear-Ridge baseline (rescaled to sum to 6 per match)
  run_indep <- function(flist) {
    Xtr <- as.matrix(tr[, ..flist]); Xte <- as.matrix(te[, ..flist])
    mu <- colMeans(Xtr); sd <- pmax(apply(Xtr, 2, stats::sd), 1e-6)
    Xtr_s <- scale(Xtr, center = mu, scale = sd)
    Xte_s <- scale(Xte, center = mu, scale = sd)
    XtX <- crossprod(Xtr_s) + diag(200.0, ncol(Xtr_s))
    b <- as.numeric(solve(XtX, crossprod(Xtr_s, tr$brownlow_votes)))
    raw <- pmax(0, mean(tr$brownlow_votes) + as.numeric(Xte_s %*% b))
    # Rescale per match to sum to 6
    dt_p <- data.table(mid = te$match_id, raw = raw)
    dt_p[, ev := { s <- sum(raw); if (s > 0) 6.0 * raw / s else rep(6.0 / .N, .N) }, by = mid]
    dt_p$ev
  }

  # 2. Exact Within-Match Plackett-Luce Conditional Logit!
  run_pl <- function(flist) {
    Xtr <- as.matrix(tr[, ..flist]); Xte <- as.matrix(te[, ..flist])
    mu <- colMeans(Xtr); sd <- pmax(apply(Xtr, 2, stats::sd), 1e-6)
    Xtr_s <- scale(Xtr, center = mu, scale = sd)
    Xte_s <- scale(Xte, center = mu, scale = sd)
    w <- fit_pl_ridge(Xtr_s, tr$brownlow_votes, tr$match_id, lam = 25.0)
    sc_te <- as.numeric(Xte_s %*% w)
    pl_expected_votes(sc_te, te$match_id, beta = 1.0, top_k = 12L)
  }

  te_out <- data.table(
    season = szn, match_id = te$match_id, player_id = te$player_id,
    actual = as.numeric(te$brownlow_votes),
    ind_no_cv = run_indep(feats_no_cv),
    pl_no_cv  = run_pl(feats_no_cv),
    ind_cv    = run_indep(feats_with_cv),
    pl_cv     = run_pl(feats_with_cv)
  )
  res_rows[[length(res_rows) + 1L]] <- te_out
}

all_res <- rbindlist(res_rows)
cat(sprintf("\n=== STRICTLY OOS BROWNLOW WALK-FORWARD (2019-2025, n=%d player-matches) ===\n", nrow(all_res)))
for (nm in c("ind_no_cv", "pl_no_cv", "ind_cv", "pl_cv")) {
  rmse <- sqrt(mean((all_res$actual - all_res[[nm]])^2))
  # Season-level totals & Top-20 star bias (the exact deficit behind -14.8% O/U ROI!)
  st <- all_res[, .(act = sum(actual), pred = sum(get(nm))), by = .(season, player_id)]
  top20 <- st[order(season, -act), .SD[1:20], by = season]
  star_bias <- mean(top20$pred - top20$act)
  top20_mae <- mean(abs(top20$pred - top20$act))
  # Winner rank check (how often is actual Brownlow winner in our Top 3?)
  wr <- st[order(season, -pred), .(rank = which.max(act)), by = season]
  cat(sprintf("  %-12s | Match RMSE=%.4f | Top-20 Star Bias=%+5.2f votes | Top-20 MAE=%.2f | Actual Winner Mean Rank=%.2f\n",
              nm, rmse, star_bias, top20_mae, mean(wr$rank)))
}
# Error correlation between Independent vs Within-Match Plackett-Luce!
e_ind <- all_res$actual - all_res$ind_cv
e_pl  <- all_res$actual - all_res$pl_cv
cat(sprintf("  Error correlation (Indep vs Plackett-Luce): r=%.4f (vs 0.975 GAM/XGB!)\n", cor(e_ind, e_pl)))
# Blended 50/50 check
p_blend <- 0.5 * all_res$ind_cv + 0.5 * all_res$pl_cv
cat(sprintf("  50/50 Indep+PL Match RMSE=%.4f\n", sqrt(mean((all_res$actual - p_blend)^2))))
