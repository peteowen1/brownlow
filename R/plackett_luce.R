# Plackett-Luce vote allocation ------------------------------------------------
#
# The current pipeline models each player row independently as a 4-class
# multinomial over {0,1,2,3} votes, then rescales after the fact so the match
# totals 6. That is not how votes are produced. In each match the umpires pick a
# best, then a second, then a third, from the 44-46 players on the park. Whether
# a player polls depends entirely on who else played.
#
# Plackett-Luce is the standard model for exactly that: each player has a worth
# v_i, the best is drawn with probability v_i / sum(v), the second is drawn the
# same way from the remaining field, and so on. Expected votes follow directly:
#
#   E[votes_i] = 3 * P(i is 1st) + 2 * P(i is 2nd) + 1 * P(i is 3rd)
#
# and the constraints hold by construction rather than by post-processing: the
# three placings each sum to 1 across the match, so the total is always exactly 6.

#' Live Promoted Brownlow Model Version Identifier
#'
#' Stamped on season predictions, simulation summaries, and dated prediction
#' history exports for automated lineage verification.
#'
#' @export
BROWNLOW_MODEL_VERSION <- "brownlow_meta_pl_aflca_2027"

#' Default Hierarchical Season Random-Effect SD for Brownlow Simulation
#'
#' Calibrated strictly on 2021-2025 nested walk-forward CV season-total
#' dispersion (`sigma_u = 0.35`, empirical/simulated SD ratio ~0.99).
#'
#' @export
BROWNLOW_DEFAULT_SEASON_RE_SD <- 0.35

#' Plackett-Luce Placing Probabilities Within One Match
#'
#' Exact by default (`top_k = Inf`, all players ranked). Setting `top_k` to a
#' finite value truncates the field to the k highest-worth players, which is
#' faster but loses tail mass that must then be renormalised away. Cost is
#' O(k^2 * n) with k = min(top_k, n); a full 2,154-match season takes a few
#' seconds with `top_k = 12L`.
#'
#' @param v Numeric vector of non-negative worths, one per player
#' @param top_k Players ranked into the exact calculation
#'
#' @return n x 3 matrix of P(1st), P(2nd), P(3rd)
#' @export
pl_placing_probs <- function(v, top_k = Inf) {
  n <- length(v)
  v <- pmax(as.numeric(v), 1e-12)
  S <- sum(v)

  p1 <- v / S
  p2 <- numeric(n)
  p3 <- numeric(n)

  lead <- order(v, decreasing = TRUE)[seq_len(min(top_k, n))]

  # P(i is 2nd) = sum over first-placed j of  P(j 1st) * v_i / (S - v_j)
  for (j in lead) {
    p2 <- p2 + p1[j] * v / (S - v[j])
    p2[j] <- p2[j] - p1[j] * v[j] / (S - v[j])   # j cannot also be 2nd
  }

  # P(i is 3rd) = sum over ordered pairs (j 1st, k 2nd) of the sequential draw
  for (j in lead) {
    Sj <- S - v[j]
    for (k in lead) {
      if (k == j) next
      pjk <- p1[j] * v[k] / Sj
      Sjk <- Sj - v[k]
      if (Sjk <= 0) next
      p3 <- p3 + pjk * v / Sjk
      p3[j] <- p3[j] - pjk * v[j] / Sjk
      p3[k] <- p3[k] - pjk * v[k] / Sjk
    }
  }

  cbind(p1, pmax(p2, 0), pmax(p3, 0))
}

#' Convert Model Scores to a Plackett-Luce Vote Submission
#'
#' Reparameterises any per-player score into the sequential-choice form above.
#' `beta` sets how sharply worth responds to the score and is the one tunable:
#' larger beta concentrates votes on the favourites.
#'
#' @param score Numeric per-player score, higher meaning more likely to poll
#' @param match_ids Match identifier per row
#' @param beta Scale on the score
#' @param top_k Players ranked into the exact calculation per match
#' @param renormalise Rescale placings to sum to exactly 1 per match, absorbing
#'   the tail truncation
#'
#' @return Numeric vector of expected votes, summing to 6 in every match
#' @export
pl_expected_votes <- function(score, match_ids, beta = 1, top_k = Inf, renormalise = TRUE) {
  out <- numeric(length(score))
  for (idx in split(seq_along(score), match_ids)) {
    s <- score[idx]
    v <- exp(beta * (s - max(s)))
    P <- pl_placing_probs(v, top_k = top_k)
    if (renormalise) {
      cs <- colSums(P)
      cs[cs <= 0] <- 1
      P <- sweep(P, 2, cs, "/")
    }
    out[idx] <- P %*% c(3, 2, 1)
  }
  out
}

#' Turn Plackett-Luce Expected Votes into a Harness-Compatible Probability Matrix
#'
#' `evaluate_seeds()` expects an n x 4 matrix. The placing probabilities map
#' straight onto it: P(3 votes) is P(1st), P(2 votes) is P(2nd), P(1 vote) is
#' P(3rd), and the remainder is P(0).
#'
#' @param score Numeric per-player score
#' @param match_ids Match identifier per row
#' @param beta Scale on the score
#' @param top_k Players ranked into the exact calculation per match
#'
#' @return n x 4 matrix of P(0), P(1), P(2), P(3)
#' @export
pl_prob_matrix <- function(score, match_ids, beta = 1, top_k = Inf) {
  out <- matrix(0, nrow = length(score), ncol = 4)
  for (idx in split(seq_along(score), match_ids)) {
    s <- score[idx]
    v <- exp(beta * (s - max(s)))
    P <- pl_placing_probs(v, top_k = top_k)
    cs <- colSums(P); cs[cs <= 0] <- 1
    P <- sweep(P, 2, cs, "/")
    out[idx, 4] <- P[, 1]   # 3 votes  <- 1st
    out[idx, 3] <- P[, 2]   # 2 votes  <- 2nd
    out[idx, 2] <- P[, 3]   # 1 vote   <- 3rd
    out[idx, 1] <- pmax(0, 1 - rowSums(P))
  }
  out
}

#' Add Strictly Causal Star-Prominence & Prior-Halo Features for Plackett-Luce
#'
#' Computes leak-free current-season-to-date star prominence (strictly prior
#' rounds within the same season, never seeing the current or future rounds)
#' blended via Empirical Bayes with recency-decayed prior-season AFLCA and
#' Brownlow rates (`decay = 0.65` per season gap), plus within-team and
#' within-match star prominence ranks.
#'
#' Zero target leakage: `brownlow_votes` from the current season `S` is NEVER
#' used to construct any feature for season `S`; only completed seasons `< S`
#' contribute to `prior_dec_bv_pg`, `prior_halo_bv_vs_cv`, and `prev1_bv_pg`.
#'
#' @param data Data frame with at least `match_id`. When `player_name`,
#'   `season`, and `date` (or `match_round`) are present, computes full
#'   causal season-to-date and prior-season summaries; otherwise fills zeros.
#' @param prior_decay Geometric decay weight per prior-season gap (default `0.65`).
#' @param holdout_seasons Optional integer vector of seasons whose `brownlow_votes`
#'   must be masked to zero even if populated (extra defence-in-depth).
#'
#' @return `data` with causal star-prominence columns appended.
#' @export
add_pl_star_prominence_features <- function(data,
                                            prior_decay = 0.65,
                                            holdout_seasons = NULL) {
  df <- as.data.frame(data)
  n <- nrow(df)
  out_cols <- c(
    "prior_dec_bv_pg", "prior_dec_cv_pg", "prior_halo_bv_vs_cv", "prev1_bv_pg",
    "szn_games_prior", "std_cv_eb", "std_cv_sum_log",
    "std_sc_pg", "std_disp_pg", "std_cl_pg",
    "team_star_rank_inv", "match_star_rank_inv"
  )
  if (n == 0L) {
    for (cc in out_cols) df[[cc]] <- numeric(0)
    return(df)
  }

  get_num <- function(col, default_val = 0) {
    if (!col %in% names(df)) return(rep(default_val, n))
    v <- suppressWarnings(as.numeric(df[[col]]))
    v[!is.finite(v)] <- default_val
    v
  }

  cv_num   <- get_num("coaches_votes", 0)
  sc_num   <- get_num("supercoach_score", 0)
  disp_num <- get_num("disposals", 0)
  cl_num   <- get_num("clearances", 0)
  bv_num   <- get_num("brownlow_votes", 0)

  has_id <- all(c("player_name", "season") %in% names(df))
  if (!has_id) {
    for (cc in out_cols) {
      if (!cc %in% names(df)) df[[cc]] <- numeric(n)
    }
    return(df)
  }

  p_chr <- as.character(df$player_name)
  s_int <- as.integer(df$season)
  if (!is.null(holdout_seasons)) {
    bv_num[s_int %in% as.integer(holdout_seasons)] <- 0
  }

  # Ordering key within (season, player_name): date if present, else match_round, else row order
  ord_key <- if ("date" %in% names(df)) {
    as.numeric(as.Date(df$date))
  } else if ("match_round" %in% names(df)) {
    suppressWarnings(as.numeric(df$match_round))
  } else {
    seq_len(n)
  }
  ord_key[!is.finite(ord_key)] <- seq_len(n)[!is.finite(ord_key)]

  # 1. Strictly prior-season recency-decayed Brownlow & AFLCA summaries
  ps_key <- paste(p_chr, s_int, sep = "\r")
  ps_split <- split(seq_len(n), ps_key)
  ps_names <- names(ps_split)
  ps_parts <- strsplit(ps_names, "\r", fixed = TRUE)
  ps_player <- vapply(ps_parts, `[`, character(1), 1L)
  ps_season <- as.integer(vapply(ps_parts, `[`, character(1), 2L))
  ps_ng <- lengths(ps_split)
  ps_cv <- vapply(ps_split, function(ii) sum(cv_num[ii]), numeric(1))
  ps_bv <- vapply(ps_split, function(ii) sum(bv_num[ii]), numeric(1))

  n_ps <- length(ps_names)
  dec_bv <- numeric(n_ps); dec_cv <- numeric(n_ps); dec_g <- numeric(n_ps)
  prev1_bv <- numeric(n_ps); prev1_g <- numeric(n_ps)

  for (p_idx in split(seq_len(n_ps), ps_player)) {
    if (length(p_idx) <= 1L) next
    p_idx <- p_idx[order(ps_season[p_idx])]
    for (k in 2:length(p_idx)) {
      cur <- p_idx[k]
      prv <- p_idx[seq_len(k - 1L)]
      gap <- ps_season[cur] - ps_season[prv]
      wt <- prior_decay^(gap - 1)
      dec_bv[cur] <- sum(wt * ps_bv[prv])
      dec_cv[cur] <- sum(wt * ps_cv[prv])
      dec_g[cur]  <- sum(wt * ps_ng[prv])
      if (gap[length(gap)] == 1L) {
        prev1_bv[cur] <- ps_bv[prv[length(prv)]]
        prev1_g[cur]  <- ps_ng[prv[length(prv)]]
      }
    }
  }

  ps_prior_dec_bv <- ifelse(dec_g > 0, dec_bv / (dec_g + 6), 0)
  ps_prior_dec_cv <- ifelse(dec_g > 0, dec_cv / (dec_g + 6), 0)
  ps_prior_halo   <- (dec_bv - 0.19 * dec_cv) / (dec_g + 15)
  ps_prev1_bv_pg  <- ifelse(prev1_g > 0, prev1_bv / (prev1_g + 4), 0)

  row_ps_idx <- match(ps_key, ps_names)
  prior_dec_bv_pg     <- ps_prior_dec_bv[row_ps_idx]
  prior_dec_cv_pg     <- ps_prior_dec_cv[row_ps_idx]
  prior_halo_bv_vs_cv <- ps_prior_halo[row_ps_idx]
  prev1_bv_pg         <- ps_prev1_bv_pg[row_ps_idx]

  # 2. Strictly prior-rounds-in-current-season cumulative totals (excluding current match!)
  szn_games_prior <- numeric(n)
  szn_cv_prior    <- numeric(n)
  szn_sc_prior    <- numeric(n)
  szn_disp_prior  <- numeric(n)
  szn_cl_prior    <- numeric(n)

  for (ii in ps_split) {
    if (length(ii) <= 1L) next
    ii <- ii[order(ord_key[ii])]
    m <- length(ii)
    szn_games_prior[ii] <- seq_len(m) - 1L
    szn_cv_prior[ii]    <- c(0, cumsum(cv_num[ii[-m]]))
    szn_sc_prior[ii]    <- c(0, cumsum(sc_num[ii[-m]]))
    szn_disp_prior[ii]  <- c(0, cumsum(disp_num[ii[-m]]))
    szn_cl_prior[ii]    <- c(0, cumsum(cl_num[ii[-m]]))
  }

  std_cv_eb      <- (szn_cv_prior + 5 * prior_dec_cv_pg) / (szn_games_prior + 5)
  std_cv_sum_log <- log1p(pmax(0, szn_cv_prior))
  std_sc_pg      <- ifelse(szn_games_prior > 0, szn_sc_prior / szn_games_prior, 75)
  std_disp_pg    <- ifelse(szn_games_prior > 0, szn_disp_prior / szn_games_prior, 15)
  std_cl_pg      <- ifelse(szn_games_prior > 0, szn_cl_prior / szn_games_prior, 2)

  # 3. Within-match and within-team star-prominence inverse ranks
  match_star_rank_inv <- numeric(n)
  for (ii in split(seq_len(n), df$match_id)) {
    match_star_rank_inv[ii] <- 1 / rank(-std_cv_eb[ii], ties.method = "average")
  }

  team_col <- if ("team" %in% names(df)) {
    as.character(df$team)
  } else if ("player_team" %in% names(df)) {
    as.character(df$player_team)
  } else {
    rep("ALL", n)
  }
  team_star_rank_inv <- numeric(n)
  mt_key <- paste(df$match_id, team_col, sep = "\r")
  for (ii in split(seq_len(n), mt_key)) {
    team_star_rank_inv[ii] <- 1 / rank(-std_cv_eb[ii], ties.method = "average")
  }

  df$prior_dec_bv_pg     <- prior_dec_bv_pg
  df$prior_dec_cv_pg     <- prior_dec_cv_pg
  df$prior_halo_bv_vs_cv <- prior_halo_bv_vs_cv
  df$prev1_bv_pg         <- prev1_bv_pg
  df$szn_games_prior     <- szn_games_prior
  df$std_cv_eb           <- std_cv_eb
  df$std_cv_sum_log      <- std_cv_sum_log
  df$std_sc_pg           <- std_sc_pg
  df$std_disp_pg         <- std_disp_pg
  df$std_cl_pg           <- std_cl_pg
  df$team_star_rank_inv  <- team_star_rank_inv
  df$match_star_rank_inv <- match_star_rank_inv
  df
}

#' Build Within-Match Plackett-Luce Feature Matrix
#'
#' Constructs a strictly leak-free design matrix of match-relative z-scores,
#' leader gaps, inverse within-match ranks, nonlinear AFLCA coaches' votes
#' transforms, prior-season career vote summaries, and (when
#' `include_star_prominence = TRUE`) strictly causal current-season-to-date
#' star prominence and prior-halo features for the Within-Match Plackett-Luce
#' conditional logit model.
#'
#' @param data Data frame containing `match_id` and match/prior stat columns
#'   (as produced by `02_base_feature_engineering.R`).
#' @param feature_names Optional character vector of expected output column
#'   names (used at prediction time to enforce identical column order).
#' @param include_star_prominence Logical; if `TRUE`, appends the 20 causal
#'   star-prominence, recency-decayed prior halo, within-team star rank, and
#'   winning-team interaction features (`PL-v2`). Default `FALSE` preserves
#'   backward compatibility with the 43-feature `PL-Rich` schema.
#'
#' @return Numeric matrix with `nrow(data)` rows and named feature columns,
#'   guaranteed free of `NA`/`NaN`/`Inf`.
#' @export
build_pl_feature_matrix <- function(data,
                                    feature_names = NULL,
                                    include_star_prominence = FALSE) {
  if (!"match_id" %in% names(data)) {
    stop("build_pl_feature_matrix: data must contain a match_id column.")
  }
  n <- nrow(data)
  if (n == 0L) {
    cols <- if (!is.null(feature_names)) feature_names else character(0)
    return(matrix(numeric(0), nrow = 0L, ncol = length(cols),
                  dimnames = list(NULL, cols)))
  }

  if (isTRUE(include_star_prominence) && !"std_cv_eb" %in% names(data)) {
    data <- add_pl_star_prominence_features(data)
  }

  get_num <- function(col) {
    if (!col %in% names(data)) return(numeric(n))
    v <- suppressWarnings(as.numeric(data[[col]]))
    v[!is.finite(v)] <- 0
    v
  }

  m_idx <- split(seq_len(n), data$match_id)

  mz_vec <- function(v) {
    out <- numeric(n)
    for (idx in m_idx) {
      x <- v[idx]
      s <- stats::sd(x)
      if (is.finite(s) && s > 1e-6) {
        out[idx] <- (x - mean(x)) / s
      }
    }
    out
  }

  gap_top_vec <- function(v) {
    out <- numeric(n)
    for (idx in m_idx) {
      x <- v[idx]
      out[idx] <- x - max(x)
    }
    out
  }

  rank_inv_vec <- function(v) {
    out <- numeric(n)
    for (idx in m_idx) {
      out[idx] <- 1 / rank(-v[idx], ties.method = "average")
    }
    out
  }

  mz_cols <- c(
    "supercoach_score", "afl_fantasy_score", "rating_points", "impact_score",
    "disposals", "kicks", "handballs", "marks", "tackles", "goals", "clearances",
    "contested_possessions", "inside_fifties", "metres_gained", "score_involvement",
    "player_impact_share", "player_disposal_share", "match_margin"
  )

  cols <- list()
  raw_cache <- list()
  for (cc in mz_cols) {
    v <- get_num(cc)
    raw_cache[[cc]] <- v
    cols[[paste0(cc, "_mz")]] <- mz_vec(v)
  }

  cols[["sc_gap_top"]]   <- gap_top_vec(raw_cache[["supercoach_score"]])
  cols[["rp_gap_top"]]   <- gap_top_vec(raw_cache[["rating_points"]])
  cols[["imp_gap_top"]]  <- gap_top_vec(raw_cache[["impact_score"]])
  cols[["disp_gap_top"]] <- gap_top_vec(raw_cache[["disposals"]])
  cols[["sc_rank_inv"]]  <- rank_inv_vec(raw_cache[["supercoach_score"]])
  cols[["af_rank_inv"]]  <- rank_inv_vec(raw_cache[["afl_fantasy_score"]])

  cv_num <- get_num("coaches_votes")
  cv_share <- numeric(n)
  for (idx in m_idx) {
    s <- sum(cv_num[idx])
    if (s > 0) cv_share[idx] <- cv_num[idx] / s
  }
  cols[["cv_num"]]     <- cv_num
  cols[["cv_share"]]   <- cv_share
  cols[["cv_sqrt"]]    <- sqrt(pmax(0, cv_num))
  cols[["cv_sq"]]      <- (cv_num / 10)^2
  cols[["cv_gt0"]]     <- as.numeric(cv_num > 0)
  cols[["cv_ge6"]]     <- as.numeric(cv_num >= 6)
  cols[["cv_ge8"]]     <- as.numeric(cv_num >= 8)
  cols[["cv_eq10"]]    <- as.numeric(cv_num >= 10)
  cols[["cv_gap_top"]] <- gap_top_vec(cv_num)

  prior_cols <- c(
    "career_avg_brownlow_votes_prior_seasons", "career_avg_coaches_votes",
    "career_avg_rating_points", "career_avg_supercoach_score", "recent_avg_impact"
  )
  for (cc in prior_cols) {
    cols[[cc]] <- get_num(cc)
  }
  prior_bv <- cols[["career_avg_brownlow_votes_prior_seasons"]]
  cols[["prior_bv_mz"]]  <- mz_vec(prior_bv)
  cols[["prior_bv_log"]] <- log1p(pmax(0, prior_bv))

  if ("team_out_scored_opposition" %in% names(data)) {
    tw <- data$team_out_scored_opposition
    team_won <- as.numeric(tw == 1 | tw == TRUE)
    team_won[!is.finite(team_won)] <- 0
  } else if (all(c("player_team", "match_winner") %in% names(data))) {
    team_won <- as.numeric(as.character(data$player_team) == as.character(data$match_winner))
    team_won[!is.finite(team_won)] <- 0
  } else {
    team_won <- numeric(n)
  }
  cols[["team_won"]]    <- team_won
  cols[["won_x_sc_mz"]] <- team_won * cols[["supercoach_score_mz"]]
  cols[["won_x_cv"]]    <- team_won * cv_share

  if (isTRUE(include_star_prominence)) {
    p_dec_bv <- get_num("prior_dec_bv_pg")
    s_cv_eb  <- get_num("std_cv_eb")
    cols[["prior_dec_bv_pg"]]     <- p_dec_bv
    cols[["prior_dec_cv_pg"]]     <- get_num("prior_dec_cv_pg")
    cols[["prior_halo_bv_vs_cv"]] <- get_num("prior_halo_bv_vs_cv")
    cols[["prev1_bv_pg"]]         <- get_num("prev1_bv_pg")
    cols[["prior_dec_bv_mz"]]     <- mz_vec(p_dec_bv)
    cols[["won_x_prior_bv"]]      <- team_won * p_dec_bv
    cols[["std_cv_eb"]]           <- s_cv_eb
    cols[["std_cv_eb_sq"]]        <- s_cv_eb^2
    cols[["std_cv_eb_mz"]]        <- mz_vec(s_cv_eb)
    cols[["std_cv_eb_log"]]       <- log1p(pmax(0, s_cv_eb))
    cols[["std_cv_sum_log"]]      <- get_num("std_cv_sum_log")
    cols[["std_sc_pg_mz"]]        <- mz_vec(get_num("std_sc_pg"))
    cols[["std_disp_pg_mz"]]      <- mz_vec(get_num("std_disp_pg"))
    cols[["std_cl_pg_mz"]]        <- mz_vec(get_num("std_cl_pg"))
    cols[["team_star_rank_inv"]]  <- get_num("team_star_rank_inv")
    cols[["match_star_rank_inv"]] <- get_num("match_star_rank_inv")
    cols[["won_x_std_cv_eb"]]     <- team_won * s_cv_eb
    cols[["cv_x_std_cv_eb"]]      <- cv_num * s_cv_eb
    cols[["is_midfielder"]]       <- get_num("is_midfielder")
    cols[["is_back"]]             <- get_num("is_back")
  }

  if (!is.null(feature_names)) {
    for (fn in feature_names) {
      if (is.null(cols[[fn]])) cols[[fn]] <- numeric(n)
    }
    cols <- cols[feature_names]
  }

  X <- do.call(cbind, cols)
  X[!is.finite(X)] <- 0
  X
}

#' Fit Within-Match Plackett-Luce Conditional Logit with L2 Regularisation
#'
#' Minimises the exact (optionally match-weighted) sequential 3-2-1
#' Plackett-Luce negative log-likelihood across all valid matches (automatically
#' excluding matches without a unique 3-, 2-, and 1-vote winner, such as
#' vote-less matches), plus a ridge penalty. Uses a vectorised C-level
#' `rowsum()` gradient for fast exact BFGS convergence.
#'
#' @param X Standardised numeric design matrix (`n x p`).
#' @param votes Integer/numeric vector of actual Brownlow votes (`0..3`).
#' @param match_ids Match identifier per row.
#' @param lam Non-negative L2 ridge penalty (default `10.0`).
#' @param maxit Maximum BFGS iterations (default `120L`).
#' @param match_weights Optional positive numeric vector of length `nrow(X)`
#'   giving per-row match weights (e.g. exponential season time-decay). When
#'   `NULL` (default), all valid matches receive unit weight.
#'
#' @return Numeric weight vector of length `ncol(X)`.
#' @export
fit_pl_ridge <- function(X, votes, match_ids, lam = 10.0, maxit = 120L,
                         match_weights = NULL) {
  n <- nrow(X)
  p <- ncol(X)
  mids_chr <- as.character(match_ids)
  v_int <- as.integer(votes)

  m_split <- split(seq_len(n), mids_chr)
  valid_flags <- vapply(m_split, function(idx) {
    v <- v_int[idx]
    sum(v == 3L, na.rm = TRUE) == 1L &&
      sum(v == 2L, na.rm = TRUE) == 1L &&
      sum(v == 1L, na.rm = TRUE) == 1L
  }, logical(1))
  valid_mids <- names(m_split)[valid_flags]
  nm <- length(valid_mids)
  if (nm == 0L) {
    stop("fit_pl_ridge: no valid matches with unique 3-2-1 vote winners found.")
  }

  keep <- mids_chr %in% valid_mids
  Xv <- X[keep, , drop = FALSE]
  v_v <- v_int[keep]
  m_int <- match(mids_chr[keep], valid_mids)
  nv <- nrow(Xv)

  idx3 <- integer(nm)
  idx2 <- integer(nm)
  idx1 <- integer(nm)
  w3 <- which(v_v == 3L); idx3[m_int[w3]] <- w3
  w2 <- which(v_v == 2L); idx2[m_int[w2]] <- w2
  w1 <- which(v_v == 1L); idx1[m_int[w1]] <- w1

  if (is.null(match_weights)) {
    w_m <- rep(1.0, nm)
  } else {
    if (length(match_weights) != n) {
      stop("fit_pl_ridge: match_weights must have length nrow(X).")
    }
    w_m <- as.numeric(match_weights[keep][idx3])
    if (any(!is.finite(w_m) | w_m <= 0)) {
      stop("fit_pl_ridge: match_weights must be finite and strictly positive.")
    }
  }
  w_row <- w_m[m_int]
  W_sum <- sum(w_m)
  grp_split <- split(seq_len(nv), m_int)

  obj_grad <- function(w) {
    sc <- as.numeric(Xv %*% w)
    sc_max <- vapply(grp_split, function(ii) max(sc[ii]), numeric(1))
    s <- pmin(25, pmax(-25, sc - sc_max[m_int]))
    ex <- exp(s)

    S1 <- as.numeric(rowsum(ex, m_int, reorder = TRUE))
    p1 <- ex / S1[m_int]

    S2 <- pmax(1e-12, S1 - ex[idx3])
    p2 <- ex / S2[m_int]
    p2[idx3] <- 0.0

    S3 <- pmax(1e-12, S2 - ex[idx2])
    p3 <- ex / S3[m_int]
    p3[idx3] <- 0.0
    p3[idx2] <- 0.0

    loss <- -sum(w_m * (
      log(pmax(1e-12, p1[idx3])) +
      log(pmax(1e-12, p2[idx2])) +
      log(pmax(1e-12, p3[idx1]))
    ))

    g <- p1 + p2 + p3
    g[idx3] <- g[idx3] - 1.0
    g[idx2] <- g[idx2] - 1.0
    g[idx1] <- g[idx1] - 1.0

    grad <- as.numeric(crossprod(Xv, w_row * g))
    list(
      val = loss / W_sum + 0.5 * (lam / W_sum) * sum(w^2),
      gr  = grad / W_sum + (lam / W_sum) * w
    )
  }

  opt <- stats::optim(
    par = rep(0, p),
    fn = function(w) obj_grad(w)$val,
    gr = function(w) obj_grad(w)$gr,
    method = "BFGS",
    control = list(maxit = as.integer(maxit), reltol = 1e-7)
  )
  stats::setNames(opt$par, colnames(X))
}

#' Fit a Production Within-Match Plackett-Luce Model
#'
#' Builds the match-relative design matrix, standardises features on the
#' training set, and fits the sequential 3-2-1 Plackett-Luce conditional logit
#' ridge model with optional exponential season time-decay (`half_life`) and
#' causal star-prominence features (`include_star_prominence`).
#'
#' @param train_data Training data frame with `match_id` and `target_col`.
#' @param target_col Target column name (default `"brownlow_votes"`).
#' @param lam Ridge penalty (default `10.0`).
#' @param beta Plackett-Luce temperature applied at prediction time (default `1.0`).
#' @param top_k Players ranked in exact placing probability sum (default `12L`).
#' @param half_life Exponential time-decay half-life in seasons (`Inf` = equal
#'   weight across all training seasons, default `Inf`).
#' @param include_star_prominence Logical; if `TRUE`, includes causal
#'   season-to-date star prominence and prior-halo features (`PL-v2`).
#'
#' @return A `plackett_luce_model` list storing weights, feature scaling, and
#'   hyperparameters.
#' @export
fit_pl_model <- function(train_data, target_col = "brownlow_votes",
                         lam = 10.0, beta = 1.0, top_k = 12L,
                         half_life = Inf, include_star_prominence = FALSE) {
  if (!target_col %in% names(train_data)) {
    stop(sprintf("fit_pl_model: target column '%s' not found.", target_col))
  }
  keep <- !is.na(train_data[[target_col]]) & !is.na(train_data$match_id)
  tr <- train_data[keep, , drop = FALSE]
  X <- build_pl_feature_matrix(tr, include_star_prominence = include_star_prominence)
  mu <- colMeans(X)
  sdv <- pmax(apply(X, 2, stats::sd), 1e-6)
  X_s <- scale(X, center = mu, scale = sdv)

  mw <- NULL
  if (is.finite(half_life) && "season" %in% names(tr)) {
    if (half_life <= 0) stop("fit_pl_model: half_life must be positive.")
    max_s <- max(as.numeric(tr$season), na.rm = TRUE)
    mw <- 0.5^((max_s - as.numeric(tr$season)) / half_life)
  }

  w <- fit_pl_ridge(X_s, as.integer(tr[[target_col]]), tr$match_id,
                    lam = lam, match_weights = mw)

  structure(
    list(
      weights                 = w,
      feature_names           = colnames(X),
      mu                      = mu,
      sd                      = sdv,
      lam                     = lam,
      beta                    = beta,
      top_k                   = top_k,
      half_life               = half_life,
      include_star_prominence = isTRUE(include_star_prominence),
      n_train_rows            = nrow(tr),
      train_seasons           = if ("season" %in% names(tr)) sort(unique(tr$season)) else NULL,
      fitted_at               = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    ),
    class = "plackett_luce_model"
  )
}

#' Predict Within-Match Plackett-Luce Vote Probabilities
#'
#' Scores new player-match rows with a fitted [fit_pl_model()] object and
#' returns a doubly-stochastic `n x 4` probability matrix `[P(0), P(1), P(2), P(3)]`
#' conserving exactly 6 expected votes per match.
#'
#' @param pl_model Fitted object from [fit_pl_model()].
#' @param newdata Data frame containing `match_id` and model features.
#' @param return_scores Logical; if `TRUE`, returns `list(probs = P, scores = scores)`.
#'
#' @return Numeric `n x 4` matrix with columns `pl_prob_0..pl_prob_3` (or list
#'   when `return_scores = TRUE`).
#' @export
predict_pl_probabilities <- function(pl_model, newdata, return_scores = FALSE) {
  inc_sp <- isTRUE(pl_model$include_star_prominence)
  X <- build_pl_feature_matrix(
    newdata,
    feature_names = pl_model$feature_names,
    include_star_prominence = inc_sp
  )
  X_s <- scale(X, center = pl_model$mu, scale = pl_model$sd)
  scores <- as.numeric(X_s %*% pl_model$weights)
  P <- pl_prob_matrix(scores, newdata$match_id, beta = pl_model$beta, top_k = pl_model$top_k)
  rs <- rowSums(P)
  if (any(abs(rs - 1) > 1e-6)) {
    P <- normalize_probability_matrix(P, newdata$match_id, max_votes_per_match = 6,
                                      verbose = FALSE)$normalized_probabilities
  }
  colnames(P) <- paste0("pl_prob_", 0:3)
  if (isTRUE(return_scores)) {
    return(list(probs = P, scores = scores))
  }
  P
}

#' Build Feature Matrix for Stage-2 Stacked Within-Match Meta-PL Model
#'
#' Combines out-of-sample base probabilities from XGBoost, GAM, and Within-Match
#' Plackett-Luce (`PL-v2`) with strictly target-free season star-prominence
#' summaries (`std_ev_eb`, `std_ev_sum_log`, and optionally pre-count
#' leave-one-match-out `lomo_ev_pg` / `lomo_ev_sum_log`), `team_won`
#' star-prominence interactions, and (by default) direct strictly causal AFLCA
#' Coaches' Votes features (`coaches_votes`, match share/rank/gap, prior-season
#' umpire-vs-coach halo, STD and pre-count LOMO AFLCA prominence).
#'
#' Zero target leakage: this function NEVER reads `brownlow_votes` or `actual`
#' from `data` - only base model probabilities, `prior_dec_bv_pg` (from seasons
#' strictly `< S`), public AFLCA `coaches_votes` (published Tuesday after each
#' round, 100% public before Brownlow night), and `team_won`.
#'
#' @param data Data frame containing `match_id`, `season`, `player_name`,
#'   `x0..x3` (or `xgboost_prob_0..3`), `g0..g3` (or `gam_prob_0..3`),
#'   `pl2_0..pl2_3` (or `pl_prob_0..3`), `pl2_sc` (or `pl_score`), `team_won`
#'   (or `team_out_scored_opposition`), and optionally `date`, `prior_dec_bv_pg`,
#'   `coaches_votes`, `prior_dec_cv_pg`, `prior_halo_bv_vs_cv`.
#' @param prominence_mode One of `"both"` (pre-count STD + LOMO, default),
#'   `"std"` (strictly prior rounds `< r` only), or `"lomo"` (leave-one-match-out).
#' @param feature_names Optional expected column names (for prediction-time alignment).
#' @param include_aflca Logical; if `TRUE` (default), append strictly causal
#'   direct AFLCA Coaches' Votes match, halo, STD, and pre-count LOMO features.
#'
#' @return Numeric design matrix guaranteed free of `NA`/`NaN`/`Inf`.
#' @export
build_meta_pl_feature_matrix <- function(data,
                                         prominence_mode = c("both", "std", "lomo"),
                                         feature_names = NULL,
                                         include_aflca = TRUE) {
  prominence_mode <- match.arg(prominence_mode)
  df <- as.data.frame(data)
  if (!"match_id" %in% names(df)) {
    stop("build_meta_pl_feature_matrix: data must contain a match_id column.")
  }
  n <- nrow(df)
  if (n == 0L) {
    cols <- if (!is.null(feature_names)) feature_names else character(0)
    return(matrix(numeric(0), nrow = 0L, ncol = length(cols),
                  dimnames = list(NULL, cols)))
  }

  pick_col <- function(cands, default_val = 0) {
    for (cc in cands) {
      if (cc %in% names(df)) {
        v <- suppressWarnings(as.numeric(df[[cc]]))
        v[!is.finite(v)] <- default_val
        return(v)
      }
    }
    rep(default_val, n)
  }

  x0 <- pick_col(c("x0", "xgboost_prob_0"))
  x1 <- pick_col(c("x1", "xgboost_prob_1"))
  x2 <- pick_col(c("x2", "xgboost_prob_2"))
  x3 <- pick_col(c("x3", "xgboost_prob_3"))

  g0 <- pick_col(c("g0", "gam_prob_0"))
  g1 <- pick_col(c("g1", "gam_prob_1"))
  g2 <- pick_col(c("g2", "gam_prob_2"))
  g3 <- pick_col(c("g3", "gam_prob_3"))

  pl0 <- pick_col(c("pl2_0", "pl_prob_0"))
  pl1 <- pick_col(c("pl2_1", "pl_prob_1"))
  pl2 <- pick_col(c("pl2_2", "pl_prob_2"))
  pl3 <- pick_col(c("pl2_3", "pl_prob_3"))
  pl_sc <- if ("pl2_sc" %in% names(df)) {
    pick_col("pl2_sc")
  } else if ("pl_score" %in% names(df)) {
    pick_col("pl_score")
  } else {
    log(pmax(pl3, 1e-6))
  }

  team_won <- if ("team_won" %in% names(df)) {
    pick_col("team_won")
  } else if ("team_out_scored_opposition" %in% names(df)) {
    tw <- df$team_out_scored_opposition
    v <- as.numeric(tw == 1 | tw == TRUE)
    v[!is.finite(v)] <- 0
    v
  } else {
    numeric(n)
  }

  prior_bv <- pick_col(c("prior_dec_bv_pg", "career_avg_brownlow_votes_prior_seasons"))

  ev_x   <- x1 + 2 * x2 + 3 * x3
  ev_g   <- g1 + 2 * g2 + 3 * g3
  ev_pl  <- pl1 + 2 * pl2 + 3 * pl3
  ev_3h  <- 0.45 * ev_x + 0.40 * ev_g + 0.15 * ev_pl

  # Compute strictly target-free STD & LOMO base expected votes (and AFLCA votes)
  # per (season, player_name)
  szn_games_prior <- numeric(n)
  szn_ev_prior    <- numeric(n)
  lomo_ev_sum     <- numeric(n)
  lomo_ev_pg      <- numeric(n)

  use_aflca <- isTRUE(include_aflca)
  cv_num <- if (use_aflca) pick_col("coaches_votes", 0) else numeric(n)
  szn_cv_prior <- numeric(n)
  lomo_cv_sum  <- numeric(n)
  lomo_cv_pg   <- numeric(n)

  if (all(c("season", "player_name") %in% names(df))) {
    ord_key <- if ("date" %in% names(df)) {
      as.numeric(as.Date(df$date))
    } else if ("match_round" %in% names(df)) {
      suppressWarnings(as.numeric(df$match_round))
    } else {
      seq_len(n)
    }
    ord_key[!is.finite(ord_key)] <- seq_len(n)[!is.finite(ord_key)]

    ps_key <- paste(as.character(df$player_name), as.integer(df$season), sep = "\r")
    for (ii in split(seq_len(n), ps_key)) {
      m <- length(ii)
      tot_ev <- sum(ev_3h[ii])
      lomo_ev_sum[ii] <- pmax(0, tot_ev - ev_3h[ii])
      lomo_ev_pg[ii]  <- lomo_ev_sum[ii] / max(1, m - 1)
      if (use_aflca) {
        tot_cv <- sum(cv_num[ii])
        lomo_cv_sum[ii] <- pmax(0, tot_cv - cv_num[ii])
        lomo_cv_pg[ii]  <- lomo_cv_sum[ii] / max(1, m - 1)
      }
      if (m > 1L) {
        ii_ord <- ii[order(ord_key[ii])]
        szn_games_prior[ii_ord] <- seq_len(m) - 1L
        szn_ev_prior[ii_ord]    <- c(0, cumsum(ev_3h[ii_ord[-m]]))
        if (use_aflca) {
          szn_cv_prior[ii_ord] <- c(0, cumsum(cv_num[ii_ord[-m]]))
        }
      }
    }
  }

  std_ev_eb       <- (szn_ev_prior + 5 * prior_bv) / (szn_games_prior + 5)
  std_ev_sum_log  <- log1p(pmax(0, szn_ev_prior))
  lomo_ev_sum_log <- log1p(pmax(0, lomo_ev_sum))

  m_idx <- split(seq_len(n), df$match_id)
  mz_vec <- function(v) {
    out <- numeric(n)
    for (idx in m_idx) {
      x <- v[idx]
      s <- stats::sd(x)
      if (is.finite(s) && s > 1e-6) out[idx] <- (x - mean(x)) / s
    }
    out
  }

  eps <- 1e-6
  cols <- list(
    l_x3     = log(pmax(x3, eps)),
    l_g3     = log(pmax(g3, eps)),
    l_xp     = log(pmax(1 - x0, eps)),
    l_gp     = log(pmax(1 - g0, eps)),
    l_xev    = log(pmax(ev_x, eps)),
    l_gev    = log(pmax(ev_g, eps)),
    l_pl2    = pl_sc,
    ev_x     = ev_x,
    ev_g     = ev_g
  )

  if (prominence_mode %in% c("std", "both")) {
    cols[["std_ev_eb"]]      <- std_ev_eb
    cols[["std_ev_eb_mz"]]   <- mz_vec(std_ev_eb)
    cols[["std_ev_sum_log"]] <- std_ev_sum_log
    cols[["won_x_std_ev"]]   <- team_won * std_ev_eb
  }
  if (prominence_mode %in% c("lomo", "both")) {
    cols[["lomo_ev_pg"]]      <- lomo_ev_pg
    cols[["lomo_ev_pg_mz"]]   <- mz_vec(lomo_ev_pg)
    cols[["lomo_ev_sum_log"]] <- lomo_ev_sum_log
    cols[["won_x_lomo_ev"]]   <- team_won * lomo_ev_pg
  }
  cols[["team_won"]] <- team_won

  if (use_aflca) {
    prior_halo <- pick_col("prior_halo_bv_vs_cv", 0)
    prior_cv   <- pick_col(c("prior_dec_cv_pg", "career_avg_coaches_votes"), 0)

    cv_share       <- numeric(n)
    cv_gap_top     <- numeric(n)
    cv_rank_inv    <- numeric(n)
    cv_minus_ev3h  <- numeric(n)
    for (idx in m_idx) {
      v <- cv_num[idx]
      s <- sum(v)
      if (s > 0) {
        cv_share[idx]      <- v / s
        cv_minus_ev3h[idx] <- 6.0 * (v / s) - ev_3h[idx]
      }
      cv_gap_top[idx]  <- v - max(v)
      cv_rank_inv[idx] <- 1 / rank(-v, ties.method = "average")
    }

    cols[["cv_num"]]         <- cv_num
    cols[["cv_share"]]       <- cv_share
    cols[["cv_sqrt"]]        <- sqrt(pmax(0, cv_num))
    cols[["cv_ge8"]]         <- as.numeric(cv_num >= 8)
    cols[["cv_eq10"]]        <- as.numeric(cv_num >= 10)
    cols[["cv_gap_top"]]     <- cv_gap_top
    cols[["cv_rank_inv"]]    <- cv_rank_inv
    cols[["won_x_cv_share"]] <- team_won * cv_share
    cols[["cv_minus_ev3h"]]  <- cv_minus_ev3h
    cols[["prior_halo_cv"]]  <- prior_halo

    if (prominence_mode %in% c("std", "both")) {
      std_cv_eb <- (szn_cv_prior + 5 * prior_cv) / (szn_games_prior + 5)
      cols[["std_cv_eb"]]      <- std_cv_eb
      cols[["std_cv_eb_mz"]]   <- mz_vec(std_cv_eb)
      cols[["std_cv_sum_log"]] <- log1p(pmax(0, szn_cv_prior))
    }
    if (prominence_mode %in% c("lomo", "both")) {
      cols[["lomo_cv_pg"]]      <- lomo_cv_pg
      cols[["lomo_cv_pg_mz"]]   <- mz_vec(lomo_cv_pg)
      cols[["lomo_cv_sum_log"]] <- log1p(pmax(0, lomo_cv_sum))
      cols[["won_x_lomo_cv"]]   <- team_won * lomo_cv_pg
    }
  }

  if (!is.null(feature_names)) {
    for (fn in feature_names) {
      if (is.null(cols[[fn]])) cols[[fn]] <- numeric(n)
    }
    cols <- cols[feature_names]
  }

  X <- do.call(cbind, cols)
  X[!is.finite(X)] <- 0
  X
}

#' Fit Stage-2 Stacked Within-Match Plackett-Luce Meta-Model
#'
#' Fits an exact sequential 3-2-1 Plackett-Luce conditional logit meta-model on
#' strictly out-of-sample base predictions from XGBoost, GAM, and `PL-v2`
#' augmented with season star-prominence, winning-team interactions, and
#' (by default) direct strictly causal AFLCA Coaches' Votes features.
#' Directly corrects the systematic Top-20 star under-prediction and long-tail
#' probability bleed caused by row-wise independent models + linear averaging.
#'
#' @param oos_train_data Data frame of strictly out-of-sample base predictions
#'   (e.g. walk-forward 2019-2025 folds) containing `match_id`, `target_col`,
#'   and base model probability columns.
#' @param target_col Target column name (default `"actual"`).
#' @param prominence_mode One of `"both"` (pre-count, default), `"std"`
#'   (strictly round-by-round causal), or `"lomo"`.
#' @param lam Ridge regularisation penalty (default `100.0` for `"both"` with
#'   direct AFLCA; `25.0` recommended for `"std"`).
#' @param beta Plackett-Luce temperature (default `1.0`).
#' @param top_k Players ranked in exact placing probability sum (default `12L`).
#' @param half_life Exponential season time-decay half-life (`Inf` = equal weight).
#' @param include_aflca Logical; if `TRUE` (default), include direct strictly
#'   causal AFLCA Coaches' Votes match, halo, STD, and LOMO features.
#'
#' @return A `meta_pl_model` object storing fitted weights, scaling, and metadata.
#' @export
fit_meta_pl_model <- function(oos_train_data,
                              target_col = "actual",
                              prominence_mode = c("both", "std", "lomo"),
                              lam = 100.0,
                              beta = 1.0,
                              top_k = 12L,
                              half_life = Inf,
                              include_aflca = TRUE) {
  prominence_mode <- match.arg(prominence_mode)
  if (!target_col %in% names(oos_train_data)) {
    stop(sprintf("fit_meta_pl_model: target column '%s' not found.", target_col))
  }
  keep <- !is.na(oos_train_data[[target_col]]) & !is.na(oos_train_data$match_id)
  tr <- oos_train_data[keep, , drop = FALSE]

  X <- build_meta_pl_feature_matrix(
    tr,
    prominence_mode = prominence_mode,
    include_aflca = include_aflca
  )
  mu <- colMeans(X)
  sdv <- pmax(apply(X, 2, stats::sd), 1e-6)
  X_s <- scale(X, center = mu, scale = sdv)

  mw <- NULL
  if (is.finite(half_life) && "season" %in% names(tr)) {
    if (half_life <= 0) stop("fit_meta_pl_model: half_life must be positive.")
    max_s <- max(as.numeric(tr$season), na.rm = TRUE)
    mw <- 0.5^((max_s - as.numeric(tr$season)) / half_life)
  }

  w <- fit_pl_ridge(X_s, as.integer(tr[[target_col]]), tr$match_id,
                    lam = lam, match_weights = mw)

  structure(
    list(
      weights         = w,
      feature_names   = colnames(X),
      mu              = mu,
      sd              = sdv,
      prominence_mode = prominence_mode,
      include_aflca   = isTRUE(include_aflca),
      lam             = lam,
      beta            = beta,
      top_k           = top_k,
      half_life       = half_life,
      n_train_rows    = nrow(tr),
      train_seasons   = if ("season" %in% names(tr)) sort(unique(tr$season)) else NULL,
      fitted_at       = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    ),
    class = "meta_pl_model"
  )
}

#' Predict Probabilities with a Fitted Stage-2 Meta-PL Model
#'
#' Scores new player-match rows with a fitted [fit_meta_pl_model()] object and
#' returns a doubly-stochastic `n x 4` probability matrix `[meta_prob_0..meta_prob_3]`
#' conserving exactly 6 expected votes per match, whose `meta_prob_3` column is
#' the exact Plackett-Luce worth (zero marginal distortion in
#' [simulate_counts_vectorised()]).
#'
#' @param meta_model Fitted object from [fit_meta_pl_model()].
#' @param newdata Data frame containing `match_id` and base model probability columns.
#' @param return_scores Logical; if `TRUE`, returns `list(probs = P, scores = scores)`.
#'
#' @return Numeric `n x 4` matrix with columns `meta_prob_0..meta_prob_3` (or
#'   list when `return_scores = TRUE`).
#' @export
predict_meta_pl_probabilities <- function(meta_model, newdata, return_scores = FALSE) {
  X <- build_meta_pl_feature_matrix(
    newdata,
    prominence_mode = meta_model$prominence_mode,
    feature_names = meta_model$feature_names,
    include_aflca = isTRUE(meta_model$include_aflca)
  )
  X_s <- scale(X, center = meta_model$mu, scale = meta_model$sd)
  scores <- as.numeric(X_s %*% meta_model$weights)
  P <- pl_prob_matrix(scores, newdata$match_id, beta = meta_model$beta, top_k = meta_model$top_k)
  rs <- rowSums(P)
  if (any(abs(rs - 1) > 1e-6)) {
    P <- normalize_probability_matrix(P, newdata$match_id, max_votes_per_match = 6,
                                      verbose = FALSE)$normalized_probabilities
  }
  colnames(P) <- paste0("meta_prob_", 0:3)
  if (isTRUE(return_scores)) {
    return(list(probs = P, scores = scores))
  }
  P
}

#' Predict Live Brownlow Probabilities via Hierarchical Meta-PL+AFLCA_BOTH
#'
#' Scores player-match rows through the promoted 2027 hierarchical pipeline:
#' base XGBoost + GAM probabilities, Within-Match Plackett-Luce (`PL-v2`) with
#' strictly causal star-prominence/prior-halo features, and Stage-2 stacked
#' `Meta-PL+AFLCA_BOTH` (`lam = 100`, direct AFLCA Coaches' Votes).
#'
#' Handles incomplete or unpublished weekly AFLCA Coaches' Votes gracefully:
#' matches whose AFLCA votes have not yet been published (all-zero or missing
#' `coaches_votes`) are scored via `meta_pl_fallback_model` if provided, or via
#' `meta_pl_model` with neutralised single-match AFLCA contrast features so
#' row-sum (`= 1`) and match-total (`= 6` expected votes) constraints hold
#' identically without distortion.
#'
#' @param prediction_data Data frame of player-match rows with `match_id`,
#'   `season`, `player_name`, `team`, and match stat features.
#' @param xgboost_probs Numeric `n x 4` matrix of XGBoost `[P(0)..P(3)]`.
#' @param gam_probs Numeric `n x 4` matrix of GAM `[P(0)..P(3)]`.
#' @param pl_model Optional fitted `plackett_luce_model` (`PL-v2`).
#' @param meta_pl_model Optional fitted `meta_pl_model` (`Meta-PL+AFLCA_BOTH`).
#' @param meta_pl_fallback_model Optional fitted no-AFLCA `meta_pl_model` used
#'   for rounds/matches whose AFLCA votes have not yet been published.
#' @param weights_3head Numeric length-3 weights `c(xgb, gam, pl)` for the
#'   3-head structural blend (default `c(0.45, 0.30, 0.25)`).
#' @param weights_2head Numeric length-2 weights `c(xgb, gam)` fallback when
#'   neither `pl_model` nor `meta_pl_model` is provided (default `c(0.50, 0.50)`).
#' @param aflca_votes Optional tibble of weekly AFLCA Coaches' Votes (as from
#'   [load_aflca_votes_cache()]) to enrich missing/unpublished `coaches_votes`.
#' @param prior_history Optional data frame of strictly prior seasons (`< S`)
#'   used solely to compute causal prior-season Brownlow/AFLCA halo features.
#' @param model_version Character version tag stamped on output (default
#'   [BROWNLOW_MODEL_VERSION]).
#' @param verbose Logical; print diagnostic summary.
#'
#' @return Named list containing `ensemble_probs` (primary promoted `n x 4`
#'   matrix conserving 6 votes/match), `pl_probs`, `meta_pl_probs`,
#'   `blend_3head_probs`, `expected_votes`, `model_version`, `head_used`,
#'   `aflca_coverage`, `aflca_available_matches`, and `total_matches`.
#' @export
predict_brownlow_meta_pl_live <- function(prediction_data,
                                          xgboost_probs,
                                          gam_probs,
                                          pl_model = NULL,
                                          meta_pl_model = NULL,
                                          meta_pl_fallback_model = NULL,
                                          weights_3head = c(0.45, 0.30, 0.25),
                                          weights_2head = c(0.50, 0.50),
                                          aflca_votes = NULL,
                                          prior_history = NULL,
                                          model_version = BROWNLOW_MODEL_VERSION,
                                          verbose = FALSE) {
  df <- as.data.frame(prediction_data)
  n <- nrow(df)
  if (n == 0L) {
    empty_m <- matrix(numeric(0), nrow = 0L, ncol = 4L)
    return(list(
      ensemble_probs = empty_m,
      pl_probs = NULL,
      meta_pl_probs = NULL,
      blend_3head_probs = NULL,
      expected_votes = numeric(0),
      model_version = as.character(model_version),
      head_used = "empty",
      aflca_coverage = NA_real_,
      aflca_available_matches = 0L,
      total_matches = 0L
    ))
  }

  if (!"match_id" %in% names(df)) {
    if (all(c("date", "match_round") %in% names(df))) {
      df$match_id <- paste(df$date, df$match_round, sep = "_")
    } else {
      stop("predict_brownlow_meta_pl_live: prediction_data must contain match_id.")
    }
  }

  clean_prob_mat <- function(M) {
    M <- as.matrix(M)
    storage.mode(M) <- "double"
    if (nrow(M) != n || ncol(M) != 4L) {
      stop("predict_brownlow_meta_pl_live: base probability matrices must be nrow(prediction_data) x 4.")
    }
    M[!is.finite(M) | M < 0] <- 0
    rs <- rowSums(M)
    bad <- rs <= 0
    if (any(bad)) {
      M[bad, ] <- rep(c(1, 0, 0, 0), each = sum(bad))
      rs[bad] <- 1
    }
    M / rs
  }

  P_xgb <- clean_prob_mat(xgboost_probs)
  P_gam <- clean_prob_mat(gam_probs)

  # Optional AFLCA enrichment without clobbering already-populated rounds
  if (!is.null(aflca_votes) && nrow(aflca_votes) > 0L &&
      all(c("season", "player_name") %in% names(df)) &&
      any(c("match_round", "round") %in% names(df)) &&
      any(c("team", "player_team") %in% names(df))) {
    had_cv <- "coaches_votes" %in% names(df)
    old_cv <- if (had_cv) suppressWarnings(as.numeric(df$coaches_votes)) else rep(NA_real_, n)
    joined <- join_aflca_votes(df, aflca_votes)
    new_cv <- suppressWarnings(as.numeric(joined$coaches_votes))
    if (had_cv) {
      # Keep existing positive match votes when aflca_votes only covers a subset of rounds
      m_idx_tmp <- split(seq_len(n), df$match_id)
      merged_cv <- ifelse(is.finite(old_cv), old_cv, 0)
      for (ii in m_idx_tmp) {
        if (sum(pmax(0, new_cv[ii]), na.rm = TRUE) > 0) {
          merged_cv[ii] <- new_cv[ii]
        }
      }
      df$coaches_votes <- merged_cv
    } else {
      df$coaches_votes <- ifelse(is.finite(new_cv), new_cv, 0)
    }
  } else if (!"coaches_votes" %in% names(df)) {
    df$coaches_votes <- rep(0, n)
  } else {
    cv_v <- suppressWarnings(as.numeric(df$coaches_votes))
    cv_v[!is.finite(cv_v)] <- 0
    df$coaches_votes <- cv_v
  }

  # Measure per-match AFLCA availability
  m_split <- split(seq_len(n), df$match_id)
  n_matches <- length(m_split)
  match_has_aflca <- vapply(m_split, function(ii) {
    sum(pmax(0, df$coaches_votes[ii]), na.rm = TRUE) > 0
  }, logical(1))
  n_aflca_matches <- sum(match_has_aflca)
  aflca_coverage <- if (n_matches > 0L) n_aflca_matches / n_matches else 0.0
  row_has_aflca <- unname(match_has_aflca[as.character(df$match_id)])

  # Compute strictly causal star-prominence & prior-season halo features
  target_seasons <- if ("season" %in% names(df)) unique(as.integer(df$season)) else integer(0)
  feat_df <- df
  if (!is.null(prior_history) && nrow(prior_history) > 0L && length(target_seasons) > 0L) {
    ph <- as.data.frame(prior_history)
    if ("season" %in% names(ph)) {
      ph <- ph[as.integer(ph$season) < min(target_seasons), , drop = FALSE]
    }
    if (nrow(ph) > 0L) {
      shared_cols <- unique(c(
        "season", "date", "match_round", "match_id", "player_name", "team",
        "coaches_votes", "supercoach_score", "disposals", "clearances", "brownlow_votes"
      ))
      for (cc in setdiff(shared_cols, names(ph))) ph[[cc]] <- NA
      for (cc in setdiff(shared_cols, names(df))) df[[cc]] <- NA
      ph_sub <- ph[, intersect(shared_cols, names(ph)), drop = FALSE]
      df_sub <- df[, intersect(shared_cols, names(df)), drop = FALSE]
      ph_sub$.is_target_row <- FALSE
      df_sub$.is_target_row <- TRUE
      df_sub$.target_row_id <- seq_len(n)
      ph_sub$.target_row_id <- NA_integer_
      comb_sp <- add_pl_star_prominence_features(
        dplyr::bind_rows(ph_sub, df_sub),
        holdout_seasons = target_seasons
      )
      tgt_sp <- comb_sp[comb_sp$.is_target_row, , drop = FALSE]
      tgt_sp <- tgt_sp[order(tgt_sp$.target_row_id), , drop = FALSE]
      sp_cols <- c(
        "prior_dec_bv_pg", "prior_dec_cv_pg", "prior_halo_bv_vs_cv", "prev1_bv_pg",
        "szn_games_prior", "std_cv_eb", "std_cv_sum_log",
        "std_sc_pg", "std_disp_pg", "std_cl_pg",
        "team_star_rank_inv", "match_star_rank_inv"
      )
      for (cc in sp_cols) feat_df[[cc]] <- tgt_sp[[cc]]
    } else {
      feat_df <- add_pl_star_prominence_features(feat_df, holdout_seasons = target_seasons)
    }
  } else {
    feat_df <- add_pl_star_prominence_features(feat_df, holdout_seasons = target_seasons)
  }

  # Stage 1: Within-Match Plackett-Luce (PL-v2)
  P_pl <- NULL
  sc_pl <- NULL
  P_3head <- NULL
  if (!is.null(pl_model)) {
    pl_out <- predict_pl_probabilities(pl_model, feat_df, return_scores = TRUE)
    P_pl <- pl_out$probs
    sc_pl <- pl_out$scores
    w3 <- as.numeric(weights_3head)
    if (length(w3) != 3L || any(!is.finite(w3)) || sum(w3) <= 0) {
      w3 <- c(0.45, 0.30, 0.25)
    }
    w3 <- w3 / sum(w3)
    P_3h_raw <- w3[1] * P_xgb + w3[2] * P_gam + w3[3] * P_pl
    P_3head <- normalize_probability_matrix(
      P_3h_raw, feat_df$match_id, max_votes_per_match = 6, verbose = FALSE
    )$normalized_probabilities
    colnames(P_3head) <- paste0("ensemble_prob_", 0:3)
  }

  # Stage 2: Stacked Within-Match Meta-PL+AFLCA_BOTH (with graceful AFLCA fallback)
  P_meta <- NULL
  head_used <- NULL
  if (!is.null(meta_pl_model) && !is.null(P_pl)) {
    meta_in <- feat_df
    meta_in$xgboost_prob_0 <- P_xgb[, 1]
    meta_in$xgboost_prob_1 <- P_xgb[, 2]
    meta_in$xgboost_prob_2 <- P_xgb[, 3]
    meta_in$xgboost_prob_3 <- P_xgb[, 4]
    meta_in$gam_prob_0     <- P_gam[, 1]
    meta_in$gam_prob_1     <- P_gam[, 2]
    meta_in$gam_prob_2     <- P_gam[, 3]
    meta_in$gam_prob_3     <- P_gam[, 4]
    meta_in$pl_prob_0      <- P_pl[, 1]
    meta_in$pl_prob_1      <- P_pl[, 2]
    meta_in$pl_prob_2      <- P_pl[, 3]
    meta_in$pl_prob_3      <- P_pl[, 4]
    meta_in$pl_score       <- sc_pl

    P_meta <- predict_meta_pl_probabilities(meta_pl_model, meta_in)

    if (n_aflca_matches < n_matches) {
      if (!is.null(meta_pl_fallback_model)) {
        P_fb <- predict_meta_pl_probabilities(meta_pl_fallback_model, meta_in)
        P_meta[!row_has_aflca, ] <- P_fb[!row_has_aflca, , drop = FALSE]
        head_used <- if (n_aflca_matches == 0L) {
          "meta_pl_no_aflca_fallback"
        } else {
          "meta_pl_aflca_both_partial_fallback"
        }
      } else {
        head_used <- if (n_aflca_matches == 0L) {
          "meta_pl_aflca_both_graceful_no_aflca"
        } else {
          "meta_pl_aflca_both_partial_aflca"
        }
      }
    } else {
      head_used <- "meta_pl_aflca_both"
    }

    P_ens <- P_meta
    colnames(P_ens) <- paste0("ensemble_prob_", 0:3)
  } else if (!is.null(P_3head)) {
    P_ens <- P_3head
    head_used <- "3head_pl_v2_fallback"
  } else {
    w2 <- as.numeric(weights_2head)
    if (length(w2) != 2L || any(!is.finite(w2)) || sum(w2) <= 0) {
      w2 <- c(0.50, 0.50)
    }
    w2 <- w2 / sum(w2)
    P_2h_raw <- w2[1] * P_xgb + w2[2] * P_gam
    P_ens <- normalize_probability_matrix(
      P_2h_raw, feat_df$match_id, max_votes_per_match = 6, verbose = FALSE
    )$normalized_probabilities
    colnames(P_ens) <- paste0("ensemble_prob_", 0:3)
    head_used <- "2head_gam_xgb_fallback"
  }

  # Final numerical guard: guarantee exact row-simplex and 6 votes/match
  ev <- as.numeric(P_ens %*% c(0, 1, 2, 3))
  row_err <- max(abs(rowSums(P_ens) - 1))
  match_err <- max(abs(tapply(ev, feat_df$match_id, sum) - 6))
  if (row_err > 1e-6 || match_err > 1e-4) {
    P_ens <- normalize_probability_matrix(
      P_ens, feat_df$match_id, max_votes_per_match = 6, verbose = FALSE
    )$normalized_probabilities
    colnames(P_ens) <- paste0("ensemble_prob_", 0:3)
    ev <- as.numeric(P_ens %*% c(0, 1, 2, 3))
  }

  if (isTRUE(verbose)) {
    cat(sprintf(
      "Meta-PL live head: %s | model_version=%s | AFLCA coverage=%d/%d matches (%.1f%%)\n",
      head_used, model_version, n_aflca_matches, n_matches, 100 * aflca_coverage
    ))
  }

  list(
    ensemble_probs          = P_ens,
    pl_probs                = P_pl,
    meta_pl_probs           = P_meta,
    blend_3head_probs       = P_3head,
    expected_votes          = ev,
    model_version           = as.character(model_version),
    head_used               = head_used,
    aflca_coverage          = aflca_coverage,
    aflca_available_matches = as.integer(n_aflca_matches),
    total_matches           = as.integer(n_matches)
  )
}
