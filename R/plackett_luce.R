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

#' Plackett-Luce Placing Probabilities Within One Match
#'
#' Exact by default (`top_k = Inf`, all players ranked). Setting `top_k` to a
#' finite value truncates the field to the k highest-worth players, which is
#' faster but loses tail mass that must then be renormalised away. Cost is
#' O(k^2 * n) with k = min(top_k, n); a full 2,154-match season takes a few
#' seconds exactly, so truncation is rarely worth the approximation.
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

#' Build Within-Match Plackett-Luce Feature Matrix
#'
#' Constructs a strictly leak-free design matrix of match-relative z-scores,
#' leader gaps, inverse within-match ranks, nonlinear AFLCA coaches' votes
#' transforms, and prior-season career vote summaries for the Within-Match
#' Plackett-Luce conditional logit model.
#'
#' @param data Data frame containing `match_id` and match/prior stat columns
#'   (as produced by `02_base_feature_engineering.R`).
#' @param feature_names Optional character vector of expected output column
#'   names (used at prediction time to enforce identical column order).
#'
#' @return Numeric matrix with `nrow(data)` rows and named feature columns,
#'   guaranteed free of `NA`/`NaN`/`Inf`.
#' @export
build_pl_feature_matrix <- function(data, feature_names = NULL) {
  if (!"match_id" %in% names(data)) {
    stop("build_pl_feature_matrix: data must contain a match_id column.")
  }
  n <- nrow(data)
  if (n == 0L) {
    cols <- if (!is.null(feature_names)) feature_names else character(0)
    return(matrix(numeric(0), nrow = 0L, ncol = length(cols),
                  dimnames = list(NULL, cols)))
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
#' Minimises the exact sequential 3-2-1 Plackett-Luce negative log-likelihood
#' across all valid matches (automatically excluding matches without a unique
#' 3-, 2-, and 1-vote winner, such as vote-less matches), plus a ridge penalty.
#'
#' @param X Standardised numeric design matrix (`n x p`).
#' @param votes Integer/numeric vector of actual Brownlow votes (`0..3`).
#' @param match_ids Match identifier per row.
#' @param lam Non-negative L2 ridge penalty (default `10.0`).
#' @param maxit Maximum BFGS iterations (default `80L`).
#'
#' @return Numeric weight vector of length `ncol(X)`.
#' @export
fit_pl_ridge <- function(X, votes, match_ids, lam = 10.0, maxit = 80L) {
  m_idx <- split(seq_len(nrow(X)), match_ids)
  m_info <- lapply(m_idx, function(idx) {
    v <- votes[idx]
    i3 <- which(v == 3L)
    i2 <- which(v == 2L)
    i1 <- which(v == 1L)
    if (length(i3) != 1L || length(i2) != 1L || length(i1) != 1L) return(NULL)
    list(idx = idx, i3 = i3, i2 = i2, i1 = i1)
  })
  m_info <- Filter(Negate(is.null), m_info)
  n_m <- length(m_info)
  if (n_m == 0L) {
    stop("fit_pl_ridge: no valid matches with unique 3-2-1 vote winners found.")
  }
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

      S1 <- sum(ex)
      p1 <- ex / S1
      loss <- loss - log(pmax(1e-12, p1[mi$i3]))
      g1 <- p1
      g1[mi$i3] <- g1[mi$i3] - 1.0

      ex2 <- ex
      ex2[mi$i3] <- 0.0
      S2 <- sum(ex2)
      p2 <- ex2 / S2
      loss <- loss - log(pmax(1e-12, p2[mi$i2]))
      g2 <- p2
      g2[mi$i2] <- g2[mi$i2] - 1.0

      ex3 <- ex2
      ex3[mi$i2] <- 0.0
      S3 <- sum(ex3)
      p3 <- ex3 / S3
      loss <- loss - log(pmax(1e-12, p3[mi$i1]))
      g3 <- p3
      g3[mi$i1] <- g3[mi$i1] - 1.0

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
    control = list(maxit = as.integer(maxit), reltol = 1e-6)
  )
  stats::setNames(opt$par, colnames(X))
}

#' Fit a Production Within-Match Plackett-Luce Model
#'
#' Builds the match-relative design matrix, standardises features on the
#' training set, and fits the sequential 3-2-1 Plackett-Luce conditional logit
#' ridge model.
#'
#' @param train_data Training data frame with `match_id` and `target_col`.
#' @param target_col Target column name (default `"brownlow_votes"`).
#' @param lam Ridge penalty (default `10.0`).
#' @param beta Plackett-Luce temperature applied at prediction time (default `1.0`).
#' @param top_k Players ranked in exact placing probability sum (default `12L`).
#'
#' @return A `plackett_luce_model` list storing weights, feature scaling, and
#'   hyperparameters.
#' @export
fit_pl_model <- function(train_data, target_col = "brownlow_votes",
                         lam = 10.0, beta = 1.0, top_k = 12L) {
  if (!target_col %in% names(train_data)) {
    stop(sprintf("fit_pl_model: target column '%s' not found.", target_col))
  }
  keep <- !is.na(train_data[[target_col]]) & !is.na(train_data$match_id)
  tr <- train_data[keep, , drop = FALSE]
  X <- build_pl_feature_matrix(tr)
  mu <- colMeans(X)
  sdv <- pmax(apply(X, 2, stats::sd), 1e-6)
  X_s <- scale(X, center = mu, scale = sdv)
  w <- fit_pl_ridge(X_s, as.integer(tr[[target_col]]), tr$match_id, lam = lam)

  structure(
    list(
      weights       = w,
      feature_names = colnames(X),
      mu            = mu,
      sd            = sdv,
      lam           = lam,
      beta          = beta,
      top_k         = top_k,
      n_train_rows  = nrow(tr),
      train_seasons = if ("season" %in% names(tr)) sort(unique(tr$season)) else NULL,
      fitted_at     = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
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
#'
#' @return Numeric `n x 4` matrix with columns `pl_prob_0..pl_prob_3`.
#' @export
predict_pl_probabilities <- function(pl_model, newdata) {
  X <- build_pl_feature_matrix(newdata, feature_names = pl_model$feature_names)
  X_s <- scale(X, center = pl_model$mu, scale = pl_model$sd)
  scores <- as.numeric(X_s %*% pl_model$weights)
  P <- pl_prob_matrix(scores, newdata$match_id, beta = pl_model$beta, top_k = pl_model$top_k)
  rs <- rowSums(P)
  if (any(abs(rs - 1) > 1e-6)) {
    P <- normalize_probability_matrix(P, newdata$match_id, max_votes_per_match = 6,
                                      verbose = FALSE)$normalized_probabilities
  }
  colnames(P) <- paste0("pl_prob_", 0:3)
  P
}
