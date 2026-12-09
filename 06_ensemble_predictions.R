# 06 - Ensemble Predictions for Brownlow Medal Competition ####
# This script combines XGBoost and GAM probability models, optimizes ensemble weights
# based on multinomial log-loss, and generates final predictions for competition submission.

# Setup ####

## Load required libraries ----
library(dplyr)
library(tidyr)
library(ggplot2)
library(readr)
library(lubridate)

## Load custom functions ----
devtools::load_all()

## Set up environment ----
set.seed(42)
theme_set(theme_minimal())

## Create necessary directories ----
dir.create("plots/ensemble", showWarnings = FALSE, recursive = TRUE)

# Load Models and Results ####

model_results <- load_ensemble_models(verbose = TRUE)

# Optimize Ensemble Weights ####

ensemble_weights <- optimize_ensemble_weights(
  model_results = model_results,
  optimization_metric = "log_loss",
  weight_constraints = list(min = 0.1, max = 0.9),
  verbose = TRUE
)

# Generate Ensemble Predictions ####

ensemble_predictions <- generate_ensemble_predictions(
  model_results = model_results,
  ensemble_weights = ensemble_weights,
  verbose = TRUE
)

# Evaluate Ensemble Performance ####

performance_summary <- create_ensemble_performance_summary(
  model_results = model_results,
  ensemble_results = ensemble_predictions,
  actual_values = model_results[[names(model_results)[1]]]$test_data[[model_results[[names(model_results)[1]]]$target_col]],
  save_summary = TRUE
)

# Enhanced Ensemble Normalization ####

cat("\n=== APPLYING ENHANCED ENSEMBLE NORMALIZATION ===\n")

# Load test data with proper match IDs
prepared_data <- readRDS("data/processed/modeling_data.rds")
test_data <- prepared_data$test
match_ids <- test_data$match_id

# Apply enhanced ensemble probability normalization
if (!is.null(ensemble_predictions$test_pred_probs)) {
  cat("Normalizing ensemble probabilities with dual constraints...\n")

  # Use the enhanced normalization for ensemble probabilities
  ensemble_norm_result <- normalize_probability_matrix(
    prob_matrix = ensemble_predictions$test_pred_probs,
    match_ids = match_ids,
    max_votes_per_match = 6,
    verbose = TRUE
  )

  # Update ensemble predictions with normalized results
  constrained_predictions <- ensemble_norm_result$expected_votes
  normalized_probabilities <- ensemble_norm_result$normalized_probabilities

  # Enhanced constraint validation
  if (ensemble_norm_result$diagnostics$constraint_violations$all_constraints_satisfied) {
    cat("✅ All ensemble probability constraints satisfied\n")
  } else {
    cat("⚠️  Ensemble constraint violations detected:\n")
    cat(sprintf("  Row violations: %d\n", ensemble_norm_result$diagnostics$constraint_violations$row_violations_count))
    cat(sprintf("  Vote total violations: %d\n", ensemble_norm_result$diagnostics$constraint_violations$vote_total_violations))
  }

  constrained_ensemble <- list(
    constrained_predictions = constrained_predictions,
    normalized_probabilities = normalized_probabilities,
    normalization_diagnostics = ensemble_norm_result$diagnostics,
    expected_votes_by_player = ensemble_norm_result$expected_votes
  )

} else {
  # Fallback to legacy method if probabilities not available
  cat("No ensemble probabilities found, using legacy constraint method...\n")
  constrained_predictions <- apply_voting_constraints(
    predictions = ensemble_predictions$test_pred,
    match_ids = match_ids,
    method = "proportional",
    max_votes_per_match = 6
  )

  constrained_ensemble <- list(
    constrained_predictions = constrained_predictions
  )
}

# Create Ensemble Probability DataFrame ####

cat("\n=== CREATING ENSEMBLE PROBABILITIES ===\n")

# Load pre-saved XGBoost, GAM, and (optional) Within-Match Plackett-Luce probabilities
xgboost_prob_df <- readRDS("results/xgboost_probabilities.rds")
gam_prob_df <- readRDS("results/gam_probabilities.rds")

cat(sprintf("✓ XGBoost probabilities loaded: %d rows\n", nrow(xgboost_prob_df)))
cat(sprintf("✓ GAM probabilities loaded: %d rows\n", nrow(gam_prob_df)))

# Three-head structural ensemble toggle (GAM + XGB + Within-Match Plackett-Luce).
# Validated strictly OOS on 2026 (analysis/eval_3head_ensemble_2026_sportsbet_oos.R):
#   - 2026 Match RMSE: 0.29140 -> 0.29011 (-0.00129, 2.3x the 0.00055 bar)
#   - 2026 Sportsbet LL improved across all 6/6 market families (dLL = -0.00552)
# Weights are derived strictly pre-2026 on 2019-2025 walk-forward OOS folds and
# stored in models/ensemble_weight_3head_walkforward.rds with provenance checks.
USE_PL_THIRD_HEAD <- TRUE
PL_PROB_FILE <- "results/plackett_luce_probabilities.rds"
WALKFORWARD_3HEAD_WEIGHT_FILE <- "models/ensemble_weight_3head_walkforward.rds"

has_pl_head <- isTRUE(USE_PL_THIRD_HEAD) && file.exists(PL_PROB_FILE) && file.exists(WALKFORWARD_3HEAD_WEIGHT_FILE)
if (isTRUE(USE_PL_THIRD_HEAD) && !has_pl_head) {
  cat("ℹ️  3-head PL artifacts not both present (run 05b_plackett_luce_model.R and\n")
  cat("    analysis/eval_3head_ensemble_2026_sportsbet_oos.R); falling back to 2-head blend.\n")
}

# Combine using ensemble weights
#
# optimize_ensemble_weights() above fits the blend on the models' stored
# 2023-24 probabilities -- but stage 05 produces those from a model trained on
# 2015-2024, so it is selecting on rows the booster memorised. XGBoost scores
# 0.3357 there against 0.3577 out of sample while the GAM barely moves, so the
# search runs monotonically to the 0.9 cap and only the cap stops it going to
# 1.0. See POSTMORTEM-2025.md Sec 5j.
#
# WALKFORWARD_XGB_WEIGHT is chosen instead on genuinely out-of-sample
# predictions (2023 scored by models trained on < 2023, 2024 on < 2024) by
# analysis/ensemble_weight_walkforward.R (2-head) or
# analysis/eval_3head_ensemble_2026_sportsbet_oos.R (3-head).
#
# The weight is a DERIVED ARTIFACT, not a constant in this file. It carries the
# provenance of the hyperparameters, round count, and prediction procedure it
# was selected against, so a stale weight announces itself instead of sitting
# here looking authoritative.
#
# Set USE_WALKFORWARD_WEIGHT <- FALSE to fall back to the in-sample search.
USE_WALKFORWARD_WEIGHT <- TRUE
WALKFORWARD_WEIGHT_FILE <- "models/ensemble_weight_walkforward.rds"

ensemble_weights_values <- ensemble_weights$weights
pl_weight <- 0.0
pl_prob_df <- NULL

if (USE_WALKFORWARD_WEIGHT && has_pl_head) {
  pl_prob_df <- readRDS(PL_PROB_FILE)
  cat(sprintf("✓ Plackett-Luce probabilities loaded: %d rows\n", nrow(pl_prob_df)))

  wf3 <- readRDS(WALKFORWARD_3HEAD_WEIGHT_FILE)
  xgb_weight <- wf3$xgb_weight
  gam_weight <- wf3$gam_weight
  pl_weight  <- wf3$pl_weight

  tuning_now <- readRDS("models/xgboost_tuning_results.rds")
  drift <- character(0)
  if (!isTRUE(all.equal(wf3$tuning_nrounds, tuning_now$best_iteration))) {
    drift <- c(drift, sprintf("nrounds %s -> %s", wf3$tuning_nrounds, tuning_now$best_iteration))
  }
  for (p in names(wf3$tuning_params)) {
    if (!isTRUE(all.equal(wf3$tuning_params[[p]], tuning_now$best_params[[p]]))) {
      drift <- c(drift, sprintf("%s %s -> %s", p, wf3$tuning_params[[p]], tuning_now$best_params[[p]]))
    }
  }
  now_provenance  <- attr(xgboost_prob_df, "seed_provenance")
  then_provenance <- wf3$production_seed_provenance
  fmt <- function(p) if (is.null(p)) "unknown/unstamped" else sprintf("%d seed(s) %s",
                                                                      p$n_seeds, paste(p$seeds, collapse = ","))
  if (!identical(fmt(then_provenance), fmt(now_provenance))) {
    drift <- c(drift, sprintf("prediction procedure %s -> %s", fmt(then_provenance), fmt(now_provenance)))
  }
  now_pl_spec <- attr(pl_prob_df, "pl_spec")
  if (!is.null(wf3$pl_spec) && !is.null(now_pl_spec)) {
    for (k in intersect(names(wf3$pl_spec), names(now_pl_spec))) {
      if (!isTRUE(all.equal(wf3$pl_spec[[k]], now_pl_spec[[k]]))) {
        drift <- c(drift, sprintf("PL %s %s -> %s", k, wf3$pl_spec[[k]], now_pl_spec[[k]]))
      }
    }
  }
  if (length(drift) > 0) {
    stop(sprintf(paste0("3-head ensemble weight is STALE. Derived %s against a model that has since ",
                        "changed: %s. Rerun analysis/eval_3head_ensemble_2026_sportsbet_oos.R."),
                 wf3$derived_at, paste(drift, collapse = "; ")))
  }
  stopifnot(abs((xgb_weight + gam_weight + pl_weight) - 1) < 1e-6)
  cat(sprintf(
    "Ensemble weights (3-head walk-forward %s, %s): XGBoost=%.3f, GAM=%.3f, PL=%.3f\n",
    wf3$derived_at, wf3$selection_metric, xgb_weight, gam_weight, pl_weight
  ))
} else if (USE_WALKFORWARD_WEIGHT) {
  if (!file.exists(WALKFORWARD_WEIGHT_FILE)) {
    stop(sprintf(paste0("%s not found. Run analysis/ensemble_weight_walkforward.R first, ",
                        "or set USE_WALKFORWARD_WEIGHT <- FALSE to accept the in-sample ",
                        "weight (contaminated -- POSTMORTEM Sec 5j)."), WALKFORWARD_WEIGHT_FILE))
  }
  wf <- readRDS(WALKFORWARD_WEIGHT_FILE)
  xgb_weight <- wf$xgb_weight
  gam_weight <- wf$gam_weight

  tuning_now <- readRDS("models/xgboost_tuning_results.rds")
  drift <- character(0)
  if (!isTRUE(all.equal(wf$tuning_nrounds, tuning_now$best_iteration))) {
    drift <- c(drift, sprintf("nrounds %s -> %s", wf$tuning_nrounds, tuning_now$best_iteration))
  }
  for (p in names(wf$tuning_params)) {
    if (!isTRUE(all.equal(wf$tuning_params[[p]], tuning_now$best_params[[p]]))) {
      drift <- c(drift, sprintf("%s %s -> %s", p, wf$tuning_params[[p]], tuning_now$best_params[[p]]))
    }
  }

  now_provenance <- attr(xgboost_prob_df, "seed_provenance")
  then_provenance <- wf$production_seed_provenance
  fmt <- function(p) if (is.null(p)) "unknown/unstamped" else sprintf("%d seed(s) %s",
                                                                      p$n_seeds, paste(p$seeds, collapse = ","))
  if (!identical(fmt(then_provenance), fmt(now_provenance))) {
    drift <- c(drift, sprintf("prediction procedure %s -> %s", fmt(then_provenance), fmt(now_provenance)))
  }

  if (length(drift) > 0) {
    stop(sprintf(paste0("Ensemble weight is STALE. Derived %s against a model that has since ",
                        "changed: %s. Rerun analysis/ensemble_weight_walkforward.R, or set ",
                        "USE_WALKFORWARD_WEIGHT <- FALSE to knowingly accept the contaminated ",
                        "in-sample weight (POSTMORTEM Sec 5j)."),
                 wf$derived_at, paste(drift, collapse = "; ")))
  }

  cat(sprintf("Ensemble weights (walk-forward %s, Sec 5j): XGBoost=%.3f, GAM=%.3f  [in-sample search wanted %.3f]\n",
              wf$derived_at, xgb_weight, gam_weight, ensemble_weights_values[1]))
} else {
  xgb_weight <- ensemble_weights_values[1]
  gam_weight <- ensemble_weights_values[2]
  cat(sprintf("Ensemble weights (in-sample search, LEAKY -- see Sec 5j): XGBoost=%.3f, GAM=%.3f\n",
              xgb_weight, gam_weight))
}

# Create ensemble probabilities by weighted combination.
#
# JOIN, do not bind by position. These frames are built by separate scripts
# (03, 05, 05b) from separately prepared data; that they happen to share a row
# order today is luck, not a guarantee.
combined <- xgboost_prob_df %>%
  select(player_name, team, date, match_id, season, brownlow_votes,
         dplyr::starts_with("xgboost_prob_")) %>%
  inner_join(
    gam_prob_df %>% select(player_name, team, date, match_id,
                           dplyr::starts_with("gam_prob_")),
    by = c("player_name", "team", "date", "match_id")
  )

if (pl_weight > 0 && !is.null(pl_prob_df)) {
  combined <- combined %>%
    inner_join(
      pl_prob_df %>% select(player_name, team, date, match_id,
                            dplyr::starts_with("pl_prob_")),
      by = c("player_name", "team", "date", "match_id")
    )
}

if (nrow(combined) != nrow(xgboost_prob_df)) {
  stop(sprintf(paste0("Ensemble join changed the row count: %d -> %d. ",
                      "Either the model outputs disagree on their rows, or ",
                      "(player, team, date, match_id) is not unique."),
               nrow(xgboost_prob_df), nrow(combined)))
}

if (pl_weight > 0 && !is.null(pl_prob_df)) {
  P_blend <- cbind(
    xgb_weight * combined$xgboost_prob_0 + gam_weight * combined$gam_prob_0 + pl_weight * combined$pl_prob_0,
    xgb_weight * combined$xgboost_prob_1 + gam_weight * combined$gam_prob_1 + pl_weight * combined$pl_prob_1,
    xgb_weight * combined$xgboost_prob_2 + gam_weight * combined$gam_prob_2 + pl_weight * combined$pl_prob_2,
    xgb_weight * combined$xgboost_prob_3 + gam_weight * combined$gam_prob_3 + pl_weight * combined$pl_prob_3
  )
  if (max(abs(rowSums(P_blend) - 1)) > 1e-6) {
    P_blend <- normalize_probability_matrix(P_blend, combined$match_id,
                                            max_votes_per_match = 6, verbose = FALSE)$normalized_probabilities
  }
  ensemble_prob_df <- combined %>%
    mutate(
      ensemble_prob_0 = P_blend[, 1],
      ensemble_prob_1 = P_blend[, 2],
      ensemble_prob_2 = P_blend[, 3],
      ensemble_prob_3 = P_blend[, 4],
      ensemble_expected_votes = ensemble_prob_0 * 0 + ensemble_prob_1 * 1 + ensemble_prob_2 * 2 + ensemble_prob_3 * 3
    )
} else {
  ensemble_prob_df <- combined %>%
    mutate(
      ensemble_prob_0 = xgb_weight * xgboost_prob_0 + gam_weight * gam_prob_0,
      ensemble_prob_1 = xgb_weight * xgboost_prob_1 + gam_weight * gam_prob_1,
      ensemble_prob_2 = xgb_weight * xgboost_prob_2 + gam_weight * gam_prob_2,
      ensemble_prob_3 = xgb_weight * xgboost_prob_3 + gam_weight * gam_prob_3,
      ensemble_expected_votes = ensemble_prob_0 * 0 + ensemble_prob_1 * 1 + ensemble_prob_2 * 2 + ensemble_prob_3 * 3
    )
}

# Save ensemble probabilities
saveRDS(ensemble_prob_df, "results/ensemble_probabilities.rds")
write_csv(ensemble_prob_df, "results/ensemble_probabilities.csv")

cat(sprintf("✓ Ensemble probabilities saved: %d rows\n", nrow(ensemble_prob_df)))
if (pl_weight > 0) {
  cat("Columns: player_name, team, date, match_id, season, brownlow_votes, xgboost/gam/pl_prob_0-3, ensemble_prob_0-3, ensemble_expected_votes\n")
} else {
  cat("Columns: player_name, team, date, match_id, season, brownlow_votes, ensemble_prob_0-3, ensemble_expected_votes\n")
}

# Save Ensemble Results ####

# Persist the weights ACTUALLY USED above, not the ones the contaminated search
# returned. Without this the corrected blend reaches the submission (09 reads
# results/ensemble_probabilities.rds) while results/ensemble_results.rds keeps
# the in-sample weight -- and 07_season_predictions.R reads THAT via
# load_trained_models() (R/script_utils.R:205) to rebuild its own ensemble for
# the season predictions and the 08 winner simulation.
ensemble_weights_used <- ensemble_weights
if (pl_weight > 0) {
  ensemble_weights_used$weights <- stats::setNames(
    c(xgb_weight, gam_weight),
    names(ensemble_weights$weights)
  )
  ensemble_weights_used$weights_3head <- c(XGBoost = xgb_weight, GAM = gam_weight, PlackettLuce = pl_weight)
  ensemble_weights_used$weight_source <- "3-head walk-forward 2019-2025 mlogloss (GAM+XGB+PL)"
} else {
  ensemble_weights_used$weights <- stats::setNames(c(xgb_weight, gam_weight),
                                                   names(ensemble_weights$weights))
  ensemble_weights_used$weight_source <- if (USE_WALKFORWARD_WEIGHT) {
    "walk-forward (POSTMORTEM Sec 5j)"
  } else {
    "in-sample search (CONTAMINATED - Sec 5j)"
  }
}

ensemble_results_final <- save_ensemble_results(
  ensemble_weights = ensemble_weights_used,
  ensemble_predictions = ensemble_predictions,
  constrained_ensemble = constrained_ensemble,
  performance_summary = performance_summary,
  model_results = model_results,
  verbose = TRUE
)