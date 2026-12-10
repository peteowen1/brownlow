# 05b - Within-Match Plackett-Luce Conditional Logit Model (PL-v2) ####
# Third structural head for the Brownlow Medal ensemble (GAM + XGB + PL-v2).
# Fits the exact sequential 3-2-1 Plackett-Luce conditional logit model with
# L2 regularisation, exponential season time-decay (half_life = 3 seasons),
# match-relative stats, AFLCA coaches' votes, and strictly causal
# current-season-to-date star prominence + prior-season umpire halo features,
# conserving 6 votes per match by construction.
#
# Run after 02_base_feature_engineering.R (and before 06_ensemble_predictions.R):
#   Rscript "05b_plackett_luce_model.R"

# Setup ####
library(dplyr)
library(readr)

devtools::load_all()
set.seed(42)

dir.create("models", showWarnings = FALSE, recursive = TRUE)
dir.create("results", showWarnings = FALSE, recursive = TRUE)

PL_LAMBDA                  <- 20.0
PL_BETA                    <- 1.0
PL_TOP_K                   <- 12L
PL_HALF_LIFE               <- 3.0
PL_INCLUDE_STAR_PROMINENCE <- TRUE

# Load Processed Data ####
if (!file.exists("data/processed/modeling_data.rds")) {
  stop("Processed data not found. Please run 02_base_feature_engineering.R first.")
}

cat("Loading processed data for Within-Match Plackett-Luce (PL-v2) model...\n")
prepared_data <- readRDS("data/processed/modeling_data.rds")

all_data <- dplyr::bind_rows(
  prepared_data$train,
  prepared_data$test,
  prepared_data$holdout
)

# Attach position flags from raw datathon dataset if not already present
if (!all(c("is_midfielder", "is_back") %in% names(all_data)) &&
    file.exists("data/brownlow_datathon_dataset.csv")) {
  raw_pos <- readr::read_csv(
    "data/brownlow_datathon_dataset.csv",
    col_select = dplyr::any_of(c(
      "season", "match_date", "player_first_name", "player_last_name",
      "player_team", "is_midfielder", "is_back"
    )),
    show_col_types = FALSE
  ) %>%
    dplyr::transmute(
      player_name   = paste(player_first_name, player_last_name),
      team          = sub(" Lions$", "", player_team),
      date          = as.Date(match_date, format = "%d/%m/%Y"),
      is_midfielder = as.numeric(is_midfielder),
      is_back       = as.numeric(is_back)
    ) %>%
    dplyr::distinct(player_name, team, date, .keep_all = TRUE)

  all_data <- all_data %>%
    dplyr::mutate(date = as.Date(date)) %>%
    dplyr::left_join(raw_pos, by = c("player_name", "team", "date")) %>%
    dplyr::mutate(
      is_midfielder = dplyr::coalesce(is_midfielder, 0),
      is_back       = dplyr::coalesce(is_back, 0)
    )
}

# Pre-compute strictly causal star-prominence & prior-halo features across all
# seasons with holdout_seasons masked so holdout brownlow_votes can never leak.
all_data <- add_pl_star_prominence_features(
  all_data,
  holdout_seasons = prepared_data$holdout_seasons
)

# Training set: all non-holdout seasons with valid 3-2-1 vote allocation
# (fit_pl_ridge also automatically excludes any vote-less match such as
# 2025-03-29_Brisbane_Geelong).
train_data <- all_data %>%
  dplyr::filter(!season %in% prepared_data$holdout_seasons)

cat(sprintf(
  "Training Within-Match PL-v2 on %d rows across seasons %s (half_life=%.1f, lam=%.1f, excluding holdout: %s)...\n",
  nrow(train_data),
  paste(range(train_data$season), collapse = "-"),
  PL_HALF_LIFE, PL_LAMBDA,
  paste(prepared_data$holdout_seasons, collapse = ", ")
))

t0 <- Sys.time()
pl_model <- fit_pl_model(
  train_data              = train_data,
  target_col              = prepared_data$target_col,
  lam                     = PL_LAMBDA,
  beta                    = PL_BETA,
  top_k                   = PL_TOP_K,
  half_life               = PL_HALF_LIFE,
  include_star_prominence = PL_INCLUDE_STAR_PROMINENCE
)
cat(sprintf(
  "✓ Plackett-Luce (PL-v2) fitted (%d features, lam=%.1f, half_life=%.1f) in %.1f sec\n",
  length(pl_model$feature_names), PL_LAMBDA, PL_HALF_LIFE,
  as.numeric(Sys.time() - t0, units = "secs")
))

# Top feature weights diagnostic
top_w <- sort(abs(pl_model$weights), decreasing = TRUE)[seq_len(min(12L, length(pl_model$weights)))]
cat("Top 12 standardised PL-v2 weights:\n")
for (nm in names(top_w)) {
  cat(sprintf("  %-40s %+.4f\n", nm, pl_model$weights[[nm]]))
}

saveRDS(pl_model, "models/plackett_luce_production_model.rds")
cat("✓ Saved models/plackett_luce_production_model.rds\n")

# Generate Probabilities Across All Seasons ####
cat("\n=== SAVING PLACKETT-LUCE PROBABILITIES ===\n")
pl_pred <- predict_pl_probabilities(pl_model, all_data, return_scores = TRUE)
P_pl <- pl_pred$probs
sc_pl <- pl_pred$scores

# Verify match-level conservation & row-sum simplex constraints
row_errs <- max(abs(rowSums(P_pl) - 1))
ev_vec   <- as.numeric(P_pl %*% c(0, 1, 2, 3))
match_ev <- tapply(ev_vec, all_data$match_id, sum)
vote_errs <- max(abs(match_ev - 6))
cat(sprintf("Constraint check: max |rowSum - 1| = %.2e | max |matchSum - 6| = %.2e\n",
            row_errs, vote_errs))
stopifnot(row_errs < 1e-5, vote_errs < 1e-4)

pl_prob_df <- all_data %>%
  dplyr::select(player_name, team, date, match_id, season, brownlow_votes) %>%
  dplyr::bind_cols(as.data.frame(P_pl)) %>%
  dplyr::mutate(
    pl_score          = sc_pl,
    pl_expected_votes = pl_prob_0 * 0 + pl_prob_1 * 1 + pl_prob_2 * 2 + pl_prob_3 * 3
  )

attr(pl_prob_df, "pl_spec") <- list(
  n_features              = length(pl_model$feature_names),
  lam                     = pl_model$lam,
  beta                    = pl_model$beta,
  top_k                   = pl_model$top_k,
  half_life               = pl_model$half_life,
  include_star_prominence = pl_model$include_star_prominence
)

saveRDS(pl_prob_df, "results/plackett_luce_probabilities.rds")
readr::write_csv(pl_prob_df, "results/plackett_luce_probabilities.csv")

cat(sprintf("✓ Plackett-Luce probabilities saved: %d rows across %d matches\n",
            nrow(pl_prob_df), length(unique(pl_prob_df$match_id))))
