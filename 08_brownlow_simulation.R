# 08 - Brownlow Medal Season Simulation
# Fast vectorised Plackett-Luce Monte Carlo simulation of Brownlow Medal seasons
# using model predictions (37x faster than legacy furrr/simulate_single_season).

# Setup
library(tidyverse)
devtools::load_all()

set.seed(42)
theme_set(theme_minimal())

# Configuration (override via env vars for scripted/CI runs)
target_season <- as.integer(Sys.getenv("BROWNLOW_SEASON", unset = format(Sys.Date(), "%Y")))
n_simulations <- as.integer(Sys.getenv("BROWNLOW_N_SIMS", unset = "5000"))
season_re_sd <- as.numeric(Sys.getenv("BROWNLOW_SEASON_RE_SD",
                                      unset = as.character(BROWNLOW_DEFAULT_SEASON_RE_SD)))
models_to_run <- c("ensemble")  # Options: "xgb", "gam", "ensemble" (promoted Meta-PL+AFLCA_BOTH)
publish_history <- identical(Sys.getenv("BROWNLOW_PUBLISH_HISTORY", unset = "0"), "1")
upload_history <- identical(Sys.getenv("BROWNLOW_UPLOAD_HISTORY", unset = "0"), "1")

# Load and prepare data
sim_data <- load_simulation_data(target_season, verbose = FALSE)

# Validate and normalize probabilities
prepare_model_data <- function(data) {
  if (is.null(data)) return(NULL)

  prob_cols <- grep("_prob_[0-3]$", names(data), value = TRUE)
  if (length(prob_cols) != 4) return(NULL)

  prob_matrix <- as.matrix(data[, prob_cols])
  validation <- validate_probability_constraints(prob_matrix, data$match_id, verbose = FALSE)

  if (!validation$all_constraints_satisfied) {
    norm_result <- normalize_probability_matrix(prob_matrix, data$match_id, verbose = FALSE)
    data[, prob_cols] <- norm_result$normalized_probabilities
  }

  return(data)
}

sim_data <- map(sim_data, prepare_model_data)
available_models <- names(sim_data)[!sapply(sim_data, is.null)]
models_to_run <- intersect(models_to_run, available_models)

# Vectorised Plackett-Luce season counts (~5s for 5,000 counts)
summarise_vectorised_counts <- function(totals, data, model_name,
                                        model_version = BROWNLOW_MODEL_VERSION) {
  n_sims <- ncol(totals)
  max_votes <- apply(totals, 2L, max)
  is_win <- sweep(totals, 2L, max_votes, "==")
  ranks <- apply(-totals, 2L, rank, ties.method = "min")

  keys <- rownames(totals)
  meta <- data |>
    dplyr::mutate(player_key = paste(player_name, team, sep = "_")) |>
    dplyr::distinct(player_key, .keep_all = TRUE) |>
    dplyr::select(player_key, player_name, team)

  tibble::tibble(
    player_key = keys,
    model = model_name,
    model_version = as.character(model_version),
    mean_votes = rowMeans(totals),
    sd_votes = apply(totals, 1L, stats::sd),
    win_probability = rowMeans(is_win),
    top_5_probability = rowMeans(ranks <= 5),
    top_10_probability = rowMeans(ranks <= 10)
  ) |>
    dplyr::left_join(meta, by = "player_key") |>
    dplyr::select(player_name, team, model, model_version, mean_votes, sd_votes,
                  win_probability, top_5_probability, top_10_probability) |>
    dplyr::arrange(dplyr::desc(win_probability), dplyr::desc(mean_votes))
}

t0 <- proc.time()[[3]]
summary_list <- map(set_names(models_to_run), function(m) {
  mv <- attr(sim_data[[m]], "model_version") %||% BROWNLOW_MODEL_VERSION
  prep <- prepare_season_sim(sim_data[[m]], prob_prefix = paste0(m, "_prob_"))
  totals <- simulate_counts_vectorised(
    prep,
    n_sims = n_simulations,
    seed = 42L,
    season_re_sd = season_re_sd
  )
  summarise_vectorised_counts(totals, sim_data[[m]], m, model_version = mv)
})
results_table <- bind_rows(summary_list)
elapsed <- proc.time()[[3]] - t0

dir.create(sprintf("results/%d", target_season), showWarnings = FALSE, recursive = TRUE)
readr::write_csv(results_table, sprintf("results/%d/simulation_summary.csv", target_season))

# Summary
active_mv <- if (nrow(results_table) > 0) results_table$model_version[1] else BROWNLOW_MODEL_VERSION
cat(sprintf("Simulated %d vectorised counts (sigma_u=%.2f, model_version=%s) for %s in %.2fs\n",
            n_simulations, season_re_sd, active_mv, paste(models_to_run, collapse = ", "), elapsed))
if (nrow(results_table) > 0) {
  winner <- results_table[1, ]
  cat(sprintf("Top candidate: %s (%s) - %.1f%% win probability (%.1f exp votes)\n",
              winner$player_name, winner$team, 100 * winner$win_probability, winner$mean_votes))
}

# Dated predictions history (#20): write/upload in tryCatch so history failures never break simulation
if (publish_history && nrow(results_table) > 0) {
  tryCatch({
    hist_df <- format_brownlow_history(
      results_table |> dplyr::filter(model == models_to_run[1]),
      season = target_season,
      model_version = active_mv
    )
    hist_path <- publish_predictions_history(
      hist_df,
      model_version = active_mv,
      upload = upload_history
    )
    cat(sprintf("Published dated predictions history: %s (upload=%s, model_version=%s)\n",
                hist_path, upload_history, active_mv))
  }, error = function(e) {
    warning("Predictions history publish failed: ", conditionMessage(e), call. = FALSE)
  })
}

# Round-by-round expected votes table
round_table <- create_top_players_round_table(sim_data[[models_to_run[1]]], results_table, models_to_run[1])
if (interactive()) {
  View(results_table)
  if (!is.null(round_table)) View(round_table)
}
