test_that("prepare_season_sim and simulate_counts_vectorised conserve 6 votes per match and are reproducible", {
  sim_df <- tibble::tibble(
    match_id = rep(c("m1", "m2", "m3"), each = 6L),
    player_name = rep(paste0("Player", 1:6), times = 3L),
    team = rep(c("A", "A", "A", "B", "B", "B"), times = 3L),
    ensemble_prob_0 = rep(c(0.40, 0.55, 0.70, 0.80, 0.90, 0.95), times = 3L),
    ensemble_prob_1 = rep(c(0.15, 0.15, 0.12, 0.10, 0.05, 0.03), times = 3L),
    ensemble_prob_2 = rep(c(0.20, 0.15, 0.10, 0.06, 0.03, 0.01), times = 3L),
    ensemble_prob_3 = rep(c(0.25, 0.15, 0.08, 0.04, 0.02, 0.01), times = 3L)
  )

  prep <- prepare_season_sim(sim_df, prob_prefix = "ensemble_prob_")
  t1 <- simulate_counts_vectorised(prep, n_sims = 200L, seed = 99L)
  t2 <- simulate_counts_vectorised(prep, n_sims = 200L, seed = 99L)

  expect_identical(t1, t2)
  expect_equal(nrow(t1), 6L)
  expect_equal(ncol(t1), 200L)
  # Every simulated count allocates exactly 3 + 2 + 1 = 6 votes per match = 18 total
  expect_true(all(colSums(t1) == 18L))
  # Player1 has highest P(3) and should have highest mean votes
  expect_equal(rownames(t1)[which.max(rowMeans(t1))], "Player1_A")
})

test_that("hierarchical season_re_sd widens season-total dispersion while conserving 6 votes/match", {
  n_m <- 20L
  sim_df <- tibble::tibble(
    match_id = rep(paste0("m", seq_len(n_m)), each = 6L),
    player_name = rep(paste0("Player", 1:6), times = n_m),
    team = rep(c("A", "A", "A", "B", "B", "B"), times = n_m),
    ensemble_prob_0 = rep(c(0.40, 0.55, 0.70, 0.80, 0.90, 0.95), times = n_m),
    ensemble_prob_1 = rep(c(0.15, 0.15, 0.12, 0.10, 0.05, 0.03), times = n_m),
    ensemble_prob_2 = rep(c(0.20, 0.15, 0.10, 0.06, 0.03, 0.01), times = n_m),
    ensemble_prob_3 = rep(c(0.25, 0.15, 0.08, 0.04, 0.02, 0.01), times = n_m)
  )
  prep <- prepare_season_sim(sim_df, prob_prefix = "ensemble_prob_")

  t_ind <- simulate_counts_vectorised(prep, n_sims = 600L, seed = 42L, season_re_sd = 0)
  t_re1 <- simulate_counts_vectorised(prep, n_sims = 600L, seed = 42L, season_re_sd = 0.41)
  t_re2 <- simulate_counts_vectorised(prep, n_sims = 600L, seed = 42L, season_re_sd = 0.41)

  expect_identical(t_re1, t_re2)
  expect_true(all(colSums(t_re1) == 6L * n_m))
  # Season random effect must strictly widen top-star vote total SD vs independent-match draws
  expect_gt(stats::sd(t_re1["Player1_A", ]), stats::sd(t_ind["Player1_A", ]))
  expect_error(simulate_counts_vectorised(prep, n_sims = 10L, season_re_sd = -0.1), "non-negative")
})

test_that("format_brownlow_history feeds publish_predictions_history cleanly", {
  skip_if_not_installed("arrow")
  d <- tempfile("bh_hist_")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  sim_sum <- tibble::tibble(
    player_name = c("Nick Daicos", "Marcus Bontempelli"),
    team = c("Collingwood", "Western Bulldogs"),
    mean_votes = c(31.2, 28.5),
    win_probability = c(0.42, 0.28),
    top_5_probability = c(0.91, 0.84)
  )
  h <- format_brownlow_history(sim_sum, season = 2027L)
  expect_equal(nrow(h), 4L)
  expect_setequal(unique(h$market), c("Winner", "Top 5"))
  expect_true(all(h$event == "2027 AFL Brownlow Medal"))

  fp <- publish_predictions_history(h, dir = d, upload = FALSE)
  expect_true(file.exists(fp))
  out <- arrow::read_parquet(fp)
  expect_equal(nrow(out), 4L)
})

test_that("prepare_modeling_data excludes holdout seasons completely", {
  feats <- tibble::tibble(
    season = rep(2022:2026, each = 4L),
    match_id = paste0("m", seq_len(20L)),
    player_name = paste0("P", seq_len(20L)),
    brownlow_votes = rep(c(3, 2, 1, 0), times = 5L),
    disposals = seq(15, 34)
  )
  sp <- prepare_modeling_data(feats, test_seasons = c(2024, 2025), holdout_seasons = c(2026))
  expect_false(2026 %in% sp$train$season)
  expect_false(2026 %in% sp$test$season)
  expect_equal(unique(sp$holdout$season), 2026)
})
