test_that("map_aflca_club maps all 18 AFLCA club codes to canonical brownlow team names", {
  codes <- c("ADEL", "BL", "CARL", "COLL", "ESS", "FRE", "GEEL", "GCFC", "GWS",
             "HAW", "MELB", "NMFC", "PORT", "RICH", "STK", "SYD", "WCE", "WB")
  mapped <- map_aflca_club(codes)
  expect_equal(length(unique(mapped)), 18L)
  expect_true("Brisbane" %in% mapped)
  expect_true("Greater Western Sydney" %in% mapped)
  expect_true("North Melbourne" %in% mapped)
  expect_true("Western Bulldogs" %in% mapped)
})

test_that("parse_aflca_round_html parses HTML tables and compact vote lines cleanly", {
  fixture_html <- '
    <div class="votes-round">
      <table>
        <tr><td>10</td><td>Nick Daicos (COLL)</td></tr>
        <tr><td>8</td><td>Marcus Bontempelli (WB)</td></tr>
        <tr><td>5</td><td>Lachie Neale (BL)</td></tr>
        <tr><td>1</td><td>Ollie O&#39;Connor (GEEL)</td></tr>
      </table>
      <p>6 Errol Gulden (SYD)</p>
    </div>
  '
  res <- parse_aflca_round_html(fixture_html, season = 2027L, match_round = 1L)
  expect_equal(nrow(res), 5L)
  expect_true(all(res$season == 2027L))
  expect_true(all(res$match_round == 1L))
  expect_true(all(res$coaches_votes >= 1L & res$coaches_votes <= 10L))
  expect_equal(res$coaches_votes[res$player_name == "Nick Daicos"], 10L)
  expect_equal(res$team[res$player_name == "Marcus Bontempelli"], "Western Bulldogs")
  expect_equal(res$team[res$player_name == "Lachie Neale"], "Brisbane")
  expect_equal(res$coaches_votes[res$player_name == "Ollie O'Connor"], 1L)
})

test_that("join_aflca_votes matches normalized names and zero-fills non-polled players", {
  stats <- tibble::tibble(
    season = c(2027L, 2027L, 2027L),
    match_round = c(1L, 1L, 1L),
    player_name = c("Nick Daicos", "Ollie OConnor", "Depth Player"),
    team = c("Collingwood Magpies", "Geelong Cats", "Collingwood")
  )
  votes <- tibble::tibble(
    season = c(2027L, 2027L),
    match_round = c(1L, 1L),
    player_name = c("Nick Daicos", "Ollie O'Connor"),
    team = c("COLL", "GEEL"),
    coaches_votes = c(10L, 4L)
  )
  out <- join_aflca_votes(stats, votes)
  expect_equal(out$coaches_votes, c(10L, 4L, 0L))
  expect_false(anyNA(out$coaches_votes))
  expect_true(is.integer(out$coaches_votes))
})

test_that("load_aflca_votes_cache fetches missing rounds once and reuses local cache", {
  tmp_dir <- tempfile("aflca_cache_")
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  calls <- integer()
  fake_fetch <- function(season, rd) {
    calls <<- c(calls, rd)
    tibble::tibble(
      season = as.integer(season),
      match_round = as.integer(rd),
      player_name = sprintf("Player R%d", rd),
      team = "Collingwood",
      coaches_votes = 10L
    )
  }

  r1 <- load_aflca_votes_cache(2027L, rounds = 1:2, cache_dir = tmp_dir, fetcher = fake_fetch)
  expect_equal(calls, c(1L, 2L))
  expect_equal(nrow(r1), 2L)

  # Second call should reuse cache for rounds 1-2 and only fetch round 3
  r2 <- load_aflca_votes_cache(2027L, rounds = 1:3, cache_dir = tmp_dir, fetcher = fake_fetch)
  expect_equal(calls, c(1L, 2L, 3L))
  expect_equal(nrow(r2), 3L)
})
