# Weekly AFLCA Coaches' Association Votes Scraper, Cache & Join Helper
#
# Provides a clean, zero-NA `coaches_votes` (integer 0..10) feed matching the
# exact schema expected by `brownlow_datathon_dataset.csv`, `03_gam_model.R`,
# and `R/historical_features.R` ahead of the 2027 AFL season.

#' Normalize a Player Name for AFLCA Matching
#'
#' Strips punctuation, collapses whitespace, and lowercases names so minor
#' formatting differences (e.g. apostrophes, hyphens, trailing spaces) match
#' cleanly between AFLCA vote tables and datathon player stats.
#'
#' @param x Character vector of player names.
#' @return Character vector of normalized lowercase names.
#' @export
normalize_aflca_player_name <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("['`\u2019]", "", x)
  x <- gsub("[\\.-]", " ", x)
  x <- gsub("[^a-z0-9 ]+", " ", x)
  trimws(gsub("\\s+", " ", x))
}

#' Map AFLCA Club Abbreviations to Canonical Brownlow Team Names
#'
#' Converts common AFLCA / AFL club codes (e.g. `"COLL"`, `"WB"`, `"NMFC"`,
#' `"BL"`) to canonical `brownlow` team names via [standardize_team_name()].
#'
#' @param club Character vector of club names or abbreviations.
#' @return Character vector of standardized team names.
#' @export
map_aflca_club <- function(club) {
  code <- toupper(trimws(as.character(club)))
  mapped <- dplyr::case_when(
    code %in% c("ADEL", "ADE", "ADELAIDE") ~ "Adelaide",
    code %in% c("BL", "BRI", "BRIS", "BRISBANE", "BRISBANE LIONS") ~ "Brisbane",
    code %in% c("CARL", "CAR", "CARLTON") ~ "Carlton",
    code %in% c("COLL", "COL", "COLLINGWOOD") ~ "Collingwood",
    code %in% c("ESS", "ESSENDON") ~ "Essendon",
    code %in% c("FRE", "FREM", "FREMANTLE") ~ "Fremantle",
    code %in% c("GEEL", "GEE", "GEELONG") ~ "Geelong",
    code %in% c("GC", "GCFC", "GCS", "GOLD COAST") ~ "Gold Coast",
    code %in% c("GWS", "GWSG", "GIANTS") ~ "Greater Western Sydney",
    code %in% c("HAW", "HAWTHORN") ~ "Hawthorn",
    code %in% c("MELB", "MEL", "MELBOURNE") ~ "Melbourne",
    code %in% c("NM", "NMFC", "NTH", "NORTH", "NORTH MELBOURNE") ~ "North Melbourne",
    code %in% c("PA", "PORT", "PAFC", "PORT ADELAIDE") ~ "Port Adelaide",
    code %in% c("RICH", "RIC", "RICHMOND") ~ "Richmond",
    code %in% c("STK", "ST K", "ST KILDA") ~ "St Kilda",
    code %in% c("SYD", "SYDNEY") ~ "Sydney",
    code %in% c("WC", "WCE", "WEST COAST") ~ "West Coast",
    code %in% c("WB", "WBD", "DOGS", "WESTERN BULLDOGS") ~ "Western Bulldogs",
    TRUE ~ as.character(club)
  )
  standardize_team_name(mapped)
}

#' Parse AFLCA Round Votes HTML
#'
#' Extracts `(season, match_round, player_name, team, coaches_votes)` from an
#' AFLCA round votes page. Supports both compact text entries
#' (`"10 Nick Daicos (COLL)"`) and HTML table rows (`<td>10</td><td>Nick Daicos (COLL)</td>`).
#'
#' @param html Character vector of HTML lines or single HTML string.
#' @param season Integer AFL season year (e.g. `2027L`).
#' @param match_round Integer round number (`0L` for Opening Round, `1L..24L`).
#' @return A tibble with columns `season`, `match_round`, `player_name`,
#'   `team`, and `coaches_votes` (integer `1..10`).
#' @export
parse_aflca_round_html <- function(html, season, match_round) {
  season_i <- as.integer(season)
  round_i <- as.integer(match_round)
  empty_tbl <- tibble::tibble(
    season = integer(),
    match_round = integer(),
    player_name = character(),
    team = character(),
    coaches_votes = integer()
  )
  if (length(html) == 0L || all(is.na(html))) {
    return(empty_tbl)
  }
  doc <- paste(html, collapse = "\n")

  # Normalize table rows into line-oriented tokens before stripping tags
  doc_norm <- gsub("</tr>|</p>|</li>|<br\\s*/?>|</div>", "\n", doc, ignore.case = TRUE)
  doc_norm <- gsub("</td>|</th>", " ", doc_norm, ignore.case = TRUE)
  doc_norm <- gsub("<[^>]+>", " ", doc_norm)
  doc_norm <- gsub("&nbsp;", " ", doc_norm, fixed = TRUE)
  doc_norm <- gsub("&amp;", "&", doc_norm, fixed = TRUE)
  doc_norm <- gsub("&#39;|&apos;", "'", doc_norm)

  lines <- trimws(strsplit(doc_norm, "\n", fixed = TRUE)[[1L]])
  lines <- gsub("\\s+", " ", lines)
  lines <- lines[nzchar(lines)]

  # Match patterns like: "10 Nick Daicos (COLL)" or "8 Lachie Neale (BL)"
  pat <- "^(10|[1-9])\\s+([A-Za-z][A-Za-z'\\-\\. ]+?)\\s*\\(([A-Za-z ]{2,20})\\)$"
  matched <- lines[grepl(pat, lines, perl = TRUE)]
  if (length(matched) == 0L) {
    return(empty_tbl)
  }

  votes_v <- as.integer(sub(pat, "\\1", matched, perl = TRUE))
  names_v <- trimws(sub(pat, "\\2", matched, perl = TRUE))
  clubs_v <- map_aflca_club(sub(pat, "\\3", matched, perl = TRUE))

  out <- tibble::tibble(
    season = rep(season_i, length(matched)),
    match_round = rep(round_i, length(matched)),
    player_name = names_v,
    team = clubs_v,
    coaches_votes = votes_v
  ) |>
    dplyr::filter(
      !is.na(coaches_votes),
      coaches_votes >= 1L,
      coaches_votes <= 10L,
      nzchar(player_name)
    ) |>
    dplyr::group_by(season, match_round, player_name, team) |>
    dplyr::summarise(coaches_votes = max(coaches_votes), .groups = "drop")

  out
}

#' Fetch AFLCA Coaches' Votes for One Season Round
#'
#' Downloads the public AFLCA round votes HTML page and parses it with
#' [parse_aflca_round_html()].
#'
#' @param season Integer AFL season year.
#' @param match_round Integer round number (`0L..24L`).
#' @param url Optional full URL override; defaults to the AFLCA round votes page.
#' @param timeout_sec HTTP timeout in seconds (default `20`).
#' @return A tibble from [parse_aflca_round_html()].
#' @export
fetch_aflca_round_votes <- function(season,
                                    match_round,
                                    url = NULL,
                                    timeout_sec = 20) {
  season_i <- as.integer(season)
  round_i <- as.integer(match_round)
  if (is.null(url)) {
    url <- sprintf(
      "https://aflcoaches.com.au/awards/the-aflca-champion-player-of-the-year-award/leaderboard/%d/%d01%02d",
      season_i, season_i, round_i
    )
  }
  old_to <- getOption("timeout")
  on.exit(options(timeout = old_to), add = TRUE)
  options(timeout = max(5, as.numeric(timeout_sec)))

  con <- url(url, open = "rb")
  on.exit(try(close(con), silent = TRUE), add = TRUE)
  raw_lines <- readLines(con, warn = FALSE, encoding = "UTF-8")
  parse_aflca_round_html(raw_lines, season = season_i, match_round = round_i)
}

#' Load or Refresh Local AFLCA Coaches' Votes Cache
#'
#' Reads per-season cached AFLCA votes from `cache_dir` (`.rds`), optionally
#' fetching missing rounds via `fetcher` (defaults to [fetch_aflca_round_votes()]).
#'
#' @param season Integer AFL season year.
#' @param rounds Integer vector of rounds to ensure are present (default `0:24`).
#' @param cache_dir Directory storing `aflca_votes_<season>.rds`.
#' @param refresh Logical; if `TRUE`, re-fetch all requested `rounds`.
#' @param fetcher Function `(season, match_round) -> tibble` (injectable for tests).
#' @return Combined tibble of AFLCA votes for `season`.
#' @export
load_aflca_votes_cache <- function(season,
                                   rounds = 0:24,
                                   cache_dir = "data/aflca",
                                   refresh = FALSE,
                                   fetcher = fetch_aflca_round_votes) {
  season_i <- as.integer(season)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  cache_path <- file.path(cache_dir, sprintf("aflca_votes_%d.rds", season_i))

  existing <- if (!refresh && file.exists(cache_path)) {
    readRDS(cache_path)
  } else {
    tibble::tibble(
      season = integer(),
      match_round = integer(),
      player_name = character(),
      team = character(),
      coaches_votes = integer()
    )
  }

  have_rounds <- unique(as.integer(existing$match_round))
  need_rounds <- setdiff(as.integer(rounds), have_rounds)

  if (length(need_rounds) > 0L) {
    fetched_list <- lapply(need_rounds, function(rd) {
      tryCatch(
        fetcher(season_i, rd),
        error = function(e) {
          warning(sprintf("AFLCA fetch failed for %d R%d: %s", season_i, rd, conditionMessage(e)))
          NULL
        }
      )
    })
    fetched <- dplyr::bind_rows(fetched_list)
    if (nrow(fetched) > 0L) {
      existing <- dplyr::bind_rows(existing, fetched) |>
        dplyr::group_by(season, match_round, player_name, team) |>
        dplyr::summarise(coaches_votes = as.integer(max(coaches_votes)), .groups = "drop") |>
        dplyr::arrange(season, match_round, team, dplyr::desc(coaches_votes), player_name)
      saveRDS(existing, cache_path)
    }
  }

  existing
}

#' Join Weekly AFLCA Coaches' Votes onto Brownlow Player-Match Stats
#'
#' Joins `coaches_votes` (integer `0..10`, zero NAs) onto a player-match data
#' frame using normalized `(season, match_round, team, player_name)`. Unmatched
#' players receive `0L`, matching `brownlow_datathon_dataset.csv` and
#' `03_gam_model.R`.
#'
#' @param player_stats Data frame containing `season`, `match_round` (or `round`),
#'   `player_name`, and `team` (or `player_team`).
#' @param aflca_votes Tibble produced by [parse_aflca_round_html()] or
#'   [load_aflca_votes_cache()].
#' @return `player_stats` with integer `coaches_votes` column populated (`0L..10L`).
#' @export
join_aflca_votes <- function(player_stats, aflca_votes) {
  df <- tibble::as_tibble(player_stats)
  round_col <- if ("match_round" %in% names(df)) "match_round" else if ("round" %in% names(df)) "round" else NULL
  team_col <- if ("team" %in% names(df)) "team" else if ("player_team" %in% names(df)) "player_team" else NULL
  if (is.null(round_col) || is.null(team_col) || !all(c("season", "player_name") %in% names(df))) {
    stop("join_aflca_votes: player_stats must contain season, match_round/round, player_name, and team/player_team")
  }

  if (is.null(aflca_votes) || nrow(aflca_votes) == 0L) {
    df$coaches_votes <- rep(0L, nrow(df))
    return(df)
  }

  v_keyed <- tibble::as_tibble(aflca_votes) |>
    dplyr::mutate(
      .join_season = as.integer(season),
      .join_round = as.integer(match_round),
      .join_team = map_aflca_club(team),
      .join_player = normalize_aflca_player_name(player_name),
      .aflca_cv = as.integer(pmax(0L, pmin(10L, as.integer(coaches_votes))))
    ) |>
    dplyr::group_by(.join_season, .join_round, .join_team, .join_player) |>
    dplyr::summarise(.aflca_cv = max(.aflca_cv), .groups = "drop")

  df$.join_season <- as.integer(df$season)
  df$.join_round <- as.integer(df[[round_col]])
  df$.join_team <- map_aflca_club(df[[team_col]])
  df$.join_player <- normalize_aflca_player_name(df$player_name)

  joined <- dplyr::left_join(
    df,
    v_keyed,
    by = c(".join_season", ".join_round", ".join_team", ".join_player")
  )
  joined$coaches_votes <- dplyr::coalesce(as.integer(joined$.aflca_cv), 0L)
  joined <- dplyr::select(joined, -c(".join_season", ".join_round", ".join_team", ".join_player", ".aflca_cv"))
  joined
}
