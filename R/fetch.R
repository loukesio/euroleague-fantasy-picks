# Download everything the model needs.
# Box scores are cached in data/boxscores.csv: only new games are fetched.

suppressPackageStartupMessages({
  library(dplyr); library(httr2); library(jsonlite); library(readr); library(purrr)
})

ua <- "euroleague-fantasy-helper (personal, twice-weekly)"

get_json <- function(url, ...) {
  request(url) |>
    req_user_agent(ua) |>
    req_headers(...) |>
    req_retry(max_tries = 4, backoff = function(i) 5 * i) |>
    req_timeout(60) |>
    req_perform() |>
    resp_body_string() |>
    fromJSON(simplifyVector = FALSE)
}

# All 380 regular-season games, played and to come
fetch_schedule <- function(season) {
  url <- sprintf("https://api-live.euroleague.net/v2/competitions/E/seasons/E%d/games", season)
  g <- get_json(url)$data
  tibble(
    gamecode = map_int(g, "gameCode"),
    round    = map_int(g, "round"),
    phase    = map_chr(g, c("phaseType", "code"), .default = NA),
    utc      = as.POSIXct(map_chr(g, "utcDate"), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"),
    home     = map_chr(g, c("local", "club", "code")),
    away     = map_chr(g, c("road", "club", "code")),
    played   = map_lgl(g, "played")
  ) |> arrange(gamecode)
}

# Current rosters with positions
fetch_roster <- function(season) {
  url <- sprintf("https://api-live.euroleague.net/v2/competitions/E/seasons/E%d/people?personType=J", season)
  p <- get_json(url)$data
  tibble(
    player_id = paste0("P", map_chr(p, c("person", "code"))),
    name      = map_chr(p, c("person", "name")),
    team      = map_chr(p, c("club", "code")),
    team_name = map_chr(p, c("club", "abbreviatedName"), .default = NA),
    pos       = c("1" = "G", "2" = "F", "3" = "C")[as.character(map_int(p, "position", .default = NA))],
    active    = map_lgl(p, "active")
  ) |>
    filter(active) |>
    select(-active) |>
    distinct(player_id, .keep_all = TRUE)
}

mmss_to_min <- function(x) {
  x <- trimws(x)
  out <- rep(0, length(x))
  ok <- grepl("^\\d+:\\d+$", x)
  parts <- strsplit(x[ok], ":")
  out[ok] <- map_dbl(parts, ~ as.numeric(.x[1]) + as.numeric(.x[2]) / 60)
  out
}

fetch_one_boxscore <- function(season, gamecode) {
  url <- sprintf("https://live.euroleague.net/api/Boxscore?gamecode=%d&seasoncode=E%d", gamecode, season)
  b <- get_json(url)
  map_dfr(b$Stats, function(team) {
    map_dfr(team$PlayersStats, function(p) {
      tibble(
        gamecode  = gamecode,
        player_id = trimws(p$Player_ID),
        player    = p$Player,
        team      = trimws(p$Team),
        starter   = isTRUE(p$IsStarter == 1),
        minutes   = mmss_to_min(p$Minutes %||% ""),
        pts = p$Points %||% 0, reb = p$TotalRebounds %||% 0, ast = p$Assistances %||% 0,
        stl = p$Steals %||% 0, tov = p$Turnovers %||% 0, blk = p$BlocksFavour %||% 0,
        pir = p$Valuation %||% 0
      )
    })
  })
}

fetch_boxscores <- function(season, schedule, cache = "data/boxscores.csv") {
  old <- if (file.exists(cache)) read_csv(cache, show_col_types = FALSE) else NULL
  have <- unique(old$gamecode)
  todo <- schedule |> filter(played, !gamecode %in% have) |> pull(gamecode)
  message(sprintf("Box scores: %d cached, %d new to fetch", length(have), length(todo)))
  new <- map_dfr(todo, function(gc) {
    Sys.sleep(0.5)  # be gentle with the API
    tryCatch(fetch_one_boxscore(season, gc),
             error = function(e) { message("  game ", gc, " failed: ", conditionMessage(e)); NULL })
  })
  out <- bind_rows(old, new) |> arrange(gamecode)
  write_csv(out, cache)
  out
}

# ---- injuries: RotoWire names -> EuroLeague player ids -------------------

name_key <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII") |> tolower()
  x <- gsub("\\b(jr|sr|ii|iii|iv)\\b\\.?", "", x)
  gsub("[^a-z]", "", x)
}

fetch_injuries <- function(url, roster) {
  raw <- tryCatch(
    get_json(url, Referer = "https://www.rotowire.com/euro/injury-report.php"),
    error = function(e) { message("Injury list not available: ", conditionMessage(e)); list() })
  if (!length(raw)) return(tibble(player_id = character(), status = character(), injury = character()))
  inj <- tibble(
    first  = map_chr(raw, "firstname"),
    last   = map_chr(raw, "lastname"),
    injury = map_chr(raw, "injury"),
    status = map_chr(raw, "status")
  ) |>
    mutate(key = name_key(paste(last, first)),
           key2 = paste0(name_key(last), substr(name_key(first), 1, 1)))
  # EuroLeague names are "LAST, FIRST"
  ro <- roster |>
    mutate(last = sub(",.*$", "", name), first = trimws(sub("^[^,]*,", "", name)),
           key = name_key(paste(last, first)),
           key2 = paste0(name_key(last), substr(name_key(first), 1, 1)))
  m1 <- inj |> inner_join(ro |> select(player_id, key), by = "key")
  rest <- inj |> anti_join(m1, by = "key")
  uniq2 <- ro |> add_count(key2) |> filter(n == 1) |> select(player_id, key2)
  m2 <- rest |> inner_join(uniq2, by = "key2")
  missed <- rest |> anti_join(m2, by = "key2")
  if (nrow(missed)) message("Injured players not matched to a roster: ",
                            paste(missed$first, missed$last, collapse = ", "))
  bind_rows(m1, m2) |> distinct(player_id, .keep_all = TRUE) |> select(player_id, status, injury)
}
