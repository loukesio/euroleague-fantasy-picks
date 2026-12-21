# Build one table of every EuroLeague player-game since 2001 from the raw
# files on the external drive (box scores + game lists), for the storyline tests.
# Output: <drive>/processed/fantasy_history.parquet  (too big for the repo)

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(jsonlite) })

raw <- "/Volumes/Untitled/NBA_VS_Euroleague_data/raw/euroleague"
out <- "/Volumes/Untitled/NBA_VS_Euroleague_data/processed/fantasy_history.parquet"

seasons <- sort(list.files(file.path(raw, "box")))

read_season <- function(s) {
  g <- fromJSON(file.path(raw, "games", paste0(s, ".json")), simplifyVector = FALSE)
  g <- if (!is.null(g$data)) g$data else g
  games <- tibble(
    gamecode = map_int(g, "gameCode"),
    round    = map_int(g, "round", .default = NA),
    phase    = map_chr(g, c("phaseType", "code"), .default = NA),
    date     = substr(map_chr(g, "utcDate", .default = NA), 1, 10),
    home     = map_chr(g, c("local", "club", "code"), .default = NA),
    away     = map_chr(g, c("road", "club", "code"), .default = NA)
  )
  files <- list.files(file.path(raw, "box", s), pattern = "\\.json$", full.names = TRUE)
  map_dfr(files, function(f) {
    b <- tryCatch(fromJSON(f, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(b)) return(NULL)
    gc <- as.integer(sub("\\.json$", "", basename(f)))
    map_dfr(c("local", "road"), function(side) {
      t <- b[[side]]
      if (is.null(t$players)) return(NULL)
      coach <- t$coach$name %||% NA_character_
      map_dfr(t$players, function(p) {
        st <- p$stats
        if (is.null(st)) return(NULL)
        tibble(gamecode = gc, side = side, coach = coach,
               player_id = paste0("P", p$player$person$code),
               name = p$player$person$name,
               pos = p$player$positionName %||% NA_character_,
               club = p$player$club$code %||% NA_character_,
               seconds = st$timePlayed %||% 0, pir = st$valuation %||% 0,
               start = isTRUE(st$startFive))
      })
    })
  }) |>
    left_join(games, by = "gamecode") |>
    mutate(season = as.integer(sub("E", "", s)),
           team = if_else(side == "local", home, away),
           opp  = if_else(side == "local", away, home),
           is_home = side == "local")
}

hist <- map_dfr(seasons, function(s) { message(s); read_season(s) })
arrow::write_parquet(hist, out)
message(sprintf("%d player-games, %d seasons -> %s", nrow(hist), n_distinct(hist$season), out))
