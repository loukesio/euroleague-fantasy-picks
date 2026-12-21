# Prices, injuries and chance-to-play straight from the fantasy game
# (EuroLeague Fantasy Challenge, run on Dunkest's "fantaking" API).
# Needs your login token: env var FANTASY_TOKEN (a GitHub secret) or the
# private file ~/.euroleague_fantasy_token. Read-only: nothing is ever changed.

suppressPackageStartupMessages({ library(dplyr); library(httr2); library(purrr) })

fk_base <- "https://fantaking-api.dunkest.com/api/v1"

fantasy_token <- function() {
  tok <- Sys.getenv("FANTASY_TOKEN")
  f <- path.expand("~/.euroleague_fantasy_token")
  if (!nzchar(tok) && file.exists(f)) tok <- trimws(readLines(f, warn = FALSE)[1])
  if (nzchar(tok)) tok else NULL
}

fk_get <- function(path, token = NULL, query = list()) {
  req <- request(fk_base) |> req_url_path_append(path) |> req_url_query(!!!query) |>
    req_headers(Accept = "application/json") |> req_user_agent(ua) |>
    req_error(is_error = function(r) FALSE) |> req_timeout(60)
  if (!is.null(token)) req <- req |> req_auth_bearer_token(token)
  resp <- req_perform(req)
  if (resp_status(resp) == 401) stop("the fantasy login token is missing or expired")
  if (resp_status(resp) >= 400) stop("fantasy API error ", resp_status(resp), " on ", path)
  resp_body_json(resp)
}

fantasy_league_info <- function(league = 10) {
  cfg <- fk_get(sprintf("leagues/%d/config", league))$data
  list(players_list = cfg$current_players_list_id,
       matchday_id = cfg$current_matchday$id,
       matchday = cfg$current_matchday$number,
       status = cfg$status_id)
}

fetch_fantasy_players <- function(token, league = 10) {
  info <- fantasy_league_info(league)
  d <- fk_get(sprintf("players-lists/%d/matchdays/%d/players", info$players_list, info$matchday_id),
              token, list(per_page = 1000, page = 1, sort_by = "quotation", sort_order = "desc"))$data
  pos_map <- c(Guard = "G", Forward = "F", Center = "C", `Head Coach` = "HC")
  out <- tibble(
    fk_id      = map_int(d, "id"),
    first      = map_chr(d, "first_name"),
    last       = map_chr(d, "last_name"),
    pos        = unname(pos_map[map_chr(d, c("position", "name"))]),
    fk_team    = map_chr(d, c("team", "abbreviation")),
    price      = map_dbl(d, "quotation"),
    jersey     = map_chr(d, "jersey", .default = NA),
    avg_fpts   = map_dbl(d, "avg_pts", .default = NA),
    injured    = map_lgl(d, "is_injured", .default = FALSE),
    prob_play  = map_dbl(d, "probability_of_playing", .default = NA),
    popularity = map_dbl(d, "popularity", .default = NA),
    matchday   = info$matchday
  )
  message(sprintf("Fantasy game: %d players and coaches priced for matchday %d", nrow(out), info$matchday))
  out
}

# Attach EuroLeague player ids by name (the two sources use different club codes)
match_fantasy_players <- function(fk, roster) {
  key <- function(last, first) name_key(paste(last, first))
  key2 <- function(last, first) paste0(name_key(last), substr(name_key(first), 1, 1))
  ro <- roster |>
    mutate(l = sub(",.*$", "", name), f = trimws(sub("^[^,]*,", "", name)),
           k = key(l, f), k2 = key2(l, f))
  pl <- fk |> filter(pos != "HC") |> mutate(k = key(last, first), k2 = key2(last, first))
  m1 <- pl |> inner_join(ro |> select(player_id, k), by = "k", relationship = "many-to-one")
  rest <- pl |> filter(!fk_id %in% m1$fk_id)
  m2 <- rest |> inner_join(ro |> add_count(k2) |> filter(n == 1) |> select(player_id, k2), by = "k2")
  # nicknames ("Olek" / "Aleksander"): a surname only one player has
  rest <- rest |> filter(!fk_id %in% m2$fk_id) |> mutate(kl = name_key(last))
  m3 <- rest |> inner_join(ro |> mutate(kl = name_key(l)) |> add_count(kl) |> filter(n == 1) |>
                             select(player_id, kl), by = "kl") |> select(-kl)
  m2 <- bind_rows(m2, m3)
  missed <- rest |> filter(!fk_id %in% m3$fk_id)
  if (nrow(missed)) message("Fantasy players not matched to a EuroLeague roster: ",
                            paste(missed$first, missed$last, collapse = ", "))
  bind_rows(m1, m2) |> select(-k, -k2) |> distinct(player_id, .keep_all = TRUE)
}

# The game's points are not exactly PIR: a straight line from season PIR to the
# game's own average fantasy points converts the model's PIR into fantasy points.
fantasy_calibration <- function(xp, fk_matched) {
  d <- xp |> inner_join(fk_matched |> select(player_id, avg_fpts), by = "player_id") |>
    filter(gp >= 5, !is.na(avg_fpts))
  fit <- lm(avg_fpts ~ season_pir, d)
  co <- unname(coef(fit))
  message(sprintf("Fantasy points ≈ %.2f + %.3f × PIR (R² %.3f, %d players)",
                  co[1], co[2], summary(fit)$r.squared, nrow(d)))
  function(pir) co[1] + co[2] * pir
}
