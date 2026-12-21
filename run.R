# EuroLeague Fantasy helper: one run = download, model, pick, chart, report.
# Usage: Rscript run.R

suppressPackageStartupMessages({ library(dplyr); library(readr); library(yaml) })
for (f in list.files("R", full.names = TRUE)) source(f)

cfg <- read_yaml("config.yml")
dir.create("data", showWarnings = FALSE)
dir.create("docs/fig", recursive = TRUE, showWarnings = FALSE)

# ---- data ----------------------------------------------------------------
schedule <- fetch_schedule(cfg$season)
roster   <- fetch_roster(cfg$season)
box      <- fetch_boxscores(cfg$season, schedule)
injuries <- fetch_injuries(cfg$injuries$url, roster)   # RotoWire: the reason for an injury

# ---- the fantasy game: prices, availability, coaches -------------------------
token <- fantasy_token()
fk <- if (is.null(token)) { message("No fantasy login token: prices from data/prices.csv"); NULL } else
  tryCatch(fetch_fantasy_players(token),
           error = function(e) { message("Fantasy prices not read: ", conditionMessage(e)); NULL })
token_problem <- !is.null(token) && is.null(fk)

if (!is.null(fk)) {
  fk_m <- match_fantasy_players(fk, roster)
  # the game's own list decides who is out; RotoWire only adds the reason
  injuries <- fk_m |>
    filter(injured | prob_play < 1) |>
    transmute(player_id, status = if_else(injured | prob_play == 0, "OUT", "Doubtful")) |>
    left_join(injuries |> select(player_id, injury), by = "player_id") |>
    mutate(injury = coalesce(injury, "listed by the game"))
  prices <- fk_m |> select(player_id, price)
  write_csv(fk |> select(fk_id, first, last, pos, fk_team, price, avg_fpts, injured, prob_play, popularity, matchday) |>
              left_join(fk_m |> select(fk_id, player_id), by = "fk_id"),
            "data/prices.csv")
  # prices move every round: keep their history
  hist <- fk |> transmute(date = Sys.Date(), matchday, fk_id, name = paste(first, last), price)
  old <- if (file.exists("data/price_history.csv")) read_csv("data/price_history.csv", show_col_types = FALSE) else NULL
  write_csv(bind_rows(old, hist) |> distinct(matchday, fk_id, .keep_all = TRUE), "data/price_history.csv")
} else {
  prices <- if (file.exists("data/prices.csv")) read_csv("data/prices.csv", show_col_types = FALSE) |>
    select(any_of(c("player_id", "price"))) |> filter(!is.na(player_id)) else tibble(player_id = character(), price = numeric())
}
write_csv(schedule, "data/schedule.csv")
write_csv(roster, "data/roster.csv")
write_csv(injuries, "data/injuries.csv")
my_team <- if (file.exists("data/my_team.csv")) read_csv("data/my_team.csv", show_col_types = FALSE) else NULL

# ---- model and picks -----------------------------------------------------
xp <- expected_points(box, schedule, roster, injuries, cfg)
target <- unique(xp$round)
# storylines measured on 25 seasons (analysis/storylines.R): tags + PIR adjustments
story <- storyline_tags(box, schedule, xp)
xp <- apply_storylines(xp, story)
if (file.exists("data/storyline_effects.csv")) file.copy("data/storyline_effects.csv", "docs/storyline_effects.csv", overwrite = TRUE)
message(sprintf("Storylines: %d players tagged, %d with a points adjustment",
                nrow(story), sum(story$adj != 0)))

if (!is.null(fk)) {
  # 1. the game's chance-to-play; 2. PIR converted to the game's fantasy points
  xp <- xp |> left_join(fk_m |> select(player_id, prob_play, jersey, popularity), by = "player_id") |>
    mutate(p_play = if_else(!is.na(prob_play) & prob_play < 1, pmin(p_play, prob_play), p_play))
  to_fpts <- fantasy_calibration(xp, fk_m)
  xp <- xp |> mutate(xp = n_games * p_play * to_fpts(per_game),
                     xp_if_fit = n_games * to_fpts(per_game),
                     lo = n_games * to_fpts(per_game - 1.2816 * sd),
                     hi = n_games * to_fpts(per_game + 1.2816 * sd)) |>
    arrange(desc(xp))
  options(fantasy.units = "fantasy points")

  # head coaches: their season average, if their team plays this round
  team_map <- fk_m |> left_join(roster |> select(player_id, team), by = "player_id") |>
    count(fk_team, team) |> group_by(fk_team) |> slice_max(n, n = 1, with_ties = FALSE) |> select(fk_team, team)
  team_games <- xp |> distinct(team, n_games, opp_label)
  coaches <- fk |> filter(pos == "HC") |> left_join(team_map, by = "fk_team") |>
    left_join(team_games, by = "team") |>
    transmute(player_id = paste0("HC", fk_id), name = toupper(paste0(last, ", ", first)), team, pos,
              n_games = coalesce(n_games, 0L), opp_label, p_play = 1, jersey = "HC", popularity,
              xp = n_games * avg_fpts, xp_if_fit = xp, lo = xp, hi = xp, price)
  xp <- bind_rows(xp, coaches |> select(-price))
  prices <- bind_rows(prices, coaches |> select(player_id, price))
  cfg$rules$positions$HC <- 1
  cfg$rules$squad_size <- cfg$rules$squad_size + 1
}

has_prices <- sum(!is.na(prices$price)) >= cfg$rules$squad_size
squad <- if (has_prices) pick_squad(xp, prices, cfg, my_team) else NULL
if (is.null(squad)) {
  # no usable prices: best squad by the position and club rules, budget ignored
  free_cfg <- cfg; free_cfg$rules$budget <- 1e9
  squad <- pick_squad(xp, roster |> select(player_id) |> mutate(price = 0), free_cfg, my_team) |> mutate(price = NA_real_)
}
moves <- transfers(squad, my_team, xp)

write_csv(xp |> select(player_id, name, team, pos, gp, season_pir, last5_pir, form_shrunk,
                       p_play, status, injury, opp_label, xp, lo, hi),
          "docs/expected_points.csv")
write_csv(squad |> select(name, team, pos, price, opp_label, xp, role, captain), "docs/squad.csv")

# data for the interactive squad builder (docs/app.html)
app_players <- xp |>
  inner_join(prices |> select(player_id, price), by = "player_id") |>
  filter(!is.na(price), !is.na(pos)) |>
  transmute(id = player_id, full = name, name = short_name(name), team, pos, price,
            xp = round(xp, 2), lo = round(lo, 1), hi = round(hi, 1),
            opp = opp_label, status, injury, p_play = round(p_play, 2),
            season = round(season_pir, 1), last5 = round(last5_pir, 1),
            jersey = if (exists("fk") && !is.null(fk)) jersey else NA_character_,
            popularity = if (exists("fk") && !is.null(fk)) round(popularity, 3) else NA_real_,
            adj = round(coalesce(adj, 0), 1), tags)
jsonlite::write_json(list(
  round = target,
  updated = format(Sys.time(), "%d %b %Y %H:%M UTC", tz = "UTC"),
  units = getOption("fantasy.units", "PIR"),
  rules = cfg$rules,
  players = app_players), "docs/players.json", auto_unbox = TRUE, na = "null", digits = NA)

# ---- figures ---------------------------------------------------------------
save <- function(p, file, h) if (!is.null(p)) ggsave(file.path("docs/fig", file), p, width = 9, height = h, dpi = 150, bg = "white")
save(plot_lineup(squad, cfg, target), "lineup.png", 6.5)
save(plot_form(xp, cfg), "form.png", 7)
save(plot_injuries(xp, cfg), "injuries.png", 6.5)
if (has_prices) save(plot_value(xp, prices, squad, cfg), "value.png", 6.5)

# ---- report (GitHub Pages serves docs/) ------------------------------------
html_table <- function(d) {
  head <- paste0("<tr>", paste0("<th>", names(d), "</th>", collapse = ""), "</tr>")
  body <- apply(d, 1, function(r) paste0("<tr>", paste0("<td>", r, "</td>", collapse = ""), "</tr>"))
  paste0("<table>", head, paste(body, collapse = ""), "</table>")
}
fmt <- function(x) formatC(x, format = "f", digits = 1)
squad_tbl <- squad |>
  transmute(Player = paste0(short_name(name), if_else(captain, " (C)", "")), Team = team, Pos = pos,
            Price = if_else(is.na(price), "–", fmt(price)), Next = opp_label,
            `Expected points` = fmt(xp), Role = role)
moves_html <- if (is.null(moves)) "" else paste0(
  "<h2>Transfers</h2><p><b>Sell:</b> ", paste(short_name(moves$sell$name), collapse = ", "),
  "<br><b>Buy:</b> ", paste(short_name(moves$buy$name), collapse = ", "), "</p>")
note <- if (token_problem) "<p class='warn'>The fantasy login token has expired: prices could not be read. Copy a new one into the FANTASY_TOKEN secret.</p>" else if (!has_prices) "<p class='warn'>No prices yet: this squad follows the position and club rules but ignores the budget. Fill in <code>data/prices.csv</code> to get a squad you can afford.</p>" else ""
st <- squad |> filter(role == "Starter") |> arrange(desc(xp))
captain_html <- sprintf(
  "<h2>Captain: %s</h2><p>%.1f expected %s (×%d = %.1f) %s. Safest alternative: <b>%s</b> (worst likely game %.1f). Highest ceiling: <b>%s</b> (best likely game %.1f).</p>",
  short_name(st$name[1]), st$xp[1], getOption("fantasy.units", "PIR"), cfg$rules$captain_multiplier,
  st$xp[1] * cfg$rules$captain_multiplier, st$opp_label[1],
  short_name(st$name[which.max(st$lo)]), max(st$lo), short_name(st$name[which.max(st$hi)]), max(st$hi))
img <- function(f, alt) if (file.exists(file.path("docs/fig", f))) sprintf("<img src='fig/%s' alt='%s'>", f, alt) else ""

writeLines(sprintf('<!DOCTYPE html><html><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>EuroLeague Fantasy: round %d picks</title>
<style>
body{font-family:"Fira Sans",system-ui,sans-serif;max-width:960px;margin:2rem auto;padding:0 1rem;color:#1f1f1f;background:#fff}
h1{margin-bottom:.2rem} .sub{color:#5a5a5a;margin-top:0} img{width:100%%;margin:1.2rem 0}
table{border-collapse:collapse;width:100%%;font-size:.92rem} th,td{padding:.35rem .5rem;border-bottom:1px solid #e5e5e5;text-align:left}
th{color:#5a5a5a;font-weight:600} .warn{background:#fff4e0;padding:.6rem .8rem;border-left:3px solid #b8860b}
code{font-family:"Roboto Mono",monospace;font-size:.9em}
</style></head><body>
<h1>Round %d picks</h1>
<p class="sub">Updated %s · data through round %d · %d players on the injury list</p>
%s %s
%s
<h2>Suggested squad</h2>%s
%s %s %s %s
<p><a href="app.html"><b>Build your own squad for any budget →</b></a></p>
<p class="sub">Download: <a href="expected_points.csv">expected points for every player</a> · <a href="squad.csv">squad</a></p>
</body></html>',
  target, target, format(Sys.time(), "%d %b %Y %H:%M UTC", tz = "UTC"), max(schedule$round[schedule$played]),
  nrow(injuries), note, moves_html, captain_html, html_table(squad_tbl),
  img("lineup.png", "Suggested line-up"), img("value.png", "Price against expected points"),
  img("form.png", "Recent form"), img("injuries.png", "Injury board")), "docs/index.html")

message(sprintf("Done: round %d, captain %s (%.1f expected %s), squad cost %.1f", target,
                short_name(squad$name[squad$captain]), squad$xp[squad$captain], getOption("fantasy.units", "PIR"),
                sum(squad$price, na.rm = TRUE)))
