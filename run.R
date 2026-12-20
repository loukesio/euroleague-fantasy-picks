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
injuries <- fetch_injuries(cfg$injuries$url, roster)
write_csv(schedule, "data/schedule.csv")
write_csv(roster, "data/roster.csv")
write_csv(injuries, "data/injuries.csv")

# prices: kept by hand. A template with every player is made the first time,
# and new players are added (with an empty price) when they join.
prices_file <- "data/prices.csv"
prices <- if (file.exists(prices_file)) read_csv(prices_file, show_col_types = FALSE,
                                                 col_types = cols(player_id = "c", price = "d")) else
  tibble(player_id = character(), price = numeric())
new_players <- roster |> filter(!player_id %in% prices$player_id) |> mutate(price = NA_real_)
if (nrow(new_players)) {
  prices <- bind_rows(prices, new_players |> select(player_id, name, team, pos, price)) |> arrange(team, name)
  write_csv(prices, prices_file, na = "")
}
my_team <- if (file.exists("data/my_team.csv")) read_csv("data/my_team.csv", show_col_types = FALSE) else NULL

# ---- model and picks -----------------------------------------------------
xp <- expected_points(box, schedule, roster, injuries, cfg)
target <- unique(xp$round)
has_prices <- sum(!is.na(prices$price)) >= cfg$rules$squad_size

squad <- if (has_prices) pick_squad(xp, prices, cfg, my_team) else NULL
if (is.null(squad)) {
  # no usable prices: best squad by the position and club rules, budget ignored
  free_cfg <- cfg; free_cfg$rules$budget <- 1e9
  squad <- pick_squad(xp, prices |> mutate(price = 0), free_cfg, my_team) |> mutate(price = NA_real_)
}
moves <- transfers(squad, my_team, xp)

write_csv(xp |> select(player_id, name, team, pos, gp, season_pir, last5_pir, form_shrunk,
                       p_play, status, injury, opp_label, xp, lo, hi),
          "docs/expected_points.csv")
write_csv(squad |> select(name, team, pos, price, opp_label, xp, role, captain), "docs/squad.csv")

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
            `Expected PIR` = fmt(xp), Role = role)
moves_html <- if (is.null(moves)) "" else paste0(
  "<h2>Transfers</h2><p><b>Sell:</b> ", paste(short_name(moves$sell$name), collapse = ", "),
  "<br><b>Buy:</b> ", paste(short_name(moves$buy$name), collapse = ", "), "</p>")
note <- if (!has_prices) "<p class='warn'>No prices yet: this squad follows the position and club rules but ignores the budget. Fill in <code>data/prices.csv</code> to get a squad you can afford.</p>" else ""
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
<h2>Suggested squad</h2>%s
%s %s %s %s
<p class="sub">Download: <a href="expected_points.csv">expected points for every player</a> · <a href="squad.csv">squad</a></p>
</body></html>',
  target, target, format(Sys.time(), "%d %b %Y %H:%M UTC", tz = "UTC"), max(schedule$round[schedule$played]),
  nrow(injuries), note, moves_html, html_table(squad_tbl),
  img("lineup.png", "Suggested line-up"), img("value.png", "Price against expected points"),
  img("form.png", "Recent form"), img("injuries.png", "Injury board")), "docs/index.html")

message(sprintf("Done: round %d, captain %s (%.1f expected PIR)", target,
                short_name(squad$name[squad$captain]), squad$xp[squad$captain]))
