# Storyline tags for the coming round, with the effects measured on 25 seasons
# (analysis/storylines.R -> data/storyline_effects.csv). A tag changes a player's
# expected PIR only when the data showed a clear effect (column `apply`).

suppressPackageStartupMessages({ library(dplyr); library(readr) })

storyline_tags <- function(box, schedule, xp, effects_file = "data/storyline_effects.csv",
                           former_file = "data/former_clubs.csv") {
  if (!file.exists(effects_file)) return(tibble(player_id = character(), tags = list(), adj = numeric()))
  eff <- read_csv(effects_file, show_col_types = FALSE)
  former <- if (file.exists(former_file)) read_csv(former_file, show_col_types = FALSE) else tibble(player_id = character(), clubs = character())

  g <- build_games(box, schedule)
  team_rounds <- g |> distinct(team, round) |> group_by(team) |> arrange(round, .by_group = TRUE) |>
    mutate(team_game = row_number()) |> ungroup()
  pl <- g |> filter(played) |> select(player_id, team, round, minutes) |>
    inner_join(team_rounds, by = c("team", "round"))

  per <- pl |> group_by(player_id, team) |> arrange(team_game, .by_group = TRUE) |>
    summarise(
      last_game = max(team_game),
      # games back since the last gap of 2+ (0 = not returning)
      # games played since coming back from a 2+ game absence (0 = no such absence)
      games_back = { gaps <- c(0, diff(team_game) - 1); i <- which(gaps >= 2)
                     if (length(i)) n() - max(i) + 1L else 0L },
      prior_min = { w <- 0.5^((n() - seq_len(n())) / 6); sum(w * minutes) / sum(w) },
      last3_min = mean(tail(minutes, 3)),
      n = n(), .groups = "drop") |>
    left_join(team_rounds |> group_by(team) |> summarise(team_last = max(team_game)), by = "team") |>
    mutate(missed_now = team_last - last_game,                       # team games he has just missed
           min_trend = if_else(n >= 4, (last3_min - prior_min) / pmax(prior_min, 5), 0))

  e <- function(tag) eff[eff$tag == tag, ]
  tagged <- xp |> filter(n_games > 0, pos != "HC") |>
    select(player_id, team, opp_label, status) |>
    left_join(per |> select(-team), by = "player_id") |>
    left_join(former, by = "player_id") |>
    mutate(next_opp = sub("^(vs|@) ", "", opp_label),
           revenge = !is.na(clubs) & mapply(function(cl, o, t) o %in% strsplit(cl, " ")[[1]] && o != t, clubs, next_opp, team),
           back1 = coalesce(missed_now >= 2, FALSE) & (is.na(status) | status != "OUT"),
           back23 = !back1 & coalesce(missed_now == 0 & games_back %in% 1:2, FALSE),
           trend_up = coalesce(min_trend > 0.25, FALSE),
           trend_down = coalesce(min_trend < -0.25, FALSE))

  rows <- list()
  for (t in c("revenge", "back1", "back23", "trend_up", "trend_down")) {
    et <- e(t); if (!nrow(et)) next
    hit <- tagged |> filter(.data[[t]])
    if (!nrow(hit)) next
    rows[[t]] <- tibble(player_id = hit$player_id, tag = t, label = et$label,
                        effect = round(et$effect, 1), applied = et$apply)
  }
  long <- bind_rows(rows)
  if (!nrow(long)) return(tibble(player_id = character(), tags = list(), adj = numeric()))
  long |> group_by(player_id) |>
    summarise(adj = sum(effect[applied]),
              tags = list(lapply(seq_len(n()), function(i) list(tag = tag[i], label = label[i], effect = effect[i], applied = applied[i]))),
              .groups = "drop")
}

# Add the measured storyline effects (PIR per game) and recompute the expectations
apply_storylines <- function(xp, tags) {
  xp |> left_join(tags, by = "player_id") |>
    mutate(adj = coalesce(adj, 0),
           per_game = per_game + adj,
           xp = n_games * p_play * per_game,
           xp_if_fit = n_games * per_game,
           lo = pmax(n_games * (per_game - 1.2816 * sd), -10),
           hi = n_games * (per_game + 1.2816 * sd)) |>
    arrange(desc(xp))
}
