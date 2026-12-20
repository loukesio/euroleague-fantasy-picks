# Expected fantasy points (PIR) for the next round.
#
# For each player:
#   form      recent PIR, weighted so a game `half_life` rounds ago counts half,
#             with each past game adjusted for how generous the opponent was
#   shrinkage form is pulled toward the position average, as if the player had
#             also played `prior_games` average games (protects against 2-game samples)
#   plays     share of the team's recent games he actually played in
#   injuries  OUT -> 0, doubtful -> x questionable_factor
#   matchup   opponent's PIR allowed (shrunk) and home/away
# Expected points = plays x form x matchup, summed over his games in the round.

suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

wmean <- function(x, w) sum(w * x) / sum(w)

build_games <- function(box, schedule) {
  box |>
    inner_join(schedule |> select(gamecode, round, home, away), by = "gamecode") |>
    mutate(is_home = team == home,
           opp = if_else(is_home, away, home),
           played = minutes > 0) |>
    select(-home, -away)
}

# How much PIR each team gives away, relative to the league (1 = average)
opponent_factors <- function(games, prior_games) {
  team_game <- games |> group_by(gamecode, team, opp) |> summarise(pir = sum(pir), .groups = "drop")
  avg <- mean(team_game$pir)
  team_game |>
    group_by(team = opp) |>
    summarise(n = n(), allowed = mean(pir), .groups = "drop") |>
    mutate(ratio = allowed / avg,
           opp_factor = 1 + (ratio - 1) * n / (n + prior_games)) |>
    select(team, opp_factor, allowed)
}

home_factor <- function(games) {
  tg <- games |> group_by(gamecode, is_home) |> summarise(pir = sum(pir), .groups = "drop")
  r <- mean(tg$pir[tg$is_home]) / mean(tg$pir[!tg$is_home])
  c(home = sqrt(r), away = 1 / sqrt(r))
}

next_round <- function(schedule) {
  min(schedule$round[!schedule$played])
}

expected_points <- function(box, schedule, roster, injuries, cfg) {
  m <- cfg$model
  games <- build_games(box, schedule)
  opp_f <- opponent_factors(games, m$opponent_prior_games)
  hf <- home_factor(games)
  last_round <- max(games$round)
  target <- next_round(schedule)

  # form: opponent-adjusted, time-weighted, shrunk to the position average
  played <- games |>
    filter(played) |>
    left_join(opp_f |> select(opp = team, of = opp_factor), by = "opp") |>
    mutate(pir_adj = pir / coalesce(of, 1),
           w = 0.5^((last_round - round) / m$half_life_games))

  per_player <- played |>
    group_by(player_id) |>
    summarise(gp = n(),
              season_pir = mean(pir),
              last5_pir = mean(tail(pir[order(round)], 5)),
              minutes = mean(minutes),
              n_eff = sum(w),
              form = wmean(pir_adj, w),
              sd = if (n() > 2) sd(pir) else NA_real_,
              .groups = "drop") |>
    left_join(roster |> select(player_id, pos), by = "player_id")

  pos_prior <- per_player |>
    group_by(pos) |>
    summarise(prior = weighted.mean(season_pir, gp), prior_sd = median(sd, na.rm = TRUE), .groups = "drop")

  # availability: share of the team's last games (since he joined) that he played
  team_rounds <- games |> distinct(team, round)
  avail <- games |>
    group_by(player_id) |>
    summarise(team = last(team), first_round = min(round), .groups = "drop") |>
    left_join(team_rounds, by = "team", relationship = "many-to-many") |>
    filter(round >= first_round) |>
    group_by(player_id) |>
    slice_max(round, n = m$availability_games) |>
    left_join(games |> filter(played) |> distinct(player_id, round, p = TRUE),
              by = c("player_id", "round")) |>
    summarise(p_play = mean(coalesce(p, FALSE)), .groups = "drop")

  # the round to predict
  upcoming <- schedule |>
    filter(round == target) |>
    select(gamecode, home, away, utc) |>
    pivot_longer(c(home, away), names_to = "side", values_to = "team") |>
    left_join(schedule |> filter(round == target) |> select(gamecode, h = home, a = away), by = "gamecode") |>
    mutate(opp = if_else(side == "home", a, h), is_home = side == "home") |>
    left_join(opp_f |> select(opp = team, opp_factor), by = "opp") |>
    mutate(opp_factor = coalesce(opp_factor, 1),
           match_factor = opp_factor * if_else(is_home, hf[["home"]], hf[["away"]])) |>
    group_by(team) |>
    summarise(n_games = n(),
              match_factor = mean(match_factor),
              opp_label = paste0(if_else(is_home, "vs ", "@ "), opp, collapse = ", "),
              first_tip = min(utc), .groups = "drop")

  roster |>
    left_join(per_player |> select(-pos), by = "player_id") |>
    left_join(pos_prior, by = "pos") |>
    left_join(avail, by = "player_id") |>
    left_join(injuries, by = "player_id") |>
    left_join(upcoming, by = "team") |>
    mutate(
      gp = coalesce(gp, 0L), n_eff = coalesce(n_eff, 0),
      # recency sets the level (form); the number of games played sets how much we trust it
      form_shrunk = (gp * coalesce(form, 0) + m$prior_games * prior) / (gp + m$prior_games),
      sd = coalesce(sd, prior_sd),
      p_play = coalesce(p_play, 0.5),
      p_play = case_when(status == "OUT" ~ 0,
                         !is.na(status) ~ p_play * m$questionable_factor,
                         TRUE ~ p_play),
      n_games = coalesce(n_games, 0L),
      per_game = form_shrunk * coalesce(match_factor, 1),
      xp = n_games * p_play * per_game,
      xp_if_fit = n_games * per_game,  # what he would give if healthy and playing
      # 80% range for one game he plays (game-to-game spread of PIR)
      lo = pmax(n_games * (per_game - 1.2816 * sd), -10),
      hi = n_games * (per_game + 1.2816 * sd),
      round = target
    ) |>
    arrange(desc(xp))
}

# Per-game PIR history, for the form chart
pir_history <- function(box, schedule) {
  build_games(box, schedule) |> filter(played) |> select(player_id, round, pir, minutes, opp)
}
