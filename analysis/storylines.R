# Do the fantasy "storylines" hold up in 25 seasons of EuroLeague data?
#   1. revenge game       vs a club he played for in the previous 3 seasons
#   2. back from absence  first games after missing 2+ games in a row
#   3. coach trust        minutes rising / falling over the last 3 games
#   4. new coach          first 5 games after a mid-season coaching change
#
# Outcome: PIR minus the player's own expectation going into the game
# (recency-weighted form, like the live model), with the opponent-season and
# home/away taken out by regression. Standard errors are clustered by player.
# Writes data/storyline_effects.csv and data/former_clubs.csv (both small).

suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(purrr); library(sandwich); library(lmtest) })

h <- arrow::read_parquet("/Volumes/Untitled/NBA_VS_Euroleague_data/processed/fantasy_history.parquet") |>
  filter(season >= 2004, !is.na(team), !is.na(opp)) |>
  mutate(minutes = seconds / 60, played = minutes > 0) |>
  arrange(season, date, gamecode)

# ---- team schedule: every game a team played, to spot absences ----------------
team_games <- h |> distinct(season, team, gamecode, date) |>
  group_by(season, team) |> arrange(date, gamecode, .by_group = TRUE) |>
  mutate(team_game = row_number()) |> ungroup()

# a player's season = the team games from his first to his last appearance
pg <- h |> filter(played) |>
  select(season, team, gamecode, player_id, name, minutes, pir, start, opp, is_home, coach, phase) |>
  inner_join(team_games |> select(season, team, gamecode, team_game), by = c("season", "team", "gamecode"))

pg <- pg |>
  group_by(season, player_id, team) |>
  arrange(team_game, .by_group = TRUE) |>
  mutate(
    n = row_number(),
    gap = team_game - lag(team_game) - 1,                 # team games missed just before this one
    # expectation going into the game: half-life 6 games, shrunk to 8 PIR with weight 4 games
    prior_form = {
      out <- numeric(n()); for (i in seq_len(n())) {
        if (i == 1) { out[i] <- NA; next }
        w <- 0.5^((i - 1 - seq_len(i - 1)) / 6)
        out[i] <- (sum(w * pir[1:(i - 1)]) + 4 * 8) / (sum(w) + 4)
      }; out },
    prior_min = {
      out <- numeric(n()); for (i in seq_len(n())) {
        if (i == 1) { out[i] <- NA; next }
        w <- 0.5^((i - 1 - seq_len(i - 1)) / 6)
        out[i] <- sum(w * minutes[1:(i - 1)]) / sum(w)
      }; out },
    last3_min = (lag(minutes, 1) + lag(minutes, 2) + lag(minutes, 3)) / 3,
    min_trend = (last3_min - prior_min) / pmax(prior_min, 5)  # relative change in minutes
  ) |>
  ungroup() |>
  filter(n >= 4) |>                                         # need some history
  mutate(resid = pir - prior_form)

# ---- 1. revenge: clubs he played for in the 3 seasons before -----------------
clubs <- h |> filter(played) |> distinct(player_id, season, team)
former <- clubs |>
  inner_join(clubs |> rename(prev_season = season, prev_team = team), by = "player_id",
             relationship = "many-to-many") |>
  filter(prev_season < season, prev_season >= season - 3, prev_team != team) |>
  distinct(player_id, season, prev_team)
pg <- pg |>
  left_join(former |> mutate(revenge = TRUE), by = c("player_id", "season", "opp" = "prev_team")) |>
  mutate(revenge = coalesce(revenge, FALSE))

# ---- 2. back from absence ----------------------------------------------------
pg <- pg |>
  group_by(season, player_id, team) |> arrange(team_game, .by_group = TRUE) |>
  mutate(back_idx = {                                     # 1, 2, 3 = games since returning
    out <- rep(NA_integer_, n()); k <- NA_integer_
    for (i in seq_len(n())) {
      if (!is.na(gap[i]) && gap[i] >= 2) k <- 1L else if (!is.na(k)) k <- k + 1L
      out[i] <- if (!is.na(k) && k <= 3) k else NA_integer_
    }; out }) |> ungroup()

# ---- 4. new coach: first 5 team games after a mid-season change ----------------
coach_seq <- h |> filter(!is.na(coach)) |> distinct(season, team, gamecode, coach) |>
  inner_join(team_games, by = c("season", "team", "gamecode")) |>
  group_by(season, team) |> arrange(team_game, .by_group = TRUE) |>
  mutate(change = coach != lag(coach) & !is.na(lag(coach)),
         since = { out <- rep(NA_integer_, n()); k <- NA_integer_
                   for (i in seq_len(n())) { if (isTRUE(change[i])) k <- 1L else if (!is.na(k)) k <- k + 1L
                                             out[i] <- if (!is.na(k) && k <= 5) k else NA_integer_ }; out }) |>
  ungroup() |> select(season, team, gamecode, new_coach = since)
pg <- pg |> left_join(coach_seq, by = c("season", "team", "gamecode"))

# ---- the regression ---------------------------------------------------------
pg <- pg |>
  mutate(opp_season = paste(opp, season),
         back1 = coalesce(back_idx == 1L, FALSE), back23 = coalesce(back_idx %in% 2:3, FALSE),
         new_coach = !is.na(new_coach),
         trend_up = coalesce(min_trend > 0.25, FALSE), trend_down = coalesce(min_trend < -0.25, FALSE))

fit <- lm(resid ~ revenge + back1 + back23 + trend_up + trend_down + new_coach + is_home + factor(opp_season), pg)
V <- vcovCL(fit, cluster = ~player_id)
ct <- coeftest(fit, V)
terms <- c(revenge = "revengeTRUE", back1 = "back1TRUE", back23 = "back23TRUE",
           trend_up = "trend_upTRUE", trend_down = "trend_downTRUE", new_coach = "new_coachTRUE")
labels <- c(revenge = "Revenge game (vs a former club)", back1 = "First game back after missing 2+",
            back23 = "Second and third game back", trend_up = "Minutes up 25%+ (last 3 games)",
            trend_down = "Minutes down 25%+ (last 3 games)", new_coach = "First 5 games under a new coach")
eff <- tibble(tag = names(terms), label = labels[names(terms)],
              effect = ct[terms, 1], se = ct[terms, 2],
              n = map_int(names(terms), ~ sum(pg[[.x]]))) |>
  mutate(lo = effect - 1.96 * se, hi = effect + 1.96 * se,
         # use it in the predictions only if it is clearly there and big enough to matter
         apply = abs(effect / se) > 2.5 & abs(effect) >= 0.5)

# minutes-trend effect on the next game's minutes, for context
mins <- lm(I(minutes - prior_min) ~ trend_up + trend_down + new_coach + back1, pg)

# new coach: do bench players gain and starters lose?
nc <- pg |> filter(new_coach) |> mutate(role = if_else(prior_min >= 20, "starter (20+ min)", "bench (<20 min)")) |>
  group_by(role) |> summarise(n = n(), resid = mean(resid), min_change = mean(minutes - prior_min), .groups = "drop")

cat(sprintf("\n%d player-games (2004-2025) in the tests\n\n", nrow(pg)))
print(eff |> mutate(across(c(effect, se, lo, hi), ~ round(.x, 2))) |> as.data.frame())
cat("\nMinutes in the next game vs his usual (min):\n"); print(round(coef(summary(mins))[-1, 1:2], 2))
cat("\nNew coach, by role before the change:\n"); print(as.data.frame(nc))

readr::write_csv(eff, "data/storyline_effects.csv")

# former clubs of today's players (last 3 seasons), for the live revenge tag
last <- max(h$season)
former_now <- clubs |> filter(season >= last - 2) |>
  group_by(player_id) |> summarise(clubs = paste(sort(unique(team)), collapse = " "), .groups = "drop")
readr::write_csv(former_now, "data/former_clubs.csv")
cat(sprintf("\nFormer clubs written for %d players\n", nrow(former_now)))
