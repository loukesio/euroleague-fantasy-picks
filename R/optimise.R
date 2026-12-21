# Pick the squad with the most expected points that fits the rules.
# Integer programme (lpSolve): one yes/no per player.

suppressPackageStartupMessages({ library(dplyr); library(lpSolve) })

pick_squad <- function(xp, prices, cfg, my_team = NULL) {
  r <- cfg$rules
  pool <- xp |>
    inner_join(prices |> select(player_id, price), by = "player_id") |>
    filter(!is.na(price), !is.na(pos))
  if (nrow(pool) < r$squad_size) {
    message(sprintf("Only %d players have a price: no squad picked. Fill in data/prices.csv.", nrow(pool)))
    return(NULL)
  }

  n <- nrow(pool)
  rows <- list(); dir <- character(); rhs <- numeric()
  add <- function(a, d, b) { rows[[length(rows) + 1]] <<- a; dir <<- c(dir, d); rhs <<- c(rhs, b) }

  add(rep(1, n), "=", r$squad_size)
  add(pool$price, "<=", r$budget)
  for (p in names(r$positions)) add(as.numeric(pool$pos == p), "=", r$positions[[p]])
  for (t in unique(pool$team)) add(as.numeric(pool$team == t), "<=", r$max_per_team)
  if (!is.null(my_team) && nrow(my_team)) {
    keep <- as.numeric(pool$player_id %in% my_team$player_id)
    add(keep, ">=", min(sum(keep), r$squad_size - r$max_transfers))
  }

  sol <- lp("max", pool$xp, do.call(rbind, rows), dir, rhs, all.bin = TRUE)
  if (sol$status != 0) {
    message("No squad fits the rules (check budget, positions and prices).")
    return(NULL)
  }
  squad <- pool[sol$solution > 0.5, ] |> arrange(desc(xp))
  starters <- best_five(squad, r$formations)
  squad |>
    mutate(role = case_when(pos == "HC" ~ "Coach", player_id %in% starters ~ "Starter", TRUE ~ "Bench")) |>
    arrange(factor(role, c("Starter", "Bench", "Coach")), desc(xp)) |>
    mutate(captain = row_number() == 1,
           in_my_team = if (is.null(my_team)) NA else player_id %in% my_team$player_id)
}

# What to sell and buy, compared with the current squad
transfers <- function(squad, my_team, xp) {
  if (is.null(squad) || is.null(my_team) || !nrow(my_team)) return(NULL)
  out <- my_team |> filter(!player_id %in% squad$player_id) |>
    left_join(xp |> select(player_id, name, team, pos, xp, status), by = "player_id")
  inn <- squad |> filter(!player_id %in% my_team$player_id)
  list(sell = out, buy = inn)
}

# Best starting five that fits one of the allowed formations (G-F-C)
best_five <- function(squad, formations) {
  best <- NULL; best_pts <- -Inf
  for (f in formations) {
    pick <- c(head(squad$player_id[squad$pos == "G"], f[[1]]),
              head(squad$player_id[squad$pos == "F"], f[[2]]),
              head(squad$player_id[squad$pos == "C"], f[[3]]))
    pts <- sum(squad$xp[squad$player_id %in% pick])
    if (length(pick) == sum(unlist(f)) && pts > best_pts) { best <- pick; best_pts <- pts }
  }
  best
}
