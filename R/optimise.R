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
  # the same model as the app (docs/pick.js): squad, starting five and captain
  # chosen together, one solve per allowed formation, keep the best
  best <- NULL
  for (f in r$formations) {
    s <- solve_formation(pool, r, unlist(f), my_team)
    if (!is.null(s) && (is.null(best) || s$objective > best$objective + 1e-9)) best <- s
  }
  if (is.null(best)) { message("No squad fits the rules (check budget, positions and prices)."); return(NULL) }
  best$squad
}

# Variables: x (in squad), s (starter), k (captain) for each player; the coach has x only.
# Objective: starters count fully, bench players bench_weight, captain gets the extra multiple.
solve_formation <- function(pool, r, form, my_team) {
  n <- nrow(pool); bw <- r$bench_weight %||% 0.2; capx <- r$captain_multiplier - 1
  hc <- pool$pos == "HC"
  ix <- seq_len(n); is_ <- n + ix; ik <- 2 * n + ix; nv <- 3 * n
  obj <- c(ifelse(hc, pool$xp, bw * pool$xp), ifelse(hc, 0, (1 - bw) * pool$xp), ifelse(hc, 0, capx * pool$xp))
  rows <- list(); dir <- character(); rhs <- numeric()
  add <- function(a, d, b) { rows[[length(rows) + 1]] <<- a; dir <<- c(dir, d); rhs <<- c(rhs, b) }
  vx <- function(a) { v <- numeric(nv); v[ix] <- a; v }
  add(vx(rep(1, n)), "=", r$squad_size)
  add(vx(pool$price), "<=", r$budget)
  for (p in names(r$positions)) add(vx(as.numeric(pool$pos == p)), "=", r$positions[[p]])
  for (t in unique(pool$team)) add(vx(as.numeric(pool$team == t)), "<=", r$max_per_team)
  if (!is.null(my_team) && nrow(my_team)) {
    keep <- as.numeric(pool$player_id %in% my_team$player_id)
    add(vx(keep), ">=", min(sum(keep), r$squad_size - r$max_transfers))
  }
  for (j in seq_along(c("G", "F", "C"))) {          # starters per position = formation
    v <- numeric(nv); v[is_] <- as.numeric(pool$pos == c("G", "F", "C")[j]); add(v, "=", form[j])
  }
  v <- numeric(nv); v[ik] <- 1; add(v, "=", 1)       # one captain
  v <- numeric(nv); v[is_[hc]] <- 1; v[ik[hc]] <- 1; add(v, "=", 0)   # coach: no starter/captain flag
  for (i in which(!hc)) {                             # s <= x, k <= s
    v <- numeric(nv); v[is_[i]] <- 1; v[ix[i]] <- -1; add(v, "<=", 0)
    v <- numeric(nv); v[ik[i]] <- 1; v[is_[i]] <- -1; add(v, "<=", 0)
  }
  sol <- lp("max", obj, do.call(rbind, rows), dir, rhs, all.bin = TRUE)
  if (sol$status != 0) return(NULL)
  x <- sol$solution
  squad <- pool[x[ix] > 0.5, ] |>
    mutate(role = case_when(pos == "HC" ~ "Coach", x[is_][x[ix] > 0.5] > 0.5 ~ "Starter", TRUE ~ "Bench"),
           captain = x[ik][x[ix] > 0.5] > 0.5) |>
    arrange(factor(role, c("Starter", "Bench", "Coach")), desc(captain), desc(xp)) |>
    mutate(in_my_team = if (is.null(my_team)) NA else player_id %in% my_team$player_id)
  list(squad = squad, objective = sol$objval)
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
