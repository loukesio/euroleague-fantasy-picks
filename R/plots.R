# Figures in the ggbasket style: white background, finding as the title,
# group names coloured in the subtitle instead of a legend, direct labels.

suppressPackageStartupMessages({ library(dplyr); library(ggplot2); library(ggbasket); library(ggrepel) })

# Validated with the dataviz palette checker (all checks pass on white)
pos_col <- c(G = "#0089a8", F = "#d1495b", C = "#b8860b", HC = "#4a4a4a")
pos_name <- c(G = "Guards", F = "Forwards", C = "Centers", HC = "Coach")

# "fantasy points" once prices come from the game (the model is calibrated), else "PIR"
units <- function() getOption("fantasy.units", "PIR")

pos_subtitle <- function() {
  paste(colour_text(pos_name["G"], pos_col["G"]), colour_text(pos_name["F"], pos_col["F"]),
        colour_text(pos_name["C"], pos_col["C"]), colour_text(pos_name["HC"], pos_col["HC"]), sep = " · ")
}

short_name <- function(x) {  # "MOTLEY, JOHNATHAN" -> "J. Motley"
  last <- tools::toTitleCase(tolower(sub(",.*$", "", x)))
  last <- gsub("\\b(Ii|Iii|Iv)\\b", "\\U\\1", last, perl = TRUE)  # Baldwin IV
  first <- trimws(sub("^[^,]*,", "", x))
  paste0(substr(first, 1, 1), ". ", last)
}

# short names, with the club added where two players would share one
player_label <- function(name, team) {
  s <- short_name(name)
  dup <- s %in% s[duplicated(s)]
  ifelse(dup, paste0(s, " (", team, ")"), s)
}

cap <- function(cfg) ggbasket_caption(
  sprintf("EuroLeague API · EuroLeague Fantasy Challenge · RotoWire · %s", format(Sys.Date(), "%d %b %Y")),
  note = "Expected points = recent form (shrunk to the position average) × chance to play × matchup")

# 1. The suggested line-up: one row per player, dot = expected PIR, bar = 80% range
plot_lineup <- function(board, cfg, title_round) {
  d <- board |>
    mutate(label = player_label(name, team),
           label = if_else(captain %in% TRUE, paste0(label, "  (C)"), label),
           label = factor(label, rev(label)),
           detail = sprintf("%s %s%s", team, opp_label,
                            if_else(is.na(price), "", sprintf(" · %.1f cr", price))))
  cpt <- d |> filter(captain %in% TRUE) |> slice(1)
  starters_n <- sum(d$role == "Starter", na.rm = TRUE)
  ggplot(d, aes(y = label)) +
    { if (starters_n > 0 && starters_n < nrow(d))
        geom_hline(yintercept = nrow(d) - starters_n + 0.5, colour = "grey60", linewidth = 0.4, linetype = "22") } +
    geom_segment(aes(x = lo, xend = hi, colour = pos), linewidth = 2.2, alpha = 0.25, lineend = "round") +
    geom_point(aes(x = xp, colour = pos), size = 3.6) +
    geom_text(aes(x = hi, label = detail), hjust = 0, nudge_x = 0.8, size = 3, colour = "#5A5A5A") +
    scale_colour_manual(values = pos_col, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0.02, 0.3))) +
    labs(title = sprintf("Round %d: captain %s, expected %.0f %s %s", title_round,
                         short_name(cpt$name), cpt$xp, units(), cpt$opp_label),
         subtitle = paste0(pos_subtitle(), ". Dot: expected ", units(), " this round. Band: 8 in 10 of his games",
                           " land inside it. Above the dashed line: the starters."),
         x = paste("Expected", units(), "this round"), y = NULL, caption = cap(cfg)) +
    theme_ggbasket(grid = "x")
}

# 2. Value map: price against expected points (needs prices)
plot_value <- function(xp, prices, squad, cfg) {
  d <- xp |> inner_join(prices |> select(player_id, price), by = "player_id") |>
    filter(!is.na(price), !is.na(pos)) |>
    mutate(picked = player_id %in% squad$player_id)
  if (nrow(d) < 5) return(NULL)
  fit <- lm(xp ~ price, d)
  best <- d |> mutate(res = resid(fit)) |> filter(!picked) |> slice_max(res, n = 1)
  ggplot(d, aes(price, xp)) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "grey75", linewidth = 0.5, linetype = "22") +
    geom_point(data = filter(d, !picked), colour = "grey80", size = 2) +
    geom_point(data = filter(d, picked), aes(colour = pos), size = 3.4) +
    geom_text_repel(data = filter(d, picked), aes(label = player_label(name, team), colour = pos),
                    size = 3.2, family = ggbasket_fonts()$body, seed = 1, show.legend = FALSE,
                    min.segment.length = 0.2, box.padding = 0.4) +
    scale_colour_manual(values = pos_col, guide = "none") +
    labs(title = "Points per credit: the picks sit above the line",
         subtitle = paste0("Every priced player in grey; the suggested squad in colour (", pos_subtitle(),
                           "). Above the dashed line = more points than the price suggests.",
                           if (nrow(best)) sprintf(" Best bargain left out: **%s**.", short_name(best$name)) else ""),
         x = "Price (credits)", y = paste("Expected", units(), "this round"), caption = cap(cfg)) +
    theme_ggbasket()
}

# 3. Who is hot: season average -> last 5 games, for the best candidates
plot_form <- function(xp, cfg, n = 16) {
  d <- xp |> filter(gp >= 5, xp > 0) |> slice_max(xp, n = n) |>
    mutate(label = player_label(name, team), delta = last5_pir - season_pir,
           label = factor(label, label[order(last5_pir)]))
  hot <- d |> slice_max(delta, n = 1); cold <- d |> slice_min(delta, n = 1)
  ggplot(d, aes(y = label)) +
    geom_segment(aes(x = season_pir, xend = last5_pir, colour = pos),
                 linewidth = 0.9, arrow = arrow(length = unit(5, "pt"), type = "closed")) +
    geom_point(aes(x = season_pir), colour = "grey60", size = 2.2) +
    scale_colour_manual(values = pos_col, guide = "none") +
    labs(title = sprintf("%s is heating up (+%.0f PIR), %s cooling down (%.0f)",
                         short_name(hot$name), hot$delta, short_name(cold$name), cold$delta),
         subtitle = paste0("The ", n, " best candidates this round. Grey dot: season average PIR. ",
                           "Arrow tip: average of the last 5 games. ", pos_subtitle(), "."),
         x = "PIR per game", y = NULL, caption = cap(cfg)) +
    theme_ggbasket(grid = "x")
}

# 4. Injury board: who is missing, and how much they would have scored
plot_injuries <- function(xp, cfg, n = 14) {
  d <- xp |> filter(!is.na(status), gp > 0) |> slice_max(xp_if_fit, n = n) |>
    mutate(label = sprintf("%s (%s)", short_name(name), team),
           label = factor(label, rev(label)),
           tag = if_else(status == "OUT", "Out", "Doubtful"))
  if (!nrow(d)) return(NULL)
  top <- d[1, ]
  ggplot(d, aes(y = label)) +
    geom_segment(aes(x = 0, xend = xp_if_fit, colour = pos), linewidth = 3.2, alpha = 0.3, lineend = "round") +
    geom_point(aes(x = xp, colour = pos), size = 3.2) +
    geom_text(aes(x = xp_if_fit, label = paste0(tag, " · ", injury)), hjust = 0, nudge_x = 0.6,
              size = 3, colour = "#5A5A5A") +
    scale_colour_manual(values = pos_col, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0.02, 0.35))) +
    labs(title = sprintf("%d players are on the injury list; %s is the biggest loss",
                         sum(!is.na(xp$status)), short_name(top$name)),
         subtitle = paste0("Faded bar: expected ", units(), " if fit. Dot: what the model now expects. ",
                           pos_subtitle(), "."),
         x = paste("Expected", units(), "this round"), y = NULL, caption = cap(cfg)) +
    theme_ggbasket(grid = "x")
}
