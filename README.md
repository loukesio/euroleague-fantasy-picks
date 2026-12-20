# EuroLeague Fantasy helper

Twice a week a GitHub Action downloads the latest EuroLeague box scores, the schedule, the rosters
and the injury list. It then estimates every player's fantasy points (PIR) for the next round and
picks the squad with the most expected points that still follows the game's rules. The report,
with ggbasket-styled charts, is published on GitHub Pages from `docs/`.

| When (UTC) | Why |
|---|---|
| Saturday 08:00 | the round is over: pull the results |
| Tuesday 10:00 | fresh injuries and picks before the deadline |
| by hand | *Actions → Fantasy picks → Run workflow*, for double-round weeks |

## What you keep up to date

- **`config.yml`**: the game rules (budget, positions, max per club, captain, transfers).
  They are a best guess, so check them against the app once.
- **`data/prices.csv`**: one row per player, with the `price` column filled in by hand. New
  signings are added automatically with an empty price. Players without a price are still
  modelled but can't be picked. With fewer priced players than a full squad, the report
  ignores the budget.
- **`data/my_team.csv`** (optional): your current squad (`player_id,name`). When it exists,
  the picks stay within `max_transfers` changes of it and the report lists who to sell and buy.
  See `data/my_team.example.csv`.

## How the expected points are made (`R/model.R`)

1. **Form**: each past game's PIR, adjusted for how much PIR that opponent usually gives away.
   Recent games count more: a game 6 rounds ago counts half.
2. **Shrinkage**: the form is pulled toward the position average as if the player had also
   played 4 average games. A hot two-game start doesn't fool it.
3. **Chance to play**: the share of his team's last 6 games in which he got minutes. A player
   listed OUT gets 0; a doubtful one gets half.
4. **Matchup**: the next opponent's PIR allowed (shrunk) and home or away.

Expected points = chance to play × form × matchup, summed over his games in the round.
The squad comes from an integer programme (`R/optimise.R`, lpSolve).

## Data

- Box scores, schedule and rosters: the EuroLeague's public live API (`api-live.euroleague.net`, `live.euroleague.net/api`).
- Injuries: RotoWire's EuroLeague injury report, fetched twice a week for personal use.

## Run it locally

```r
Rscript run.R   # then open docs/index.html
```
