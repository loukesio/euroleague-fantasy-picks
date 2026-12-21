# EuroLeague Fantasy helper

Twice a week a GitHub Action downloads the latest EuroLeague box scores, the schedule, the rosters
and the injury list. It then estimates every player's fantasy points (PIR) for the next round and
picks the squad with the most expected points that still follows the game's rules. The report,
with ggbasket-styled charts, is published on GitHub Pages from `docs/`.

**Squad builder** (`docs/app.html`): type your budget and get the best squad. You can also
lock players in, drop players, or keep your current squad with at most N changes. It solves the
same integer programme in the browser (`docs/pick.js`, javascript-lp-solver) on the latest
`docs/players.json`, which each run rewrites.

| When (UTC) | Why |
|---|---|
| Saturday 08:00 | the round is over: pull the results |
| Tuesday 10:00 | fresh injuries and picks before the deadline |
| by hand | *Actions → Fantasy picks → Run workflow*, for double-round weeks |

## Prices come from the game itself

Prices, injuries, chance to play and head coaches are read from the EuroLeague Fantasy
Challenge's own data (`fantaking-api.dunkest.com`, league 10). Reading them needs a login
token, kept as the encrypted repository secret `FANTASY_TOKEN`, or locally in
`~/.euroleague_fantasy_token`. It is only ever used to read. Prices change every round, so each
run saves them to `data/prices.csv` and adds them to `data/price_history.csv`.

If the token expires, the report says so. Log in on the fantasy site, copy the new token and run
`gh secret set FANTASY_TOKEN -R loukesio/euroleague-fantasy-picks`. Without a token the run
still works but ignores the budget.

The game's points are almost exactly 1.06 × PIR (checked against its own season averages),
so the model predicts PIR and converts it to fantasy points.

## Settings

Every run picks the best fresh squad for **100 credits**. In the game the budget grows as
your players gain value, but we deliberately rebuild around 100 each week.


- **`config.yml`**: the game's rules (4 guards, 4 forwards, 2 centers + 1 head coach;
  max 6 per club; starters in a 1-2-2 … 3-1-1 formation; captain ×2) and the model's knobs.
- **`data/my_team.csv`** (optional): your current squad (`player_id,name`). The picks then stay
  within `max_transfers` changes, and the report lists who to sell and buy.

## How the expected points are made (`R/model.R`)

1. **Form**: each past game's PIR, adjusted for how much PIR that opponent usually gives away.
   Recent games count more: a game 6 rounds ago counts half.
2. **Shrinkage**: the form is pulled toward the position average as if the player had also
   played 4 average games. A hot two-game start doesn't fool it.
3. **Chance to play**: the share of his team's last 6 games in which he got minutes, capped by
   the game's own chance-to-play. A player the game lists as injured gets 0.
4. **Matchup**: the next opponent's PIR allowed (shrunk) and home or away.

Expected points = chance to play × form × matchup, summed over his games in the round.
The squad comes from an integer programme (`R/optimise.R`, lpSolve).

## Data

- Box scores, schedule and rosters: the EuroLeague's public live API (`api-live.euroleague.net`, `live.euroleague.net/api`).
- Prices, availability, coaches: the EuroLeague Fantasy Challenge (read-only, with the login token).
- Injury reasons: RotoWire's EuroLeague injury report, fetched twice a week for personal use.

## Run it locally

```r
Rscript run.R   # then open docs/index.html
```
