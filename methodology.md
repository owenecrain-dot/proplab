### What this app does

PropLab sets an opening line and price for NFL player props the way a sportsbook's pricing model would, **before any betting market information exists**. It covers passing yards, rushing yards, receiving yards and receptions. It is built for a trader at a small sportsbook, prediction market or pick'em operator who must post hundreds of props a week and cannot afford a licensed odds feed.

### How a line is built

1. **Usage share.** The player's share of his team's attempts, carries or targets, recency-weighted (6-game half-life, up to 24 games). It is shrunk toward the league average for his position so small samples don't produce extreme numbers.
2. **Team volume.** The team's recent volume, adjusted for how much volume the opponent allows (50% weight) and for game script. Our own team-strength rating (recency-weighted point differential plus 1.5 points home field) projects the margin. Teams projected to trail pass more and run less.
3. **Efficiency.** Completion or catch rate and yards per completion, catch or carry, shrunk toward position averages and adjusted for the opponent's defense (50% weight). Wind above 10 mph reduces passing efficiency by 0.6% per mph, capped at a 15% cut.
4. **Simulation.** 10,000 simulated games: opportunities from a negative binomial, successes from a binomial, yards from a gamma distribution. This captures the right skew of real yardage. Each simulated game also draws its own expected volume (±20%) and efficiency (±12%), because we never know a player's true role exactly. This was added after the backtest showed the model was overconfident in the tails.
5. **Line and price.** The line is the half point next to the **median** of the simulated outcomes that splits them closest to 50/50, and it cannot push. For whole-number props like receptions, this choice matters: always rounding up left the over hitting only 37% of the time in the backtest. Fair odds come from the simulated probabilities, and the hold slider adds the book's margin proportionally to both sides.

### What is deliberately excluded

Market information: other books' lines, betting action, limits and liability management. The game environment comes from our own team ratings, not the Vegas spread or total.

### Data

* **nflverse** (via `nflreadr`): weekly player stats and schedules, regular season only, five most recent seasons. Includes recorded kickoff wind for games already played.
* **Open-Meteo**: free hourly forecast of kickoff wind for upcoming outdoor games.

### Guarding against fooling ourselves

* **No look-ahead.** Every projection uses only games *before* the selected week. The backtest prices each week walk-forward.
* **Validation.** Backtest on the last full season: the over should hit about 50% at our lines, model error is compared to a naive recent-average line, and a calibration chart checks predicted probabilities.

### Limitations

* Assumes the player plays a normal snap count. Injuries and role changes are only captured through the "teammates ruled out" control.
* Rookies and players new to a team have little history, so they lean heavily on position averages.
* Week 1 relies on last season's rosters and usage.
* Touchdowns, longest-play props and correlations between players (same-game parlays) are not modeled.
* Stadium locations for the forecast assume home stadiums, so international and neutral-site games are approximate.
* For education only. This is not betting advice.
