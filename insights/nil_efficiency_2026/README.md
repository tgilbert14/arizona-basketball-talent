# Roster spend vs wins, 2026 football

Side analysis, not part of the app yet. The question: which Power 4 teams got
the most wins out of their roster budget this season?

## What's here

| File | What it shows |
|---|---|
| `p4_wins_above_expected_2026.png` / `.csv` | All 67 Power 4 teams plus Notre Dame, ranked by wins above what their roster spend predicts |
| `p4_spend_vs_wins_2026.png` | Scatter of spend vs wins with the fitted line, logos as points |
| `big12_wins_above_expected_2026.png` / `.csv` | Same idea, Big 12 only (line fit within the Big 12) |
| `big12_spend_vs_wins_2026.png` | Big 12 scatter |
| `big12_nil_per_win_2026.png` / `.csv` | Big 12 estimated spend per win (first pass; penalizes big spenders, see below) |

## How it works

- **Roster spend** = school revenue share + third-party NIL for the football
  roster. It does not include coaching salaries, scholarships, or other sports.
- **Expected wins** come from a straight line of wins on spend across the teams
  in the chart. **Wins above expected** = actual wins minus that line.
- We moved away from spend per win because wins cap at 12, so a $40M team can
  never look efficient on that metric even at 11-1.

## Data sources

- `data/p4_football_roster_spend_2026_estimates.csv`: midpoints of estimated
  ranges from The Athletic's Sept 2026 roster-budget survey (about 70 anonymous
  sources), as compiled by the
  [Baratelli Institute](https://baratelliinstitute.com/college-football-payroll-by-school.html).
  These are estimates, not school disclosures. No school publishes this.
- 13 ACC teams (all but Miami, Clemson, Florida State, Boston College) use
  NIL-NCAA.com model values instead of survey figures. They assume a flat $15.6M
  revenue share, so their spend is rougher. Marked with `*` on charts and in the
  `spend_source` column.
- `data/espn_standings/`: ESPN public standings API, pulled Nov 30, 2026, after
  the 12-game regular season. Group ids: 1 ACC, 4 Big 12, 5 Big Ten, 8 SEC,
  18 Independents.
- Logos come from `www/`. Notre Dame isn't in the app, so its ESPN logo is
  cached in `logos/`.

## Caveats

- Spend explains little: R² is about 0.17 across the Power 4 and 0.14 in the
  Big 12. Coaching, development, and roster continuity matter more.
- No schedule-strength adjustment. A 9-3 in the SEC and a 9-3 in the ACC count
  the same.
- Regular season only. Conference title games and bowls aren't counted.

## Rebuild

Python 3 with `pandas`, `matplotlib`, `pillow`. Run from the repo root:

```bash
T=insights/nil_efficiency_2026
# optional: refresh records
for g in 1 4 5 8 18; do
  curl -s "https://site.api.espn.com/apis/v2/sports/football/college-football/standings?group=$g&season=2026" \
    > $T/data/espn_standings/group_$g.json
done
python3 $T/scripts/big12_nil_per_win.py $T/data/p4_football_roster_spend_2026_estimates.csv $T/data/espn_standings/group_4.json . $T
python3 $T/scripts/big12_wins_above_expected.py $T/big12_nil_per_win_2026.csv . $T
python3 $T/scripts/p4_wins_above_expected.py $T/data/p4_football_roster_spend_2026_estimates.csv $T/data/espn_standings . $T
```

## Should this go in the app?

Open question, tracked in `docs/ROADMAP.md`. It would fit next to Talent vs
Results as a "budget vs results" view. Before doing that, it's worth deciding
whether the spend estimates are solid enough to show, how to refresh them each
season, and whether to port the scripts to R to match the rest of the app.
