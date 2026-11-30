"""Power 4 (+ Notre Dame) football, 2026: wins above what roster spend predicts.

Fits a straight line of wins on estimated roster spend across all 68 teams, then
scores each team as actual wins minus expected wins.

Args: spend_csv standings_dir repo_dir out_dir
  spend_csv     Baratelli compilation of The Athletic's Sept 2026 survey (midpoints)
  standings_dir ESPN standings JSON, one file per conference group
  repo_dir      app repo (data/team_config.csv + www/ logos)
  out_dir       where charts, table, and any downloaded logos go
"""
import json
import sys
import urllib.request
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.offsetbox import AnnotationBbox, OffsetImage
from PIL import Image

spend_csv, standings_dir, repo_dir, out_dir = map(Path, sys.argv[1:5])

# These 13 ACC values come from NIL-NCAA.com's model (flat $15.6M rev share), not the survey.
MODELED_ACC = {"North Carolina", "NC State", "Louisville", "SMU", "Virginia Tech", "Pittsburgh",
               "Georgia Tech", "Syracuse", "Duke", "Virginia", "California", "Stanford", "Wake Forest"}
CONF_ABBR = {"SEC": "SEC", "Big Ten": "B1G", "ACC": "ACC", "Big 12": "B12", "Independent": "Ind"}

# ---- load + join --------------------------------------------------------------
spend = pd.read_csv(spend_csv, comment="#")
spend["team"] = spend.school.replace({"Miami (FL)": "Miami"})

records = []
for f in sorted(standings_dir.glob("*.json")):
    for e in json.loads(f.read_text())["standings"]["entries"]:
        overall = next(s for s in e["stats"] if s["name"] == "overall")["displayValue"]
        wins, losses = map(int, overall.split("-")[:2])
        records.append({"team": e["team"]["location"], "wins": wins, "losses": losses,
                        "espn_logo": e["team"]["logos"][0]["href"]})
records = pd.DataFrame(records)

config = pd.read_csv(repo_dir / "data/team_config.csv")[["team_name", "logo"]].drop_duplicates()
df = (spend.merge(records, on="team", how="inner", validate="1:1")
           .merge(config, left_on="team", right_on="team_name", how="left"))
assert len(df) == len(spend), f"unmatched: {set(spend.team) - set(df.team)}"

# Teams outside the app (Notre Dame) get ESPN's logo, cached next to the outputs.
logo_cache = out_dir / "logos"
logo_cache.mkdir(exist_ok=True)


def logo_path(row):
    if isinstance(row.logo, str) and (repo_dir / "www" / row.logo).exists():
        return repo_dir / "www" / row.logo
    path = logo_cache / f"{row.team.lower().replace(' ', '-')}.png"
    if not path.exists():
        urllib.request.urlretrieve(row.espn_logo, path)
    return path


df["logo_path"] = df.apply(logo_path, axis=1)
df["spend_m"] = df.est_spend_usd / 1e6
df["modeled"] = df.team.isin(MODELED_ACC)

slope, intercept = np.polyfit(df.spend_m, df.wins, 1)
r_squared = np.corrcoef(df.spend_m, df.wins)[0, 1] ** 2
df["expected_wins"] = intercept + slope * df.spend_m
df["wins_above_expected"] = df.wins - df.expected_wins
df = df.sort_values(["wins_above_expected", "spend_m"], ascending=[False, True]).reset_index(drop=True)

table = df.assign(record=df.wins.astype(str) + "-" + df.losses.astype(str),
                  spend_source=np.where(df.modeled, "NIL-NCAA model", "Athletic survey"))
table = table[["team", "conference", "est_spend_usd", "spend_source", "record",
               "expected_wins", "wins_above_expected"]].round(2)
table.insert(0, "rank", range(1, len(table) + 1))
table.to_csv(out_dir / "p4_wins_above_expected_2026.csv", index=False)


# ---- drawing helpers -------------------------------------------------------------
def load_logo(path, px=90):
    """Trim padding around the logo so every mark renders at the same size."""
    im = Image.open(path).convert("RGBA")
    arr = np.asarray(im)
    alpha = arr[..., 3]
    if alpha.min() == 255:
        alpha = np.where(arr[..., :3].min(axis=2) > 245, 0, 255)
    ys, xs = np.nonzero(alpha)
    im = im.crop((xs.min(), ys.min(), xs.max() + 1, ys.max() + 1))
    im.thumbnail((px, px), Image.LANCZOS)
    return np.asarray(im)


def add_logo(ax, path, x, y, zoom):
    ax.add_artist(AnnotationBbox(OffsetImage(load_logo(path), zoom=zoom), (x, y),
                                 frameon=False, zorder=3))


INK, MUTED, GRID = "#1f2328", "#6e7781", "#e6e8eb"
ABOVE, BELOW = "#1a7f5a", "#b3453b"
SOURCE_NOTE = ("Spend: midpoint of estimated range, The Athletic roster-budget survey (Sept 2026) via Baratelli "
               "Institute. Estimates, not school disclosures.\n* 13 ACC teams use NIL-NCAA.com model values instead "
               "of survey figures (flat $15.6M revenue share), so treat their spend as rougher.\n"
               "Records: ESPN, 2026 regular season (12 games). Expected wins from a straight-line fit across all "
               f"68 teams (R² = {r_squared:.2f}). Ignores schedule strength.").replace("$", "\\$")

# ---- chart 1: ranked wins above expected ---------------------------------------
fig, ax = plt.subplots(figsize=(11, 25), dpi=170)
y = np.arange(len(df))[::-1]
colors = np.where(df.wins_above_expected >= 0, ABOVE, BELOW)
ax.hlines(y, 0, df.wins_above_expected, color=colors, lw=3, alpha=0.35, zorder=1)
ax.axvline(0, color=MUTED, lw=1, zorder=1)

for yi, row, color in zip(y, df.itertuples(), colors):
    add_logo(ax, row.logo_path, row.wins_above_expected, yi, zoom=0.22)
    sign = "+" if row.wins_above_expected >= 0 else "−"
    star = "*" if row.modeled else ""
    label = (f"{sign}{abs(row.wins_above_expected):.1f}   {row.wins}-{row.losses} vs "
             f"{row.expected_wins:.1f} exp, \\${row.spend_m:.1f}M{star}")
    offset, ha = (0.4, "left") if row.wins_above_expected >= 0 else (-0.4, "right")
    ax.text(row.wins_above_expected + offset, yi, label, va="center", ha=ha, fontsize=8, color=INK)

ax.set_yticks(y, [f"{t}  ({CONF_ABBR[c]})" for t, c in zip(df.team, df.conference)],
              fontsize=9, color=INK)
ax.tick_params(axis="y", length=0)
ax.tick_params(axis="x", colors=MUTED, labelsize=9)
ax.set_xlim(df.wins_above_expected.min() - 4.6, df.wins_above_expected.max() + 4.6)
ax.set_ylim(-0.7, len(df) - 0.3)
ax.set_xlabel("Wins above (+) or below (−) what roster spend predicts", color=MUTED, fontsize=10)
for side in ("top", "right", "left"):
    ax.spines[side].set_visible(False)
ax.spines["bottom"].set_color(GRID)
fig.suptitle("Power 4 football: who did the most with their roster budget in 2026", x=0.02, ha="left",
             y=0.996, fontsize=16, fontweight="bold", color=INK)
fig.text(0.02, 0.977, f"All 67 Power 4 teams plus Notre Dame. Each extra \\$1M in roster spend bought about "
         f"{slope:.2f} wins.", fontsize=10.5, color=MUTED)
fig.text(0.02, 0.006, SOURCE_NOTE, fontsize=7.5, color=MUTED, va="bottom")
fig.subplots_adjust(left=0.2, right=0.98, top=0.965, bottom=0.04)
fig.savefig(out_dir / "p4_wins_above_expected_2026.png", facecolor="white")
plt.close(fig)

# ---- chart 2: spend vs wins with the fitted line -------------------------------
fig, ax = plt.subplots(figsize=(13, 9), dpi=200)
xs = np.linspace(df.spend_m.min() - 1, df.spend_m.max() + 1, 50)
ax.plot(xs, intercept + slope * xs, color=MUTED, lw=1.2, ls="--", zorder=1)
label_x = 45.5
ax.text(label_x, intercept + slope * label_x + 0.3, "expected wins for spend", color=MUTED,
        fontsize=9, ha="center", va="bottom", rotation=6)

dup_rank = df.groupby(["spend_m", "wins"]).cumcount()
dup_size = df.groupby(["spend_m", "wins"]).team.transform("size")
df["plot_x"] = df.spend_m + (dup_rank - (dup_size - 1) / 2) * 0.9
for row in df.itertuples():
    color = ABOVE if row.wins_above_expected >= 0 else BELOW
    ax.vlines(row.spend_m, row.expected_wins, row.wins, color=color, lw=1.6, alpha=0.3, zorder=1)
    add_logo(ax, row.logo_path, row.plot_x, row.wins, zoom=0.2)

ax.set_xlabel("Estimated 2026 roster spend, revenue share + NIL (\\$M)", color=MUTED, fontsize=10)
ax.set_ylabel("2026 regular-season wins", color=MUTED, fontsize=10)
ax.set_xlim(df.spend_m.min() - 2, df.spend_m.max() + 2)
ax.set_ylim(-0.5, 12.8)
ax.set_yticks(range(0, 13, 2))
ax.grid(axis="y", color=GRID, lw=0.8)
ax.set_axisbelow(True)
ax.tick_params(colors=MUTED, labelsize=9)
ax.tick_params(axis="y", length=0)
for side in ("top", "right", "left"):
    ax.spines[side].set_visible(False)
ax.spines["bottom"].set_color(GRID)
fig.suptitle("Power 4 football: roster spend vs wins, 2026", x=0.02, ha="left",
             fontsize=16, fontweight="bold", color=INK)
fig.text(0.02, 0.915, "Line = wins the spend predicts. Green stems: beat it. Red stems: fell short.",
         fontsize=10.5, color=MUTED)
fig.text(0.02, 0.012, SOURCE_NOTE, fontsize=7.5, color=MUTED, va="bottom")
fig.subplots_adjust(left=0.06, right=0.98, top=0.88, bottom=0.17)
fig.savefig(out_dir / "p4_spend_vs_wins_2026.png", facecolor="white")

print(f"slope={slope:.3f} wins per $1M, intercept={intercept:.2f}, R2={r_squared:.3f}")
print(table.to_string(index=False))
