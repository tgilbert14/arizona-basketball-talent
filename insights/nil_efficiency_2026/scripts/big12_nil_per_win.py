"""Big 12 football, 2026: estimated roster spend (rev share + NIL) per win.

Inputs
  spend CSV  : Baratelli Institute compilation of The Athletic's Sept 2026 survey (midpoints)
  standings  : ESPN public standings API JSON, 2026 regular season
  logos      : app logos in www/, mapped through data/team_config.csv
Outputs (to out_dir): big12_nil_per_win_2026.png, big12_nil_per_win_2026.csv
"""
import json
import sys
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.offsetbox import AnnotationBbox, OffsetImage
from PIL import Image

spend_csv, standings_json, repo_dir, out_dir = map(Path, sys.argv[1:5])

# ESPN short names -> names used in the spend table
ESPN_TO_SPEND = {"Oklahoma St": "Oklahoma State", "Arizona St": "Arizona State",
                 "Kansas St": "Kansas State"}

spend = pd.read_csv(spend_csv, comment="#")
spend = spend[spend.conference == "Big 12"]

entries = json.loads(standings_json.read_text())["standings"]["entries"]
records = []
for e in entries:
    stats = {s["name"]: s for s in e["stats"]}
    w, l = stats["overall"]["displayValue"].split("-")[:2]
    name = e["team"]["shortDisplayName"]
    records.append({"school": ESPN_TO_SPEND.get(name, name), "wins": int(w), "losses": int(l)})
records = pd.DataFrame(records)

config = pd.read_csv(repo_dir / "data/team_config.csv")
config = config[config.conference == "Big 12"][["team_name", "logo"]].drop_duplicates()

df = (spend.merge(records, on="school", how="left", validate="1:1")
           .merge(config, left_on="school", right_on="team_name", how="left"))
missing = df[df.wins.isna() | df.logo.isna()]
if not missing.empty:
    sys.exit(f"Unmatched teams: {missing.school.tolist()}")

df["spend_m"] = df.est_spend_usd / 1e6
df["m_per_win"] = df.spend_m / df.wins
df = df.sort_values("m_per_win").reset_index(drop=True)

# ---- data table -------------------------------------------------------------
table = df.assign(record=df.wins.astype(str) + "-" + df.losses.astype(str))[
    ["school", "est_spend_usd", "record", "m_per_win"]]
table = table.rename(columns={"school": "team", "est_spend_usd": "est_nil_spend_usd",
                              "m_per_win": "est_spend_per_win_musd"})
table["est_spend_per_win_musd"] = table.est_spend_per_win_musd.round(2)
table.to_csv(out_dir / "big12_nil_per_win_2026.csv", index=False)


# ---- plot -------------------------------------------------------------------
def load_logo(path, px=90):
    """Trim padding around the logo so every mark renders at the same size."""
    im = Image.open(path).convert("RGBA")
    arr = np.asarray(im)
    alpha = arr[..., 3]
    if alpha.min() == 255:  # no transparency: treat near-white as background
        alpha = np.where(arr[..., :3].min(axis=2) > 245, 0, 255)
    ys, xs = np.nonzero(alpha)
    im = im.crop((xs.min(), ys.min(), xs.max() + 1, ys.max() + 1))
    im.thumbnail((px, px), Image.LANCZOS)
    return np.asarray(im)


INK, MUTED, GRID = "#1f2328", "#6e7781", "#e6e8eb"
fig, ax = plt.subplots(figsize=(10, 9), dpi=200)
y = np.arange(len(df))[::-1]  # most efficient on top
median = df.m_per_win.median()

ax.hlines(y, 0, df.m_per_win, color=GRID, lw=1.5, zorder=1)
ax.axvline(median, color=MUTED, lw=1, ls="--", zorder=1)
ax.text(median, len(df) - 0.35, f"Big 12 median \\${median:.1f}M/win", color=MUTED,
        fontsize=8.5, ha="center", va="bottom")

for yi, row in zip(y, df.itertuples()):
    logo = OffsetImage(load_logo(repo_dir / "www" / row.logo), zoom=0.30)
    ax.add_artist(AnnotationBbox(logo, (row.m_per_win, yi), frameon=False, zorder=3))
    ax.text(row.m_per_win + 0.32, yi,
            f"\\${row.m_per_win:.1f}M/win   {row.wins}-{row.losses}, \\${row.spend_m:.1f}M est.",
            va="center", fontsize=8.5, color=INK,
            bbox=dict(facecolor="white", edgecolor="none", pad=1))

ax.set_yticks(y, df.school, fontsize=10, color=INK)
ax.set_xlim(0, df.m_per_win.max() + 2.6)
ax.set_ylim(-0.7, len(df) - 0.1)
ax.set_xlabel("Estimated roster spend per win ($M)  ·  lower = more wins per dollar",
              color=MUTED, fontsize=9.5)
ax.tick_params(axis="x", colors=MUTED, labelsize=9)
ax.tick_params(axis="y", length=0)
for side in ("top", "right", "left"):
    ax.spines[side].set_visible(False)
ax.spines["bottom"].set_color(GRID)

fig.suptitle("Big 12 football: what each win cost in 2026", x=0.02, ha="left",
             fontsize=15, fontweight="bold", color=INK)
fig.text(0.02, 0.925, "Estimated roster spend (revenue share + third-party NIL) ÷ 2026 regular-season wins",
         fontsize=10, color=MUTED)
fig.text(0.02, 0.015,
         "Spend: midpoint of estimated range, The Athletic roster-budget survey (Sept 2026) via Baratelli Institute. "
         "Estimates, not school disclosures.\nRecords: ESPN, 2026 regular season (12 games). "
         "Excludes conference title game and bowls.",
         fontsize=7.5, color=MUTED, va="bottom")
fig.subplots_adjust(left=0.16, right=0.98, top=0.9, bottom=0.1)
fig.savefig(out_dir / "big12_nil_per_win_2026.png", facecolor="white")
print(table.to_string(index=False))
