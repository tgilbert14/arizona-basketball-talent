"""Big 12 football, 2026: wins above what roster spend predicts.

Fits a straight line of wins on estimated roster spend across the 16 Big 12 teams,
then measures each team's distance from that line (actual wins - expected wins).
Input is the table written by big12_nil_per_win.py.
Outputs: big12_wins_above_expected_2026.png, big12_spend_vs_wins_2026.png,
         big12_wins_above_expected_2026.csv
"""
import sys
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.offsetbox import AnnotationBbox, OffsetImage
from PIL import Image

table_csv, repo_dir, out_dir = map(Path, sys.argv[1:4])

df = pd.read_csv(table_csv)
df["wins"] = df.record.str.split("-").str[0].astype(int)
df["spend_m"] = df.est_nil_spend_usd / 1e6

config = pd.read_csv(repo_dir / "data/team_config.csv")
config = config[config.conference == "Big 12"][["team_name", "logo"]].drop_duplicates()
df = df.merge(config, left_on="team", right_on="team_name", how="left", validate="1:1")
assert df.logo.notna().all(), "missing logo"

slope, intercept = np.polyfit(df.spend_m, df.wins, 1)
r_squared = np.corrcoef(df.spend_m, df.wins)[0, 1] ** 2
df["expected_wins"] = intercept + slope * df.spend_m
df["wins_above_expected"] = df.wins - df.expected_wins
df = df.sort_values("wins_above_expected", ascending=False).reset_index(drop=True)

df[["team", "est_nil_spend_usd", "record", "expected_wins", "wins_above_expected"]].round(2).to_csv(
    out_dir / "big12_wins_above_expected_2026.csv", index=False)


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


def add_logo(ax, logo_file, x, y, zoom=0.30):
    img = OffsetImage(load_logo(repo_dir / "www" / logo_file), zoom=zoom)
    ax.add_artist(AnnotationBbox(img, (x, y), frameon=False, zorder=3))


def clean_axes(ax):
    for side in ("top", "right", "left"):
        ax.spines[side].set_visible(False)
    ax.spines["bottom"].set_color(GRID)
    ax.tick_params(axis="x", colors=MUTED, labelsize=9)


INK, MUTED, GRID = "#1f2328", "#6e7781", "#e6e8eb"
ABOVE, BELOW = "#1a7f5a", "#b3453b"
SOURCE_NOTE = ("Spend: midpoint of estimated range, The Athletic roster-budget survey (Sept 2026) via Baratelli "
               "Institute. Estimates, not school disclosures.\nRecords: ESPN, 2026 regular season (12 games). "
               f"Expected wins from a straight-line fit across all 16 Big 12 teams (R² = {r_squared:.2f}).")

# ---- chart 1: ranked wins above expected ------------------------------------
fig, ax = plt.subplots(figsize=(10, 9), dpi=200)
y = np.arange(len(df))[::-1]
colors = np.where(df.wins_above_expected >= 0, ABOVE, BELOW)
ax.hlines(y, 0, df.wins_above_expected, color=colors, lw=3, alpha=0.35, zorder=1)
ax.axvline(0, color=MUTED, lw=1, zorder=1)

for yi, row, color in zip(y, df.itertuples(), colors):
    add_logo(ax, row.logo, row.wins_above_expected, yi)
    sign = "+" if row.wins_above_expected >= 0 else "−"
    label = (f"{sign}{abs(row.wins_above_expected):.1f}   {row.record} vs "
             f"{row.expected_wins:.1f} expected, \\${row.spend_m:.1f}M")
    offset, ha = (0.45, "left") if row.wins_above_expected >= 0 else (-0.45, "right")
    ax.text(row.wins_above_expected + offset, yi, label, va="center", ha=ha, fontsize=8.5, color=INK)

ax.set_yticks(y, df.team, fontsize=10, color=INK)
ax.tick_params(axis="y", length=0)
ax.set_xlim(df.wins_above_expected.min() - 4.6, df.wins_above_expected.max() + 4.6)
ax.set_ylim(-0.7, len(df) - 0.3)
ax.set_xlabel("Wins above (+) or below (−) what roster spend predicts", color=MUTED, fontsize=9.5)
clean_axes(ax)
fig.suptitle("Big 12 football: who did the most with their roster budget in 2026", x=0.02, ha="left",
             fontsize=15, fontweight="bold", color=INK)
fig.text(0.02, 0.925, f"Across the Big 12, each extra \\$1M in roster spend bought about {slope:.2f} wins",
         fontsize=10, color=MUTED)
fig.text(0.02, 0.015, SOURCE_NOTE, fontsize=7.5, color=MUTED, va="bottom")
fig.subplots_adjust(left=0.16, right=0.98, top=0.9, bottom=0.1)
fig.savefig(out_dir / "big12_wins_above_expected_2026.png", facecolor="white")
plt.close(fig)

# ---- chart 2: spend vs wins with the fitted line ----------------------------
fig, ax = plt.subplots(figsize=(10, 7.5), dpi=200)
xs = np.linspace(df.spend_m.min() - 1, df.spend_m.max() + 1, 50)
ax.plot(xs, intercept + slope * xs, color=MUTED, lw=1.2, ls="--", zorder=1)
ax.text(xs[-1] - 6, intercept + slope * (xs[-1] - 6) + 0.25, "expected wins for spend", color=MUTED,
        fontsize=8.5, ha="center", va="bottom", rotation=8)
# teams with identical spend and wins would stack; nudge them apart sideways
dup_rank = df.groupby(["spend_m", "wins"]).cumcount()
dup_size = df.groupby(["spend_m", "wins"]).team.transform("size")
df["plot_x"] = df.spend_m + (dup_rank - (dup_size - 1) / 2) * 0.9
for row in df.itertuples():
    color = ABOVE if row.wins_above_expected >= 0 else BELOW
    ax.vlines(row.spend_m, row.expected_wins, row.wins, color=color, lw=2, alpha=0.35, zorder=1)
    add_logo(ax, row.logo, row.plot_x, row.wins, zoom=0.26)

ax.set_xlabel("Estimated 2026 roster spend, revenue share + NIL (\\$M)", color=MUTED, fontsize=9.5)
ax.set_ylabel("2026 regular-season wins", color=MUTED, fontsize=9.5)
ax.set_xlim(df.spend_m.min() - 2, df.spend_m.max() + 2)
ax.set_ylim(2.5, 13)
ax.grid(axis="y", color=GRID, lw=0.8)
ax.set_axisbelow(True)
clean_axes(ax)
ax.spines["left"].set_visible(False)
ax.tick_params(axis="y", length=0, colors=MUTED, labelsize=9)
fig.suptitle("Big 12 football: roster spend vs wins, 2026", x=0.02, ha="left",
             fontsize=15, fontweight="bold", color=INK)
fig.text(0.02, 0.915, "Line = wins the spend predicts. Green stems: beat it. Red stems: fell short.",
         fontsize=10, color=MUTED)
fig.text(0.02, 0.015, SOURCE_NOTE, fontsize=7.5, color=MUTED, va="bottom")
fig.subplots_adjust(left=0.08, right=0.98, top=0.88, bottom=0.17)
fig.savefig(out_dir / "big12_spend_vs_wins_2026.png", facecolor="white")

print(f"slope={slope:.3f} wins per $1M, intercept={intercept:.2f}, R2={r_squared:.3f}")
print(df[["team", "record", "spend_m", "expected_wins", "wins_above_expected"]].round(2).to_string(index=False))
