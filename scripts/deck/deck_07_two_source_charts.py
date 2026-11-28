"""Two-source framing charts: equations, 2026 leaderboard (stuff + talent), Valdez waterfall,
Valdez by edge, league scatter."""
import sys
from pathlib import Path
import numpy as np
import pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

D = Path(sys.argv[1]) if len(sys.argv) > 1 else Path("output/deck"); OUT = D / "figures"; OUT.mkdir(parents=True, exist_ok=True)
plt.rcParams.update({"font.family": "Arial", "font.size": 11, "axes.spines.top": False,
                     "axes.spines.right": False, "axes.edgecolor": "#999999",
                     "axes.labelcolor": "#595959", "xtick.color": "#595959", "ytick.color": "#595959"})
BAR, RED, GRAY, TEAL, ORANGE = "#4F7CAC", "#F44A53", "#999999", "#5FB9B3", "#FF8800"
l = pd.read_csv(D / "lb2026.csv")
l["total"] = l.framing_runs + l.stuff_runs
v = pd.read_csv(D / "valdez_2026_pitches.csv")
cal = pd.read_csv(D / "calibration_edge.csv")


def save(fig, name):
    fig.savefig(OUT / name, dpi=200, bbox_inches="tight", facecolor="white"); plt.close(fig)


# 1. Equations: two sources.
plt.rcParams["mathtext.fontset"] = "cm"
lines = [
    r"$\mathrm{Stuff}_P=\sum_{i\in P}\left[\mathrm{logit}^{-1}(\hat{\eta}^{\,\mathrm{pitch}}_i)-\mathrm{logit}^{-1}(\hat{\eta}^{\,\mathrm{pitch}}_i\,|\,\theta_i\rightarrow\bar{\theta}_{t(i)})\right]\cdot RV(\mathrm{count}_i)$",
    r"$\mathrm{Talent}_P=\sum_{i\in P}\left[\mathrm{logit}^{-1}(\hat{\eta}_i)-\mathrm{logit}^{-1}(\hat{\eta}_i-a_{P}-b_{P,t(i)})\right]\cdot RV(\mathrm{count}_i)$",
    r"$\mathrm{Framing}_P=\mathrm{Stuff}_P+\mathrm{Talent}_P,\qquad RV(b,s)=v(b{+}1,s)-v(b,s{+}1)$",
]
fig = plt.figure(figsize=(10, 2.0))
for i, ln in enumerate(lines):
    fig.text(0.0, 1 - (i + 0.5) / 3, ln, fontsize=16, va="center")
save(fig, "eq_two_sources.png")
plt.rcParams["mathtext.fontset"] = "dejavusans"

# 2. 2026 leaderboard, sorted by talent: stacked talent + stuff, total marker.
l = l.sort_values("framing_runs", ascending=False).reset_index(drop=True)
rows = pd.concat([l.head(8), l.tail(8)]).iloc[::-1]
fig, ax = plt.subplots(figsize=(6.4, 5.0))
y = np.arange(len(rows))
ax.barh(y, rows.framing_runs, height=0.62, color=[BAR if x >= 0 else RED for x in rows.framing_runs], label="Latent talent runs")
left = np.where(np.sign(rows.stuff_runs) == np.sign(rows.framing_runs), rows.framing_runs, 0)
ax.barh(y, rows.stuff_runs, left=left, height=0.62, color=TEAL, label="Stuff runs")
ax.scatter(rows.total, y, color="black", s=22, zorder=3, label="Total (stuff + talent)")
ax.set_yticks(y, [f"{n}  (#{r})" for n, r in zip(rows.name, rows["rank"])], fontsize=9)
for t in ax.get_yticklabels():
    if t.get_text().startswith("Framber Valdez"):
        t.set_fontweight("bold"); t.set_color(RED)
ax.axhline(7.5, color="#CCCCCC", lw=0.8, ls="--")
ax.axvline(0, color=GRAY, lw=0.8)
ax.set_xlabel("2026 runs (positive = runs saved); rank by latent talent of 305")
ax.legend(frameon=False, loc="upper center", bbox_to_anchor=(0.45, -0.12), ncol=3, fontsize=9)
save(fig, "lb2026_two_sources.png")

# 3. Valdez waterfall: trait-by-trait stuff, then talent, then total.
names = {"x0_arm": "Release side", "extension": "Extension", "z0": "Release height", "ind_vert_break": "Sink (low IVB)",
         "horiz_break_arm": "Arm-side run", "drag": "Drag", "release_speed": "Velocity"}
traits = v[list(names)].sum().sort_values(ascending=False)
stuff_total = v["all"].sum()
# 2026 baseline: the trait contributions are against the 2021-25 average pitch of each type; the
# adjustment moves zero to the 2026 average pitch of that type (deck_03_stuff_runs.R).
st_type = pd.read_csv(D / "stuff_runs_type_2026.csv")
vt = st_type[st_type.pitcher == 664285]
adjust = float(vt.stuff_runs.sum() - vt.stuff_runs_raw.sum())
stuff_total = stuff_total + adjust
traits["baseline"] = adjust
names["baseline"] = "2026 baseline"
talent = float(l.loc[l.name == "Framber Valdez", "framing_runs"].iloc[0])
labels = [names[k] for k in traits.index] + ["Stuff total", "Latent talent", "Total framing"]
vals = list(traits.values) + [stuff_total, talent, stuff_total + talent]
fig, ax = plt.subplots(figsize=(8.6, 4.0))
cum = 0
for i, (lab, val) in enumerate(zip(labels, vals)):
    if lab in ("Stuff total", "Total framing"):
        bottom, h, col = 0, val, (TEAL if lab == "Stuff total" else ("black" if val >= 0 else "#595959"))
        if lab == "Stuff total": cum = val
    elif lab == "Latent talent":
        bottom, h, col = cum, val, RED
        cum += val
    else:
        bottom, h, col = cum, val, (TEAL if val >= 0 else ORANGE)
        cum += val
    ax.bar(i, h, bottom=bottom, color=col, width=0.65)
    top = bottom + h if h >= 0 else bottom
    ax.text(i, (bottom + h) + (0.06 if h >= 0 else -0.06), f"{val:+.2f}", ha="center", va="bottom" if h >= 0 else "top",
            fontsize=9, fontweight="bold", color=RED if val < 0 else "black")
ax.axhline(0, color=GRAY, lw=0.8)
ax.set_xticks(range(len(labels)), labels, rotation=30, ha="right", fontsize=9)
ax.set_ylabel("2026 framing runs")
ax.axvline(len(traits) - 0.5, color="#CCCCCC", lw=0.8, ls="--")
ax.set_ylim(-0.6, 2.4)
save(fig, "valdez_waterfall.png")

# 4. Valdez by edge: stuff runs, and strike rate vs expectation relative to the 2026 league gap.
league = cal[cal.season == 2026].set_index("edge")
league_gap = league.strike - league.expected
order = ["arm", "glove", "top", "bottom"]; lab = ["Arm side", "Glove side", "Top", "Bottom"]
e = v.groupby("edge").agg(n=("all", "size"), stuff=("all", "sum"), strike=("is_strike", "mean"), exp=("expected", "mean"))
gap = [100 * ((e.loc[o, "strike"] - e.loc[o, "exp"]) - league_gap[o]) for o in order]
fig, axes = plt.subplots(1, 2, figsize=(8.6, 3.6))
b = axes[0].bar(lab, [e.loc[o, "stuff"] for o in order], color=TEAL, width=0.6)
for r, o in zip(b, order):
    axes[0].text(r.get_x() + r.get_width() / 2, r.get_height() + 0.01, f"+{e.loc[o, 'stuff']:.2f}", ha="center", va="bottom", fontsize=9, fontweight="bold")
axes[0].set_title("Stuff runs by edge", fontweight="bold", color="black"); axes[0].set_ylim(0, 0.75)
b = axes[1].bar(lab, gap, color=[RED if g < 0 else BAR for g in gap], width=0.6)
for r, g in zip(b, gap):
    axes[1].text(r.get_x() + r.get_width() / 2, g + (0.4 if g >= 0 else -0.4), f"{g:+.0f}", ha="center",
                 va="bottom" if g >= 0 else "top", fontsize=10, fontweight="bold", color=RED if g < 0 else "black")
axes[1].axhline(0, color=GRAY, lw=0.8)
axes[1].set_title("Strikes vs expected, minus league (pts)", fontweight="bold", color="black"); axes[1].set_ylim(-19, 8)
for ax in axes: ax.tick_params(axis="x", labelsize=9)
fig.text(0.0, -0.04, "n = " + ", ".join(f"{a} {int(e.loc[o, 'n'])}" for a, o in zip(lab, order)) + " border pitches",
         fontsize=8, color="#595959")
save(fig, "valdez_edges.png")

# 5. League scatter: stuff vs latent talent, Valdez labeled.
fig, ax = plt.subplots(figsize=(6.2, 4.3))
other = l[l.name != "Framber Valdez"]
ax.scatter(other.stuff_runs, other.framing_runs, s=16, color=BAR, alpha=0.55, edgecolor="none")
r0 = l[l.name == "Framber Valdez"].iloc[0]
ax.scatter([r0.stuff_runs], [r0.framing_runs], s=70, color=RED, zorder=3)
ax.annotate("Framber Valdez", (r0.stuff_runs, r0.framing_runs), (r0.stuff_runs - 1.75, r0.framing_runs - 0.05),
            color=RED, fontweight="bold", fontsize=10)
bb = np.polyfit(l.stuff_runs, l.framing_runs, 1); xs = np.linspace(l.stuff_runs.min(), l.stuff_runs.max(), 10)
ax.plot(xs, np.polyval(bb, xs), color=GRAY, lw=1.2, ls="--")
rr = l[["stuff_runs", "framing_runs"]].corr().iloc[0, 1]
ax.text(0.02, 0.04, f"r = {rr:.2f}  (n = {len(l)})", transform=ax.transAxes, color=RED, fontweight="bold")
ax.axhline(0, color="#DDDDDD", lw=0.8); ax.axvline(0, color="#DDDDDD", lw=0.8)
ax.set_xlabel("2026 stuff runs"); ax.set_ylabel("2026 latent talent runs")
save(fig, "scatter_two_sources.png")
print("ok", traits.round(2).to_dict(), round(stuff_total, 2), gap)
