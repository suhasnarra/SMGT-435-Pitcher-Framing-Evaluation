"""Charts and equation images for the framing deck (deck palette, Arial)."""
import sys
from pathlib import Path
import numpy as np
import pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Rectangle
from matplotlib.colors import TwoSlopeNorm, LinearSegmentedColormap

D = Path(sys.argv[1]) if len(sys.argv) > 1 else Path("output/deck")
OUT = D / "figures"
OUT.mkdir(parents=True, exist_ok=True)
plt.rcParams.update({"font.family": "Arial", "font.size": 11, "axes.spines.top": False,
                     "axes.spines.right": False, "axes.edgecolor": "#999999",
                     "axes.labelcolor": "#595959", "xtick.color": "#595959", "ytick.color": "#595959"})
BAR, RED, TEAL, BLUE = "#4F7CAC", "#F44A53", "#5FB9B3", "#3F7AAB"
DIV = LinearSegmentedColormap.from_list("div", [RED, "#F7F7F7", BAR])
SEQ = LinearSegmentedColormap.from_list("seq", ["#FFFFFF", "#CFE0F1", BAR, "#0B5394"])

HALF_W, R_BALL, MID, HALF_Z, BAND = 17 / 24 + 0.12, 0.12, 2.5, 0.9, 0.25


def zone(ax):
    """Rulebook zone (solid) and the +/- 3 in framing band (dashed) on an average batter."""
    for d, ls in ((0, "-"), (BAND, "--"), (-BAND, "--")):
        w, h = HALF_W + d, HALF_Z + R_BALL + d
        ax.add_patch(Rectangle((-w, MID - h), 2 * w, 2 * h, fill=False, ec="black",
                               lw=1.6 if d == 0 else 0.9, ls=ls))
    ax.set_aspect("equal")
    ax.set_xlim(-1.4, 1.4); ax.set_ylim(MID - 1.65, MID + 1.65)


def save(fig, name):
    fig.savefig(OUT / name, dpi=200, bbox_inches="tight", facecolor="white")
    plt.close(fig)


# 1. Model strike-probability surface by count.
s = pd.read_csv(D / "strike_surface.csv")
s["z"] = MID + s.zone_z * HALF_Z
fig, axes = plt.subplots(1, 3, figsize=(10, 4.3))
for ax, cnt in zip(axes, ["3-0", "0-0", "0-2"]):
    g = s[s["count"] == cnt].pivot(index="z", columns="plate_x", values="p")
    im = ax.pcolormesh(g.columns, g.index, g.values, cmap=SEQ, vmin=0, vmax=1, shading="auto")
    ax.contour(g.columns, g.index, g.values, levels=[0.5], colors=RED, linewidths=2)
    zone(ax)
    ax.set_title(f"{cnt} count", fontweight="bold", color="black")
axes[0].set_ylabel("Height (ft)"); axes[1].set_xlabel("Horizontal location (ft, catcher's view)")
cb = fig.colorbar(im, ax=axes, shrink=0.8, pad=0.02); cb.set_label("P(called strike)")
fig.text(0.13, 0.02, "Red line = 50% strike contour.  Solid box = rulebook zone; dashed = ±3 in framing band.",
         color=RED, fontsize=10, fontweight="bold")
save(fig, "heat_surface_count.png")

# 2. Four-seamer vs sinker surface (each at its own average traits), and the difference.
s2 = pd.read_csv(D / "surface_ff_si.csv"); s2["z"] = MID + s2.zone_z * HALF_Z
ff = s2[s2.pt == "FF"].pivot(index="z", columns="plate_x", values="p")
si = s2[s2.pt == "SI"].pivot(index="z", columns="plate_x", values="p")
fig, axes = plt.subplots(1, 3, figsize=(10, 4.3))
for ax, g, t in ((axes[0], ff, "Four-seamer (avg RHP)"), (axes[1], si, "Sinker (avg RHP)")):
    im = ax.pcolormesh(g.columns, g.index, g.values, cmap=SEQ, vmin=0, vmax=1, shading="auto")
    ax.contour(g.columns, g.index, g.values, levels=[0.5], colors=RED, linewidths=2)
    zone(ax); ax.set_title(t, fontweight="bold", color="black")
diff = si - ff
lim = np.nanmax(np.abs(diff.values))
im2 = axes[2].pcolormesh(diff.columns, diff.index, diff.values, cmap=DIV, norm=TwoSlopeNorm(0, -lim, lim), shading="auto")
zone(axes[2]); axes[2].set_title("Sinker − four-seam", fontweight="bold", color="black")
axes[1].set_xlabel("Horizontal location (ft, catcher's view)")
axes[0].set_ylabel("Height (ft)")
fig.colorbar(im2, ax=axes, shrink=0.8, pad=0.02).set_label("Δ P(strike)")
fig.text(0.13, 0.02, "RHP vs RHB, 0-0. RHP arm side is the left of each panel. Stuff shifts the expected call; this is credited to the pitch, not the pitcher.",
         color=RED, fontsize=9, fontweight="bold")
save(fig, "heat_ff_vs_si.png")

# 3. Strikes above expected on the border band: top-20 vs bottom-20 pitchers (arm side left).
f = pd.read_csv(D / "focus_pitches.csv")
f["z"] = MID + f.zone_z * HALF_Z
f["sae"] = f.is_strike - f.expected
bins_x = np.arange(-1.4, 1.41, 0.2); bins_z = np.arange(MID - 1.6, MID + 1.61, 0.2)


def sae_map(ax, d, title, min_n=25):
    hx = np.digitize(d.x_arm, bins_x) - 1; hz = np.digitize(d.z, bins_z) - 1
    grid = np.full((len(bins_z) - 1, len(bins_x) - 1), np.nan)
    for (i, j), g in d.groupby([hz, hx]):
        if 0 <= i < grid.shape[0] and 0 <= j < grid.shape[1] and len(g) >= min_n:
            grid[i, j] = g.sae.mean()
    im = ax.pcolormesh(bins_x, bins_z, grid, cmap=DIV, norm=TwoSlopeNorm(0, -0.25, 0.25))
    zone(ax); ax.set_title(title, fontweight="bold", color="black")
    ax.text(-1.35, MID - 1.6, "← arm side", color="#595959", fontsize=9)
    ax.text(0.55, MID - 1.6, "glove side →", color="#595959", fontsize=9)
    return im


fig, axes = plt.subplots(1, 2, figsize=(8.4, 4.6))
sae_map(axes[0], f[f.group == "top20"], "Top 20 pitchers (runs/1,000)")
im = sae_map(axes[1], f[f.group == "bottom20"], "Bottom 20 pitchers")
for ax in axes: ax.set_xlabel("Horizontal (ft), mirrored so arm side is left")
axes[0].set_ylabel("Height (ft)")
fig.colorbar(im, ax=axes, shrink=0.8, pad=0.02).set_label("Called-strike rate minus model expectation")
save(fig, "heat_sae_top_bottom.png")

fig, axes = plt.subplots(1, 2, figsize=(8.4, 4.6))
sae_map(axes[0], f[f.pitcher == 668678], "Zac Gallen (+13.9 runs)", min_n=12)
im = sae_map(axes[1], f[f.pitcher == 664285], "Framber Valdez (−18.4 runs)", min_n=12)
for ax in axes: ax.set_xlabel("Horizontal (ft), mirrored so arm side is left")
axes[0].set_ylabel("Height (ft)")
fig.colorbar(im, ax=axes, shrink=0.8, pad=0.02).set_label("Called-strike rate minus model expectation")
save(fig, "heat_sae_gallen_valdez.png")

# 4. Strikes above expected by edge, top-20 vs bottom-20.
e = pd.read_csv(D / "edge_gap.csv")
order = ["arm", "glove", "top", "bottom"]
labels = ["Arm side", "Glove side", "Top", "Bottom"]
fig, ax = plt.subplots(figsize=(6.2, 4))
x = np.arange(4); w = 0.38
for k, (grp, col, lab) in enumerate((("top20", BAR, "Top 20 pitchers"), ("bottom20", RED, "Bottom 20 pitchers"))):
    v = [100 * e[(e.group == grp) & (e.edge == o)].above.iloc[0] for o in order]
    ax.bar(x + (k - 0.5) * w, v, w, color=col, label=lab)
    for xi, vi in zip(x + (k - 0.5) * w, v):
        ax.text(xi, vi + (0.3 if vi >= 0 else -0.3), f"{vi:+.1f}", ha="center",
                va="bottom" if vi >= 0 else "top", fontsize=9, fontweight="bold", color=RED if vi < 0 else "black")
ax.axhline(0, color="#999999", lw=0.8)
ax.set_xticks(x, labels); ax.set_ylabel("Strike rate minus expected (pct. pts)")
ax.legend(frameon=False, loc="lower left", ncol=2, bbox_to_anchor=(0, -0.28)); ax.set_ylim(-7, 5.5)
save(fig, "edge_bars.png")

# 5. Sample size, not noise: Spearman-Brown reliability vs framing opportunities.
r_p, n_p, n_c, r_c = 0.30, 242, 1175, 0.50
n = np.linspace(50, 2000, 300)
rel = lambda r0, n0, n: (n / n0 * r0) / (1 + (n / n0 - 1) * r0)
fig, ax = plt.subplots(figsize=(6.2, 4))
ax.plot(n, rel(r_p, n_p, n), color=BAR, lw=2.5, label="Pitcher (projected from r = 0.30 at 242)")
ax.plot(n, rel(r_c, n_c, n), color="#999999", lw=2, ls="--", label="Catcher (projected from r = 0.50 at 1,175)")
ax.scatter([n_p], [r_p], color=BAR, s=60, zorder=3); ax.scatter([n_c], [r_c], color="#595959", s=60, zorder=3)
proj = rel(r_p, n_p, n_c)
ax.scatter([n_c], [proj], color=RED, s=70, zorder=3)
ax.annotate(f"Pitcher at a catcher's\nsample: r ≈ {proj:.2f}", (n_c, proj), (1300, 0.42), color=RED,
            fontweight="bold", fontsize=10, arrowprops=dict(arrowstyle="->", color=RED))
ax.annotate("Median pitcher-season\n242 border pitches", (n_p, r_p), (330, 0.12), fontsize=9, color="#595959",
            arrowprops=dict(arrowstyle="->", color="#999999"))
ax.set_xlabel("Border pitches per season"); ax.set_ylabel("Year-to-year correlation")
ax.set_ylim(0, 1); ax.legend(frameon=False, loc="lower right", fontsize=9)
save(fig, "reliability_curve.png")

# 6. Valdez and Gallen every season.
p = pd.read_csv("output/tables/leaderboard_pitcher.csv")
fig, ax = plt.subplots(figsize=(6.2, 4))
for nm, col in (("Zac Gallen", BAR), ("Framber Valdez", RED)):
    d = p[p.name == nm].sort_values("season")
    ax.bar(d.season + (-0.2 if col == BAR else 0.2), d.framing_runs, 0.4, color=col, label=nm)
ax.axhline(0, color="#999999", lw=0.8)
ax.set_ylabel("Framing runs (season)"); ax.legend(frameon=False)
save(fig, "valdez_gallen_seasons.png")


# 7. Equations (mathtext).
def eq(name, lines, size=17, w=9.0, gap=0.62):
    fig = plt.figure(figsize=(w, gap * len(lines) + 0.1))
    for i, ln in enumerate(lines):
        fig.text(0.0, 1 - (i + 0.5) / len(lines), ln, fontsize=size, va="center", color="black",
                 family="DejaVu Sans" if ln.startswith("$") else "Arial")
    save(fig, name)


plt.rcParams["mathtext.fontset"] = "cm"
eq("eq_stage_a.png", [
    r"$y_i \sim \mathrm{Bernoulli}(p_i),\quad \mathrm{logit}\,p_i=\eta_i^{\,\mathrm{pitch}}+u_{P(i)}+u_{C(i)}$",
    r"$\eta_i^{\,\mathrm{pitch}}=\beta_0+\mathbf{x}_i^{\top}\beta+f_{s(i)}(x_i,z_i)+\sum_{k}f_{k}(x_i,z_i)\,\mathbb{1}[\mathrm{count}_k]+\sum_{j=1}^{7} g_j(\theta_{ij})+\sum_m h_m(\cdot,\cdot)$",
    r"$\theta_i=$ (velocity, IVB, arm-side break, release height, release side, extension, drag);   one fit per pitch group $G$",
], size=15, w=10.5)
eq("eq_stage_b.png", [
    r"$\mathrm{logit}\,P(y_i=1)=\alpha+\hat{\eta}_i^{\,\mathrm{pitch}}+a_{P(i)}+b_{P(i),\,t(i)}+c_{C(i)}+d_{C(i),\,t(i)}$",
    r"$a_P\sim N(0,\sigma_a^2),\;\; b_{P,t}\sim N(0,\sigma_b^2),\;\; c_C\sim N(0,\sigma_c^2),\;\; d_{C,t}\sim N(0,\sigma_d^2)$",
    r"$\hat{\eta}_i^{\,\mathrm{pitch}}$ = stage-1 log-odds with $u_P,u_C$ removed: an offset, fit once per season",
], size=16, w=10)
eq("eq_runs.png", [
    r"$\Delta p_i=\mathrm{logit}^{-1}(\hat{\eta}_i)-\mathrm{logit}^{-1}(\hat{\eta}_i-a_{P(i)}-b_{P(i),t(i)})$",
    r"$RV(b,s)=v(b{+}1,s)-v(b,s{+}1),\qquad \mathrm{Runs}_P=\sum_{i\in P}\Delta p_i\cdot RV(\mathrm{count}_i)$",
    r"$\mathrm{Career}_P=\sum_{\mathrm{season}}\mathrm{Runs}_{P,\mathrm{season}},\qquad \mathrm{Rate}_P=1000\cdot\mathrm{Runs}_P/n_P$",
], size=16, w=10)
print("ok")
