"""Imagen: qué regla ayuda a quién — probabilidad de alcanzar la pensión mínima vs. caso malo, por densidad."""
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

SURF, MUTED, GRID, TXT = "#fcfcfb", "#898781", "#e1e0d9", "#0b0b0b"
COLS = {"Edad": "#2a78d6", "Saldo": "#eb6834", "Meta": "#1baf7a"}
LAB = {"Edad": "Age-based glide path", "Saldo": "Balance-based glide path", "Meta": "Target-based (more risk when behind)"}
tab = pd.read_csv("output/<same file>.csv")
dens = sorted(tab["densidad"].unique()); x = np.arange(len(dens)); bw = 0.26

fig, axes = plt.subplots(1, 2, figsize=(12, 9), facecolor=SURF)
for ax, col, titulo, ylab in [(axes[0], "p_alcanza", "Chance of reaching the minimum-pension floor", "% of simulated careers with pension ≥ wage"),
                               (axes[1], "p10", "Bad case: 10th-percentile pension", "Pension as % of wage")]:
    ax.set_facecolor(SURF)
    for i, regla in enumerate(["Edad", "Saldo", "Meta"]):
        v = [tab[(tab.densidad == d) & (tab.regla == regla)][col].iloc[0] for d in dens]
        bars = ax.bar(x + (i - 1) * bw, v, bw - 0.03, color=COLS[regla], label=LAB[regla], edgecolor=SURF, linewidth=1)
        for b, val in zip(bars, v):
            ax.text(b.get_x() + b.get_width() / 2, val + 0.8, f"{val:.0f}", ha="center", va="bottom", fontsize=9.5, color=TXT)
    ax.set_xticks(x); ax.set_xticklabels([f"{int(d*100)}%" for d in dens])
    ax.set_xlabel("Contribution density (share of months the worker contributes)", color=MUTED, fontsize=11)
    ax.set_ylabel(ylab, color=MUTED, fontsize=11)
    ax.set_title(titulo, loc="left", color=TXT, fontsize=13, fontweight="bold", pad=12)
    ax.tick_params(colors=MUTED, labelsize=11)
    for sp in ["top", "right", "left"]:
        ax.spines[sp].set_visible(False)
    ax.spines["bottom"].set_color(GRID)
    ax.grid(axis="y", color=GRID, lw=0.8); ax.set_axisbelow(True)
axes[0].set_ylim(0, 60); axes[1].set_ylim(0, 68)
axes[0].annotate("Density, not the portfolio,\nis what moves this bar", (0.0, 20), xytext=(0.15, 42), color=TXT, fontsize=10.5,
                 arrowprops=dict(arrowstyle="-", color=MUTED, lw=1))
axes[1].annotate("The rule that raises the\nchance of a pension also\nlowers the floor if it fails", (0.26, 17), xytext=(-0.35, 58),
                 color=COLS["Meta"], fontsize=10.5, arrowprops=dict(arrowstyle="-", color=COLS["Meta"], lw=1))
h, l = axes[0].get_legend_handles_labels()
fig.legend(h, l, loc="lower center", ncol=3, frameon=False, fontsize=10.5, bbox_to_anchor=(0.5, 0.05))
fig.suptitle("Which investment rule helps whom? Same rules, workers with different contribution histories",
             x=0.04, y=0.98, ha="left", color=TXT, fontsize=18, fontweight="bold")
fig.text(0.04, 0.925, "10,000 simulated 40-year careers per cell, real returns, 16% contribution rate, pension floor = 100% of wage. Not a recommendation: a test of framings.",
         color="#52514e", fontsize=11.5)
fig.text(0.04, 0.025, "Source: Banco de la República (COLCAP + 3% dividend; TES zero-coupon curve), deflated at 4.5%/yr. Block bootstrap; annuity at the 10-year real TES rate, 20-year certain. Own calculations.",
         color=MUTED, fontsize=9)
fig.tight_layout(rect=[0, 0.09, 0.98, 0.905], w_pad=3)
fig.savefig("charts/<name>.png", dpi=100, facecolor=SURF)
