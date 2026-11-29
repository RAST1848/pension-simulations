"""Imagen para LinkedIn: qué compra la senda por edad y qué añaden dos complementos. 1200x900, inglés."""
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

SURF, MUTED, GRID, TXT = "#fcfcfb", "#898781", "#e1e0d9", "#0b0b0b"
C1, C2, C3 = "#2a78d6", "#eb6834", "#1baf7a"

renta = pd.read_csv("output/<same file>.csv")
sendas = pd.read_csv("output/<same file>.csv")
base = np.median(renta["B. Senda por edad 70/45/20"])

filas = [("Constant 70% equity, no de-risking", "A. 70% RV constante", MUTED),
         ("Age-based glide path 70/45/20\n(multifondos-style default)", "B. Senda por edad 70/45/20", C1),
         ("Balance-based glide path\n(same median as age-based)", "C. Senda por saldo", C2),
         ("Age-based + phased conversion\nover the last 5 years", "B + conversión por tramos", C1),
         ("Balance-based + phased conversion", "C + conversión por tramos", C2)]

fig, axes = plt.subplots(1, 2, figsize=(12, 9), facecolor=SURF, gridspec_kw={"width_ratios": [1.35, 1]})

# Panel izquierdo: punto (mediana) y bigote p10–p90 por estrategia, indexado a la mediana de la senda por edad
ax = axes[0]; ax.set_facecolor(SURF)
ys = np.arange(len(filas))[::-1]
for y, (lab, col, c) in zip(ys, filas):
    v = 100 * renta[col].values / base
    p10, p50, p90 = np.percentile(v, [10, 50, 90])
    ax.plot([p10, p90], [y, y], color=c, lw=3, solid_capstyle="round", alpha=0.9)
    ax.plot([p50], [y], "o", color=c, ms=11, markeredgecolor=SURF, markeredgewidth=2)
    ax.text(p10 - 3, y, f"{p10:.0f}", ha="right", va="center", color=TXT, fontsize=11, fontweight="bold")
    ax.text(p90 + 3, y, f"{p90:.0f}", ha="left", va="center", color=TXT, fontsize=11)
    ax.text(p50, y + 0.22, f"{p50:.0f}", ha="center", va="bottom", color=TXT, fontsize=10)
ax.set_yticks(ys); ax.set_yticklabels([f[0] for f in filas], fontsize=11, color=TXT)
ax.axvline(100, color=GRID, lw=1.2)
ax.set_xlim(20, 260); ax.set_xlabel("Pension income at retirement (age-based median = 100). Bar: 10th–90th percentile; dot: median", color=MUTED, fontsize=10.5)
ax.set_title("Pension income under each rule (10,000 careers)", loc="left", color=TXT, fontsize=13, fontweight="bold", pad=12)
ax.tick_params(axis="y", length=0)

# Panel derecho: forma de las dos sendas
ax = axes[1]; ax.set_facecolor(SURF)
anios = sendas["mes"] / 12
ax.plot(anios, 100 * sendas["w_edad"], color=C1, lw=2.6, label="Age-based (steps at 10 and 5 years to go)")
ax.plot(anios, 100 * sendas["w_saldo_mediana"], color=C2, lw=2.6, label="Balance-based (balance ÷ remaining contributions)")
ax.set_xlabel("Years into a 40-year career", color=MUTED, fontsize=11)
ax.set_ylabel("Equity share of the portfolio (%)", color=MUTED, fontsize=11)
ax.set_ylim(0, 100); ax.set_xlim(0, 40)
ax.set_title("Shape of the two rules", loc="left", color=TXT, fontsize=13, fontweight="bold", pad=12)
ax.legend(frameon=False, fontsize=9.5, loc="lower left", bbox_to_anchor=(-0.02, 0.02))
ax.text(6, 96, "More risk early, when the balance\nis small and a crash costs little", color=C2, fontsize=10, va="top")
ax.text(26, 12, "Less risk late, when\nthe balance is large", color=C2, fontsize=10, ha="left")

for ax in axes:
    ax.tick_params(colors=MUTED, labelsize=11)
    for sp in ["top", "right", "left"]:
        ax.spines[sp].set_visible(False)
    ax.spines["bottom"].set_color(GRID)
    ax.grid(axis="x" if ax is axes[0] else "y", color=GRID, lw=0.8); ax.set_axisbelow(True)

fig.suptitle("What an age-based glide path buys, and what two complements add", x=0.04, y=0.98, ha="left",
             color=TXT, fontsize=19, fontweight="bold")
fig.text(0.04, 0.925, "Block-bootstrapped 40-year careers from COLCAP and 5-year TES monthly returns, 2008–2026. Not a recommendation: a test of framings.",
         color="#52514e", fontsize=12)
fig.text(0.04, 0.035, "Source: Banco de la República (COLCAP price index + 3% assumed dividend yield; TES zero-coupon curve). Annuity priced at the 10-year TES rate, 20-year certain, nominal.",
         color=MUTED, fontsize=9)
fig.text(0.04, 0.015, "Own calculations; personal analysis. Results indexed to the median of the age-based rule.", color=MUTED, fontsize=9)
fig.tight_layout(rect=[0, 0.055, 0.98, 0.905], w_pad=3)
fig.savefig("charts/<name>.png", dpi=100, facecolor=SURF)
