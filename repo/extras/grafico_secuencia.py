"""Imagen para LinkedIn: riesgo de secuencia con los retornos del COLCAP. 1200x900, inglés."""
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

SURF, MUTED, GRID, TXT = "#fcfcfb", "#898781", "#e1e0d9", "#0b0b0b"
C1, C2, C3 = "#2a78d6", "#eb6834", "#6250d6"

rt = pd.read_csv("output/<same file>.csv", parse_dates=["fecha"])
r = rt["retorno"].values; fechas = rt["fecha"]; T = len(r)
sim = pd.read_csv("output/<same file>.csv")["saldo_sobre_aportes"].values

def trayectoria(ret):
    s, out = 0.0, []
    for x in ret:
        s = (s + 1.0) * (1 + x); out.append(s)
    return np.array(out)

real, inv = trayectoria(r), trayectoria(r[::-1])
aportado = np.arange(1, T + 1)
anios = np.arange(T) / 12

fig, axes = plt.subplots(1, 2, figsize=(12, 9), facecolor=SURF, gridspec_kw={"width_ratios": [1.15, 1]})

# Panel izquierdo: dos trayectorias con los mismos retornos
ax = axes[0]; ax.set_facecolor(SURF)
ax.plot(anios, aportado, color=MUTED, lw=1.6, ls=":", label="Total contributed")
ax.plot(anios, real, color=C1, lw=2.6, label="Actual order (2008 → 2026)")
ax.plot(anios, inv, color=C2, lw=2.6, label="Same returns, reversed order")
ax.annotate(f"{real[-1]/T:.2f}×\ncontributions", (anios[-1], real[-1]), xytext=(8, 0),
            textcoords="offset points", ha="left", va="center", color=C1, fontsize=11, fontweight="bold")
ax.annotate(f"{inv[-1]/T:.2f}×\ncontributions", (anios[-1], inv[-1]), xytext=(8, 0),
            textcoords="offset points", ha="left", va="center", color=C2, fontsize=11, fontweight="bold")
ax.annotate("2008 crash arrives\nin the final year", (anios[-1] - 0.9, 250), xytext=(-70, 20),
            textcoords="offset points", ha="right", color=C2, fontsize=10,
            arrowprops=dict(arrowstyle="-", color=C2, lw=1))
ax.set_title("Two savers, identical returns, different order", loc="left", color=TXT, fontsize=14, fontweight="bold", pad=10)
ax.set_xlabel("Years of monthly contributions", color=MUTED, fontsize=11)
ax.set_ylabel("Account balance (units of monthly contribution)", color=MUTED, fontsize=11)
ax.set_xlim(0, 21.5); ax.set_ylim(0, 420)
ax.legend(frameon=False, fontsize=10.5, loc="upper left")

# Panel derecho: distribución del saldo final al barajar el orden
ax = axes[1]; ax.set_facecolor(SURF)
ax.hist(sim, bins=70, color=C3, alpha=0.85, edgecolor=SURF, linewidth=0.5)
p10, p50, p90 = np.percentile(sim, [10, 50, 90])
lump = np.prod(1 + r)
ax.set_ylim(0, 1400); ymax = 1400
for v, lab, y, ha in [(p10, f"p10: {p10:.2f}×", 0.93, "right"), (p50, f"median: {p50:.2f}×", 0.98, "left"), (p90, f"p90: {p90:.2f}×", 0.93, "left")]:
    ax.axvline(v, color=TXT, lw=1, ls="--")
    ax.text(v + (0.03 if ha == "left" else -0.03), ymax * y, lab, va="top", ha=ha, color=TXT, fontsize=10.5,
            bbox=dict(facecolor=SURF, edgecolor="none", pad=1.5))
ax.axvline(lump, color=C1, lw=2)
ax.text(lump + 0.03, ymax * 0.55, f"Lump sum at start:\n{lump:.2f}× under\nevery ordering", color=C1, fontsize=10.5,
        ha="left", va="center", fontweight="bold")
ax.set_title("20,000 shuffles of the same 217 months", loc="left", color=TXT, fontsize=14, fontweight="bold", pad=10)
ax.set_xlabel("Final balance ÷ total contributions", color=MUTED, fontsize=11)
ax.set_ylabel("Number of shuffled paths", color=MUTED, fontsize=11)
ax.set_xlim(0.8, 3.4)

for ax in axes:
    ax.tick_params(colors=MUTED, labelsize=11)
    for sp in ["top", "right", "left"]:
        ax.spines[sp].set_visible(False)
    ax.spines["bottom"].set_color(GRID)
    ax.grid(axis="y", color=GRID, lw=0.8); ax.set_axisbelow(True)

fig.suptitle("Same average return, very different pensions: sequence risk in the COLCAP",
             x=0.04, y=0.98, ha="left", color=TXT, fontsize=19, fontweight="bold")
fig.text(0.04, 0.915, "A saver contributing monthly since 2008 ends with 1.3× to 2.3× what they put in, depending only on the order the returns arrive.",
         color="#52514e", fontsize=12)
fig.text(0.04, 0.02, "Source: Banco de la República, COLCAP price index, monthly, Jan 2008 – Feb 2026 (217 returns, nominal COP, no dividends). "
         "Own calculations; personal analysis.", color=MUTED, fontsize=9.5)
fig.tight_layout(rect=[0, 0.045, 0.98, 0.9], w_pad=4)
fig.savefig("charts/<name>.png", dpi=100, facecolor=SURF)
