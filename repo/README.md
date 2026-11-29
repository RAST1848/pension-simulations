# Sequence risk, glide paths and who they help: simulations with Colombian market data

Three short analyses, each behind a LinkedIn post, built on the same data and the
same simulation engine: monthly COLCAP and TES returns from Banco de la República,
2008–2026, resampled into simulated savers.

None of this is a recommendation. Each script tests a framing with its assumptions
in the open; the parameters are at the top of every file.

| # | Question | Script | Chart |
| --- | --- | --- | --- |
| 1 | Same returns, different order: how much does sequence risk matter? | `scripts/Riesgo_Secuencia_COLCAP.R` | `charts/sequence_risk_colcap.png` |
| 2 | What does an age-based glide path buy, and what do two complements add? | `scripts/Sendas_Multifondos_COLCAP_TES.R` | `charts/glide_path_complements.png` |
| 3 | Which rule helps whom? The same rules for workers with different contribution histories | `scripts/Equidad_Reglas_Densidad.R` | `charts/equity_by_density.png` |

## 1. Sequence risk

![Sequence risk](charts/sequence_risk_colcap.png)

A saver contributing one unit per month over the 217 months from Jan 2008 to Feb 2026
ends with 1.76× contributions in the actual order of COLCAP returns and 1.53× in the
exact reverse order. Shuffling the same 217 returns 20,000 times gives a 10th–90th
percentile range of 1.28× to 2.33×. A lump sum invested at the start ends at 2.58×
under every ordering: the dispersion exists only because money flows in over time.

## 2. Glide paths and two complements

![Glide paths](charts/glide_path_complements.png)

10,000 simulated 40-year careers, built by block-bootstrapping 12-month blocks of
joint (COLCAP, 5-year TES, 10-year TES yield) months. The balance buys a 20-year
annuity priced at the 10-year TES rate. Results indexed to the median of the age-based
rule.

| Rule | p10 | median | p90 |
| --- | --- | --- | --- |
| Constant 70% equity | 42 | 101 | 254 |
| Age-based glide path 70/45/20 | 47 | 100 | 233 |
| Balance-based glide path, calibrated to the same median | 53 | 100 | 193 |
| Age-based + phased conversion over the last 5 years | 50 | 102 | 232 |
| Balance-based + phased conversion | 57 | 103 | 189 |

Sensitivity: the phased-conversion gain holds for assumed dividend yields of 0%, 3%
and 5%. The balance rule's median cost ranges from a gain at 0% to about −4% at 5%;
its p10 gain holds throughout.

## 3. Who does each rule help?

![Equity by density](charts/equity_by_density.png)

Same engine, real returns (4.5% assumed inflation), 16% contribution rate, pension
floor equal to the wage. Workers differ by contribution density (share of months they
contribute). A target-based rule (100% equity when the funded ratio is low, 20% when
high) raises the chance of reaching the floor for low-density workers, from 10% to 17%
at 50% density, and lowers their 10th-percentile pension from 25% to 17% of wage. The
balance-based rule has the best p10 at every density and the lowest chance of reaching
the floor for low-density workers. Moving density from 50% to 100% moves the chance
of a pension by ~36 points; the best rule moves it by ~7.

## Data

`data/colcap_diario.csv`: COLCAP price index, daily, Banco de la República export
format (`Periodo(MMM DD, AAAA)`, `Índice COLCAP`). Dividends are not included; the
scripts add an assumed yield (`DIVIDENDO_ANUAL`).

`data/tes_cero_cupon_diario.csv`: TES zero-coupon curve (1, 5, 10 years, pesos and
UVR), daily, Banco de la República. The scripts build a constant-maturity 5-year
total-return series from the peso curve.

Both are public series from <https://www.banrep.gov.co> (Estadísticas → Mercado
bursátil / Tasas de interés).

## How to run

Open this folder in VS Code or RStudio and run any script in `scripts/`. Base R
only, no packages. Each writes its tables and chart to `output/`. Runtime: seconds
to a couple of minutes.

The English LinkedIn charts in `charts/` are rendered by the Python scripts in
`extras/` from the R outputs (pandas + matplotlib).

## Main assumptions and limits

- Nominal COP in analyses 1–2; real terms in analysis 3 with a flat 4.5% inflation.
- No wage growth, no fees, no mortality in the annuity (20-year certain).
- The 2008–2026 sample has unusually high nominal TES yields; results on the
  fixed-income leg should be read with that in mind.
- Analysis 3 does not model the weeks requirement for the minimum pension or the
  rules of the 2024 reform.

Personal analysis with public data. It does not represent the views of any employer.

## License

Code under the MIT License. Data belongs to Banco de la República.
