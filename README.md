# Replication package

**Does disclosing the share of profitable investors move fund demand? Evidence from an online experiment**

This package reproduces Tables 2–7, Table A1 and Figures 1–2 of the article from the anonymised analysis file.

## Contents

```
data/analysis_n500.csv   anonymised analysis file (n = 500; 32 variables, see codebook.csv)
codebook.csv             variable descriptions
R/00_setup.R             helpers (HC2, Welch, standardised mean differences)
R/01_tables.R            Tables 2-7
R/02_robustness.R        robustness checks and three analyses not reported in the paper
R/03_simulate.R          generates a synthetic file with the same schema (self-test only)
run_all.R                runs everything
output/                  results are written here
```

## How to run

```bash
Rscript run_all.R
```

Requires R (≥ 4.0) with `sandwich`, `lmtest` and `quantreg`:

```r
install.packages(c("sandwich", "lmtest", "quantreg"))
```

To check that the pipeline runs without the study data, `Rscript run_all.R --simulate` creates a synthetic file and writes it into `data/` — restore the real file afterwards with `git checkout data/`.

Quantile Table 6 bootstraps 5,000 times by default; set `BOOT=500` for a quick run.

## Data

The file distributed here is the analysis sample used in the paper (n = 500: 262 control, 238 treatment). It contains no names, identifiers, IP addresses or geolocation.

The raw Credamo export (526 completed responses, 247 columns) is **not** redistributed: it records IP addresses and latitude/longitude for every submission. The five exclusion rules of Section 4.6 were applied to it in sequence, and Table A1 of the article documents the count removed at each step.

## What is in `output/`

| File | Corresponds to |
|---|---|
| `table2.csv` | Table 2, with standardised mean differences added |
| `table3.csv` | Table 3 columns (1)-(3), including the linear probability model for allocation above 50% |
| `table4_panelA/B/C.csv` | Table 4 panels A, B and C |
| `table5.csv` | Table 5 |
| `table6.csv` | Table 6 |
| `table7.csv` | Table 7 |
| `robustness.csv` | checks referenced in Section 6 |
| `unexploited.csv`, `U2_slope_welch.csv` | analyses on the same data that the article does not report |

## License

Code: MIT. Data: CC BY 4.0. See `LICENSE`.
