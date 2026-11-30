# Replication package

Data and R code for Table 4 of the manuscript and for Tables B.1 to B.10 of its online appendix.

## Contents

- `data/`: the estimation data in two gzipped CSV parts, `codebook.md` (the variables), `column_sums.csv` and
  `SHA256SUMS.txt` (checks of a download).
- `code/`: one script per table and the shared routines (`engine.R`, `routines.R`, `columns.R`).

## Software

R with the packages data.table and R.utils (tested with R 4.4.1; the published numbers were computed with R 4.5.3).

## How to run

Run the scripts from the package folder. The results are written to `output/`.

```
Rscript code/check_data.R          # optional: check the data files
Rscript code/01_table4_main.R      # Table 4
Rscript code/run_all.R             # all tables
```

Options of every table script: `cols=` (the columns to run) and `sample=k` (a quick test on a subset of the applications).

## Scripts and tables

| script | table |
|---|---|
| `01_table4_main.R` | Table 4 |
| `A01_share.R` | Table B.1 |
| `A02_rank.R` | Table B.2 |
| `A03_lag.R` | Table B.3 |
| `A04_2sls.R` | Table B.4 |
| `A05_control_function.R` | Table B.5 |
| `A06_first_stages.R` | Table B.6 |
| `A07_tobit.R` | Table B.7 |
| `A08_heckman.R` | Table B.8 |
| `A09_week_fe.R` | Table B.9 |
| `A10_day_fe.R` | Table B.10 |

## Data

The data were collected from publicly accessible web pages of OpenRouter, Artificial Analysis and LMArena. Redistribution
of the underlying source data remains subject to the terms of use of the respective platforms.
