# A10_day_fe.R
# Table B.10: Table 4 with day fixed effects in place of the month fixed effects (the first day present is the base).
# Interval regression of LLM Usage (ln tokens), Table 4's 12 columns, application fixed effects, standard errors clustered
# by LLM and by application (engine.R). The rows are processed in chunks of 25,000 (about 500 day dummies).
# Run from the package folder:  Rscript code/A10_day_fe.R [cols=12,1] [sample=50]     Output: output/tableA10_day_fe.csv
# On all pairs this needs a machine with many cores and a fast BLAS: about 510 dense parameters, and the score sums per
# LLM x application cell alone take about 1.4 GB per copy.
source(file.path("code", "engine.R")); source(file.path("code", "columns.R"))
run_table("tableA10_day_fe", need = c("listed", "lntok_lo", "lntok_hi", BASE, FEATURES),
          fit_column = function(d, k) intreg_rows(fit_intreg(d, "lntok_lo", "lntok_hi", col_terms(k), time = "day", chunk = 25000L), "tableA10", k))
