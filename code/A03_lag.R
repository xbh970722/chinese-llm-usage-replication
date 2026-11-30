# A03_lag.R
# Table B.3: Table 4 with the lagged dependent variable. Interval regression of LLM Usage (ln tokens) with one more
# regressor, lag0_tok: the same pair's ln tokens on the calendar day before if the application listed the LLM that day,
# 0 if it did not or if the pair has no row that day. All pairs, Table 4's 12 columns, application and month fixed effects,
# standard errors clustered by LLM and by application (engine.R).
# Run from the package folder:  Rscript code/A03_lag.R [cols=12,1] [sample=50]     Output: output/tableA3_lag.csv
source(file.path("code", "engine.R")); source(file.path("code", "columns.R"))
run_table("tableA3_lag", need = c("month", "listed", "lntok_lo", "lntok_hi", "lag0_tok", BASE, FEATURES),
          fit_column = function(d, k) intreg_rows(fit_intreg(d, "lntok_lo", "lntok_hi", col_terms(k, base = c(BASE, "lag0_tok")), time = "month"), "tableA3", k))
