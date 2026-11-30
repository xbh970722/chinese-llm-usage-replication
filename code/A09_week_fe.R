# A09_week_fe.R
# Table B.9: Table 4 with week fixed effects in place of the month fixed effects (weeks run from Monday to Sunday; the first
# week present is the base). Interval regression of LLM Usage (ln tokens), Table 4's 12 columns, application fixed effects,
# standard errors clustered by LLM and by application (engine.R).
# Run from the package folder:  Rscript code/A09_week_fe.R [cols=12,1] [sample=50]     Output: output/tableA9_week_fe.csv
# One column on all pairs takes several times as long as a column of Table 4 (about 85 dense parameters instead of 22 to 30).
source(file.path("code", "engine.R")); source(file.path("code", "columns.R"))
run_table("tableA9_week_fe", need = c("week", "listed", "lntok_lo", "lntok_hi", BASE, FEATURES),
          fit_column = function(d, k) intreg_rows(fit_intreg(d, "lntok_lo", "lntok_hi", col_terms(k), time = "week"), "tableA9", k))
