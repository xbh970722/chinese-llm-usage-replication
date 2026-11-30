# A01_share.R
# Table B.1: LLM Usage as share. Interval regression of the logit of the pair's share of the application's tokens
# (winsorized): exact for a listed pair; for a pair that is not listed, left-censored at the logit of the share of the
# application's last listed LLM that day. Table 4's 12 columns, application and month fixed effects, standard errors
# clustered by LLM and by application (engine.R).
# Run from the package folder:  Rscript code/A01_share.R [cols=12,1] [sample=50]     Output: output/tableA1_share.csv
source(file.path("code", "engine.R")); source(file.path("code", "columns.R"))
run_table("tableA1_share", need = c("month", "listed", "lgshare_lo", "lgshare_hi", BASE, FEATURES),
          fit_column = function(d, k) intreg_rows(fit_intreg(d, "lgshare_lo", "lgshare_hi", col_terms(k), time = "month"), "tableA1", k))
