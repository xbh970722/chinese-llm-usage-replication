# A07_tobit.R
# Table B.7: Tobit. LLM Usage with a lower limit of 0: ln tokens for a listed pair, 0 for a pair that is not listed (derived
# here from listed and lntok_lo). All pairs, Table 4's 12 columns, application intercepts absorbed exactly, month dummies,
# standard errors clustered by LLM and by application (routines.R fit_glm_app()). Reports b and the error variance var_e.
# Run from the package folder:  Rscript code/A07_tobit.R [cols=12,1] [sample=50]     Output: output/tableA7_tobit.csv
source(file.path("code", "engine.R")); source(file.path("code", "columns.R")); source(file.path("code", "routines.R"))
run_table("tableA7_tobit", need = c("month", "listed", "lntok_lo", BASE, FEATURES), fit_column = function(d, k) {
  if (!"tob" %in% names(d)) set(d, j = "tob", value = ifelse(d$listed == 1L, d$lntok_lo, 0))
  f <- fit_glm_app(d, "tobit", "tob", col_terms(k), time = "month", L = 0, U = 100)
  keep <- c(f$terms, "var_e"); j <- match(keep, f$names)
  tidy_rows("tableA7", "main", k, keep, f$b[j], f$V_psd[j, j, drop = FALSE], f$N, f$npos, f$apps, f$llms, f$loglik, f$converged, f$iterations, as.integer(f$psd_fixed))
})
