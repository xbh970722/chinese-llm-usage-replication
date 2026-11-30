# A02_rank.R
# Table B.2: LLM Usage as rank. Ordered logit of the LLM's rank in the application's list that day (10 = most used, ..., 1 =
# tenth or lower, 0 = not listed) with application intercepts (absorbed exactly; the application with the most pairs is the
# base) and month dummies, Table 4's 12 columns, standard errors clustered by LLM and by application (routines.R).
# Run from the package folder:  Rscript code/A02_rank.R [cols=12,1] [sample=50]     Output: output/tableA2_rank.csv
source(file.path("code", "engine.R")); source(file.path("code", "columns.R")); source(file.path("code", "routines.R"))
run_table("tableA2_rank", need = c("month", "listed", "rank", BASE, FEATURES), fit_column = function(d, k) {
  f <- fit_ologit(d, "rank", col_terms(k), time = "month")
  keep <- c(f$terms, grep("^cut", f$names, value = TRUE)); j <- match(keep, f$names)
  tidy_rows("tableA2", "main", k, keep, f$b[j], f$V_psd[j, j, drop = FALSE], f$N, sum(f$ncat[f$levels > 0]), f$apps, f$llms,
            f$loglik, f$converged, f$iterations, as.integer(f$psd_fixed))
})
