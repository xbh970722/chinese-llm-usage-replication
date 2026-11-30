# A04_2sls.R
# Table B.4: two-stage estimates by predictor substitution. First stages (routines.R first_stage(), shown in Table B.6): each
# of Technical Capability, Community Validation, Access Cost and Strategic Openness on the four instruments (the value 15 days
# earlier of the first three, and the openness of the maker's other LLMs), Chinese LLM, Application Size and Chinese LLM x the
# column's application features, with application and month fixed effects; open weights by the linear probability model
# with its fitted value clipped to [0, 1]. Second stage: Table 4's interval regression with the four fitted values (and
# Chinese LLM x them) in place of the four LLM variables. The 15-day sample (in_d15 = 1: 8,326,362 pairs). Standard errors of
# the second stage clustered by LLM and by application, not corrected for the estimated first stages.
# Run from the package folder:  Rscript code/A04_2sls.R [cols=12,1] [sample=50]     Output: output/tableA4_2sls.csv
source(file.path("code", "engine.R")); source(file.path("code", "columns.R")); source(file.path("code", "routines.R"))
PS <- c(tech = "ps_tech", elo = "ps_elo", lnprice = "ps_price", open = "ps_open")
ps_terms <- function(k) vapply(strsplit(col_terms(k), ":", fixed = TRUE), function(p) paste(ifelse(p %in% names(PS), PS[p], p), collapse = ":"), "")
FS_LAST <- list(key = NULL, fs = NULL)
run_table("tableA4_2sls", need = c("month", "listed", "lntok_lo", "lntok_hi", "in_d15", BASE, FEATURES, FS_Z), fit_column = function(d, k) {
  key <- paste(COL_FEAT[[k]], collapse = "+")
  if (!identical(FS_LAST$key, key)) { FS_LAST <<- list(key = key, fs = NULL); gc(verbose = FALSE); FS_LAST$fs <<- first_stage(d, d$in_d15 == 1L, COL_FEAT[[k]]) }
  add_first_stage(d, FS_LAST$fs, "ps")
  intreg_rows(fit_intreg(d, "lntok_lo", "lntok_hi", ps_terms(k), time = "month", rows = d$in_d15 == 1L), "tableA4", k)
})
