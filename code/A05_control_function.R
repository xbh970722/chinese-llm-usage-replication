# A05_control_function.R
# Table B.5: control function. The first stages of Table B.6 (routines.R first_stage(); open weights: residual = open weights
# minus the clipped fitted value); the second stage is Table 4's interval regression plus the four first-stage residuals and,
# where the column has Chinese LLM x an LLM variable, Chinese LLM x that variable's residual centred on its mean over the
# Chinese pairs. The 15-day sample (in_d15 = 1: 8,326,362 pairs). Standard errors clustered by LLM and by application, not
# corrected for the estimated first stages.
# Run from the package folder:  Rscript code/A05_control_function.R [cols=12,1] [sample=50]
# Output: output/tableA5_control_function.csv
source(file.path("code", "engine.R")); source(file.path("code", "columns.R")); source(file.path("code", "routines.R"))
CFV <- c(tech = "tech", elo = "elo", lnprice = "price", open = "open")
cf_terms <- function(k) c(col_terms(k), "cfr_tech", "cfr_elo", "cfr_price", "cfr_open",
                          if (length(COL_LLMX[[k]])) paste0("china:cfc_", CFV[intersect(c("tech", "elo", "lnprice", "open"), COL_LLMX[[k]])]))
FS_LAST <- list(key = NULL, fs = NULL)
run_table("tableA5_control_function", need = c("month", "listed", "lntok_lo", "lntok_hi", "in_d15", BASE, FEATURES, FS_Z), fit_column = function(d, k) {
  key <- paste(COL_FEAT[[k]], collapse = "+")
  if (!identical(FS_LAST$key, key)) { FS_LAST <<- list(key = key, fs = NULL); gc(verbose = FALSE); FS_LAST$fs <<- first_stage(d, d$in_d15 == 1L, COL_FEAT[[k]]) }
  add_first_stage(d, FS_LAST$fs, c("cfr", "cfc"))
  intreg_rows(fit_intreg(d, "lntok_lo", "lntok_hi", cf_terms(k), time = "month", rows = d$in_d15 == 1L), "tableA5", k)
})
