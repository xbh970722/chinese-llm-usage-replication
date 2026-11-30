# A06_first_stages.R
# Table B.6: the first stages of Tables B.4 and B.5 (routines.R first_stage()), six sets: set 1 for columns 1 and 7 to 11 (no
# application feature), sets 2 to 5 for columns 2 to 5 (Chinese LLM x one feature), set 6 for columns 6 and 12 (x all four).
# Each set has four equations (part: tech, elo, price, open): the coefficients of the instruments and the exogenous regressors
# with standard errors clustered by LLM, and R2, within R2, the F of the four instruments and the Sanderson-Windmeijer F.
# Run from the package folder:  Rscript code/A06_first_stages.R [cols=1,6] [sample=50]     (cols= are the sets 1 to 6; default all six)
# Output: output/tableA6_first_stages.csv (column = the set)
source(file.path("code", "engine.R")); source(file.path("code", "columns.R")); source(file.path("code", "routines.R"))
SETS <- list(character(0), "bizcust", "flatsub", "userpick", "cndev", FEATURES)
run_table("tableA6_first_stages", need = c("month", "listed", "in_d15", BASE, FEATURES, FS_Z), fit_column = function(d, k) {
  fs <- first_stage(d, d$in_d15 == 1L, SETS[[k]])
  cf <- fs$coef[, column := k]
  st <- fs$stats[, `:=`(column = k, se = NA_real_, z = NA_real_, listed = cf$listed[1L])]
  ex <- rbindlist(lapply(names(FS_Y), function(v) data.table(table = "tableA6", part = v, column = k, term = c("month_dummies", "clip_below_0", "clip_above_1"),
                                                             b = c(fs$month_dummies, if (v == "open") unname(fs$clip) else c(NA, NA)), N = fs$N, apps = fs$apps)))
  rbind(cf, st, ex, fill = TRUE)
}, default_cols = 1:6)
