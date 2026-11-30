# run_all.R
# Runs the data check, Table 4 and every robustness table of the online appendix (Tables B.1 to B.10).
# Run from the package folder:  Rscript code/run_all.R [cols=12,1] [sample=50]
#   cols=...   the columns to run in every table (default: all; Table B.6 has six sets and takes the ones up to 6)
#   sample=k   only the applications whose number is a multiple of k (a quick test; the data check is then skipped)
# Every script runs in its own R process (memory) and writes output/<file>.csv. On all pairs this takes many hours on a
# laptop, and Table B.10 needs a large machine.
args <- commandArgs(trailingOnly = TRUE)
rs <- file.path(R.home("bin"), "Rscript")
smp <- sub("^sample=", "", grep("^sample=", args, value = TRUE)); smp <- if (length(smp)) as.integer(smp) else 1L
cols <- sub("^cols=", "", grep("^cols=", args, value = TRUE)); cols <- if (length(cols)) as.integer(strsplit(cols, ",")[[1]]) else 1:12
SCRIPTS <- c("01_table4_main.R", "A01_share.R", "A02_rank.R", "A03_lag.R", "A04_2sls.R", "A05_control_function.R", "A06_first_stages.R",
             "A07_tobit.R", "A08_heckman.R", "A09_week_fe.R", "A10_day_fe.R")
if (smp <= 1L) { cat("\n==== code/check_data.R\n"); system2(rs, file.path("code", "check_data.R")) }
for (s in SCRIPTS) {
  cl <- if (s == "A06_first_stages.R") intersect(cols, 1:6) else cols
  if (!length(cl)) next
  a <- c(file.path("code", s), paste0("cols=", paste(cl, collapse = ",")), if (smp > 1L) paste0("sample=", smp))
  cat("\n==== ", paste(a, collapse = " "), "\n"); st <- system2(rs, a)
  if (st != 0) warning(s, " ended with status ", st)
}
