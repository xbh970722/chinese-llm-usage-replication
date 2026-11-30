# 01_table4_main.R
# Table 4 of the manuscript: interval regression of LLM Usage (ln tokens) on the LLM variables and application size, with
# application and month fixed effects and standard errors clustered two ways (by LLM and by application). 12 columns:
#   1        main effects
#   2 to 5   Chinese LLM x one application feature each (Organizational Clientele, Recurring-revenue Commitment,
#            Delegated Model Choice, Home-country Congruence)
#   6        Chinese LLM x all four application features
#   7 to 10  Chinese LLM x one LLM variable each (Technical Capability, Community Validation, Strategic Openness, Access Cost)
#   11       Chinese LLM x all four LLM variables
#   12       all eight interactions
# The main effects of the application features are absorbed by the application fixed effects.
#
# Run from the package folder:  Rscript code/01_table4_main.R [cols=1,12] [sample=50] [keep=yes]
#   cols=...   the columns to run (default: all 12)
#   sample=k   only the applications whose number is a multiple of k (a quick test; default 1 = all pairs)
#   keep=yes   add the rows to those of the other columns already in the output file (default: the file holds only the
#              columns of this run)
# Output: output/table4_main.csv (output/table4_main_sample<k>.csv for a sample).

args <- commandArgs(trailingOnly = TRUE)
getarg <- function(name, default) {
  a <- grep(paste0("^", name, "="), args, value = TRUE)
  if (length(a)) sub(paste0("^", name, "="), "", a[1L]) else default
}
source(file.path("code", "engine.R"))
invisible(gc(reset = TRUE))

BASE  <-c("china", "tech", "elo", "lnprice", "open", "lnappsize")
X_LLM <- c("china:tech", "china:elo", "china:open", "china:lnprice")
X_APP <- c("china:bizcust", "china:flatsub", "china:userpick", "china:cndev")
TABLE4 <- list(
  `1`  = BASE,
  `2`  = c(BASE, "china:bizcust"),
  `3`  = c(BASE, "china:flatsub"),
  `4`  = c(BASE, "china:userpick"),
  `5`  = c(BASE, "china:cndev"),
  `6`  = c(BASE, X_APP),
  `7`  = c(BASE, "china:tech"),
  `8`  = c(BASE, "china:elo"),
  `9`  = c(BASE, "china:open"),
  `10` = c(BASE, "china:lnprice"),
  `11` = c(BASE, X_LLM),
  `12` = c(BASE, X_LLM, X_APP))

cols <- as.integer(strsplit(getarg("cols", paste(seq_along(TABLE4), collapse = ",")), ",", fixed = TRUE)[[1]])
smp  <- as.integer(getarg("sample", "1"))
if (anyNA(cols) || any(!cols %in% seq_along(TABLE4))) stop("cols must be numbers from 1 to 12")

need <- unique(c("month", "lntok_lo", "lntok_hi", unlist(strsplit(unlist(TABLE4[cols]), ":", fixed = TRUE))))
say("reading the pairs:", paste(need, collapse = " "))
d <- read_pairs("data", select = need)
if (smp > 1L) d <- d[app %% smp == 0L]
say(sprintf("%d pairs (%d listed), %d applications, %d LLMs%s", nrow(d), sum(!is.na(d$lntok_lo)), uniqueN(d$app), uniqueN(d$llm),
            if (smp > 1L) sprintf(" (sample: applications whose number is a multiple of %d)", smp) else ""))

res <- list()
for (k in cols) {
  say(sprintf("Table 4, column %d: %s", k, paste(TABLE4[[k]], collapse = " ")))
  f <- fit_intreg(d, lo = "lntok_lo", hi = "lntok_hi", terms = TABLE4[[k]], time = "month")
  res[[length(res) + 1L]] <- tidy_fit(f, table = "table4", column = k)
  say(sprintf("column %d: %.1f s, converged %d, %d iterations", k, f$secs, f$converged, f$iterations))
  rm(f); gc(verbose = FALSE)
}
out <- rbindlist(res)
dir.create("output", showWarnings = FALSE)
fn <- file.path("output", if (smp > 1L) sprintf("table4_main_sample%d.csv", smp) else "table4_main.csv")
if (identical(tolower(getarg("keep", "no")), "yes") && file.exists(fn)) {   # keep=yes: keep the rows of the other columns
  old <- fread(fn)
  out <- rbind(old[!column %in% cols], out, fill = TRUE)
}
setorder(out, column)
fwrite(out, fn, eol = "\n")
say("wrote", fn)
say(sprintf("peak memory: R objects %.2f GB, the R process %.2f GB", sum(gc()[, 6]) / 1024, peak_mem_gb()))
