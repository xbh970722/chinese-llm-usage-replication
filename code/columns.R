# columns.R
# The 12 columns shared by Table 4 and the robustness tables of the online appendix, and the runner that every table script uses.
#   1        main effects
#   2 to 5   Chinese LLM x one application feature (bizcust, flatsub, userpick, cndev)
#   6        Chinese LLM x the four application features
#   7 to 10  Chinese LLM x one LLM variable (tech, elo, open, lnprice)
#   11       Chinese LLM x the four LLM variables
#   12       all eight interactions
BASE <- c("china", "tech", "elo", "lnprice", "open", "lnappsize")
FEATURES <- c("bizcust", "flatsub", "userpick", "cndev")
COL_LLMX <- list(character(0), character(0), character(0), character(0), character(0), character(0),
                 "tech", "elo", "open", "lnprice", c("tech", "elo", "open", "lnprice"), c("tech", "elo", "open", "lnprice"))
COL_FEAT <- list(character(0), "bizcust", "flatsub", "userpick", "cndev", FEATURES,
                 character(0), character(0), character(0), character(0), character(0), FEATURES)

# the terms of column k: the base terms, then Chinese LLM x the column's LLM variables, then x its application features
col_terms <- function(k, base = BASE, llmx = COL_LLMX[[k]]) c(base, if (length(llmx)) paste0("china:", llmx), if (length(COL_FEAT[[k]])) paste0("china:", COL_FEAT[[k]]))

# command line of a table script: cols=12,1 (the columns, in the order run; default: all of the table's columns), sample=k
# (only the applications whose number is a multiple of k; default 1 = all pairs) and keep=yes (add the rows to those of the
# other columns already in the output file; default: the file holds only the columns of this run)
table_args <- function(default_cols = 1:12) {
  args <- commandArgs(trailingOnly = TRUE)
  get <- function(name, default) { a <- grep(paste0("^", name, "="), args, value = TRUE); if (length(a)) sub(paste0("^", name, "="), "", a[1L]) else default }
  cols <- as.integer(strsplit(get("cols", paste(default_cols, collapse = ",")), ",", fixed = TRUE)[[1]])
  if (anyNA(cols) || any(!cols %in% default_cols)) stop("cols must be numbers from ", min(default_cols), " to ", max(default_cols))
  list(cols = cols, sample = as.integer(get("sample", "1")), keep = identical(tolower(get("keep", "no")), "yes"))
}

# one row per reported parameter in the layout of the output files
tidy_rows <- function(table, part, column, terms, b, V, N, listed, apps, llms, loglik = NA_real_, converged = NA_integer_,
                      iterations = NA_integer_, psd_fixed = NA_integer_, se = NULL) {
  if (is.null(se)) { se <- sqrt(pmax(diag(V), 0)); se[!is.finite(se) | se == 0] <- NA_real_ }
  z <- b / se
  data.table(table = table, part = part, column = column, term = terms, b = unname(b), se = unname(se), z = unname(z), p = 2 * pnorm(-abs(unname(z))),
             N = N, listed = listed, apps = apps, llms = llms, loglik = loglik, converged = converged, iterations = iterations, psd_fixed = psd_fixed)
}

# reads the data (only the columns in need), runs fit_column(d, k) for every column k asked for and writes
# output/<name>.csv (output/<name>_sample<k>.csv for a sample) with the rows of these columns only (keep=yes: also the
# rows of the other columns already in that file)
run_table <- function(name, need, fit_column, default_cols = 1:12) {
  a <- table_args(default_cols)
  invisible(gc(reset = TRUE))
  say("reading the pairs:", paste(need, collapse = " "))
  d <- read_pairs("data", select = need)
  if (a$sample > 1L) d <- d[app %% a$sample == 0L]
  say(sprintf("%d pairs (%d listed), %d applications, %d LLMs%s", nrow(d), sum(d$listed), uniqueN(d$app), uniqueN(d$llm),
              if (a$sample > 1L) sprintf(" (sample: applications whose number is a multiple of %d)", a$sample) else ""))
  res <- list()
  for (k in a$cols) {
    t0 <- proc.time()[["elapsed"]]
    say(sprintf("%s, column %d", name, k))
    r <- fit_column(d, k)
    if (!"part" %in% names(r)) r[, part := "main"]
    res[[length(res) + 1L]] <- r
    say(sprintf("%s, column %d done: %.1f s", name, k, proc.time()[["elapsed"]] - t0))
    gc(verbose = FALSE)
  }
  out <- rbindlist(res, fill = TRUE)
  dir.create("output", showWarnings = FALSE)
  fn <- file.path("output", if (a$sample > 1L) sprintf("%s_sample%d.csv", name, a$sample) else paste0(name, ".csv"))
  if (a$keep && file.exists(fn)) { old <- fread(fn); out <- rbind(old[!column %in% a$cols], out, fill = TRUE) }
  setcolorder(out, intersect(c("table", "part", "column", "term"), names(out)))
  setorder(out, column)
  fwrite(out, fn, eol = "\n")
  say("wrote", fn)
  say(sprintf("peak memory: R objects %.2f GB, the R process %.2f GB", sum(gc()[, 6]) / 1024, peak_mem_gb()))
  invisible(out)
}

# Table 4's layout for an interval regression (engine.R's tidy_fit) with the part column
intreg_rows <- function(f, table, column, terms = f$terms) {
  r <- tidy_fit(f, table = table, column = column, include = c(terms, "sigma"))
  r[, part := "main"]
  r
}
