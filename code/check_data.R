# check_data.R
# Checks a download of the data: reads every part of data/ and compares the row count, the listed pairs, the applications,
# the LLMs and every column's non-missing count and sum with data/column_sums.csv (the values of the authors' file).
# Run from the package folder:  Rscript code/check_data.R     (under a minute, about 3.5 GB of memory)
source(file.path("code", "engine.R"))
d <- read_pairs("data")
S <- fread(file.path("data", "column_sums.csv"), colClasses = c(sum = "character"))
res <- list()
add <- function(name, ok, detail) res[[length(res) + 1L]] <<- data.table(check = name, pass = ok, detail = detail)
add("rows", nrow(d) == 8895685L, format(nrow(d)))
add("listed", sum(d$listed) == 464295L, format(sum(d$listed)))
add("applications", uniqueN(d$app) == 3490L, format(uniqueN(d$app)))
add("LLMs", uniqueN(d$llm) == 187L, format(uniqueN(d$llm)))
for (i in seq_len(nrow(S))) {
  v <- d[[S$variable[i]]]; ref <- as.numeric(S$sum[i])
  if (is.null(v)) { add(S$variable[i], FALSE, "column missing"); next }
  nn <- sum(!is.na(v)); sm <- sum(as.numeric(v), na.rm = TRUE)
  ok <- nn == S$non_missing[i] && (if (S$type[i] == "integer") sm == ref else abs(sm - ref) <= 1e-12 * max(1, abs(ref)))
  add(S$variable[i], ok, sprintf("non-missing %d (expected %d), sum %.12g (expected %.12g)", nn, S$non_missing[i], sm, ref))
}
R <- rbindlist(res)
print(R, nrows = 100)
cat(sprintf("\n%d of %d checks passed\n", sum(R$pass), nrow(R)))
if (!all(R$pass)) quit(status = 1)
