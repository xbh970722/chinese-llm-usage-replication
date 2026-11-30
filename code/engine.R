# engine.R
# Estimation routines of the replication package (base R and data.table only).
#
# fit_intreg(): interval regression (as Stata's intreg) of a dependent variable given by a lower and an upper bound, with
#   - application intercepts absorbed exactly (their Hessian block is diagonal, so each Newton step uses the Schur complement),
#   - time dummies (month by default; week or day for online appendix Tables B.9 and B.10), the first period present is the base,
#   - standard errors clustered two ways, by LLM and by application (Cameron, Gelbach and Miller 2011).
# A pair is either exact (lower bound = upper bound = y) or left-censored at its upper bound u (lower bound missing): its
# likelihood term is then Phi((u - xb) / sigma). The log likelihood is maximized in Olsen's parametrization
# (gamma = b / sigma, tau = 1 / sigma), in which it is concave.
#
# Newton's method with step halving: no parameter moves by more than 5 in one step; the fit stops when the Newton decrement
# g'H^-1 g is below 1e-9; a fit is never called converged when the Hessian is not negative definite or the decrement is not
# finite. The rows are processed in chunks of whole LLM x application cells (300,000 rows by default) to save memory.
#
# Variance. Sandwich from the scores of the same fit, summed by LLM x application cell, with the application intercepts
# partialled out of the scores:
#   V = Hi (c_llm S_llm'S_llm + c_app S_app'S_app - c_cell S_cell'S_cell) Hi,   c = G / (G - 1) with each dimension's own G,
# where Hi is the inverse of the partialled Hessian and S the score sums by LLM, by application and by LLM x application cell.
# b = gamma / tau and sigma = 1 / tau get their variance by the delta method. If V has a negative eigenvalue, the negative
# eigenvalues are set to 0 (the rule of Stata 18's regress, vce(cluster a b)); the routine reports whether that happened.
#
# The data must be sorted by llm, app, day (read_pairs() does this).

suppressPackageStartupMessages(library(data.table))

say <- function(...) { cat(format(Sys.time(), "%H:%M:%S"), ..., "\n"); flush.console() }

# ------------------------------------------------------------------------------------------------------------------ data
DOUBLE_COLS <- c("lntok_lo", "lntok_hi", "lgshare_lo", "lgshare_hi", "tech", "elo", "lnprice", "lnappsize", "lag0_tok",
                 "thr_share", "thr_lntok", "iv_tech15", "iv_elo15", "iv_price15", "iv_open_own")

# read the pair table (all parts in data_dir), only the columns in `select` (NULL: all); sorted by llm, app, day.
# fread reads .gz files through the R.utils package; tmpdir is where it puts the decompressed part while it reads it.
read_pairs <- function(data_dir = "data", select = NULL, tmpdir = tempdir()) {
  files <- sort(list.files(data_dir, pattern = "^pairs_part[0-9]+\\.csv\\.gz$", full.names = TRUE))
  if (!length(files)) stop("no data parts (pairs_partNN.csv.gz) in ", data_dir)
  if (!is.null(select)) select <- unique(c("app", "llm", "day", select))
  dbl <- if (is.null(select)) DOUBLE_COLS else intersect(DOUBLE_COLS, select)
  d <- rbindlist(lapply(files, function(f)
    fread(f, select = select, colClasses = list(double = dbl), tmpdir = tmpdir, showProgress = FALSE)))
  setorder(d, llm, app, day)
  d
}

# ------------------------------------------------------------------------------------------------------------------ algebra
# generalized inverse of a symmetric positive semi-definite matrix, columns taken in order (as Mata's invsym): a column whose
# pivot, given the columns kept before it, is at most tol times its diagonal is dropped; its row and column of the result are 0
invsym <- function(A, tol = 1e-12) {
  A <- (A + t(A)) / 2
  k <- nrow(A); keep <- logical(k); R <- matrix(0, 0, 0)
  for (j in seq_len(k)) {
    a <- A[j, j]
    if (!is.finite(a) || a <= 0) next
    K <- which(keep)
    if (length(K)) {
      r <- backsolve(R, A[K, j], transpose = TRUE)
      p <- a - sum(r * r)
    } else { r <- numeric(0); p <- a }
    if (!is.finite(p) || p <= tol * a) next
    R <- if (length(K)) rbind(cbind(R, r), c(rep(0, length(K)), sqrt(p))) else matrix(sqrt(p), 1L, 1L)
    keep[j] <- TRUE
  }
  out <- matrix(0, k, k, dimnames = dimnames(A))
  if (any(keep)) out[keep, keep] <- chol2inv(R)
  attr(out, "dropped") <- which(!keep)
  out
}

# negative eigenvalues of a symmetric matrix set to 0 (rows and columns that are entirely 0 are left out of the eigen problem)
psd_repair <- function(V) {
  V <- (V + t(V)) / 2
  ok <- which(diag(V) != 0 | rowSums(V != 0) > 0)
  if (!length(ok)) return(list(V = V, minev = 0, maxev = 0, fixed = FALSE))
  ev <- eigen(V[ok, ok, drop = FALSE], symmetric = TRUE)
  mn <- min(ev$values); mx <- max(ev$values)
  if (mn >= 0) return(list(V = V, minev = mn, maxev = mx, fixed = FALSE))
  W <- ev$vectors %*% (pmax(ev$values, 0) * t(ev$vectors))
  V[ok, ok] <- (W + t(W)) / 2
  list(V = V, minev = mn, maxev = mx, fixed = TRUE)
}

# two-way clustered variance from the score sums by LLM (S1), by application (S3) and by LLM x application cell (Sb);
# J: the Jacobian of the reported parameters (delta method), NULL for none; adj: an extra factor (1 for likelihood models)
twoway_vcov <- function(Hi, S1, S3, Sb, G1, G3, P, J = NULL, adj = 1) {
  f <- function(S, G) Hi %*% crossprod(S) %*% Hi * (G / (G - 1)) * adj
  V1 <- f(S1, G1); V3 <- f(S3, G3); V13 <- f(Sb, P)
  if (!is.null(J)) { V1 <- J %*% V1 %*% t(J); V3 <- J %*% V3 %*% t(J); V13 <- J %*% V13 %*% t(J) }
  V2 <- V1 + V3 - V13; V2 <- (V2 + t(V2)) / 2
  W <- psd_repair(V2)
  list(V_llm = V1, V_app = V3, V_cell = V13, V = V2, V_psd = W$V, minev = W$minev, maxev = W$maxev, psd_fixed = W$fixed)
}

# ------------------------------------------------------------------------------------------------------------------ design
# terms: "x" or products "x:z" (up to three columns). Rows: the logical vector `use` over the rows of d.
# Cells (LLM x application) are runs of rows, so the pairs must be sorted by llm and app.
setup_design <- function(d, y, terms, time, use, chunk) {
  parts <- strsplit(terms, ":", fixed = TRUE)
  if (any(lengths(parts) > 3L)) stop("a term has more than three parts")
  base <- unique(unlist(parts))
  rec <- matrix(0L, length(terms), 3L)
  for (j in seq_along(parts)) rec[j, seq_along(parts[[j]])] <- match(parts[[j]], base)
  miss <- setdiff(c(y, base, time), names(d))
  if (length(miss)) stop("columns missing: ", paste(miss, collapse = " "))
  w <- which(use); n <- length(w)
  if (n < 10L) stop("fewer than 10 rows")
  llm <- d$llm[w]; ap <- d$app[w]
  key <- as.numeric(llm) * 100000 + ap
  if (is.unsorted(key)) stop("the pairs are not sorted by llm, app")
  ul <- unique(llm); llmi <- match(llm, ul); G1 <- length(ul)
  bst <- c(TRUE, key[-1L] != key[-n]); blk <- cumsum(bst); P <- blk[n]; fb <- which(bst)   # cells: first row, index of each row
  ua <- sort(unique(ap)); G3 <- length(ua)
  bl <- llmi[fb]; ba <- match(ap[fb], ua)                                                    # LLM and application of each cell
  VB <- matrix(0, n, length(base), dimnames = list(NULL, base))
  for (j in seq_along(base)) VB[, j] <- as.double(d[[base[j]]][w])
  mo <- as.integer(d[[time]][w]); mos <- sort(unique(mo))[-1L]                               # the first period is the base
  nt <- length(terms); kx <- nt + length(mos)
  bend <- c(fb[-1L] - 1L, n); cid <- (bend - 1L) %/% chunk                                    # chunks of whole cells
  ce <- c(which(diff(cid) != 0L), P); cb <- c(1L, head(ce, -1L) + 1L)
  list(y = as.double(d[[y]][w]), terms = terms, base = base, rec = rec, VB = VB, mo = mo, mos = mos, nt = nt, kx = kx, w = w, n = n,
       G1 = G1, G3 = G3, P = P, blk = blk, bl = bl, ba = ba, apps = ua, chunks = cbind(b1 = cb, b2 = ce, r1 = fb[cb], r2 = bend[ce]))
}

# the design matrix of rows r1:r2: the terms, then the time dummies (no constant: the application intercepts take it)
design_chunk <- function(st, r1, r2) {
  rr <- r1:r2; VBc <- st$VB[rr, , drop = FALSE]; rec <- st$rec
  X <- matrix(0, length(rr), st$kx)
  for (j in seq_len(st$nt)) {
    v <- VBc[, rec[j, 1L]]
    if (rec[j, 2L] > 0L) v <- v * VBc[, rec[j, 2L]]
    if (rec[j, 3L] > 0L) v <- v * VBc[, rec[j, 3L]]
    X[, j] <- v
  }
  if (length(st$mos)) {
    m <- match(st$mo[rr], st$mos); i <- which(!is.na(m))
    X[cbind(i, st$nt + m[i])] <- 1
  }
  X
}

# ------------------------------------------------------------------------------------------------------------------ intreg
# d: the pairs (sorted by llm, app, day); lo, hi: the bounds (lo missing = left-censored at hi; lo = hi: exact);
# terms: the regressors; time: the column of the time dummies; rows: NULL (all) or a logical vector over the rows of d
fit_intreg <- function(d, lo, hi, terms, time = "month", rows = NULL, tol = 1e-9, maxit = 100L, chunk = 300000L, quiet = FALSE) {
  t0 <- proc.time()[["elapsed"]]
  use <- if (is.null(rows)) rep(TRUE, nrow(d)) else as.logical(rows)
  use[is.na(use)] <- FALSE
  for (v in unique(c(hi, unlist(strsplit(terms, ":", fixed = TRUE)), time, "llm", "app"))) use <- use & !is.na(d[[v]])
  bad_lo <- use & !is.na(d[[lo]]) & d[[lo]] != d[[hi]]
  if (any(bad_lo)) stop("rows whose lower bound is present but differs from the upper bound: ", sum(bad_lo))
  # applications without an exact row have no finite intercept: left out (and counted)
  w0 <- which(use)
  ta <- data.table(a = d$app[w0], ex = !is.na(d[[lo]][w0]))[, .(nex = sum(ex), n = .N), by = a]
  bad <- ta[nex == 0]; apps_out <- nrow(bad); rows_out <- sum(bad$n)
  if (apps_out) use[w0[d$app[w0] %in% bad$a]] <- FALSE
  rm(ta, w0)
  st <- setup_design(d, hi, terms, time, use, chunk)
  kx <- st$kx; kd <- kx + 1L; n <- st$n; ix <- seq_len(kx)
  yv <- st$y; cz <- is.na(d[[lo]][st$w]); aix <- st$ba[st$blk]; G3 <- st$G3     # aix: the application (1..G3) of each row
  # one pass over the rows: log likelihood; want >= 1: gradient and negative Hessian of the dense parameters (gamma, tau), the
  # application sums for the absorbed intercepts; want = 2: score sums per LLM x application cell
  pass <- function(gam, tau, al, want) {
    ll <- 0
    gd <- numeric(kd); Hdd <- matrix(0, kd, kd); gA <- numeric(G3); dA <- numeric(G3); HdA <- matrix(0, G3, kd)
    if (want == 2L) { Sb <- matrix(0, st$P, kd); sfb <- numeric(st$P) } else Sb <- sfb <- NULL
    for (c in seq_len(nrow(st$chunks))) {
      b1 <- st$chunks[c, 1L]; b2 <- st$chunks[c, 2L]; r1 <- st$chunks[c, 3L]; r2 <- st$chunks[c, 4L]; rr <- r1:r2
      X <- design_chunk(st, r1, r2)
      a_ <- aix[rr]
      e <- drop(X %*% gam) + al[a_]
      yc <- yv[rr]; c1 <- cz[rr]; c0 <- !c1
      ee <- tau * yc - e
      lpa <- pnorm(ee, log.p = TRUE)                                   # a censored row: log Phi(tau u - e)
      ll <- ll + sum(lpa[c1]) + sum((log(tau) - 0.5 * log(2 * pi)) - 0.5 * ee[c0]^2)
      if (want >= 1L) {
        la <- exp(dnorm(ee, log = TRUE) - lpa); da <- la * (ee + la)
        s <- ifelse(c1, -la, ee)                                         # score with respect to the index
        wv <- ifelse(c1, da, 1)                                          # minus its second derivative
        gt <- ifelse(c1, la * yc, 1 / tau - ee * yc)                     # score with respect to tau
        hut <- ifelse(c1, da * yc, yc)
        htt <- ifelse(c1, -da * yc^2, -1 / tau^2 - yc^2)
        gd[ix] <- gd[ix] + drop(crossprod(X, s)); gd[kd] <- gd[kd] + sum(gt)
        Hdd[ix, ix] <- Hdd[ix, ix] + crossprod(X, X * wv)
        v <- drop(crossprod(X, hut)); Hdd[ix, kd] <- Hdd[ix, kd] - v; Hdd[kd, ix] <- Hdd[kd, ix] - v
        Hdd[kd, kd] <- Hdd[kd, kd] - sum(htt)
        ids <- sort(unique(a_))
        gA[ids] <- gA[ids] + rowsum(s, a_, reorder = TRUE)[, 1L]
        dA[ids] <- dA[ids] + rowsum(wv, a_, reorder = TRUE)[, 1L]
        HdA[ids, ] <- HdA[ids, ] + rowsum(cbind(X * wv, -hut), a_, reorder = TRUE)
        if (want == 2L) {
          bk <- st$blk[rr]
          Sb[b1:b2, ] <- rowsum(cbind(X * s, gt), bk, reorder = TRUE)
          sfb[b1:b2] <- rowsum(s, bk, reorder = TRUE)[, 1L]
        }
      }
    }
    list(ll = ll, gd = gd, Hdd = Hdd, gA = gA, dA = pmax(dA, 1e-300), HdA = HdA, Sb = Sb, sfb = sfb)
  }
  # Newton step with the application intercepts absorbed: Schur complement of their diagonal block
  step <- function(P) {
    M <- P$HdA / P$dA
    S <- P$Hdd - crossprod(P$HdA, M); S <- (S + t(S)) / 2
    rhs <- P$gd - drop(crossprod(P$HdA, P$gA / P$dA))
    pd <- TRUE
    dd <- tryCatch({ R <- chol(S); backsolve(R, backsolve(R, rhs, transpose = TRUE)) },
                   error = function(e) { pd <<- FALSE; drop(invsym(S) %*% rhs) })
    da <- (P$gA - drop(P$HdA %*% dd)) / P$dA
    list(dd = dd, da = da, dec = sum(P$gd * dd) + sum(P$gA * da), S = S, pd = pd, M = M)
  }
  ex <- !cz
  tau <- 1 / sd(yv[ex]); gam <- numeric(kx)                              # start: b = 0, sigma = sd of the exact values,
  al <- tau * (rowsum(yv, aix, reorder = TRUE)[, 1L] / tabulate(aix, G3))  # intercepts = the application means of y
  P <- pass(gam, tau, al, 1L); ll <- P$ll; conv <- 0L; it <- 0L
  if (!quiet) say(sprintf("intreg %s: N = %d (exact %d, censored %d), %d terms and time dummies, %d applications (%d left out without an exact row); start ll %.6f",
                          hi, n, sum(ex), sum(cz), kx, G3, apps_out, ll))
  for (it in seq_len(maxit)) {
    s <- step(P)
    if (!s$pd || !is.finite(s$dec) || s$dec < 0) { say(sprintf("intreg: the Hessian is not negative definite or the decrement is not finite at iteration %d: not converged", it)); break }
    if (s$dec < tol) { conv <- 1L; break }
    stp <- min(1, 5 / max(abs(c(s$dd, s$da)))); ok <- FALSE
    while (stp > 1e-10) {
      gn <- gam + stp * s$dd[ix]; tn <- tau + stp * s$dd[kd]; an <- al + stp * s$da
      if (!is.finite(tn) || tn <= 0 || !all(is.finite(c(gn, an)))) { stp <- stp / 2; next }
      Pn <- pass(gn, tn, an, 1L)
      if (is.finite(Pn$ll) && Pn$ll >= ll - 1e-12 * abs(ll)) { ok <- TRUE; break }
      stp <- stp / 2
    }
    if (!ok) { say("intreg: the line search failed at iteration", it); break }
    gam <- gn; tau <- tn; al <- an; ll <- Pn$ll; P <- Pn
    if (!quiet) say(sprintf("intreg iteration %d: ll = %.8f, decrement %.2e, step %g", it, ll, s$dec, stp))
  }
  # variance: scores per cell with the intercepts partialled out, summed by LLM and by application
  Pf <- pass(gam, tau, al, 2L)
  s <- step(Pf)
  Hi <- invsym(s$S)
  Sb <- Pf$Sb - s$M[st$ba, , drop = FALSE] * Pf$sfb
  S1 <- rowsum(Sb, st$bl, reorder = TRUE); S3 <- rowsum(Sb, st$ba, reorder = TRUE)
  J <- matrix(0, kd, kd); J[ix, ix] <- diag(1 / tau, kx); J[ix, kd] <- -gam / tau^2; J[kd, kd] <- -1 / tau^2
  W <- twoway_vcov(Hi, S1, S3, Sb, st$G1, st$G3, st$P, J)
  nm <- c(st$terms, if (length(st$mos)) paste0(time, "_", st$mos), "sigma")
  b <- c(gam / tau, 1 / tau); om <- which(diag(Hi) == 0); b[om] <- NA_real_; names(b) <- nm
  secs <- proc.time()[["elapsed"]] - t0
  if (!quiet) say(sprintf("intreg %s done: N = %d, ll = %.8f, converged %d after %d iterations, %.1f s", hi, n, Pf$ll, conv, it, secs))
  list(kind = "intreg", dv = hi, terms = terms, names = nm, b = b, V = W$V, V_psd = W$V_psd, V_llm = W$V_llm, V_app = W$V_app,
       minev = W$minev, maxev = W$maxev, psd_fixed = W$psd_fixed, N = n, n_exact = sum(ex), n_cens = sum(cz),
       llms = st$G1, apps = st$G3, cells = st$P, apps_left_out = apps_out, rows_left_out = rows_out,
       loglik = Pf$ll, converged = conv, iterations = it, decrement = s$dec, secs = secs, notident = nm[om])
}

# ------------------------------------------------------------------------------------------------------------------ output
# one row per reported term: b, the two-way SE (after the eigenvalue repair, if one was needed), z, p (normal), and the fit's
# counts. include: the terms to report (default: the regressors and sigma, not the time dummies)
tidy_fit <- function(f, table, column, include = c(f$terms, "sigma")) {
  j <- match(include, f$names)
  se <- sqrt(pmax(diag(f$V_psd)[j], 0)); se[!is.finite(se) | se == 0] <- NA_real_
  b <- unname(f$b[j]); z <- b / se
  data.table(table = table, column = column, term = include, b = b, se = se, z = z, p = 2 * pnorm(-abs(z)),
             N = f$N, listed = f$n_exact, apps = f$apps, llms = f$llms, loglik = f$loglik, converged = f$converged,
             iterations = f$iterations, psd_fixed = as.integer(f$psd_fixed))
}

peak_mem_gb <- function() {   # peak memory (working set) of this R process so far in GB (Windows and Linux; NA elsewhere)
  tryCatch({
    if (.Platform$OS.type == "windows") {
      x <- system2("powershell", c("-NoProfile", "-Command", shQuote(sprintf("(Get-Process -Id %d).PeakWorkingSet64", Sys.getpid()))), stdout = TRUE)
      as.numeric(x[length(x)]) / 1024^3
    } else if (file.exists("/proc/self/status")) {
      m <- readLines("/proc/self/status"); as.numeric(sub("[^0-9]*([0-9]+).*", "\\1", m[grepl("^VmHWM", m)])) / 1024^2
    } else NA_real_
  }, error = function(e) NA_real_)
}
