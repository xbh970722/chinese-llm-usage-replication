# routines.R
# The estimation routines of the online appendix's robustness tables other than the interval regressions (those use
# engine.R's fit_intreg):
#   fit_glm_app()  probit or Tobit with application intercepts absorbed exactly and month dummies, two-way clustered
#                  standard errors (B.7 Tobit, the selection equation of B.8)
#   fit_ols_app()  linear regression with application and month fixed effects (within-application transformation), two-way
#                  clustered standard errors with the factor (N - 1) / (N - K) (the outcome equation of B.8)
#   fit_ologit()   ordered logit with application intercepts absorbed exactly and month dummies, two-way clustered standard
#                  errors (B.2)
#   first_stage()  the pair-level first stages of B.4 to B.6: linear regressions of the four LLM variables on the instruments
#                  and the exogenous regressors with application and month fixed effects; standard errors clustered by LLM;
#                  the fitted values (open weights: the linear probability model's fitted value clipped to [0, 1]) and the
#                  residuals (open weights: open weights minus the clipped fitted value)
# All use engine.R's setup_design(), design_chunk(), invsym() and twoway_vcov(). Base R and data.table only.

# ---------------------------------------------------------------------------------------------- probit and Tobit
# kind "probit": y is 0/1. kind "tobit": censored from below at L (and from above at U; U = 100 is never reached here).
# Applications whose outcome does not vary (probit: all 0 or all 1; Tobit: no value above L) have no finite intercept: left
# out first (and counted). Newton's method with the intercepts absorbed (Schur complement), step halving until the log
# likelihood does not fall, stop when the decrement is below 1e-9. The Tobit in Olsen's parametrization; it reports b and the
# error variance var_e by the delta method.
fit_glm_app <- function(d, kind, y, terms, time = "month", rows = NULL, L = 0, U = 100, maxit = 80L, chunk = 300000L, quiet = FALSE) {
  t0 <- proc.time()[["elapsed"]]
  tobit <- identical(kind, "tobit"); if (!tobit && !identical(kind, "probit")) stop("kind must be probit or tobit")
  use <- if (is.null(rows)) rep(TRUE, nrow(d)) else as.logical(rows)
  use[is.na(use)] <- FALSE
  for (v in unique(c(y, unlist(strsplit(terms, ":", fixed = TRUE)), time, "llm", "app"))) use <- use & !is.na(d[[v]])
  w0 <- which(use)
  pos <- if (tobit) as.numeric(d[[y]][w0] > L) else as.numeric(d[[y]][w0])
  ta <- data.table(a = d$app[w0], p = pos)[, .(sy = sum(p), cn = .N), by = a]
  bad <- ta[sy == 0 | (!tobit & sy == cn), a]
  apps_out <- length(bad); rows_out <- 0L
  if (apps_out) { dr <- use & d$app %in% bad; rows_out <- sum(dr); use <- use & !dr }
  rm(ta, pos, w0)
  st <- setup_design(d, y, terms, time, use, chunk)
  kx <- st$kx; kd <- kx + as.integer(tobit); n <- st$n; G3 <- st$G3; ix <- seq_len(kx)
  frow <- st$ba[st$blk]                                              # the application (1..G3) of each row
  pass <- function(th, al, want, keep_eta = FALSE) {
    bx <- th[ix]; tau <- if (tobit) th[kd] else NA_real_
    ll <- 0; gd <- numeric(kd); Hdd <- matrix(0, kd, kd)
    gL <- numeric(G3); dL <- numeric(G3); HdL <- matrix(0, G3, kd)
    if (want == 2L) { Sb <- matrix(0, st$P, kd); sfb <- numeric(st$P) } else Sb <- sfb <- NULL
    eta <- if (keep_eta) numeric(n) else NULL
    for (c in seq_len(nrow(st$chunks))) {
      b1 <- st$chunks[c, 1L]; b2 <- st$chunks[c, 2L]; r1 <- st$chunks[c, 3L]; r2 <- st$chunks[c, 4L]; rr <- r1:r2
      X <- design_chunk(st, r1, r2)
      li <- frow[rr]
      e <- drop(X %*% bx) + al[li]
      if (keep_eta) eta[rr] <- e
      yc <- st$y[rr]
      if (!tobit) {
        q <- 2 * yc - 1; z <- q * e
        lp <- pnorm(z, log.p = TRUE); ll <- ll + sum(lp)
        if (want >= 1L) { lam <- exp(dnorm(z, log = TRUE) - lp); s <- q * lam; wv <- lam * (lam + z) }
      } else {
        cL <- yc <= L; cR <- yc >= U; c0 <- !(cL | cR)
        a <- tau * L - e; bb <- e - tau * U; ee <- tau * yc - e
        lpa <- pnorm(a, log.p = TRUE); lpb <- pnorm(bb, log.p = TRUE)
        ll <- ll + sum(lpa[cL]) + sum(lpb[cR]) + sum((log(tau) - 0.5 * log(2 * pi)) - 0.5 * ee[c0]^2)
        if (want >= 1L) {
          la <- exp(dnorm(a, log = TRUE) - lpa); lb <- exp(dnorm(bb, log = TRUE) - lpb)
          da <- la * (a + la); db <- lb * (bb + lb)
          gu <- -cL * la + cR * lb + c0 * ee
          gt <- cL * la * L - cR * lb * U + c0 * (1 / tau - ee * yc)
          huu <- -cL * da - cR * db - c0
          hut <- cL * da * L + cR * db * U + c0 * yc
          htt <- -cL * da * (L^2) - cR * db * (U^2) + c0 * (-1 / (tau^2) - yc * yc)
          s <- gu; wv <- -huu
        }
      }
      if (want >= 1L) {
        gd[ix] <- gd[ix] + drop(crossprod(X, s))
        Hdd[ix, ix] <- Hdd[ix, ix] + crossprod(X, X * wv)
        if (tobit) {
          gd[kd] <- gd[kd] + sum(gt)
          v <- drop(crossprod(X, hut))
          Hdd[ix, kd] <- Hdd[ix, kd] - v; Hdd[kd, ix] <- Hdd[kd, ix] - v
          Hdd[kd, kd] <- Hdd[kd, kd] - sum(htt)
        }
        ids <- sort(unique(li))
        gL[ids] <- gL[ids] + rowsum(s, li, reorder = TRUE)[, 1L]
        dL[ids] <- dL[ids] + rowsum(wv, li, reorder = TRUE)[, 1L]
        PX <- rowsum(X * wv, li, reorder = TRUE)
        if (tobit) PX <- cbind(PX, rowsum(-hut, li, reorder = TRUE)[, 1L])
        HdL[ids, ] <- HdL[ids, ] + PX
        if (want == 2L) {
          bk <- st$blk[rr]
          Sb[b1:b2, ] <- rowsum(if (tobit) cbind(X * s, gt) else X * s, bk, reorder = TRUE)
          sfb[b1:b2] <- rowsum(s, bk, reorder = TRUE)[, 1L]
        }
      }
    }
    list(ll = ll, gd = gd, Hdd = Hdd, gL = gL, dL = dL, HdL = HdL, Sb = Sb, sfb = sfb, eta = eta)
  }
  # start values: b = 0; probit: intercepts qnorm(application mean); Tobit: 1 / sd(y) and the application means / sd(y)
  th <- numeric(kd)
  sy <- rowsum(st$y, frow, reorder = TRUE)[, 1L]; sn <- tabulate(frow, G3)
  if (!tobit) al <- qnorm(sy / sn) else { s0 <- sd(st$y); th[kd] <- 1 / s0; al <- (sy / sn) / s0 }
  conv <- 0L; it <- 0L
  P <- pass(th, al, 1L); ll <- P$ll
  if (!quiet) say(sprintf("%s %s: N = %d, %d dense parameters, %d applications (%d left out without variation), start ll %.6f", kind, y, n, kd, G3, apps_out, ll))
  for (it in seq_len(maxit)) {
    M <- P$HdL / P$dL
    Sc <- P$Hdd - crossprod(P$HdL, M); rhs <- P$gd - drop(crossprod(P$HdL, P$gL / P$dL))
    Sc <- (Sc + t(Sc)) / 2
    dd <- tryCatch({ R <- chol(Sc); backsolve(R, backsolve(R, rhs, transpose = TRUE)) }, error = function(e) NULL)
    if (is.null(dd) || anyNA(dd)) dd <- drop(invsym(Sc) %*% rhs)
    da <- (P$gL - drop(P$HdL %*% dd)) / P$dL; dec <- sum(P$gd * dd) + sum(P$gL * da)
    if (dec < 1e-9) { conv <- 1L; break }
    stp <- 1; ok <- FALSE
    while (stp > 1e-10) {
      thn <- th + stp * dd; aln <- al + stp * da
      if (tobit && thn[kd] <= 0) { stp <- stp / 2; next }
      Pn <- pass(thn, aln, 1L)
      if (is.finite(Pn$ll) && Pn$ll >= ll - 1e-12 * abs(ll)) { ok <- TRUE; break }
      stp <- stp / 2
    }
    if (!ok) { say(kind, ": the line search failed at iteration", it); break }
    th <- thn; al <- aln; ll <- Pn$ll; P <- Pn
    if (!quiet) say(sprintf("%s iteration %d: ll = %.8f, decrement %.2e, step %g", kind, it, ll, dec, stp))
  }
  # the inverse of the partialled Hessian at the estimates (a column the intercepts take up almost wholly is left out)
  Pf <- pass(th, al, 2L, keep_eta = TRUE)
  M <- Pf$HdL / Pf$dL
  Sc <- Pf$Hdd - crossprod(Pf$HdL, M); Sc <- (Sc + t(Sc)) / 2
  ab <- which(diag(Sc) < 1e-10 * pmax(diag(Pf$Hdd), 1e-300))
  if (length(ab)) { Sc[ab, ] <- 0; Sc[, ab] <- 0 }
  Hi <- invsym(Sc)
  # the variance: the intercepts recovered from the linear index (eta - X b, constant within an application), the scores of
  # the LLM x application cells with the intercepts partialled out, summed by LLM and by application
  xb0 <- numeric(n)
  for (c in seq_len(nrow(st$chunks))) { r1 <- st$chunks[c, 3L]; r2 <- st$chunks[c, 4L]; xb0[r1:r2] <- drop(design_chunk(st, r1, r2) %*% th[ix]) }
  t1 <- data.table(a = frow, v = Pf$eta - xb0)[, .(s = sum(v), n = .N), by = a]
  alr <- numeric(G3); cnr <- numeric(G3); alr[t1$a] <- t1$s; cnr[t1$a] <- t1$n; alr <- alr / cnr
  P2 <- pass(th, alr, 2L)
  M2 <- P2$HdL / P2$dL
  Sb <- P2$Sb - M2[st$ba, , drop = FALSE] * P2$sfb
  S1 <- rowsum(Sb, st$bl, reorder = TRUE); S3 <- rowsum(Sb, st$ba, reorder = TRUE)
  J <- NULL; nm <- c(terms, if (length(st$mos)) paste0(time, "_", st$mos)); b <- th
  if (tobit) {
    tau <- th[kd]; gam <- th[ix]
    J <- matrix(0, kd, kd); J[ix, ix] <- diag(1 / tau, kx); J[ix, kd] <- -gam / tau^2; J[kd, kd] <- -2 / tau^3
    b <- c(gam / tau, 1 / tau^2); nm <- c(nm, "var_e")
  }
  W <- twoway_vcov(Hi, S1, S3, Sb, st$G1, st$G3, st$P, J)
  # a parameter is not identified when the generalized inverse drops it, or when its variance by LLM or by application (from the
  # first scores, as computed with the fit's own intercepts) is not positive
  Sb0 <- Pf$Sb - M[st$ba, , drop = FALSE] * Pf$sfb
  f1 <- function(S, G) Hi %*% crossprod(S) %*% Hi * (G / (G - 1))
  V1 <- f1(rowsum(Sb0, st$bl, reorder = TRUE), st$G1); V3 <- f1(rowsum(Sb0, st$ba, reorder = TRUE), st$G3)
  if (tobit) { V1 <- J %*% V1 %*% t(J); V3 <- J %*% V3 %*% t(J) }
  om <- which(diag(Hi) == 0)
  vb <- setdiff(which(!(is.finite(diag(V1)) & diag(V1) > 0) | !(is.finite(diag(V3)) & diag(V3) > 0)), om)
  b[c(om, vb)] <- NA_real_; names(b) <- nm
  secs <- proc.time()[["elapsed"]] - t0
  if (!quiet) say(sprintf("%s %s done: N = %d, ll = %.8f, converged %d after %d iterations, %.1f s", kind, y, n, Pf$ll, conv, it, secs))
  list(kind = kind, y = y, terms = terms, names = nm, b = b, V = W$V, V_psd = W$V_psd, minev = W$minev, psd_fixed = W$psd_fixed,
       N = n, npos = sum(st$y > 0), llms = st$G1, apps = st$G3, cells = st$P, apps_left_out = apps_out, rows_left_out = rows_out,
       loglik = Pf$ll, converged = conv, iterations = it, eta = Pf$eta, w = st$w, secs = secs)
}

# ---------------------------------------------------------------------------------------------- linear, application fixed effects
# as regress y x i.month i.app with standard errors clustered by LLM and by application: K counts the application intercepts
fit_ols_app <- function(d, y, terms, time = "month", rows = NULL) {
  use <- if (is.null(rows)) rep(TRUE, nrow(d)) else as.logical(rows)
  use[is.na(use)] <- FALSE
  for (v in unique(c(y, unlist(strsplit(terms, ":", fixed = TRUE)), time, "llm", "app"))) use <- use & !is.na(d[[v]])
  st <- setup_design(d, y, terms, time, use, chunk = .Machine$integer.max)
  X <- design_chunk(st, 1L, st$n)
  nm <- c(terms, if (length(st$mos)) paste0(time, "_", st$mos)); colnames(X) <- nm
  aix <- st$ba[st$blk]; cnt <- tabulate(aix, st$G3)
  Xt <- X - (rowsum(X, aix, reorder = TRUE) / cnt)[aix, , drop = FALSE]; rm(X)
  yt <- st$y - (rowsum(st$y, aix, reorder = TRUE)[, 1L] / cnt)[aix]
  Hi <- invsym(crossprod(Xt))
  om <- attr(Hi, "dropped")
  b <- drop(Hi %*% crossprod(Xt, yt))
  e <- yt - drop(Xt %*% b)
  Sb <- rowsum(Xt * e, st$blk, reorder = TRUE)
  S1 <- rowsum(Sb, st$bl, reorder = TRUE); S3 <- rowsum(Sb, st$ba, reorder = TRUE)
  K <- ncol(Xt) - length(om) + st$G3
  adj <- (st$n - 1) / (st$n - K)
  W <- twoway_vcov(Hi, S1, S3, Sb, st$G1, st$G3, st$P, NULL, adj)
  b[om] <- NA_real_; names(b) <- nm
  ssr <- sum(e^2)
  list(kind = "ols", y = y, terms = terms, names = nm, b = b, V = W$V, V_psd = W$V_psd, minev = W$minev, psd_fixed = W$psd_fixed,
       N = st$n, llms = st$G1, apps = st$G3, cells = st$P, K = K, r2 = 1 - ssr / sum((st$y - mean(st$y))^2), r2_within = 1 - ssr / sum(yt^2),
       rmse = sqrt(ssr / (st$n - K)), converged = 1L, iterations = 1L, w = st$w)
}

# ---------------------------------------------------------------------------------------------- ordered logit
# as Stata's ologit with i.app: cut points cut1 < ... < cut(J-1) and no constant; the intercept of the application with the
# most pairs (ties: the lower application number) is fixed at 0. Categories: the distinct values of y in the sample.
# Applications whose pairs are all in the top or all in the bottom category have no finite intercept: left out, again until
# none is left. Newton's method on the observed Hessian with the intercepts absorbed (Schur complement), step halving (the log
# likelihood must not fall and the cut points must stay ordered), no parameter moving by more than 5 in a step, stop when the
# decrement is below 1e-10. The rows are processed in chunks of whole LLM x application cells (memory); the sums are the same
# as over all rows at once up to the order of floating-point additions.
fit_ologit <- function(d, y, terms, time = "month", rows = NULL, tol = 1e-10, maxit = 200L, chunk = 300000L, quiet = FALSE) {
  t0 <- proc.time()[["elapsed"]]
  use <- if (is.null(rows)) rep(TRUE, nrow(d)) else as.logical(rows)
  use[is.na(use)] <- FALSE
  for (v in unique(c(y, unlist(strsplit(terms, ":", fixed = TRUE)), time, "llm", "app"))) use <- use & !is.na(d[[v]])
  ndl <- 0L; ndr <- 0L
  repeat {
    w <- which(use); yy <- d[[y]][w]; lev <- sort(unique(yy)); ap <- d$app[w]
    ta <- data.table(a = ap, y = yy)[, .(mn = min(y), mx = max(y), n = .N), by = a]
    bad <- ta[mn == max(lev) | mx == min(lev)]
    if (!nrow(bad)) break
    ndl <- ndl + nrow(bad); ndr <- ndr + sum(bad$n); use[w[ap %in% bad$a]] <- FALSE
  }
  rm(w, yy, ap, ta)
  st <- setup_design(d, y, terms, time, use, chunk)
  J <- length(lev); if (J < 3L) stop("fewer than 3 categories")
  n <- st$n; yc <- match(st$y, lev); nk <- J - 1L; px <- st$kx; kd <- px + nk
  aix <- st$ba[st$blk]; G3 <- st$G3
  b0 <- which.max(tabulate(aix, G3))                                  # the base application: the most pairs (ties: the lower number)
  acc <- function(v, idx) { o <- numeric(nk); if (!length(v)) return(o); r <- rowsum(v, idx, reorder = TRUE); o[as.integer(rownames(r))] <- r[, 1L]; o }
  ib <- seq_len(px); ik <- px + seq_len(nk)
  # one pass over the rows: the log likelihood; want: the gradient and the negative Hessian of the dense parameters (b, cut
  # points), the application sums for the absorbed intercepts; cells: the score sums per LLM x application cell
  pass <- function(beta, kap, al, want, cells = FALSE) {
    ll <- 0
    if (want) {
      gth <- numeric(kd); Nth <- matrix(0, kd, kd); dk <- numeric(nk); off <- numeric(nk)
      ga <- numeric(G3); D <- numeric(G3); Nat <- matrix(0, G3, kd)
      if (cells) { Ub <- matrix(0, st$P, kd); sfb <- numeric(st$P) }
    }
    for (c in seq_len(nrow(st$chunks))) {
      b1 <- st$chunks[c, 1L]; b2 <- st$chunks[c, 2L]; r1 <- st$chunks[c, 3L]; r2 <- st$chunks[c, 4L]; rr <- r1:r2; m <- length(rr)
      X <- design_chunk(st, r1, r2)
      a_ <- aix[rr]; y_ <- yc[rr]
      eta <- drop(X %*% beta) + al[a_]
      up <- y_ < J; lo <- y_ > 1L; iu <- which(up); il <- which(lo); ku <- y_[iu]; kl <- y_[il] - 1L
      a <- rep(Inf, m); b <- rep(-Inf, m)
      a[iu] <- kap[ku] - eta[iu]; b[il] <- kap[kl] - eta[il]
      p <- ifelse(b > 0, plogis(-b) - plogis(-a), plogis(a) - plogis(b))
      ll <- ll + sum(log(p))
      if (!want) next
      Fa <- plogis(a); Fb <- plogis(b); fa <- dlogis(a); fb <- dlogis(b)
      fpa <- fa * (1 - 2 * Fa); fpb <- fb * (1 - 2 * Fb)
      se <- -(fa - fb) / p
      hee <- (fpa - fpb) / p - se^2
      su <- fa / p; sl <- -fb / p
      huu <- fpa / p - su^2; hll <- -fpb / p - sl^2
      hue <- -fpa / p - su * se; hle <- fpb / p - sl * se
      hul <- -su * sl
      C <- matrix(0, m, nk); C[cbind(iu, ku)] <- hue[iu]; C[cbind(il, kl)] <- C[cbind(il, kl)] + hle[il]     # d2 l / d eta d cut_k
      Sk <- matrix(0, m, nk); Sk[cbind(iu, ku)] <- su[iu]; Sk[cbind(il, kl)] <- Sk[cbind(il, kl)] + sl[il]    # d l / d cut_k
      gth <- gth + c(drop(crossprod(X, se)), colSums(Sk))
      XH <- X * (-hee)
      Nth[ib, ib] <- Nth[ib, ib] + crossprod(X, XH)
      Nth[ib, ik] <- Nth[ib, ik] - crossprod(X, C)
      dk <- dk - (acc(huu[iu], ku) + acc(hll[il], kl))
      mid2 <- which(up & lo)
      if (length(mid2) && nk >= 2L) off <- off + acc(-hul[mid2], y_[mid2] - 1L)   # between cut_(j-1) and cut_j for rows of category j
      ids <- sort(unique(a_))
      ga[ids] <- ga[ids] + rowsum(se, a_, reorder = TRUE)[, 1L]
      D[ids] <- D[ids] + rowsum(-hee, a_, reorder = TRUE)[, 1L]
      Nat[ids, ] <- Nat[ids, ] + cbind(rowsum(XH, a_, reorder = TRUE), rowsum(-C, a_, reorder = TRUE))
      if (cells) {
        bk <- st$blk[rr]
        Ub[b1:b2, ] <- rowsum(cbind(X * se, Sk), bk, reorder = TRUE)
        sfb[b1:b2] <- rowsum(se, bk, reorder = TRUE)[, 1L]
      }
    }
    if (!want) return(list(ll = ll))
    Nth[ik, ib] <- t(Nth[ib, ik])
    Nkk <- diag(dk, nk)
    if (nk >= 2L) for (k in seq_len(nk - 1L)) { Nkk[k, k + 1L] <- off[k]; Nkk[k + 1L, k] <- off[k] }
    Nth[ik, ik] <- Nkk
    out <- list(ll = ll, gth = gth, Nth = Nth, ga = ga, D = pmax(D, 1e-300), Nat = Nat)
    if (cells) { out$Ub <- Ub; out$sfb <- sfb }
    out
  }
  solve_step <- function(P) {
    r <- seq_len(G3)[-b0]                                          # the base application's intercept is fixed at 0
    M <- P$Nat[r, , drop = FALSE] / P$D[r]
    S <- P$Nth - crossprod(P$Nat[r, , drop = FALSE], M)
    rhs <- P$gth - drop(crossprod(M, P$ga[r]))
    S <- (S + t(S)) / 2
    pd <- TRUE
    dth <- tryCatch({ R <- chol(S); backsolve(R, backsolve(R, rhs, transpose = TRUE)) }, error = function(e) { pd <<- FALSE; drop(invsym(S) %*% rhs) })
    da <- numeric(G3); da[r] <- (P$ga[r] - drop(P$Nat[r, , drop = FALSE] %*% dth)) / P$D[r]
    list(dth = dth, da = da, dec = sum(P$gth * dth) + sum(P$ga[r] * da[r]), S = S, pd = pd)
  }
  beta <- numeric(px); al <- numeric(G3)
  kap <- qlogis(cumsum(tabulate(yc, J))[seq_len(nk)] / n)
  P <- pass(beta, kap, al, TRUE); ll <- P$ll; conv <- 0L; it <- 0L
  if (!quiet) say(sprintf("ologit %s: N = %d, %d categories, %d terms and time dummies, %d applications (%d left out with %d pairs); start ll %.6f", y, n, J, px, G3, ndl, ndr, ll))
  for (it in seq_len(maxit)) {
    s <- solve_step(P)
    if (!s$pd || !is.finite(s$dec) || s$dec < 0) { say(sprintf("ologit: the Hessian is not negative definite or the decrement is not finite at iteration %d: not converged", it)); break }
    if (s$dec < tol) { conv <- 1L; break }
    stp <- min(1, 5 / max(abs(c(s$dth, s$da)))); ok <- FALSE
    while (stp > 1e-10) {
      bn <- beta + stp * s$dth[ib]; kn <- kap + stp * s$dth[ik]; an <- al + stp * s$da
      if (!all(is.finite(c(bn, kn, an))) || (nk >= 2L && any(diff(kn) <= 0))) { stp <- stp / 2; next }
      Pn <- pass(bn, kn, an, FALSE)
      if (is.finite(Pn$ll) && Pn$ll >= ll - 1e-12 * abs(ll)) { ok <- TRUE; break }
      stp <- stp / 2
    }
    if (!ok) { say("ologit: the line search failed at iteration", it); break }
    beta <- bn; kap <- kn; al <- an
    P <- pass(beta, kap, al, TRUE); ll <- P$ll
    if (!quiet) say(sprintf("ologit iteration %d: ll = %.8f, decrement %.2e, step %g", it, ll, s$dec, stp))
  }
  # the variance: scores of the LLM x application cells with the intercepts partialled out (the base application: nothing)
  Pc <- pass(beta, kap, al, TRUE, cells = TRUE)
  s <- solve_step(Pc)
  Hi <- invsym(s$S)
  M <- Pc$Nat / Pc$D; M[b0, ] <- 0
  Ub <- Pc$Ub - M[st$ba, , drop = FALSE] * Pc$sfb
  S1 <- rowsum(Ub, st$bl, reorder = TRUE); S3 <- rowsum(Ub, st$ba, reorder = TRUE)
  W <- twoway_vcov(Hi, S1, S3, Ub, st$G1, st$G3, st$P)
  b <- c(beta, kap); nm <- c(terms, if (length(st$mos)) paste0(time, "_", st$mos), paste0("cut", seq_len(nk)))
  om <- which(diag(Hi) == 0); b[om] <- NA_real_; names(b) <- nm
  secs <- proc.time()[["elapsed"]] - t0
  if (!quiet) say(sprintf("ologit %s done: N = %d, ll = %.8f, converged %d after %d iterations, %.1f s", y, n, ll, conv, it, secs))
  list(kind = "ologit", y = y, terms = terms, names = nm, b = b, V = W$V, V_psd = W$V_psd, minev = W$minev, psd_fixed = W$psd_fixed,
       N = n, llms = st$G1, apps = st$G3, cells = st$P, apps_left_out = ndl, rows_left_out = ndr, levels = lev, ncat = tabulate(yc, J),
       loglik = ll, converged = conv, iterations = it, decrement = s$dec, secs = secs)
}

# ---------------------------------------------------------------------------------------------- first stages (B.4 to B.6)
# rows: the 15-day sample; feats: the application features of the column's model (Chinese LLM x each is an exogenous
# regressor). Regressors: the four instruments, Chinese LLM, Application Size, Chinese LLM x the features, the month dummies;
# application fixed effects by the within-application transformation. Standard errors clustered by LLM with the factors
# G / (G - 1) and (N - 1) / (N - K), K counting the application intercepts.
FS_Y <- c(tech = "tech", elo = "elo", price = "lnprice", open = "open")
FS_Z <- c("iv_tech15", "iv_elo15", "iv_price15", "iv_open_own")
FS_FEAT_ORDER <- c("bizcust", "userpick", "cndev", "flatsub")          # the order of the original runs (alphabetical there)
first_stage <- function(d, rows, feats = character(0)) {
  w <- which(rows); n <- length(w)
  ap <- d$app[w]; ua <- sort(unique(ap)); aix <- match(ap, ua); G3 <- length(ua); cnt <- tabulate(aix, G3)
  gl <- d$llm[w]; mo <- d$month[w]; mos <- sort(unique(mo))
  feats <- FS_FEAT_ORDER[FS_FEAT_ORDER %in% feats]
  # the regressors, demeaned within application column by column (memory): instruments, Chinese LLM, Application Size,
  # Chinese LLM x the features, the month dummies (the first month is the base)
  xn <- c(FS_Z, "china", "lnappsize", if (length(feats)) paste0("china:", feats), if (length(mos) > 1L) paste0("month_", mos[-1L]))
  Xt <- matrix(0, n, length(xn), dimnames = list(NULL, xn))
  dm <- function(v) v - (rowsum(v, aix, reorder = TRUE)[, 1L] / cnt)[aix]
  for (j in seq_along(xn)) {
    v <- if (j <= 4L) as.double(d[[FS_Z[j]]][w]) else if (xn[j] == "china") as.double(d$china[w]) else if (xn[j] == "lnappsize") as.double(d$lnappsize[w])
         else if (startsWith(xn[j], "china:")) as.double(d$china[w] * d[[sub("^china:", "", xn[j])]][w]) else as.double(mo == mos[match(xn[j], paste0("month_", mos))])
    if (anyNA(v)) stop("a blank regressor in the first-stage sample: ", xn[j])
    Xt[, j] <- dm(v)
    if (j %% 4L == 0L) invisible(gc(FALSE))                         # memory: free the temporaries of the last columns
  }
  Y <- vapply(FS_Y, function(v) as.double(d[[v]][w]), numeric(n))
  if (anyNA(Y)) stop("a blank LLM variable in the first-stage sample")
  Yt <- Y; for (j in 1:4) Yt[, j] <- dm(Y[, j])
  K <- ncol(Xt) + G3; iz <- seq_along(FS_Z)
  XtX <- crossprod(Xt); Hi <- solve(XtX); XY <- crossprod(Xt, Yt); B <- Hi %*% XY; Er <- Yt - Xt %*% B
  Fv <- Y - Er                                                      # the fitted value with the fixed effects (y - residual)
  # the within R2: y after the application and month fixed effects only (residual sum of squares of y on the month columns)
  mcols <- grep("^month_", xn)
  rss_m <- if (length(mcols)) colSums(Yt^2) - colSums(XY[mcols, , drop = FALSE] * solve(XtX[mcols, mcols, drop = FALSE], XY[mcols, , drop = FALSE])) else colSums(Yt^2)
  vc <- function(e) {                                               # clustered by LLM, column by column (memory)
    S <- matrix(0, length(unique(gl)), ncol(Xt))
    for (j in seq_len(ncol(Xt))) { S[, j] <- rowsum(Xt[, j] * e, gl, reorder = TRUE)[, 1L]; if (j %% 4L == 0L) invisible(gc(FALSE)) }
    G <- nrow(S); list(V = Hi %*% crossprod(S) %*% Hi * (G / (G - 1)) * ((n - 1) / (n - K)), G = G)
  }
  wald <- function(b, V) tryCatch(drop(t(b) %*% solve(V, b)), error = function(e) NA_real_)
  rx <- xn[seq_len(length(FS_Z) + 2L + length(feats))]; out <- list(); stats <- list()
  for (j in 1:4) {
    y <- Y[, j]; e <- Er[, j]
    vL <- vc(e)
    FL <- wald(B[iz, j], vL$V[iz, iz]) / length(iz)
    o <- setdiff(1:4, j); Pi <- B[, o, drop = FALSE]                  # Sanderson-Windmeijer: y_j less its 2SLS fit on the other three
    XtE <- XtX[, -iz, drop = FALSE]
    HXo <- rbind(cbind(crossprod(Pi, XY[, o, drop = FALSE]), crossprod(Pi, XtE)), cbind(XY[-iz, o, drop = FALSE], XtX[-iz, -iz, drop = FALSE]))
    Hy <- c(crossprod(Pi, XY[, j]), XY[-iz, j])
    cf <- solve(HXo, Hy)
    ev <- Yt[, j] - drop(Yt[, o, drop = FALSE] %*% cf[seq_along(o)]) - drop(Xt %*% c(rep(0, length(iz)), cf[-seq_along(o)]))
    bg <- drop(Hi %*% crossprod(Xt, ev)); eg <- ev - drop(Xt %*% bg)
    sL <- vc(eg)
    SWL <- wald(bg[iz], sL$V[iz, iz]) / (length(iz) - 4L + 1L)
    ssr <- sum(e^2)
    se <- sqrt(pmax(diag(vL$V), 0))[seq_along(rx)]; bj <- B[seq_along(rx), j]
    out[[j]] <- tidy_rows("tableA6", names(FS_Y)[j], NA_integer_, rx, bj, NULL, n, sum(d$listed[w]), G3, vL$G, se = se)
    stats[[j]] <- data.table(table = "tableA6", part = names(FS_Y)[j], term = c("R2", "R2_within", "F_instruments", "SW_F"),
                             b = c(1 - ssr / sum((y - mean(y))^2), 1 - ssr / rss_m[j], FL, SWL),
                             p = c(NA, NA, pf(FL, length(iz), vL$G - 1, lower.tail = FALSE), pf(SWL, 1, sL$G - 1, lower.tail = FALSE)),
                             N = n, apps = G3, llms = vL$G)
  }
  rm(Xt, Yt)
  # open weights: the linear probability model's fitted value clipped to [0, 1]; its residual is open weights minus that value
  f0 <- Fv[, 4]; fst <- pmin(1, pmax(0, f0))
  clip <- c(n_below_0 = sum(f0 < 0), n_above_1 = sum(f0 > 1))
  Fv[, 4] <- fst; Er[, 4] <- Y[, 4] - fst
  ch <- d$china[w] == 1L
  cm <- vapply(seq_len(ncol(Er)), function(a) mean(Er[ch, a]), 0)    # the residuals' means over the Chinese pairs (for centring)
  list(w = w, fitted = Fv, resid = Er, resid_mean_china = cm, coef = rbindlist(out), stats = rbindlist(stats), clip = clip, N = n,
       apps = G3, month_dummies = max(0L, length(mos) - 1L))
}

# puts first-stage results onto the pairs: ps_<v> (fitted values), cfr_<v> (residuals), cfc_<v> (residuals centred on their
# mean over the Chinese pairs); blank outside the first-stage sample
add_first_stage <- function(d, fs, what = c("ps", "cfr", "cfc")) {
  for (a in seq_along(FS_Y)) {
    v <- names(FS_Y)[a]
    if ("ps" %in% what) { x <- rep(NA_real_, nrow(d)); x[fs$w] <- fs$fitted[, a]; set(d, j = paste0("ps_", v), value = x) }
    if ("cfr" %in% what) { x <- rep(NA_real_, nrow(d)); x[fs$w] <- fs$resid[, a]; set(d, j = paste0("cfr_", v), value = x) }
    if ("cfc" %in% what) { x <- rep(NA_real_, nrow(d)); x[fs$w] <- fs$resid[, a] - fs$resid_mean_china[a]; set(d, j = paste0("cfc_", v), value = x) }
  }
  invisible(d)
}
