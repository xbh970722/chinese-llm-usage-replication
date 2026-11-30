# A08_heckman.R
# Table B.8: Heckman two-step. The day-before sample (in_lag = 1: 7,770,045 pairs). Selection equation (part step1): probit of
# listed on Table 4's regressors and three instruments from the application's previous list (thr_share, thr_lntok, thr_nlist),
# application intercepts absorbed exactly, month dummies. Outcome equation (part step2): linear regression of LLM Usage
# (ln tokens) on Table 4's regressors and the inverse Mills ratio of the selection equation's index, among the listed pairs,
# application and month fixed effects. Standard errors of both clustered by LLM and by application (step 2 not corrected for
# the estimated Mills ratio). Also the joint Wald test of the three instruments in step 1 (part step1_wald).
# Run from the package folder:  Rscript code/A08_heckman.R [cols=12,1] [sample=50]     Output: output/tableA8_heckman.csv
source(file.path("code", "engine.R")); source(file.path("code", "columns.R")); source(file.path("code", "routines.R"))
ZV <- c("thr_share", "thr_lntok", "thr_nlist")
run_table("tableA8_heckman", need = c("month", "listed", "lntok_hi", "in_lag", ZV, BASE, FEATURES), fit_column = function(d, k) {
  X <- col_terms(k)
  f1 <- fit_glm_app(d, "probit", "listed", c(X, ZV), time = "month", rows = d$in_lag == 1L)
  mills <- rep(NA_real_, nrow(d)); mills[f1$w] <- exp(dnorm(f1$eta, log = TRUE) - pnorm(f1$eta, log.p = TRUE))
  set(d, j = "mills", value = mills); rm(mills)
  f2 <- fit_ols_app(d, "lntok_hi", c(X, "mills"), time = "month", rows = !is.na(d$mills) & d$listed == 1L)
  j1 <- match(c(X, ZV), f1$names); j2 <- match(c(X, "mills"), f2$names); jz <- match(ZV, f1$names)
  bz <- f1$b[jz]; Wz <- drop(t(bz) %*% solve(f1$V_psd[jz, jz], bz))
  rbind(tidy_rows("tableA8", "step1", k, c(X, ZV), f1$b[j1], f1$V_psd[j1, j1, drop = FALSE], f1$N, f1$npos, f1$apps, f1$llms, f1$loglik,
                  f1$converged, f1$iterations, as.integer(f1$psd_fixed)),
        tidy_rows("tableA8", "step2", k, c(X, "mills"), f2$b[j2], f2$V_psd[j2, j2, drop = FALSE], f2$N, f2$N, f2$apps, f2$llms, NA_real_, 1L, 1L,
                  as.integer(f2$psd_fixed)),
        data.table(table = "tableA8", part = "step1_wald", column = k, term = c("wald_chi2", "wald_df", "wald_p"),
                   b = c(Wz, length(ZV), pchisq(Wz, length(ZV), lower.tail = FALSE)), N = f1$N),
        fill = TRUE)
})
