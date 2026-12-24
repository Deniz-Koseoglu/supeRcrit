#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Parameter uncertainty for kin_fit() / kin_global_fit() results
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Moore-Penrose pseudo-inverse; also reports the numerical rank
.kin_pinv <- function(A, tol = 1e-12) {
  s <- svd(A)
  keep <- s$d > tol * max(s$d)
  inv <- s$v[, keep, drop = FALSE] %*% (t(s$u[, keep, drop = FALSE]) / s$d[keep])
  list(inv = inv, rank = sum(keep))
}

# Central-difference Hessian of a scalar function
.kin_hess <- function(f, theta, typ) {
  k <- length(theta)
  h <- 1e-4 * pmax(abs(theta), typ)
  H <- matrix(0, k, k)
  f0 <- f(theta)
  for (i in seq_len(k)) {
    for (j in i:k) {
      if (i == j) {
        tp <- tm <- theta; tp[i] <- tp[i] + h[i]; tm[i] <- tm[i] - h[i]
        H[i, i] <- (f(tp) - 2 * f0 + f(tm)) / h[i]^2
      } else {
        pp <- pm <- mp <- mm <- theta
        pp[c(i, j)] <- pp[c(i, j)] + c(h[i], h[j]); pm[c(i, j)] <- pm[c(i, j)] + c(h[i], -h[j])
        mp[c(i, j)] <- mp[c(i, j)] + c(-h[i], h[j]); mm[c(i, j)] <- mm[c(i, j)] - c(h[i], h[j])
        H[i, j] <- H[j, i] <- (f(pp) - f(pm) - f(mp) + f(mm)) / (4 * h[i] * h[j])
      }
    }
  }
  H
}

# Identifiability diagnostics
.kin_ident_flags <- function(corr, tab, trans, threshold = 0.95) {
  flags <- character(0)
  if (!is.null(corr) && ncol(corr) > 1) {
    idx <- which(abs(corr) > threshold & upper.tri(corr), arr.ind = TRUE)
    if (nrow(idx)) for (r in seq_len(nrow(idx))) {
      flags <- c(flags, sprintf("|corr(%s, %s)| = %.3f > %.2f", rownames(corr)[idx[r, 1]], colnames(corr)[idx[r, 2]],
                                abs(corr[idx[r, 1], idx[r, 2]]), threshold))
    }
  }
  pos <- trans == "log" | (tab$lower > 0 & is.finite(tab$lower))
  for (i in which(pos)) {
    if (!is.finite(tab$lower[i]) || !is.finite(tab$upper[i]) || tab$lower[i] <= 0) next
    if (tab$upper[i] / tab$lower[i] >= 10)
      flags <- c(flags, sprintf("CI of '%s' spans an order of magnitude or more [%.3g, %.3g]", tab$parameter[i], tab$lower[i], tab$upper[i]))
  }
  bad <- !is.finite(tab$se)
  if (any(bad)) flags <- c(flags, paste0("Standard error not available for: ", paste(tab$parameter[bad], collapse = ", ")))
  flags
}

#' @title Parameter uncertainty of fitted extraction-kinetics models
#'
#' @description Estimates standard errors, correlation matrix and confidence intervals of the parameters of a
#' \code{\link{kin_fit}} or \code{\link{kin_global_fit}} result, either asymptotically (from the least-squares Jacobian or the
#' numerical Hessian of the sum of squared errors) or by residual bootstrap, and warns about poorly identifiable parameters.
#'
#' @param fit A \code{"kin_fit"} or \code{"kin_global_fit"} object.
#' @param method \code{"hessian"} (default; asymptotic) or \code{"bootstrap"} (residual bootstrap).
#' @param level Confidence level (default 0.95).
#' @param n Number of bootstrap replicates (default 200).
#' @param seed Random seed for the bootstrap (default 1); the global RNG state is restored on exit.
#' @param hessian For \code{method = "hessian"}: \code{"jacobian"} (default; Gauss-Newton approximation
#' \eqn{H \approx 2J^TJ} from the numerical Jacobian of the weighted residuals) or \code{"numerical"} (full central-difference
#' Hessian of the SSE).
#' @param corr_threshold Absolute correlation above which an identifiability warning is issued (default 0.95).
#' @param warn Should identifiability problems raise a \code{warning()}? Defaults to \code{TRUE}.
#'
#' @return An object of class \code{"kin_uncertainty"}: a \code{list} with \strong{$table} (\code{parameter}, \code{estimate},
#' \code{se}, \code{rse_pct} (relative SE, %), \code{lower}, \code{upper}), \strong{$cov} and \strong{$corr} (natural-scale
#' covariance and correlation matrices), \strong{$sigma} (residual standard error), \strong{$df}, \strong{$flags}
#' (identifiability messages), \strong{$method}, \strong{$level}, and for the bootstrap \strong{$boot} (matrix of replicate
#' estimates) and \strong{$n_success}.
#' @export
#'
#' @details
#' Parameters are estimated on a transformed scale (logarithm for strictly positive parameters such as rate constants,
#' diffusivities and asymptotic yields; identity otherwise; see \code{\link{kin_models}}). With the Jacobian \eqn{J} of the
#' weighted residuals with respect to the transformed parameters \eqn{\theta} at the optimum, \eqn{s^2 = SSE/(n-k)} and
#' \eqn{Cov(\theta) = s^2(J^TJ)^{-1}} (or \eqn{2s^2H^{-1}} with the numerical Hessian \eqn{H} of the SSE). Confidence intervals
#' are \eqn{\theta \pm t_{n-k}\,SE(\theta)} back-transformed (hence asymmetric and positive for log-scaled parameters);
#' natural-scale standard errors follow from the delta method (\eqn{SE(p) = p\,SE(\log p)}). The correlation matrix is
#' invariant to this diagonal rescaling. A singular information matrix is pseudo-inverted and reported.
#'
#' The residual bootstrap draws, for each curve separately, centred residuals inflated by \eqn{\sqrt{n/(n-k)}} with
#' replacement, adds them to the fitted values (points at the origin, \eqn{x = 0} and \eqn{y = 0}, are kept fixed), refits from
#' the original estimate and reports percentile intervals, bootstrap standard errors and correlations.
#'
#' Identifiability warnings are raised when any \eqn{|r_{ij}|} exceeds \code{corr_threshold} or when the confidence interval
#' of a positive parameter spans an order of magnitude or more (upper/lower >= 10).
#'
#' @references
#' Bates, D.M., Watts, D.G. (1988), \emph{Nonlinear Regression Analysis and Its Applications}, Wiley, New York.
#'
#' Davison, A.C., Hinkley, D.V. (1997), \emph{Bootstrap Methods and their Application}, Cambridge University Press, Cambridge.
#'
#' @examples
#' oec <- sfex[["dimic"]][["data"]]
#' fit <- kin_fit(oec$time_min, oec$yield_percent, model = "zekovic")
#' kin_uncertainty(fit)$table
#'
#' @seealso \code{\link{kin_fit}}, \code{\link{kin_global_fit}}
kin_uncertainty <- function(fit, method = c("hessian", "bootstrap"), level = 0.95, n = 200, seed = 1,
                            hessian = c("jacobian", "numerical"), corr_threshold = 0.95, warn = TRUE) {
  method <- match.arg(method)
  hessian <- match.arg(hessian)
  if (!inherits(fit, c("kin_fit", "kin_global_fit"))) stop("'fit' must be a 'kin_fit' or 'kin_global_fit' object!")
  prob <- .kin_prob(fit$spec)
  th <- as.numeric(fit$theta)
  nobs <- prob$n; k <- prob$k
  df <- nobs - k
  if (df <= 0) stop("No residual degrees of freedom (n = ", nobs, ", k = ", k, ")!")
  rfun <- function(tt) prob$resid(tt, prob$y)
  r0 <- rfun(th)
  sse <- sum(r0^2)
  s2 <- sse / df
  est <- prob$back(th)
  dnat <- ifelse(prob$trans == "log", est, 1)
  alpha <- 1 - level
  out <- list(method = method, level = level, df = df, sigma = sqrt(s2))
  if (method == "hessian") {
    if (hessian == "jacobian") {
      J <- .kin_jac(rfun, th, prob$typ)
      info <- crossprod(J)
      scale <- s2
    } else {
      info <- .kin_hess(function(tt) sum(rfun(tt)^2), th, prob$typ)
      scale <- 2 * s2
    }
    pinv <- .kin_pinv(info)
    covt <- scale * pinv$inv
    extra_flags <- character(0)
    if (pinv$rank < k) {
      covt[] <- NA
      extra_flags <- c(extra_flags, sprintf("information matrix is rank-deficient (rank %d of %d): parameters not jointly identifiable",
                                            pinv$rank, k))
    } else if (any(diag(covt) <= 0)) {
      extra_flags <- c(extra_flags, "Hessian is not positive definite (optimum at a bound or saddle); affected SEs set to NA")
    }
    dimnames(covt) <- list(prob$gnames, prob$gnames)
    se_t <- sqrt(diag(covt))
    se_t[!is.finite(se_t) | diag(covt) <= 0] <- NA
    tq <- stats::qt(1 - alpha / 2, df)
    lo_t <- th - tq * se_t; hi_t <- th + tq * se_t
    back1 <- function(v) ifelse(prob$trans == "log", exp(v), v)
    covn <- covt * outer(dnat, dnat)
    tab <- data.frame(parameter = prob$gnames, estimate = as.numeric(est), se = se_t * dnat,
                      lower = back1(lo_t), upper = back1(hi_t), stringsAsFactors = FALSE)
    corr <- covt / outer(se_t, se_t)
  } else {
    extra_flags <- character(0)
    xall <- prob$xall
    yhat <- prob$pred(est)
    anchor <- xall == 0 & prob$y == 0
    infl <- sqrt(nobs / df)
    boot <- .kin_with_seed(seed, {
      t(vapply(seq_len(n), function(b) {
        rs <- r0
        for (g in unique(prob$group)) {
          ii <- which(prob$group == g & !anchor)
          pool <- (r0[ii] - mean(r0[ii])) * infl
          rs[ii] <- pool[sample.int(length(ii), length(ii), replace = TRUE)]
        }
        ystar <- prob$y
        nz <- !anchor & prob$sw > 0
        ystar[nz] <- yhat[nz] + rs[nz] / prob$sw[nz]
        pb <- prob; pb$y <- ystar
        tt <- tryCatch(.kin_refit(pb, th), error = function(e) rep(NA_real_, k))
        as.numeric(prob$back(tt))
      }, numeric(k)))
    })
    if (k == 1) boot <- matrix(boot, ncol = 1)
    colnames(boot) <- prob$gnames
    ok <- stats::complete.cases(boot)
    out$n_success <- sum(ok)
    if (sum(ok) < 10) stop("Too few successful bootstrap refits (", sum(ok), ")!")
    bb <- boot[ok, , drop = FALSE]
    covn <- stats::cov(bb)
    corr <- suppressWarnings(stats::cor(bb))
    tab <- data.frame(parameter = prob$gnames, estimate = as.numeric(est), se = apply(bb, 2, stats::sd),
                      lower = apply(bb, 2, stats::quantile, probs = alpha / 2, names = FALSE),
                      upper = apply(bb, 2, stats::quantile, probs = 1 - alpha / 2, names = FALSE),
                      stringsAsFactors = FALSE)
    out$boot <- boot
  }
  tab$rse_pct <- 100 * tab$se / abs(tab$estimate)
  tab <- tab[, c("parameter", "estimate", "se", "rse_pct", "lower", "upper")]
  rownames(tab) <- NULL
  dimnames(covn) <- dimnames(corr) <- list(prob$gnames, prob$gnames)
  atb <- prob$gnames[abs(th - prob$lower_t) <= 1e-6 * (prob$upper_t - prob$lower_t) |
                       abs(th - prob$upper_t) <= 1e-6 * (prob$upper_t - prob$lower_t)]
  if (length(atb)) extra_flags <- c(extra_flags, paste0("estimate at a search bound: ", paste(atb, collapse = ", ")))
  flags <- c(extra_flags, .kin_ident_flags(corr, tab, prob$trans, corr_threshold))
  if (length(flags) && warn) warning("Possible identifiability problems: ", paste(flags, collapse = "; "), call. = FALSE)
  out$table <- tab
  out$cov <- covn
  out$corr <- corr
  out$flags <- flags
  out$call <- match.call()
  structure(out, class = c("kin_uncertainty", "list"))
}

#' @export
print.kin_uncertainty <- function(x, ...) {
  cat("Parameter uncertainty (", x$method, ", ", 100 * x$level, "% CI, df = ", x$df, ")\n", sep = "")
  print(x$table, digits = 4)
  if (!is.null(x$corr) && ncol(x$corr) > 1) { cat("Correlation matrix:\n"); print(round(x$corr, 3)) }
  if (length(x$flags)) cat("Identifiability flags:\n", paste0("  - ", x$flags, collapse = "\n"), "\n")
  invisible(x)
}
