#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Subcritical water extraction (SWE) kinetics with simultaneous degradation,
#Arrhenius temperature dependence, operating-window search, and SFE -> SWE
#biorefinery (residue cascade) economics
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.swe_R <- 8.314462618 #J/(mol K)

#Yield, degraded and remaining fractions of one site (fraction fi of c0, extraction rate k, degradation rate kd)
.swe_site <- function(t, k, kd, fi, mode) {
  if(mode == "parallel") {
    s <- k + kd
    e <- exp(-s*t)
    ext <- if(s > 0) fi*k/s*(1 - e) else 0*t
    deg <- if(s > 0) fi*kd/s*(1 - e) else 0*t
    rem <- fi*e
    list(yield = ext, degraded = deg, remaining = rem)
  } else {
    #Consecutive: bound -> (k) -> extracted (in the hot liquor) -> (kd) -> degraded; bound material is protected
    rem <- fi*exp(-k*t)
    ext <- if(abs(k - kd) > 1e-10*max(k, kd, 1e-300)) fi*k/(k - kd)*(exp(-kd*t) - exp(-k*t)) else fi*k*t*exp(-k*t)
    if(k == 0) ext <- 0*t
    deg <- fi - rem - ext
    list(yield = ext, degraded = deg, remaining = rem)
  }
}

#' @title Equation: Two-site desorption with simultaneous first-order degradation
#'
#' @description Two-site kinetic desorption model (see \code{\link{tws_eq}}) extended with first-order degradation of the
#' target compound during subcritical water extraction (SWE).
#'
#' @param t A \code{numeric} vector of extraction times (same time unit as the rate constants, usually min).
#' @param k1,k2 First-order desorption rate constants of the fast and slow site.
#' @param f Fraction of the extractable compound held in the fast site (0-1).
#' @param kd First-order degradation rate constant.
#' @param c0 The total initial (extractable) amount of target compound in the raw material, in the units of the yield
#' (e.g. mg/g or % w/w). Defaults to 1 (yields as fractions of the initial content).
#' @param mode Degradation scheme. \code{"parallel"} (default) or \code{"consecutive"}; see \strong{Details}.
#' @param what Which quantity to return: \code{"yield"} (default, the recovered amount), \code{"degraded"} (amount destroyed),
#' \code{"remaining"} (amount still in the matrix), or \code{"all"} (a \code{data.frame} with all three).
#'
#' @details
#' \strong{Parallel} (recommended for dynamic/flow-through SWE). Each site pool \eqn{S_i} (initially \eqn{f c_0} and
#' \eqn{(1-f) c_0}) is extracted at rate \eqn{k_i} and degraded in place at rate \eqn{k_d} in parallel,
#' \eqn{dS_i/dt = -(k_i + k_d) S_i}; extracted compound is swept out of the hot zone and assumed stable. The recovered yield is
#' \deqn{Y(t) = c_0[f\frac{k_1}{k_1+k_d}(1 - e^{-(k_1+k_d)t}) + (1-f)\frac{k_2}{k_2+k_d}(1 - e^{-(k_2+k_d)t})]}
#' so the attainable plateau is \eqn{c_0[f k_1/(k_1+k_d) + (1-f) k_2/(k_2+k_d)] < c_0} and the yield never decreases.
#'
#' \strong{Consecutive} (static/batch SWE, extract held in the hot liquor). Bound compound is protected; once extracted it
#' degrades at \eqn{k_d} (\eqn{S_i \to L \to} products), giving
#' \deqn{Y(t) = c_0\sum_i f_i\frac{k_i}{k_i - k_d}(e^{-k_d t} - e^{-k_i t})}
#' which passes through a maximum and then decays.
#'
#' In both schemes \eqn{k_d = 0} reduces exactly to \eqn{c_0} times \code{\link{tws_eq}}.
#'
#' @return A \code{numeric} vector (or a \code{data.frame} with columns \code{t}, \code{yield}, \code{degraded}, \code{remaining}
#' when \code{what = "all"}).
#' @export
#'
#' @examples
#' tws_deg_eq(t = c(0, 10, 30, 60, 120), k1 = 0.2, k2 = 0.02, f = 0.6, kd = 0.005, c0 = 12)
#'
#' @seealso \code{\link{tws_eq}}, \code{\link{swe_fit_deg}}, \code{\link{swe_window}}
tws_deg_eq <- function(t, k1, k2, f, kd, c0 = 1, mode = c("parallel", "consecutive"),
                       what = c("yield", "degraded", "remaining", "all")) {
  mode <- match.arg(mode)
  what <- match.arg(what)
  if(any(c(k1, k2, kd) < 0, na.rm = TRUE)) stop("Rate constants 'k1', 'k2' and 'kd' cannot be negative!")
  if(any(f < 0 | f > 1, na.rm = TRUE)) stop("Argument 'f' must be between 0 and 1!")
  s1 <- .swe_site(t, k1, kd, f, mode)
  s2 <- .swe_site(t, k2, kd, 1 - f, mode)
  res <- lapply(c(yield = "yield", degraded = "degraded", remaining = "remaining"), function(x) c0*(s1[[x]] + s2[[x]]))
  if(what == "all") return(data.frame(t = t, yield = res[["yield"]], degraded = res[["degraded"]], remaining = res[["remaining"]]))
  res[[what]]
}

#Run an expression with a fixed RNG seed and restore the caller's RNG state afterwards
.swe_with_seed <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if(had) get(".Random.seed", envir = globalenv(), inherits = FALSE) else NULL
  on.exit({
    if(had) assign(".Random.seed", old, envir = globalenv()) else if(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
      rm(".Random.seed", envir = globalenv())
  })
  set.seed(seed)
  expr
}

#' @title Fit the two-site desorption + degradation model to an SWE yield curve
#'
#' @description Fits \code{\link{tws_deg_eq}} (rate constants \eqn{k_1}, \eqn{k_2}, fast-site fraction \eqn{f} and degradation
#' constant \eqn{k_d}) to a measured cumulative yield curve by multi-start bounded least squares. The fast site is always
#' labelled site 1 (\eqn{k_1 \ge k_2}).
#'
#' @param t A \code{numeric} vector of extraction times (min), or a \code{data.frame} whose first two columns are time and yield.
#' @param y A \code{numeric} vector of cumulative yields (same length as \code{t}); ignored when \code{t} is a \code{data.frame}.
#' @param c0 The total initial content of the target compound in the raw material, in the units of \code{y}
#' (e.g. from an exhaustive extraction or total-content analysis). If \code{NULL}, \eqn{c_0} is fitted too, which is only
#' possible when \code{kd} is fixed or \code{mode = "consecutive"} (see \strong{Details}).
#' @param kd \code{NULL} (default) to fit the degradation constant, or a fixed value (e.g. 0, or a value from a separate
#' stability experiment).
#' @param f \code{NULL} (default) to fit the fast-site fraction, or a fixed value between 0 and 1.
#' @param mode Degradation scheme, \code{"parallel"} or \code{"consecutive"} (see \code{\link{tws_deg_eq}}).
#' @param nstart Number of random starting points for the multi-start optimisation. Defaults to 40.
#' @param k_bounds A \code{numeric} vector of length 2: bounds for all rate constants. By default
#' \code{c(1e-4/max(t), 100/min(t[t > 0]))}.
#' @param seed Random seed for the starting points (the caller's RNG state is restored). Defaults to 1.
#'
#' @details
#' The objective is the sum of squared residuals in \code{y}; rate constants are optimised on a log scale with
#' \code{\link[stats]{optim}} (\code{"L-BFGS-B"}) from \code{nstart} log-uniform starting points, and the best solution is kept.
#'
#' \strong{Identifiability.} In the parallel scheme a two-site curve has only four observable features (two amplitudes and
#' two apparent rates \eqn{k_i + k_d}), so \eqn{c_0}, \eqn{f}, \eqn{k_1}, \eqn{k_2} and \eqn{k_d} cannot all be estimated:
#' \eqn{c_0} must be supplied to estimate \eqn{k_d}. A meaningful \eqn{k_d} also needs \eqn{c_0} to exceed the yield plateau,
#' i.e. an independent measure of the total content. In the consecutive scheme the post-maximum decay identifies \eqn{k_d}.
#'
#' @return A \code{list} with \code{pars} (named vector \code{k1}, \code{k2}, \code{f}, \code{kd}, \code{c0}), \code{fixed}
#' (which parameters were held fixed), \code{errors} (AARD, RMSE and R2 from \code{\link{moderr}}), \code{plateau} (asymptotic
#' or maximum yield), \code{fitted} (data with model predictions), \code{curve} (a smooth model curve with yield, degraded and
#' remaining amounts), \code{plot} (a \code{ggplot}), \code{optim} (best objective, convergence code and the number of starts
#' within 0.1\% of the best objective), and \code{mode}.
#' @export
#'
#' @examples
#' tt <- c(2, 5, 10, 15, 20, 30, 45, 60, 90, 120)
#' yy <- tws_deg_eq(tt, k1 = 0.25, k2 = 0.03, f = 0.55, kd = 0.01, c0 = 10)
#' fit <- swe_fit_deg(tt, yy, c0 = 10)
#' fit$pars
#'
#' @seealso \code{\link{tws_deg_eq}}, \code{\link{swe_arrhenius}}, \code{\link{ktsmod}}
#' @import ggplot2
swe_fit_deg <- function(t, y = NULL, c0, kd = NULL, f = NULL, mode = c("parallel", "consecutive"),
                        nstart = 40, k_bounds = NULL, seed = 1) {
  mode <- match.arg(mode)
  if(is.data.frame(t)) { y <- t[[2]]; t <- t[[1]] }
  if(missing(c0)) stop("Argument 'c0' (total initial content, in the units of 'y') must be supplied, or set to NULL to fit it!")
  if(!is.numeric(t) || !is.numeric(y) || length(t) != length(y)) stop("Arguments 't' and 'y' must be numeric vectors of equal length!")
  ok <- is.finite(t) & is.finite(y)
  t <- t[ok]; y <- y[ok]
  fit_c0 <- is.null(c0)
  fit_kd <- is.null(kd)
  fit_f <- is.null(f)
  if(fit_c0 && fit_kd && mode == "parallel")
    stop("In the parallel scheme 'c0' and 'kd' cannot both be fitted (not identifiable): supply 'c0' (total content) or fix 'kd'!")
  npar <- 2 + fit_f + fit_kd + fit_c0
  if(length(t) < npar + 1) stop(paste0("At least ", npar + 1, " data points are needed to fit ", npar, " parameters!"))
  if(!fit_kd && (!is.numeric(kd) || kd < 0)) stop("A fixed 'kd' must be a non-negative number!")
  if(!fit_f && (!is.numeric(f) || f < 0 || f > 1)) stop("A fixed 'f' must be between 0 and 1!")
  if(!fit_c0 && (!is.numeric(c0) || c0 <= 0)) stop("Argument 'c0' must be a positive number!")
  if(!fit_c0 && max(y) > 1.05*c0) warning("Measured yields exceed 'c0' by more than 5%: check that 'c0' is in the units of 'y'.")

  tpos <- t[t > 0]
  if(length(tpos) == 0) stop("At least one extraction time must be positive!")
  if(is.null(k_bounds)) k_bounds <- c(1e-4/max(tpos), 100/min(tpos))
  lkb <- log(k_bounds)
  ymax <- max(y)

  #Parameter vector: log k1, log k2, [f], [log kd], [c0]
  nm <- c("lk1", "lk2", if(fit_f) "f", if(fit_kd) "lkd", if(fit_c0) "c0")
  lower <- c(lk1 = lkb[1], lk2 = lkb[1], f = 0, lkd = log(1e-8), c0 = ymax*0.999)[nm]
  upper <- c(lk1 = lkb[2], lk2 = lkb[2], f = 1, lkd = lkb[2], c0 = ymax*20)[nm]
  unpack <- function(p) {
    p <- stats::setNames(p, nm)
    c(k1 = exp(p[["lk1"]]), k2 = exp(p[["lk2"]]),
      f = if(fit_f) p[["f"]] else f,
      kd = if(fit_kd) exp(p[["lkd"]]) else kd,
      c0 = if(fit_c0) p[["c0"]] else c0)
  }
  sse <- function(p) {
    q <- unpack(p)
    pred <- tws_deg_eq(t, q[["k1"]], q[["k2"]], q[["f"]], q[["kd"]], q[["c0"]], mode = mode)
    r <- sum((pred - y)^2)
    if(!is.finite(r)) 1e300 else r
  }

  starts <- .swe_with_seed(seed, {
    lk1s <- stats::runif(nstart, lkb[1], lkb[2])
    lk2s <- stats::runif(nstart, lkb[1], lkb[2])
    fs <- stats::runif(nstart, 0.05, 0.95)
    lkds <- stats::runif(nstart, log(1e-6/max(tpos)), log(1/min(tpos)))
    c0s <- ymax*stats::runif(nstart, 1, 3)
    cbind(lk1 = lk1s, lk2 = lk2s, f = fs, lkd = lkds, c0 = c0s)[, nm, drop = FALSE]
  })

  runs <- lapply(seq_len(nstart), function(i) {
    tryCatch(stats::optim(starts[i, ], sse, method = "L-BFGS-B", lower = lower, upper = upper,
                          control = list(maxit = 2000, factr = 1e5)),
             error = function(e) NULL)
  })
  runs <- runs[!vapply(runs, is.null, logical(1))]
  if(length(runs) == 0) stop("Optimisation failed from every starting point!")
  vals <- vapply(runs, function(r) r$value, numeric(1))
  best <- runs[[which.min(vals)]]
  pars <- unpack(best$par)

  #Label the fast site as site 1 (the model is symmetric under k1 <-> k2, f <-> 1 - f)
  if(pars[["k1"]] < pars[["k2"]]) {
    if(fit_f) {
      pars[c("k1", "k2", "f")] <- c(pars[["k2"]], pars[["k1"]], 1 - pars[["f"]])
    } else warning("With 'f' fixed, the fitted site 1 is the SLOW site (k1 < k2).")
  }
  if(fit_kd && pars[["kd"]] < 1e-7) pars[["kd"]] <- 0

  pred <- tws_deg_eq(t, pars[["k1"]], pars[["k2"]], pars[["f"]], pars[["kd"]], pars[["c0"]], mode = mode)
  errs <- moderr(y, pred)
  tgrid <- seq(0, max(t)*1.25, length.out = 200)
  curve <- tws_deg_eq(tgrid, pars[["k1"]], pars[["k2"]], pars[["f"]], pars[["kd"]], pars[["c0"]], mode = mode, what = "all")
  plateau <- if(mode == "parallel") pars[["c0"]]*(pars[["f"]]*pars[["k1"]]/(pars[["k1"]] + pars[["kd"]]) +
                                                    (1 - pars[["f"]])*pars[["k2"]]/(pars[["k2"]] + pars[["kd"]])) else max(curve[["yield"]])
  fitted <- data.frame(t = t, y = y, y_fit = pred, resid = y - pred)

  cl <- rbind(data.frame(t = curve[["t"]], value = curve[["yield"]], what = "Recovered (model)"),
              data.frame(t = curve[["t"]], value = curve[["degraded"]], what = "Degraded (model)"))
  p <- ggplot() +
    geom_line(data = cl, aes(x = .data[["t"]], y = .data[["value"]], colour = .data[["what"]], linetype = .data[["what"]]), linewidth = 0.9) +
    geom_point(data = fitted, aes(x = .data[["t"]], y = .data[["y"]]), size = 2.3) +
    geom_hline(yintercept = pars[["c0"]], linetype = "dotted", colour = "grey40") +
    scale_colour_manual(values = c("Recovered (model)" = "#1f5f8b", "Degraded (model)" = "#c0392b")) +
    scale_linetype_manual(values = c("Recovered (model)" = "solid", "Degraded (model)" = "dashed")) +
    labs(x = "Extraction time", y = "Amount", colour = NULL, linetype = NULL,
         title = paste0("Two-site desorption + degradation (", mode, ")"),
         subtitle = sprintf("k1 = %.4g, k2 = %.4g, f = %.3f, kd = %.3g, c0 = %.4g;  R2 = %.4f, AARD = %.2f%%",
                            pars[["k1"]], pars[["k2"]], pars[["f"]], pars[["kd"]], pars[["c0"]], errs[["r2"]], errs[["aard"]])) +
    theme_bw() + theme(legend.position = "bottom")

  list(pars = pars,
       fixed = c(k1 = FALSE, k2 = FALSE, f = !fit_f, kd = !fit_kd, c0 = !fit_c0),
       errors = errs, plateau = plateau, fitted = fitted, curve = curve, plot = p,
       optim = list(sse = best$value, convergence = best$convergence,
                    n_at_best = sum(vals <= min(vals)*1.001 + 1e-12), n_starts = length(runs)),
       mode = mode)
}

#' @title Arrhenius fit of a rate parameter measured at several temperatures
#'
#' @description Fits \eqn{\ln k = \ln A - E_a/(RT)} by linear least squares to any positive parameter (e.g. \eqn{k_1}, \eqn{k_2},
#' \eqn{k_d} from \code{\link{swe_fit_deg}}) determined at several temperatures, and returns a prediction function.
#'
#' @param T_C A \code{numeric} vector of temperatures (degC).
#' @param k A \code{numeric} vector of the parameter values at \code{T_C} (must be positive; non-positive values are dropped with a warning).
#' @param weights Optional weights for the regression on \eqn{\ln k}.
#'
#' @return An object of class \code{"swe_arrhenius"}: a \code{list} with \code{A} (pre-exponential factor, units of \code{k}),
#' \code{Ea} (J/mol), \code{Ea_kJ} (kJ/mol), \code{r2} (on \eqn{\ln k}; \code{NA} with only two points), \code{se}
#' (standard errors of \eqn{\ln A} and \eqn{E_a}), \code{n}, \code{data}, \code{fit} (the \code{lm} object) and \code{predict},
#' a \code{function(T_C)} returning \eqn{k} at new temperatures.
#' @export
#'
#' @examples
#' TT <- c(120, 140, 160, 180)
#' kk <- 5e6*exp(-60000/(8.314462618*(TT + 273.15)))
#' arr <- swe_arrhenius(TT, kk)
#' arr$Ea_kJ
#' arr$predict(150)
#'
#' @seealso \code{\link{swe_fit_deg}}, \code{\link{swe_window}}
swe_arrhenius <- function(T_C, k, weights = NULL) {
  if(!is.numeric(T_C) || !is.numeric(k) || length(T_C) != length(k)) stop("Arguments 'T_C' and 'k' must be numeric vectors of equal length!")
  ok <- is.finite(T_C) & is.finite(k) & k > 0
  if(any(!ok)) warning(paste0(sum(!ok), " non-positive or missing value(s) of 'k' dropped (ln k undefined)."))
  if(!is.null(weights)) weights <- weights[ok]
  T_C <- T_C[ok]; k <- k[ok]
  if(length(unique(T_C)) < 2) stop("At least two distinct temperatures with positive 'k' are needed!")
  dat <- data.frame(T_C = T_C, T_K = T_C + 273.15, k = k, invT = 1/(T_C + 273.15), lnk = log(k))
  fit <- if(is.null(weights)) stats::lm(lnk ~ invT, data = dat) else stats::lm(lnk ~ invT, data = dat, weights = weights)
  cf <- stats::coef(fit)
  lnA <- cf[[1]]
  Ea <- -cf[[2]]*.swe_R
  sm <- suppressWarnings(summary(fit)) #exact synthetic data trigger an "essentially perfect fit" warning
  r2 <- if(nrow(dat) > 2) sm$r.squared else NA_real_
  se <- if(nrow(dat) > 2) c(lnA = sm$coefficients[1, 2], Ea = sm$coefficients[2, 2]*.swe_R) else c(lnA = NA_real_, Ea = NA_real_)
  A <- exp(lnA)
  pf <- function(T_C) A*exp(-Ea/(.swe_R*(T_C + 273.15)))
  dat[["k_fit"]] <- pf(dat[["T_C"]])
  structure(list(A = A, Ea = Ea, Ea_kJ = Ea/1000, r2 = r2, se = se, n = nrow(dat), data = dat, fit = fit, predict = pf),
            class = c("swe_arrhenius", "list"))
}

#Coerce a temperature-dependent parameter specification to a function of T (degC):
#an swe_arrhenius object, a function, a named numeric c(A =, Ea =) (Ea in J/mol), or a constant.
.swe_as_tfun <- function(x, nm) {
  if(inherits(x, "swe_arrhenius")) return(x[["predict"]])
  if(is.function(x)) return(x)
  if(is.list(x) && all(c("A", "Ea") %in% names(x))) x <- unlist(x[c("A", "Ea")])
  if(is.numeric(x) && all(c("A", "Ea") %in% names(x))) {
    A <- x[["A"]]; Ea <- x[["Ea"]]
    return(function(T_C) A*exp(-Ea/(.swe_R*(T_C + 273.15))))
  }
  if(is.numeric(x) && length(x) == 1) return(function(T_C) rep(x, length(T_C)))
  stop(paste0("Argument '", nm, "' must be an swe_arrhenius() result, a function of T (degC), c(A = , Ea = ) or a single number!"))
}

#' @title Find the SWE temperature-time window maximising yield under degradation and by-product limits
#'
#' @description Evaluates the two-site desorption + degradation model (\code{\link{tws_deg_eq}}) over a grid of extraction
#' temperatures and times, with the rate constants given as functions of temperature (typically from \code{\link{swe_arrhenius}}),
#' optionally together with a by-product formation model (e.g. 5-hydroxymethylfurfural, HMF), and returns the
#' temperature-time combination with the highest target yield that respects the by-product and degradation limits.
#'
#' @param k1,k2,kd Temperature dependence of the fast-site, slow-site and degradation rate constants: each an
#' \code{\link{swe_arrhenius}} result, a \code{function(T_C)}, a named vector \code{c(A = , Ea = )} (Ea in J/mol), or a constant.
#' @param f Fast-site fraction: a constant (default 0.5) or a \code{function(T_C)}.
#' @param c0 Total initial content of the target compound (yield units). Defaults to 1.
#' @param T_range,t_range \code{numeric} vectors of length 2: temperature (degC) and time ranges of the grid.
#' Defaults \code{c(100, 250)} and \code{c(0, 120)}.
#' @param nT,nt Grid resolution in temperature and time. Defaults 61 and 61.
#' @param mode Degradation scheme, \code{"parallel"} or \code{"consecutive"} (see \code{\link{tws_deg_eq}}).
#' @param byproduct Optional by-product model: a \code{list} with elements \code{k} (rate constant, any form accepted for
#' \code{k1}), \code{order} (0 or 1), \code{precursor} (initial precursor amount, required for \code{order = 1}),
#' optional \code{k_loss} (first-order loss of the by-product itself, any form), \code{limit} (maximum acceptable level,
#' in the by-product's units) and \code{name} (label, default \code{"by-product"}). See \strong{Details}.
#' @param max_degraded Maximum acceptable degraded amount as a \strong{fraction of} \code{c0} (default 1, i.e. no limit).
#' @param min_t Shortest time considered for the optimum (default: the smallest positive grid time).
#'
#' @details
#' By-product level \eqn{P(t)} at each temperature (rate constant \eqn{k_b(T)}, optional loss constant \eqn{k_l(T)}):
#' \itemize{
#'   \item zero order: \eqn{P = k_b t}, or \eqn{P = (k_b/k_l)(1 - e^{-k_l t})} with loss;
#'   \item first order from a precursor \eqn{S_0}: \eqn{P = S_0(1 - e^{-k_b t})}, or
#'   \eqn{P = S_0 k_b/(k_l - k_b)(e^{-k_b t} - e^{-k_l t})} with loss.
#' }
#' A grid point is feasible when \eqn{P \le} \code{limit} and degraded/\code{c0} \eqn{\le} \code{max_degraded}. The optimum is the
#' feasible point with the highest yield; ties (within 1e-9 relative) are broken by shorter time, then lower temperature.
#'
#' @return A \code{list} with \code{best} (one-row \code{data.frame}: \code{T_C}, \code{t}, \code{yield}, \code{yield_frac},
#' \code{degraded}, \code{degraded_frac}, \code{byproduct}; \code{NULL} if nothing is feasible), \code{grid} (all grid points
#' with a \code{feasible} column), \code{plot} (a \code{ggplot} contour map of yield with infeasible points shaded, the by-product
#' limit contour and the optimum) and \code{settings}.
#' @export
#'
#' @examples
#' k1 <- c(A = 2e5, Ea = 50000); k2 <- c(A = 5e4, Ea = 55000); kd <- c(A = 1e9, Ea = 90000)
#' hmf <- list(k = c(A = 1e10, Ea = 110000), order = 0, limit = 0.01, name = "HMF")
#' win <- swe_window(k1, k2, kd, f = 0.6, c0 = 10, byproduct = hmf)
#' win$best
#'
#' @seealso \code{\link{swe_arrhenius}}, \code{\link{tws_deg_eq}}, \code{\link{swe_fit_deg}}
#' @import ggplot2
swe_window <- function(k1, k2, kd, f = 0.5, c0 = 1, T_range = c(100, 250), t_range = c(0, 120), nT = 61, nt = 61,
                       mode = c("parallel", "consecutive"), byproduct = NULL, max_degraded = 1, min_t = NULL) {
  mode <- match.arg(mode)
  fk1 <- .swe_as_tfun(k1, "k1"); fk2 <- .swe_as_tfun(k2, "k2"); fkd <- .swe_as_tfun(kd, "kd")
  ff <- if(is.function(f)) f else { if(!is.numeric(f) || length(f) != 1 || f < 0 || f > 1) stop("Argument 'f' must be a number between 0 and 1 or a function of T!"); fv <- f; function(T_C) rep(fv, length(T_C)) }
  if(length(T_range) != 2 || length(t_range) != 2) stop("Arguments 'T_range' and 't_range' must have length 2!")
  Tg <- seq(min(T_range), max(T_range), length.out = nT)
  tg <- seq(min(t_range), max(t_range), length.out = nt)

  bp <- NULL
  if(!is.null(byproduct)) {
    if(!is.list(byproduct) || is.null(byproduct[["k"]])) stop("Argument 'byproduct' must be a list with at least element 'k'!")
    bp <- list(k = .swe_as_tfun(byproduct[["k"]], "byproduct$k"),
               order = if(is.null(byproduct[["order"]])) 0 else byproduct[["order"]],
               precursor = byproduct[["precursor"]],
               k_loss = if(is.null(byproduct[["k_loss"]])) NULL else .swe_as_tfun(byproduct[["k_loss"]], "byproduct$k_loss"),
               limit = if(is.null(byproduct[["limit"]])) Inf else byproduct[["limit"]],
               name = if(is.null(byproduct[["name"]])) "by-product" else byproduct[["name"]])
    if(!bp$order %in% c(0, 1)) stop("By-product 'order' must be 0 or 1!")
    if(bp$order == 1 && (is.null(bp$precursor) || !is.numeric(bp$precursor))) stop("A first-order by-product model needs a numeric 'precursor' amount!")
  }
  bp_level <- function(t, kb, kl) {
    if(bp$order == 0) {
      if(is.null(kl) || kl <= 0) kb*t else kb/kl*(1 - exp(-kl*t))
    } else {
      S0 <- bp$precursor
      if(is.null(kl) || kl <= 0) S0*(1 - exp(-kb*t)) else if(abs(kl - kb) > 1e-12*max(kl, kb)) S0*kb/(kl - kb)*(exp(-kb*t) - exp(-kl*t)) else S0*kb*t*exp(-kb*t)
    }
  }

  rows <- lapply(Tg, function(Ti) {
    a1 <- fk1(Ti); a2 <- fk2(Ti); ad <- fkd(Ti); fi <- ff(Ti)
    if(a1 < a2) { tmp <- a1; a1 <- a2; a2 <- tmp; fi <- 1 - fi } #keep the fast site as site 1
    res <- tws_deg_eq(tg, a1, a2, fi, ad, c0, mode = mode, what = "all")
    bpv <- if(is.null(bp)) rep(NA_real_, length(tg)) else bp_level(tg, bp$k(Ti), if(is.null(bp$k_loss)) NULL else bp$k_loss(Ti))
    data.frame(T_C = Ti, t = tg, yield = res[["yield"]], yield_frac = res[["yield"]]/c0,
               degraded = res[["degraded"]], degraded_frac = res[["degraded"]]/c0, byproduct = bpv)
  })
  grid <- do.call(rbind, rows)
  feas_bp <- if(is.null(bp)) rep(TRUE, nrow(grid)) else grid[["byproduct"]] <= bp$limit
  grid[["feasible"]] <- feas_bp & grid[["degraded_frac"]] <= max_degraded
  if(is.null(min_t)) min_t <- min(tg[tg > 0])
  cand <- grid[grid[["feasible"]] & grid[["t"]] >= min_t, , drop = FALSE]
  best <- NULL
  if(nrow(cand) > 0) {
    ymax <- max(cand[["yield"]])
    top <- cand[cand[["yield"]] >= ymax*(1 - 1e-9), , drop = FALSE]
    top <- top[order(top[["t"]], top[["T_C"]]), , drop = FALSE]
    best <- top[1, setdiff(names(top), "feasible"), drop = FALSE]
    rownames(best) <- NULL
  } else warning("No grid point satisfies the by-product/degradation limits.")

  p <- ggplot(grid, aes(x = .data[["t"]], y = .data[["T_C"]])) +
    geom_raster(aes(fill = .data[["yield"]]), interpolate = TRUE) +
    geom_contour(aes(z = .data[["yield"]]), colour = "white", alpha = 0.7, bins = 10) +
    scale_fill_viridis_c(name = "Yield") +
    labs(x = "Extraction time", y = "Temperature (\u00b0C)",
         title = paste0("SWE operating window (", mode, " degradation)"),
         subtitle = paste0(if(!is.null(bp) && is.finite(bp$limit)) paste0("Red line: ", bp$name, " limit = ", bp$limit, ". ") else "",
                           "Shaded: infeasible.", if(!is.null(best)) sprintf(" Optimum: %.0f \u00b0C, %.3g time units, yield %.3g", best$T_C, best$t, best$yield) else "")) +
    theme_bw()
  infeas <- grid[!grid[["feasible"]], , drop = FALSE]
  if(nrow(infeas) > 0) p <- p + geom_tile(data = infeas, fill = "grey20", alpha = 0.45)
  if(!is.null(bp) && is.finite(bp$limit) && any(grid[["byproduct"]] > bp$limit) && any(grid[["byproduct"]] < bp$limit))
    p <- p + geom_contour(aes(z = .data[["byproduct"]]), breaks = bp$limit, colour = "red", linewidth = 1)
  if(max_degraded < 1 && any(grid[["degraded_frac"]] > max_degraded) && any(grid[["degraded_frac"]] < max_degraded))
    p <- p + geom_contour(aes(z = .data[["degraded_frac"]]), breaks = max_degraded, colour = "orange", linewidth = 1, linetype = "dashed")
  if(!is.null(best)) p <- p + geom_point(data = best, shape = 21, size = 4, fill = "white", colour = "black", stroke = 1.2)

  list(best = best, grid = grid, plot = p,
       settings = list(mode = mode, c0 = c0, T_range = range(Tg), t_range = range(tg), max_degraded = max_degraded,
                       byproduct = if(is.null(bp)) NULL else bp[c("order", "limit", "name")]))
}

#' @title Two-stage biorefinery (residue cascade) Cost of Manufacturing
#'
#' @description Runs \code{\link{calcom}} for a two-stage cascade in which stage 1 (e.g. supercritical CO2 extraction) processes
#' fresh biomass and stage 2 (e.g. subcritical water or pressurised ethanol extraction) processes the stage-1 residue, and
#' combines the monthly economics.
#'
#' @param stage1,stage2 Named \code{list}s of \code{\link{calcom}} arguments (at least \code{input}, \code{gen}, \code{crm},
#' \code{cut}, \code{col}, \code{fci}, and \code{comode} where not \code{"sfe"}). Each \code{input} must be a \strong{single}
#' operating point (e.g. \code{c(time = 120, yield = 5)}). \code{draw} is forced to \code{FALSE}.
#' @param stage2_load Stage-2 batch load (kg). By default the stage-1 residue per batch,
#' \code{load1 * (1 - yield1/100)}, where \code{yield1} is the stage-1 primary yield (percent of load, as computed by \code{calcom}).
#' @param stage2_pr_mat Raw-material price for stage 2 (currency/kg). Defaults to 0 because the biomass was already paid for in stage 1.
#' @param skip_pretreatment \code{logical}. If \code{TRUE} (default) the drying and milling steps of stage 2 are switched off
#' (their capacities set to 0) because the residue was already dried and milled before stage 1.
#' @param labels Stage labels used in the outputs and plot. Defaults to \code{c("Stage 1", "Stage 2")}.
#'
#' @details
#' Each stage is a separate production line (its own capital, labour and utilities), so the combined monthly COM, revenue and
#' profit are the sums of the stages; the blended specific cost is the combined COM divided by the combined extract mass.
#' The monthly residue produced by stage 1 (\code{load1 * (1 - yield1/100) * cycles1}) is compared with what stage 2 consumes
#' (\code{load2 * cycles2}); a warning is given if stage 2 needs more residue than stage 1 provides, since stage 2 would then
#' require additional (paid) biomass. Stage-2 yields refer to the residue it is loaded with.
#'
#' @return A \code{list} with \code{summary} (per-stage and combined monthly CRM, CUT, other costs (labour + fixed), COM, revenue,
#' profit, extract mass and specific cost per kg), \code{residue} (monthly residue balance), \code{stages} (the full
#' \code{calcom} results for each stage), \code{stage_args} (the arguments actually used) and \code{plot} (stacked-bar \code{ggplot}).
#' @export
#'
#' @examples
#' \dontrun{
#' common <- list(cut = c(pw_main = 25, pr_kwh = 0.13, pw_dry = 2, pw_com = 1, pw_evap = 13.3,
#'                        cap_dry = 4.16, cap_com = 20, cap_evap = 60),
#'                col = c(oper = 1, whr = 8, shifts = 3, wage = 940, wdays = 24),
#'                fci = c(capex = 150000, maint = 250, other = 1210))
#' s1 <- c(list(input = c(time = 120, yield = 5), comode = "sfe",
#'              gen = c(volex = 30, load = 9, pres = 300, temp = 40, flow = 3000, extime = 30, pr_sale = 90),
#'              crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8, recp = 60, rect = 10, sept = 55)), common)
#' s2 <- c(list(input = c(time = 60, yield = 15), comode = "swe",
#'              gen = c(volex = 30, load = 9, pres = 50, temp = 160, flow = 3000, extime = 30, pr_sale = 25),
#'              crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.01)), common)
#' bio <- biorefinery_com(s1, s2, labels = c("SFE", "SWE"))
#' bio$summary
#' }
#'
#' @seealso \code{\link{calcom}}
#' @import ggplot2
biorefinery_com <- function(stage1, stage2, stage2_load = NULL, stage2_pr_mat = 0, skip_pretreatment = TRUE,
                            labels = c("Stage 1", "Stage 2")) {
  if(!is.list(stage1) || !is.list(stage2)) stop("Arguments 'stage1' and 'stage2' must be named lists of calcom() arguments!")
  if(length(labels) != 2) stop("Argument 'labels' must have length 2!")
  chk_input <- function(s, nm) {
    if(is.null(s[["input"]])) stop(paste0("'", nm, "' must contain an 'input' element!"))
    if(is.data.frame(s[["input"]]) && nrow(s[["input"]]) != 1) stop(paste0("'", nm, "$input' must be a single operating point (one time/yield pair)!"))
    for(el in c("gen", "crm", "cut", "col", "fci")) if(is.null(s[[el]])) stop(paste0("'", nm, "' is missing calcom() argument '", el, "'!"))
  }
  chk_input(stage1, "stage1"); chk_input(stage2, "stage2")

  run_com <- function(args) {
    args[["draw"]] <- FALSE
    args[["export"]] <- "none"
    res <- NULL
    utils::capture.output(res <- do.call(calcom, args))
    res
  }

  #Stage 1 on fresh biomass
  r1 <- run_com(stage1)
  so1 <- r1[["simple_output"]]
  y1 <- so1[1, 2] #primary yield in percent of load (calcom converts g/kg responses to percent)
  load1 <- stage1[["gen"]][["load"]]
  residue_batch <- load1*(1 - y1/100)

  #Stage 2 on the residue: zero raw-material price, load = residue unless overridden
  s2 <- stage2
  s2[["gen"]][["load"]] <- if(is.null(stage2_load)) residue_batch else stage2_load
  s2[["crm"]][["pr_mat"]] <- stage2_pr_mat
  if(isTRUE(skip_pretreatment)) {
    cu <- s2[["cut"]]
    cu[["cap_dry"]] <- 0; cu[["cap_com"]] <- 0
    if(!"pw_dry" %in% names(cu)) cu[["pw_dry"]] <- 0
    if(!"pw_com" %in% names(cu)) cu[["pw_com"]] <- 0
    s2[["cut"]] <- cu
  }
  r2 <- run_com(s2)
  so2 <- r2[["simple_output"]]

  get_det <- function(r, par) {
    o <- r[["output"]]
    v <- o[o[["parameter"]] == par, grep("_min$", names(o))[1]]
    if(length(v) == 0) NA_real_ else as.numeric(v)
  }
  stage_row <- function(r, so, lab, load, args) {
    crm <- so[1, "CRM"]; cut <- so[1, "CUT"]; com <- so[1, "COM"]
    data.frame(stage = lab, comode = if(is.null(args[["comode"]])) "sfe" else as.character(args[["comode"]]),
               load_kg = load, yield_pct = so[1, 2],
               monthly_cycles = if("monthly_cycles" %in% names(so)) so[1, "monthly_cycles"] else NA_real_,
               raw_material_cost = get_det(r, "raw_cost"),
               CRM = crm, CUT = cut, other_costs = com - crm - cut, COM = com,
               revenue = so[1, "sales_volume"], profit = so[1, "monthly_profit"],
               extract_kg = so[1, "extract_made"], SC_per_kg = so[1, "SC_per_kg"], stringsAsFactors = FALSE)
  }
  st <- rbind(stage_row(r1, so1, labels[1], load1, stage1), stage_row(r2, so2, labels[2], s2[["gen"]][["load"]], s2))
  sumcols <- c("raw_material_cost", "CRM", "CUT", "other_costs", "COM", "revenue", "profit", "extract_kg")
  comb <- st[1, , drop = FALSE]
  comb[1, ] <- NA
  comb[["stage"]] <- "Combined"
  comb[["comode"]] <- paste(st[["comode"]], collapse = " + ")
  comb[1, sumcols] <- colSums(st[, sumcols])
  comb[["SC_per_kg"]] <- comb[["COM"]]/comb[["extract_kg"]]
  summary <- rbind(st, comb)
  summary[["margin_pct"]] <- summary[["profit"]]/summary[["revenue"]]*100
  rownames(summary) <- NULL

  #Monthly residue balance
  cyc1 <- st[1, "monthly_cycles"]; cyc2 <- st[2, "monthly_cycles"]
  residue <- data.frame(residue_per_batch_kg = residue_batch,
                        residue_produced_kg_month = residue_batch*cyc1,
                        residue_required_kg_month = s2[["gen"]][["load"]]*cyc2)
  residue[["coverage"]] <- residue[["residue_produced_kg_month"]]/residue[["residue_required_kg_month"]]
  if(is.finite(residue[["coverage"]]) && residue[["coverage"]] < 0.999)
    warning(sprintf("Stage 2 needs %.0f kg/month of residue but stage 1 only produces %.0f kg/month: the shortfall would have to be bought (stage-2 raw material is priced at %g per kg).",
                    residue[["residue_required_kg_month"]], residue[["residue_produced_kg_month"]], stage2_pr_mat))

  #Stacked bars: cost components per stage and combined, revenue as markers
  comp <- do.call(rbind, lapply(seq_len(nrow(summary)), function(i) {
    data.frame(stage = summary[i, "stage"], component = c("Raw materials & solvents (CRM)", "Utilities (CUT)", "Labour + fixed"),
               value = unlist(summary[i, c("CRM", "CUT", "other_costs")]))
  }))
  comp[["stage"]] <- factor(comp[["stage"]], levels = summary[["stage"]])
  rev <- data.frame(stage = factor(summary[["stage"]], levels = summary[["stage"]]), revenue = summary[["revenue"]],
                    lab = sprintf("Profit %s", format(round(summary[["profit"]]), big.mark = ",")))
  p <- ggplot(comp, aes(x = .data[["stage"]], y = .data[["value"]], fill = .data[["component"]])) +
    geom_col(width = 0.6) +
    geom_point(data = rev, aes(x = .data[["stage"]], y = .data[["revenue"]]), inherit.aes = FALSE,
               shape = 23, size = 4, fill = "gold", colour = "black") +
    geom_text(data = rev, aes(x = .data[["stage"]], y = .data[["revenue"]], label = .data[["lab"]]), inherit.aes = FALSE,
              vjust = -1.1, size = 3.2) +
    scale_fill_manual(values = c("Raw materials & solvents (CRM)" = "#1f5f8b", "Utilities (CUT)" = "#5fa8d3", "Labour + fixed" = "#b0b7bf")) +
    scale_y_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, 0.12))) +
    labs(x = NULL, y = "Cost or revenue per month", fill = "COM component",
         title = "Biorefinery cascade: monthly cost of manufacturing and revenue",
         subtitle = "Bars: COM by component; diamonds: revenue (sales volume)") +
    theme_bw() + theme(legend.position = "bottom")

  list(summary = summary, residue = residue, stages = stats::setNames(list(r1, r2), labels),
       stage_args = stats::setNames(list(stage1, s2), labels), plot = p)
}
