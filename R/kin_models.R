#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Extended extraction-kinetics toolbox: empirical and physically based models of
# overall extraction curves (OECs), single- and multi-curve (global) fitting,
# model comparison and predictive kinetics over pressure/temperature.
# Parameter uncertainty lives in R/kin_uncertainty.R.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#----------------------------- Internal utilities -------------------------------

# NULL-coalescing helper (base %||% needs R >= 4.4)
.kin_or <- function(a, b) if (is.null(a)) b else a

# Evaluate 'code' with a fixed seed and restore the caller's RNG state afterwards.
.kin_with_seed <- function(seed, code) {
  if (is.null(seed) || (length(seed) == 1 && is.na(seed))) return(code)
  genv <- globalenv()
  had <- exists(".Random.seed", envir = genv, inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = genv, inherits = FALSE) else NULL
  on.exit({
    if (had) assign(".Random.seed", old, envir = genv)
    else if (exists(".Random.seed", envir = genv, inherits = FALSE)) rm(".Random.seed", envir = genv)
  }, add = TRUE)
  set.seed(seed)
  code
}

# Seconds per unit of the time axis
.kin_tfac <- function(unit = "min") {
  unit <- .kin_or(unit, "min")
  switch(unit, s = 1, sec = 1, min = 60, h = 3600,
         stop("Time unit must be one of 's', 'min' or 'h'!"))
}

# Extract, clean (NA removal, sorting) and optionally cumulate an x/y curve
.kin_xy <- function(x, y = NULL, data = NULL, weights = NULL, cumulative = TRUE) {
  if (!is.null(data)) {
    if (!is.data.frame(data)) stop("Argument 'data' must be a data.frame!")
    if (!is.character(x) || !is.character(y) || !all(c(x, y) %in% colnames(data)))
      stop("When 'data' is given, 'x' and 'y' must be column names of 'data'!")
    x <- data[[x]]; y <- data[[y]]
  } else if (is.data.frame(x) && is.null(y)) {
    if (ncol(x) < 2) stop("A data.frame passed as 'x' must have at least two columns (x, y)!")
    y <- x[[2]]; x <- x[[1]]
  }
  if (!is.numeric(x) || !is.numeric(y) || length(x) != length(y))
    stop("'x' and 'y' must be numeric vectors of equal length!")
  w <- if (is.null(weights)) rep(1, length(x)) else as.numeric(weights)
  if (length(w) != length(x)) stop("'weights' must have the same length as 'x'!")
  ok <- is.finite(x) & is.finite(y) & is.finite(w)
  if (any(!ok)) { x <- x[ok]; y <- y[ok]; w <- w[ok] }
  o <- order(x)
  x <- x[o]; y <- y[o]; w <- w[o]
  if (!cumulative) y <- cumsum(y)
  if (any(w < 0)) stop("'weights' must be non-negative!")
  if (max(abs(y)) <= 0) stop("All response values are zero!")
  list(x = x, y = y, w = w)
}

# Information criteria for least squares (K = k + 1 counts the error variance)
.kin_metrics <- function(y, pred, k, w = rep(1, length(y))) {
  n <- length(y)
  sse_w <- sum(w * (y - pred)^2)
  err <- suppressWarnings(moderr(act = y, pred = pred))
  K <- k + 1
  ll <- n * log(max(sse_w, 1e-300) / n)
  aic <- ll + 2 * K
  aicc <- if (n - K - 1 > 0) aic + 2 * K * (K + 1) / (n - K - 1) else Inf
  bic <- ll + K * log(n)
  c(n = n, k = k, sse = sum((y - pred)^2), aard = err[["aard"]], rmse = err[["rmse"]],
    r2 = err[["r2"]], aic = aic, aicc = aicc, bic = bic)
}

# Hot-ball fractional recovery F(tau), tau = De*t/r^2 (Crank 1975, eqs 6.20 and 6.21).
# Long-time series for tau >= tau_switch, short-time ierfc expansion below it.
.kin_hotball_frac <- function(tau, nterms = 50, tau_switch = 0.01) {
  tau <- pmax(as.numeric(tau), 0)
  out <- numeric(length(tau))
  small <- tau < tau_switch
  if (any(small)) {
    ts <- tau[small]
    s <- sqrt(ts)
    ierfc <- function(z) ifelse(z > 26, 0, exp(-z^2) / sqrt(pi) - z * 2 * stats::pnorm(-z * sqrt(2)))
    ssum <- numeric(length(ts))
    pos <- s > 0
    if (any(pos)) for (n in 1:3) ssum[pos] <- ssum[pos] + ierfc(n / s[pos])
    out[small] <- 6 * s * (1 / sqrt(pi) + 2 * ssum) - 3 * ts
  }
  if (any(!small)) {
    tl <- tau[!small]
    n <- seq_len(nterms)
    terms <- exp(-outer(n^2 * pi^2, tl)) / n^2
    out[!small] <- 1 - (6 / pi^2) * colSums(terms)
  }
  pmin(pmax(out, 0), 1)
}

# Shrinking-core bed model (Roy et al. 1996; Goto et al. 1998): fractional recovery F(t).
# t in seconds. 'cc' is the prepared constant list (see .kin_prep_sc()).
.kin_sc_frac <- function(t, De, kf, cc) {
  if (!length(t)) return(numeric(0))
  nz <- cc$nz
  #Graded time grid (t ~ s^2, fixed by tmax so predictions do not depend on the requested times)
  #resolves the fast initial transient; uniform extension beyond tmax
  tend <- cc$tmax * cc$tfac
  tg <- tend * seq(0, 1, length.out = cc$nt + 1)^2
  tmx <- max(t, 0)
  if (tmx > tend) {
    dtl <- tg[cc$nt + 1] - tg[cc$nt]
    tg <- c(tg, tend + dtl * seq_len(ceiling((tmx - tend) / dtl)))
  } else {
    tg <- tg[seq_len(max(2L, which(tg >= tmx)[1]))]
  }
  nst <- length(tg) - 1L
  R <- cc$R
  Bi <- kf * R / De
  a1 <- (1 - cc$eps) * 3 * kf / R / cc$us * (cc$L / nz)  #transfer units per cell at xi = 1
  kf0 <- kf * cc$Cs / (R * cc$q0)                        #dG/dt at unit driving force
  drive <- function(xi) { #cell-averaged (Cs - C)/Cs
    a <- numeric(nz)
    pos <- xi > 0
    a[pos] <- a1 / (1 + Bi * (1 / xi[pos] - 1))
    before <- c(0, cumsum(a)[-nz])
    avg <- rep(1, nz)
    big <- a > 1e-10
    avg[big] <- -expm1(-a[big]) / a[big]
    avg[!big] <- 1 - a[!big] / 2
    exp(-before) * avg
  }
  Gfun <- function(xi) (1 - Bi) * xi^3 / 3 + Bi * xi^2 / 2
  #Bracketed Newton (bisection fallback): G is increasing on [0, 1] but strongly
  #concave near xi = 1 for large Bi, where plain Newton overshoots
  gtol <- 1e-14 * (1 + Bi)
  Ginv <- function(G, xold) {
    act <- which(G > 0 & xold > 0)
    x <- numeric(length(G))
    if (!length(act)) return(x)
    Ga <- G[act]; hi <- xold[act]; lo <- numeric(length(act)); xa <- hi
    for (it in 1:60) {
      g <- (1 - Bi) * xa^3 / 3 + Bi * xa^2 / 2 - Ga
      pos <- g > 0
      hi[pos] <- xa[pos]; lo[!pos] <- xa[!pos]
      if (all(abs(g) <= gtol | (hi - lo) <= 1e-13)) break
      d <- xa * (xa + Bi * (1 - xa))
      xn <- xa - g / d
      bad <- !is.finite(xn) | xn <= lo | xn >= hi
      xn[bad] <- (lo[bad] + hi[bad]) / 2
      xa <- xn
    }
    x[act] <- xa
    x
  }
  xi <- rep(1, nz)
  G <- Gfun(xi)
  Fv <- numeric(nst + 1)
  for (i in seq_len(nst)) {
    kfac <- kf0 * (tg[i + 1] - tg[i])
    Gh <- G - kfac * drive(xi) / 2       #midpoint step with frozen fluid profile
    xh <- Ginv(Gh, xi)
    G <- G - kfac * drive(xh)
    xi <- Ginv(G, xi)
    Fv[i + 1] <- 1 - mean(xi^3)
  }
  stats::approx(tg, Fv, xout = pmax(t, 0), rule = 2)$y
}

# Prepare constants of the shrinking-core model
.kin_prep_sc <- function(const) {
  g <- function(nm) const[[nm]]
  R <- .kin_or(g("r"), if (!is.null(g("dp"))) g("dp") / 2 else NULL)
  req <- c("L", "D", "mass_in", "flow", "ys", "x0")
  miss <- req[!req %in% names(const)]
  if (is.null(R)) miss <- c("r or dp", miss)
  if (length(miss)) stop("The 'shrinking_core' model requires the following elements of 'const': ",
                         paste0("'", miss, "'", collapse = ", "), "!")
  A <- pi * const$D^2 / 4
  Vb <- A * const$L
  eps <- g("eps")
  if (is.null(eps)) {
    if (is.null(g("dr"))) stop("Provide bed porosity 'eps' or the real (true, solid) density 'dr' (kg/m3; eps is then the total porosity of bed plus particles) in 'const'!")
    da <- (const$mass_in / 1000) / Vb
    eps <- 1 - da / const$dr
  }
  if (!is.finite(eps) || eps <= 0 || eps >= 1) stop("Bed porosity must lie between 0 and 1!")
  rho <- g("rho")
  if (is.null(rho)) {
    if (is.null(g("pres")) || is.null(g("temp")))
      stop("Provide the solvent density 'rho' (kg/m3) or 'pres' (bar) and 'temp' (degC) in 'const'!")
    rho <- co2dens(const$pres, const$temp, eos = .kin_or(g("eos"), "bender"))[["rho"]]
  }
  q0 <- const$x0 * (const$mass_in / 1000) / ((1 - eps) * Vb)  #kg solute / m3 particle
  us <- (const$flow / 1000 / 60) / rho / A                     #superficial velocity, m/s
  list(R = R, L = const$L, D = const$D, eps = eps, rho = rho, us = us, Cs = const$ys * rho,
       q0 = q0, nz = .kin_or(g("nz"), 20), nt = .kin_or(g("nt"), 300),
       tfac = .kin_tfac(g("time_unit")), time_unit = .kin_or(g("time_unit"), "min"),
       tmax = g("tmax"))
}

#------------------------------- Model registry ---------------------------------

.kin_def <- function(model) {
  defs <- .kin_defs()
  if (length(model) != 1 || !model %in% names(defs))
    stop("Unknown kinetic model '", paste(model, collapse = ","), "'. Available: ",
         paste0("'", names(defs), "'", collapse = ", "), ".")
  defs[[model]]
}

.kin_defs <- function() {
  noprep <- function(const) list(time_unit = .kin_or(const$time_unit, "min"))
  lg <- function(lo, hi, n) exp(seq(log(lo), log(hi), length.out = n))
  defs <- list(
    logistic = list(
      name = "logistic", label = "Logistic (Martinez et al. 2003)",
      pars = c("m0", "b", "tm"), trans = c(m0 = "log", b = "log", tm = "id"), needs_time = FALSE,
      equation = "e = m0*(1 - exp(-b*x)) / (1 + exp(b*(tm - x)))",
      prep = noprep,
      fun = function(x, p, cc) p[["m0"]] * (-expm1(-p[["b"]] * x)) / (1 + exp(p[["b"]] * (p[["tm"]] - x))),
      init = function(x, y, cc) {
        xm <- max(x); ym <- max(y)
        list(grid = list(m0 = ym * c(1.05, 1.5, 3), b = c(1, 4, 15) / xm, tm = xm * c(-0.2, 0, 0.25)),
             lower = c(m0 = 1e-3 * ym, b = 1e-3 / xm, tm = -2 * xm),
             upper = c(m0 = 1e3 * ym, b = 1e3 / xm, tm = 2 * xm))
      },
      derived = function(p, cc, x) c(e_inf = p[["m0"]], x_max_rate = p[["tm"]])
    ),
    esquivel = list(
      name = "esquivel", label = "Esquivel et al. (1999)",
      pars = c("e_lim", "b"), trans = c(e_lim = "log", b = "log"), needs_time = FALSE,
      equation = "e = e_lim*x / (b + x)",
      prep = noprep,
      fun = function(x, p, cc) p[["e_lim"]] * x / (p[["b"]] + x),
      init = function(x, y, cc) {
        xm <- max(x); ym <- max(y)
        list(grid = list(e_lim = ym * c(1.2, 2, 5), b = xm * c(0.05, 0.3, 1, 3)),
             lower = c(e_lim = 1e-3 * ym, b = 1e-4 * xm), upper = c(e_lim = 1e3 * ym, b = 1e3 * xm))
      },
      derived = function(p, cc, x) c(e_inf = p[["e_lim"]], x_half = p[["b"]])
    ),
    zekovic = list(
      name = "zekovic", label = "Zekovic et al. (2003) exponential",
      pars = c("e_lim", "k"), trans = c(e_lim = "log", k = "log"), needs_time = FALSE,
      equation = "e = e_lim*(1 - exp(-k*x))",
      prep = noprep,
      fun = function(x, p, cc) p[["e_lim"]] * (-expm1(-p[["k"]] * x)),
      init = function(x, y, cc) {
        xm <- max(x); ym <- max(y)
        list(grid = list(e_lim = ym * c(1.05, 1.5, 3), k = c(0.3, 1, 3, 10) / xm),
             lower = c(e_lim = 1e-3 * ym, k = 1e-4 / xm), upper = c(e_lim = 1e3 * ym, k = 1e3 / xm))
      },
      derived = function(p, cc, x) c(e_inf = p[["e_lim"]], x_half = log(2) / p[["k"]])
    ),
    pkm = list(
      name = "pkm", label = "Parallel kinetic model (Patricelli et al. 1979)",
      pars = c("e_w", "k_w", "e_d", "k_d"),
      trans = c(e_w = "log", k_w = "log", e_d = "log", k_d = "log"), needs_time = FALSE,
      equation = "e = e_w*(1 - exp(-k_w*x)) + e_d*(1 - exp(-k_d*x))",
      prep = noprep,
      fun = function(x, p, cc) p[["e_w"]] * (-expm1(-p[["k_w"]] * x)) + p[["e_d"]] * (-expm1(-p[["k_d"]] * x)),
      init = function(x, y, cc) {
        xm <- max(x); ym <- max(y)
        list(grid = list(e_w = ym * c(0.3, 0.7), k_w = c(5, 20) / xm, e_d = ym * c(0.3, 1), k_d = c(0.2, 1) / xm),
             lower = c(e_w = 1e-6 * ym, k_w = 1e-4 / xm, e_d = 1e-6 * ym, k_d = 1e-4 / xm),
             upper = c(e_w = 1e2 * ym, k_w = 1e3 / xm, e_d = 1e2 * ym, k_d = 1e3 / xm))
      },
      derived = function(p, cc, x) {
        einf <- p[["e_w"]] + p[["e_d"]]
        c(e_inf = einf, f_wash = p[["e_w"]] / einf, x_half_w = log(2) / p[["k_w"]], x_half_d = log(2) / p[["k_d"]])
      },
      #Label switching: the 'washing' step is the faster one
      post = function(p, free) {
        sw <- c("e_w", "k_w", "e_d", "k_d")
        if (all(sw %in% free) && p[["k_d"]] > p[["k_w"]]) p[sw] <- p[c("e_d", "k_d", "e_w", "k_w")]
        p
      }
    ),
    spline = list(
      name = "spline", label = "Three-line spline (Rodrigues et al. 2002)",
      pars = c("b0", "a1", "a2", "a3", "x1", "x2"),
      trans = c(b0 = "id", a1 = "id", a2 = "id", a3 = "id", x1 = "id", x2 = "id"), needs_time = FALSE,
      equation = "e = b0 + a1*min(x,x1) + a2*max(min(x,x2) - x1, 0) + a3*max(x - x2, 0)",
      prep = noprep,
      fun = function(x, p, cc) {
        p[["b0"]] + p[["a1"]] * pmin(x, p[["x1"]]) + p[["a2"]] * pmax(pmin(x, p[["x2"]]) - p[["x1"]], 0) +
          p[["a3"]] * pmax(x - p[["x2"]], 0)
      },
      init = function(x, y, cc) {
        xm <- max(x); ym <- max(abs(y)); s <- 1e3 * ym / max(xm - min(x), 1e-12)
        list(grid = NULL,
             lower = c(b0 = -10 * ym, a1 = -s, a2 = -s, a3 = -s, x1 = min(x), x2 = min(x)),
             upper = c(b0 = 10 * ym, a1 = s, a2 = s, a3 = s, x1 = max(x), x2 = max(x)))
      },
      derived = function(p, cc, x) {
        f <- .kin_defs()$spline$fun
        c(x_cer = p[["x1"]], x_fer = p[["x2"]], y_cer = f(p[["x1"]], p, cc), y_fer = f(p[["x2"]], p, cc),
          rate_cer = p[["a1"]], rate_fer = p[["a2"]], rate_dc = p[["a3"]])
      },
      fitter = function(x, y, sw, fixed, lower, upper, free) .kin_spline_fitter(x, y, sw, fixed, lower, upper, free)
    ),
    hot_ball = list(
      name = "hot_ball", label = "Hot-ball diffusion (Bartle et al. 1990)",
      pars = c("De", "y_inf"), trans = c(De = "log", y_inf = "log"), needs_time = TRUE,
      equation = "e = y_inf*[1 - (6/pi^2)*sum_n (1/n^2)*exp(-n^2*pi^2*De*t/r^2)]",
      prep = function(const) {
        r <- .kin_or(const$r, if (!is.null(const$dp)) const$dp / 2 else NULL)
        if (is.null(r) || !is.finite(r) || r <= 0)
          stop("The 'hot_ball' model requires the particle radius 'r' (m) or diameter 'dp' (m) in 'const'!")
        list(r = r, tfac = .kin_tfac(const$time_unit), time_unit = .kin_or(const$time_unit, "min"),
             nterms = .kin_or(const$nterms, 50))
      },
      fun = function(x, p, cc) p[["y_inf"]] * .kin_hotball_frac(p[["De"]] * x * cc$tfac / cc$r^2, cc$nterms),
      init = function(x, y, cc) {
        ts <- max(x) * cc$tfac; ym <- max(y); D1 <- cc$r^2 / ts
        list(grid = list(De = D1 * c(0.01, 0.05, 0.2, 1), y_inf = ym * c(1.05, 1.5, 3)),
             lower = c(De = D1 * 1e-6, y_inf = 1e-2 * ym), upper = c(De = D1 * 1e3, y_inf = 1e2 * ym))
      },
      derived = function(p, cc, x) {
        tau95 <- stats::uniroot(function(tt) .kin_hotball_frac(tt) - 0.95, c(1e-6, 10), tol = 1e-12)$root
        c(tau_end = p[["De"]] * max(x) * cc$tfac / cc$r^2,
          x95 = tau95 * cc$r^2 / p[["De"]] / cc$tfac)
      }
    ),
    shrinking_core = list(
      name = "shrinking_core", label = "Shrinking core (Roy/Goto et al. 1996)",
      pars = c("De", "kf", "y_inf"), trans = c(De = "log", kf = "log", y_inf = "log"), needs_time = TRUE,
      equation = "e = y_inf*F(t); F from the shrinking-core bed model (see ?kin_fit)",
      prep = .kin_prep_sc,
      fun = function(x, p, cc) p[["y_inf"]] * .kin_sc_frac(x * cc$tfac, p[["De"]], p[["kf"]], cc),
      init = function(x, y, cc) {
        ts <- max(x) * cc$tfac; ym <- max(y); D1 <- cc$R^2 / ts
        list(grid = list(De = D1 * c(0.03, 0.2, 1), kf = c(1e-6, 1e-5, 1e-4), y_inf = ym * c(1.05, 1.5)),
             lower = c(De = D1 * 1e-5, kf = 1e-9, y_inf = 1e-2 * ym), upper = c(De = D1 * 1e3, kf = 1, y_inf = 1e2 * ym))
      },
      derived = function(p, cc, x) c(Bi = p[["kf"]] * cc$R / p[["De"]], eps = cc$eps, rho = cc$rho,
                                     Cs = cc$Cs, q0 = cc$q0, us = cc$us)
    )
  )
  #Partition-regime models (Sovova 2005; Kubatova et al. 2002), see R/kin_partition.R
  c(defs, .kin_partition_defs())
}

# Profiled (variable-projection) fit of the three-line spline
.kin_spline_X <- function(x, x1, x2) {
  cbind(b0 = 1, a1 = pmin(x, x1), a2 = pmax(pmin(x, x2) - x1, 0), a3 = pmax(x - x2, 0))
}

.kin_spline_profile <- function(x, y, sw, x1, x2, fixed) {
  if (!(x1 < x2)) return(list(sse = Inf))
  X <- .kin_spline_X(x, x1, x2)
  lin <- c("b0", "a1", "a2", "a3")
  fx <- intersect(names(fixed), lin)
  yy <- y
  if (length(fx)) yy <- y - as.vector(X[, fx, drop = FALSE] %*% fixed[fx])
  fr <- setdiff(lin, fx)
  if (!length(fr)) return(list(sse = sum((sw * yy)^2), coef = numeric(0)))
  qx <- qr(X[, fr, drop = FALSE] * sw)
  if (qx$rank < length(fr)) return(list(sse = Inf))
  cf <- qr.coef(qx, yy * sw)
  list(sse = sum(qr.resid(qx, yy * sw)^2), coef = stats::setNames(as.vector(cf), fr))
}

.kin_spline_fitter <- function(x, y, sw, fixed, lower, upper, free) {
  fx1 <- "x1" %in% names(fixed); fx2 <- "x2" %in% names(fixed)
  cand <- sort(unique(c(seq(min(x), max(x), length.out = 41), (x[-1] + x[-length(x)]) / 2)))
  g1 <- if (fx1) fixed[["x1"]] else cand
  g2 <- if (fx2) fixed[["x2"]] else cand
  best <- list(sse = Inf)
  for (a in g1) for (b in g2) {
    if (b <= a) next
    pr <- .kin_spline_profile(x, y, sw, a, b, fixed)
    if (pr$sse < best$sse) best <- c(pr, list(x1 = a, x2 = b))
  }
  if (!is.finite(best$sse)) stop("Three-line spline could not be fitted (too few points per segment?)!")
  #Polish the free breakpoints on the profiled objective
  bfree <- c(x1 = !fx1, x2 = !fx2)
  if (any(bfree)) {
    pf <- function(v) {
      bp <- c(x1 = best$x1, x2 = best$x2); bp[names(bfree)[bfree]] <- v
      .kin_spline_profile(x, y, sw, bp[["x1"]], bp[["x2"]], fixed)$sse
    }
    st <- c(x1 = best$x1, x2 = best$x2)[bfree]
    op <- try(stats::nlminb(st, function(v) { s <- pf(v); if (is.finite(s)) s else 1e300 },
                            lower = c(x1 = min(x), x2 = min(x))[bfree], upper = c(x1 = max(x), x2 = max(x))[bfree]),
              silent = TRUE)
    if (!inherits(op, "try-error") && op$objective <= best$sse) {
      bp <- c(x1 = best$x1, x2 = best$x2); bp[names(bfree)[bfree]] <- op$par
      pr <- .kin_spline_profile(x, y, sw, bp[["x1"]], bp[["x2"]], fixed)
      if (is.finite(pr$sse)) best <- c(pr, list(x1 = bp[["x1"]], x2 = bp[["x2"]]))
    }
  }
  allp <- c(best$coef, x1 = best$x1, x2 = best$x2)
  allp[free]
}

#------------------------------ Problem + solver --------------------------------

# Build an optimisation 'problem' from a specification (single or global fits)
.kin_prob <- function(spec) {
  def <- .kin_def(spec$model)
  curves <- spec$curves
  map <- spec$map
  fixed <- spec$fixed
  gnames <- spec$gnames
  trans <- spec$trans
  pred <- function(pn) {
    unlist(lapply(seq_along(curves), function(i) {
      cv <- curves[[i]]
      p <- stats::setNames(as.numeric(pn[map[[i]]]), names(map[[i]]))
      p <- c(p, fixed)[def$pars]
      def$fun(cv$x, p, cv$const)
    }), use.names = FALSE)
  }
  back <- function(th) {
    v <- as.numeric(th)
    lg <- trans == "log"
    v[lg] <- exp(v[lg])
    stats::setNames(v, gnames)
  }
  y <- unlist(lapply(curves, `[[`, "y"), use.names = FALSE)
  sw <- sqrt(unlist(lapply(curves, function(cv) cv$w * .kin_or(cv$scale, 1)^-2), use.names = FALSE))
  resid <- function(th, yy) sw * (yy - pred(back(th)))
  typ <- ifelse(trans == "log", 1, pmax(1e-3 * (spec$upper_t - spec$lower_t), 1e-8))
  list(def = def, pred = pred, back = back, resid = resid, y = y, sw = sw,
       xall = unlist(lapply(curves, `[[`, "x"), use.names = FALSE),
       group = rep(seq_along(curves), vapply(curves, function(cv) length(cv$y), 1L)),
       gnames = gnames, trans = trans, lower_t = spec$lower_t, upper_t = spec$upper_t, typ = typ,
       n = length(y), k = length(gnames), spec = spec)
}

.kin_to_t <- function(v, trans) { v <- as.numeric(v); lg <- trans == "log"; v[lg] <- log(v[lg]); v }

# Central-difference Jacobian of a residual function
.kin_jac <- function(rfun, theta, typ) {
  k <- length(theta)
  h <- 1e-6 * pmax(abs(theta), typ)
  J <- NULL
  for (j in seq_len(k)) {
    tp <- tm <- theta
    tp[j] <- tp[j] + h[j]; tm[j] <- tm[j] - h[j]
    J <- cbind(J, (rfun(tp) - rfun(tm)) / (2 * h[j]))
  }
  J
}

# Projected Levenberg-Marquardt polish within box bounds
.kin_lm <- function(rfun, theta, lower, upper, typ, maxit = 200) {
  r <- rfun(theta); S <- sum(r^2)
  if (!is.finite(S)) return(list(theta = theta, S = S, iter = 0L, accepted = 0L))
  lambda <- 1e-3; it <- 0L; acc <- 0L
  while (it < maxit) {
    it <- it + 1L
    J <- .kin_jac(rfun, theta, typ)
    if (any(!is.finite(J))) break
    A <- crossprod(J); g <- crossprod(J, r)
    dA <- diag(A); dA[dA <= 0] <- 1e-12 * max(c(dA, 1e-300))
    ok <- FALSE
    for (inner in 1:30) {
      step <- tryCatch(-solve(A + lambda * diag(dA, length(dA)), g), error = function(e) NULL)
      if (!is.null(step) && all(is.finite(step))) {
        tn <- pmin(pmax(theta + as.vector(step), lower), upper)
        rn <- rfun(tn); Sn <- sum(rn^2)
        if (is.finite(Sn) && Sn < S) { ok <- TRUE; break }
      }
      lambda <- lambda * 10
    }
    if (!ok) break
    acc <- acc + 1L
    rel <- (S - Sn) / max(S, 1e-300)
    dth <- max(abs(tn - theta) / pmax(abs(theta), typ))
    theta <- tn; r <- rn; S <- Sn
    lambda <- max(lambda / 10, 1e-12)
    if (S == 0 || rel < 1e-15 || dth < 1e-14) break
  }
  list(theta = theta, S = S, iter = it, accepted = acc)
}

# Multi-start optimisation: screen candidates, local nlminb runs, LM polish
.kin_solve <- function(prob, starts_t = NULL, nstart = 50, nlocal = 6, fitter = NULL) {
  lo <- prob$lower_t; hi <- prob$upper_t; k <- prob$k
  y <- prob$y
  rfun <- function(th) prob$resid(th, y)
  scl <- sum((prob$sw * y)^2); if (!is.finite(scl) || scl <= 0) scl <- 1
  obj <- function(th) { s <- sum(rfun(th)^2); if (is.finite(s)) s / scl else 1e300 }
  clamp <- function(m) { for (j in seq_len(k)) m[, j] <- pmin(pmax(m[, j], lo[j]), hi[j]); m }
  locals <- list()
  if (!is.null(fitter)) {
    th0 <- fitter()
    locals[[1]] <- list(par = as.numeric(th0), objective = obj(th0), convergence = 0L,
                        message = "profiled (variable projection) fit")
  } else {
    rnd <- if (nstart > 0) {
      matrix(stats::runif(nstart * k), ncol = k) * rep(hi - lo, each = nstart) + rep(lo, each = nstart)
    } else NULL
    cand <- clamp(rbind(starts_t, rnd))
    fv <- apply(cand, 1, obj)
    ord <- order(fv)
    sel <- integer(0)
    for (i in ord) {
      if (length(sel) >= nlocal) break
      if (!length(sel) || all(vapply(sel, function(s) max(abs(cand[i, ] - cand[s, ])) > 1e-6, TRUE))) sel <- c(sel, i)
    }
    for (i in sel) {
      op <- try(stats::nlminb(cand[i, ], obj, lower = lo, upper = hi,
                              control = list(eval.max = 1500, iter.max = 800, rel.tol = 1e-13, x.tol = 1e-11)),
                silent = TRUE)
      if (!inherits(op, "try-error") && is.finite(op$objective)) locals[[length(locals) + 1]] <- op
    }
    if (!length(locals)) stop("All local optimisations failed!")
  }
  objs <- vapply(locals, `[[`, 1, "objective")
  b <- which.min(objs)
  best <- locals[[b]]
  pol <- .kin_lm(rfun, as.numeric(best$par), lo, hi, prob$typ)
  theta <- if (is.finite(pol$S) && pol$S <= best$objective * scl) pol$theta else as.numeric(best$par)
  n_at_best <- sum(objs <= min(objs) * (1 + 1e-4) + 1e-12)
  tol_b <- 1e-6 * (hi - lo)
  at_bounds <- prob$gnames[abs(theta - lo) <= tol_b | abs(theta - hi) <= tol_b]
  list(theta = stats::setNames(theta, prob$gnames), sse_w = sum(rfun(theta)^2),
       convergence = list(converged = (best$convergence == 0) || pol$accepted > 0,
                          code = best$convergence, message = best$message,
                          n_candidates = if (is.null(fitter)) nrow(rbind(starts_t)) + nstart else 1L,
                          n_local = length(locals), n_at_best = n_at_best,
                          lm_iterations = pol$iter, objective = sum(rfun(theta)^2) / scl,
                          at_bounds = at_bounds))
}

# Single refit from a known start (used by bootstrap)
.kin_refit <- function(prob, th_start) {
  rfun <- function(th) prob$resid(th, prob$y)
  def <- prob$def
  if (!is.null(def$fitter) && prob$spec$type == "single") {
    cv <- prob$spec$curves[[1]]
    th0 <- .kin_to_t(def$fitter(cv$x, prob$y, prob$sw, prob$spec$fixed,
                                prob$lower_t, prob$upper_t, prob$gnames), prob$trans)
  } else {
    scl <- sum((prob$sw * prob$y)^2); if (scl <= 0) scl <- 1
    obj <- function(th) { s <- sum(rfun(th)^2); if (is.finite(s)) s / scl else 1e300 }
    op <- stats::nlminb(th_start, obj, lower = prob$lower_t, upper = prob$upper_t,
                        control = list(eval.max = 1000, iter.max = 500, rel.tol = 1e-12))
    th0 <- op$par
  }
  .kin_lm(rfun, as.numeric(th0), prob$lower_t, prob$upper_t, prob$typ, maxit = 100)$theta
}

# Starting-value matrix (natural scale) from a grid list, restricted to free parameters
.kin_grid_starts <- function(grid, free, trans, user_start = NULL) {
  m <- NULL
  if (!is.null(grid)) {
    g <- expand.grid(grid[free], KEEP.OUT.ATTRS = FALSE)
    m <- as.matrix(g)
  }
  if (!is.null(user_start)) {
    us <- user_start[free]
    if (any(is.na(us))) stop("'start' must contain values for all fitted parameters: ", paste(free, collapse = ", "))
    m <- rbind(us, m)
  }
  if (is.null(m)) return(NULL)
  m <- unique(m[, free, drop = FALSE])
  t(apply(m, 1, .kin_to_t, trans = trans[free])) -> mt
  if (length(free) == 1) mt <- matrix(mt, ncol = 1)
  colnames(mt) <- free
  mt
}

.kin_xlab <- function(x_type, time_unit = "min") {
  if (identical(x_type, "q")) "q (kg/kg)" else paste0("Time (", time_unit, ")")
}

#------------------------------- Exported API -----------------------------------

#' @title List the available extraction-kinetics models
#'
#' @description Returns a table of the overall-extraction-curve models implemented in \code{\link{kin_fit}},
#' together with their parameters, equations and the \code{const} elements they require.
#'
#' @return A \code{data.frame} with columns \code{model}, \code{label}, \code{parameters}, \code{x}
#' (whether the abscissa must be time or may also be the specific solvent amount \eqn{q}), \code{equation}
#' and \code{const} (required constants).
#' @export
#'
#' @examples
#' kin_models()
#'
#' @seealso \code{\link{kin_fit}}, \code{\link{kin_compare}}
kin_models <- function() {
  defs <- .kin_defs()
  req <- c(logistic = "", esquivel = "", zekovic = "", pkm = "", spline = "",
           hot_ball = "r or dp (m); time_unit",
           shrinking_core = "r or dp, L, D (m); mass_in (g); flow (g/min); ys, x0 (g/g); eps or dr; rho or pres+temp",
           sovova_plug = "time abscissa: qprime, or flow (g/min) + mass_in (g); optional gamma, y_sat",
           sovova_mix = "time abscissa: qprime, or flow (g/min) + mass_in (g); optional gamma, y_sat",
           kubatova = "time abscissa: qprime, or flow (g/min) + mass_in (g); optional kd_form, fractions, c0")
  data.frame(model = names(defs),
             label = vapply(defs, `[[`, "", "label"),
             parameters = vapply(defs, function(d) paste(d$pars, collapse = ", "), ""),
             x = vapply(defs, function(d) if (d$needs_time) "time" else "time or q", ""),
             equation = vapply(defs, `[[`, "", "equation"),
             const = req[names(defs)], row.names = NULL, stringsAsFactors = FALSE)
}

#' @title Fit an extraction-kinetics model to an overall extraction curve
#'
#' @description One entry point for fitting empirical and physically based models to an overall extraction
#' curve (OEC) of cumulative yield versus extraction time or specific solvent amount \eqn{q}.
#' Fitting is by (optionally weighted) least squares with a deterministic multi-start strategy
#' (seeded random + heuristic starting points screened by objective value, bounded \code{\link[stats]{nlminb}}
#' local searches from the best candidates, and a final Levenberg-Marquardt polish).
#' Complements the Sovova BIC (\code{\link{bicmod}}) and two-site desorption (\code{\link{ktsmod}}) workflows.
#'
#' @param x Either a \code{numeric} vector of the abscissa (time, or \eqn{q} in kg/kg), a column name of \code{data},
#' or a two-column \code{data.frame} (abscissa, response) when \code{y} is \code{NULL}.
#' @param y A \code{numeric} vector of the response (yield, any consistent unit) or a column name of \code{data}.
#' @param model One of \code{"logistic"}, \code{"esquivel"}, \code{"zekovic"}, \code{"pkm"}, \code{"spline"},
#' \code{"hot_ball"}, \code{"shrinking_core"}, or the partition-regime models \code{"sovova_plug"}, \code{"sovova_mix"}
#' and \code{"kubatova"} (see \strong{Details} and \code{\link{kin_models}}).
#' @param data Optional \code{data.frame} holding the columns named in \code{x} and \code{y}.
#' @param x_type Either \code{"time"} (default) or \code{"q"} (specific solvent amount). The physically based
#' models (\code{"hot_ball"}, \code{"shrinking_core"}) require time. The partition-regime models accept both; with a time
#' abscissa they need the specific solvent flow (see \code{const}).
#' @param const A named \code{list} of model constants. \code{time_unit} (\code{"s"}, \code{"min"} (default)
#' or \code{"h"}) gives the unit of a time abscissa. \code{"hot_ball"} needs the particle radius \code{r} (m)
#' or diameter \code{dp} (m) and optionally \code{nterms} (series terms, default 50).
#' \code{"shrinking_core"} needs \code{r} or \code{dp} (m), bed length \code{L} and diameter \code{D} (m),
#' loaded mass \code{mass_in} (g), solvent mass flow \code{flow} (g/min), solubility \code{ys} (g/g solvent),
#' initial extractable solute fraction \code{x0} (g/g feed), bed porosity \code{eps} (or real density \code{dr},
#' kg/m3, from which porosity is computed as in \code{\link{bicmod}}), and either the solvent density \code{rho}
#' (kg/m3) or \code{pres} (bar) and \code{temp} (degC), from which CO2 density is computed with
#' \code{\link{co2dens}} (EoS in \code{eos}, default \code{"bender"}). Optional numerical settings: \code{nz}
#' (axial cells, default 20), \code{nt} (time steps of a graded grid, t proportional to s^2, default 300) and \code{tmax} (time-grid horizon in
#' \code{x} units; defaults to the prediction range).
#' The partition-regime models (\code{"sovova_plug"}, \code{"sovova_mix"}, \code{"kubatova"}) need, with a time abscissa,
#' the specific solvent flow \code{qprime} (kg solvent per kg feed per time unit) or the solvent mass flow \code{flow} (g/min)
#' and the loaded mass \code{mass_in} (g); with \code{x_type = "q"} nothing is required. Optional for the Sovova models:
#' \code{gamma}, the mass of solvent held in the bed per unit feed mass (kg/kg, default 0), and \code{y_sat}, the solubility
#' \eqn{y_s} limiting the fluid concentration of the broken-cell solute, in yield units per unit of \eqn{q} (e.g. 0.5 for
#' 0.005 g/g with the yield in %; default: no limit; named differently from the \code{ys} of \code{"shrinking_core"},
#' which is in g/g). Optional for \code{"kubatova"}: \code{kd_form} (\code{"stepwise"}, the published form and the
#' default, or \code{"continuous"}), \code{fractions} (abscissa values at which the extract fractions were collected;
#' defaults to the data abscissae, which are then stored in the fit; continued at the size of the last fraction beyond the
#' last value) and \code{c0} (measured total content of the analyte,
#' in yield units; gives the derived ratio \code{S0_C0}). For subcritical water give the mass flow, volume flow times
#' \code{\link{h2o_dens}}\eqn{(T, P)/1000} g/mL, so that \eqn{K_D} is on the mass basis of the literature.
#' The abscissa type is stored in \code{const$x_type} of the result (used by \code{\link{kin_predict}}).
#' @param fixed Optional named \code{numeric} vector of parameters held fixed (e.g. \code{c(e_lim = 5)} for the
#' one-parameter Zekovic form, or \code{c(y_inf = 4.2)} for the physical models when the extractable content is known).
#' For \code{"kubatova"} use \code{fixed = c(S0 = C0)} with the measured content to reproduce published \eqn{K_D} values.
#' @param start Optional named \code{numeric} vector of starting values (added to the multi-start candidates).
#' @param lower,upper Optional named \code{numeric} vectors overriding the default parameter bounds.
#' @param weights Optional \code{numeric} vector of least-squares weights.
#' @param cumulative Is \code{y} already cumulative? If \code{FALSE}, \code{y} is cumulated (default \code{TRUE}).
#' @param nstart Number of seeded random starting candidates (default 50) screened alongside the heuristic ones.
#' @param nlocal Number of best distinct candidates from which local searches are run
#' (default 6; 3 for \code{"shrinking_core"}).
#' @param seed Random seed for the starting candidates (default 1). The global RNG state is restored on exit.
#' Use \code{NULL} to use the current RNG stream.
#' @param npred Number of points of the dense fitted curve (default 200).
#' @param xmax Upper limit of the dense fitted curve. Defaults (\code{NA}) to 120% of the largest abscissa.
#'
#' @return An object of class \code{"kin_fit"}: a \code{list} with
#' \enumerate{
#' \item \strong{$model}, \strong{$label}, \strong{$equation}: model identifier and description.
#' \item \strong{$pars}: all model parameters (fitted and fixed); \strong{$fit_pars}: names of the fitted ones;
#' \strong{$fixed}: the fixed ones.
#' \item \strong{$derived}: derived quantities (e.g. asymptotic yield \code{e_inf}, half-times, Biot number).
#' \item \strong{$data}: \code{data.frame} of \code{x}, \code{y}, predictions \code{pred} and residuals \code{resid}.
#' \item \strong{$curve}: dense fitted curve (\code{x}, \code{y}).
#' \item \strong{$metrics}: \code{n}, \code{k} (fitted parameters), \code{sse}, \code{aard} (%), \code{rmse},
#' \code{r2}, \code{aic}, \code{aicc}, \code{bic}.
#' \item \strong{$convergence}: optimiser diagnostics (\code{converged}, nlminb \code{code} and \code{message},
#' number of candidates and local runs, \code{n_at_best} = local runs reaching the best objective,
#' Levenberg-Marquardt iterations, \code{at_bounds} = parameters ending at a search bound).
#' \item \strong{$plot}: a \code{ggplot} of data and fitted curve; \strong{$call}: the call.
#' \item \strong{$theta}, \strong{$spec}, \strong{$const}, \strong{$const_input}: internals used by
#' \code{\link{kin_uncertainty}}, \code{\link{kin_predict}} and \code{\link{kin_pt_model}}.
#' }
#' @export
#'
#' @details
#' Below, \eqn{x} is the abscissa (time \eqn{t} or specific solvent amount \eqn{q}) and \eqn{e} the cumulative yield.
#' \describe{
#' \item{\code{"logistic"}}{Martinez et al. (2003), single-pseudo-component form:
#' \deqn{e = \frac{m_0}{\exp(b t_m)}\left[\frac{1+\exp(b t_m)}{1+\exp(b(t_m - x))} - 1\right]
#' = m_0\frac{1-\exp(-bx)}{1+\exp(b(t_m - x))}}
#' (the right-hand form is algebraically identical and numerically stable). \eqn{m_0} is the asymptotic yield,
#' \eqn{b} a rate parameter and \eqn{t_m} the abscissa of maximum extraction rate (may be negative when the
#' rate is highest at the start).}
#' \item{\code{"esquivel"}}{Esquivel et al. (1999): \eqn{e = e_{lim} x/(b + x)}, \eqn{b} being the abscissa at
#' which half of \eqn{e_{lim}} is extracted.}
#' \item{\code{"zekovic"}}{Zekovic et al. (2003) single first-order exponential, as applied by Kitzberger et al. (2009):
#' \eqn{e = e_{lim}[1 - \exp(-k x)]}. Two-parameter form: \eqn{e_{lim}} and \eqn{k} fitted (default).
#' One-parameter form: \eqn{e_{lim}} fixed at the known extractable content via \code{fixed = c(e_lim = ...)}
#' and only \eqn{k} fitted.}
#' \item{\code{"pkm"}}{Parallel kinetic model (Patricelli et al. 1979; see also Sovova 2005 for its interpretation):
#' two simultaneous first-order steps, fast washing of free solute and slow diffusion from intact particles,
#' \eqn{e = e_w[1 - \exp(-k_w x)] + e_d[1 - \exp(-k_d x)]}. After single-curve fits the steps are labelled so
#' that \eqn{k_w \ge k_d}. With \eqn{e_w = F c_0} and \eqn{e_d = (1-F) c_0} this is the two-site model of \code{\link{ktsmod}}.}
#' \item{\code{"spline"}}{Rodrigues et al. (2002) three straight lines (CER, FER, DC) joined continuously:
#' \eqn{e = b_0 + a_1\min(x,x_1) + a_2\max(\min(x,x_2)-x_1, 0) + a_3\max(x-x_2, 0)}, where \eqn{a_1, a_2, a_3}
#' are the slopes of the CER, FER and diffusion-controlled periods and \eqn{x_1 = t_{CER}}, \eqn{x_2 = t_{FER}} are
#' the fitted breakpoints (equivalent to the original form with slope increments). Fitted by variable projection
#' (exact linear least squares for intercept and slopes on a breakpoint grid, then breakpoint refinement).
#' Needs at least 7 points.}
#' \item{\code{"hot_ball"}}{Bartle et al. (1990) diffusion out of a spherical particle of radius \eqn{r}
#' with negligible external resistance and solubility limitation (Crank 1975, eq. 6.20):
#' \deqn{e = y_{inf}\left[1 - \frac{6}{\pi^2}\sum_{n=1}^{\infty}\frac{1}{n^2}\exp\left(-\frac{n^2\pi^2 D_e t}{r^2}\right)\right]}
#' The series is summed with \code{nterms} terms for \eqn{\tau = D_e t/r^2 \ge 0.01} (error < 1e-100 with 50 terms),
#' and replaced by the equivalent short-time expansion (Crank 1975, eq. 6.21)
#' \eqn{6\sqrt{\tau}[\pi^{-1/2} + 2\sum ierfc(n/\sqrt{\tau})] - 3\tau} below it, where the series converges slowly.
#' \eqn{D_e} is in m2/s, \eqn{t} in s.}
#' \item{\code{"shrinking_core"}}{Shrinking-core model of Roy, Goto and Hirose (1996), as also used by
#' Akgun et al. (2000). Each particle has a core of undissolved solute (radius \eqn{r_c}, \eqn{\xi = r_c/R})
#' which dissolves at its surface at the solubility \eqn{C_s = y_s\rho}; solute diffuses through the exhausted
#' shell (\eqn{D_e}) and the external film (\eqn{k_f}). With pseudo-steady shell diffusion the rate per unit
#' particle volume is
#' \deqn{J = \frac{3k_f}{R}\frac{C_s - C}{1 + Bi(1/\xi - 1)},\quad Bi = k_f R/D_e,\qquad q_0\frac{d\xi^3}{dt} = -J}
#' and the solvent (plug flow, no axial dispersion, accumulation neglected: quasi-steady fluid phase) obeys
#' \eqn{u\,dC/dz = (1-\varepsilon)J}, \eqn{C(0)=0}. \eqn{q_0 = x_0 m/[(1-\varepsilon)V_{bed}]} is the initial solute
#' concentration in the particles and \eqn{u} the superficial velocity from the mass flow and density.
#' The bed is split into \code{nz} cells (exact exponential solution of the fluid balance within each cell) and the
#' core equation is integrated with a midpoint scheme on a graded time grid (fine near t = 0, where the shell resistance builds up quickly) using its exact separable solution
#' \eqn{G(\xi) = (1-Bi)\xi^3/3 + Bi\xi^2/2}, \eqn{dG/dt = -k_f(C_s - C)/(Rq_0)}. The model returns
#' \eqn{e = y_{inf} F(t)} with \eqn{F = 1 - \overline{\xi^3}} the recovered fraction. Parameters: \eqn{D_e} (m2/s),
#' \eqn{k_f} (m/s) and \eqn{y_{inf}}; fix \eqn{y_{inf}} (and possibly \eqn{k_f} from a correlation) when known,
#' as \eqn{D_e}, \eqn{k_f} and \eqn{y_{inf}} are often strongly correlated.}
#' \item{\code{"sovova_plug"}, \code{"sovova_mix"}}{Broken/intact-cell partition model after Sovova (2005), with first-order
#' intact-cell release, for plug flow and ideal mixing (lumped parameter) of the solvent. A fraction \eqn{G} of the
#' extractable content \eqn{x_u} lies in broken cells; it forms, with the solvent held in the bed (\eqn{\gamma} kg per kg
#' feed), the pool \eqn{P = x_b + \gamma y}, in local equilibrium with the fluid (zero fluid-film resistance, see below):
#' \deqn{y = \min(y_s, K x_b) = \min(y_s, \beta P),\quad \beta = \frac{K}{1+\gamma K}}
#' (linear partition coefficient \eqn{K}, kg feed per kg solvent, with an optional solubility limit \eqn{y_s}).
#' \strong{Equilibrium.} Sovova (2005, Eq. 6, Fig. 1) and Sovova et al. (2016, Eq. 4), after Perrut et al. (1997), use the
#' discontinuous isotherm \eqn{y = y_s} for \eqn{x_b > x_t}, \eqn{y = K x_b} for \eqn{x_b \le x_t}, with \eqn{K x_t < y_s}.
#' The present models implement only its continuous limit \eqn{x_t = y_s/K} (\eqn{K x_t = y_s}). In that limit there is no
#' washout period and no intermediate level \eqn{y = K x_t}, so only the extraction-curve Types A and D of Sovova (2005,
#' Eq. 6a) are represented: Type A (solubility-limited start, \eqn{y_0 = y_s}, when \code{y_sat} is given and the broken
#' cells saturate the solvent) and Type D (pure partition, \eqn{y_0 = KGx_u/(1+\gamma K)}). Type B (two straight sections in
#' plug flow; Sovova 2005, Eqs. 38-39; Mouahid et al. 2021, Eqs. 8-10) and Type C (dissolved solute washed out after one
#' bed volume, \eqn{q = \gamma}, in plug flow; exponential washout in the mixer, Sovova 2005, Eq. 24 middle line; Sovova et
#' al. 2016, Eqs. 13-14) are not represented.
#' \strong{Intact cells.} They hold \eqn{X_k = (1-G)x_u e^{-k_i t}} and release it to the pool at the rate \eqn{s = k_iX_k},
#' first order in the intact-cell content alone, from \eqn{t = 0} throughout the bed. This simplifies the published models:
#' Sovova (2005, Eq. 13) uses \eqn{j_s = k_s a_s \rho_s (x_2 - x_1)}, whose driving force is small while the broken cells
#' are still loaded (initially \eqn{x_{2,0} - x_{1,0} = \gamma y_0/r}, Eqs. 7-8); the 1994 model (Sovova 2005, Eq. 58;
#' Sovova 2017, Eqs. 28-35; the complete model of \code{\link{bicmod}}) starts the flux \eqn{k_s a_0 \rho_s x(1 - y/y_s)}
#' only after the local broken cells are empty; and the simplified curves of Sovova (2012, Eqs. 16, 18, 20) start the
#' intact-cell exponential at \eqn{t_1} or \eqn{t_2}. The release used here is Sovova's second-period approximation (2005,
#' Eq. 45, \eqn{x_1 \ll x_2}) applied to the whole run; the ideal-mixing form has the structure of Sovova (2012, Eq. 20a),
#' where both exponentials start at \eqn{t = 0}, with an added pool lag. Consequences: release also takes place in the
#' unswept zone; there is no retardation factor \eqn{1 + 1/(\bar{K}\Gamma\Theta_i r)} (Sovova 2005, Eqs. 48-49) and no shift
#' \eqn{\tau_r} (Eqs. 50-51); the plug-flow tail is about \eqn{x_u - (1-G)x_u\exp[-k_i(t - t_f/2)]} with
#' \eqn{t_f = 1/(q'\beta)}. With the parameters of Sovova (2005, Figs. 6-7) the curves differ by up to 0.08 \eqn{x_u} (Type A)
#' and 0.14 \eqn{x_u} (Type D), and refitting gives \eqn{G} = 0.29-0.46 for \eqn{r} = 0.5. \eqn{G} and \eqn{k_i} (and, for
#' solubility-limited data, \eqn{K}) are therefore effective parameters, not identical to Sovova's grinding efficiency
#' \eqn{r} and to \eqn{k_s a_s}. \eqn{k_i} corresponds to \eqn{1/t_i} of Sovova (2012, Eqs. 9, 16) for an inert matrix and to
#' \eqn{1/t_{comb,i}} (Eq. 14, which includes the external resistance neglected here) with solute-matrix interaction; in
#' Sovova (2005) notation, with \eqn{x_1 \to 0}, \eqn{k_i = k_s a_s/((1-\varepsilon)(1-r))} per unit time (Eqs. 3, 13), or
#' \eqn{C_2 = k_s a_s N_m/((1-r)(1-\varepsilon)\dot{Q})} per unit \eqn{q} (Eq. 57).
#' \strong{Solution.} With the specific flow \eqn{q'} (\eqn{q = q't}; for a solvent-amount abscissa \eqn{t \equiv q} and
#' \eqn{q' = 1}) and \eqn{e = x_u - P - X_k} (mass balance):
#' \itemize{
#' \item Ideal mixing: \eqn{dP/dt = s - q'y}. In a saturated period \eqn{P = P_a + X_k(t_a) - X_k(t) - q'y_s(t - t_a)}; in a
#' partition period \deqn{P = P_a e^{-a(t-t_a)} + (1-G)x_u k_i \frac{e^{-k_i t} - e^{-k_i t_a - a(t-t_a)}}{a - k_i},\quad a = q'\beta,}
#' the periods changing where \eqn{P = y_s/\beta} (located by root finding). Without intact cells this reduces to Sovova et al.
#' (2016) with \eqn{t_c = 0} in the continuous limit (\eqn{y_1 = K x_t}, so the washout period of their Eqs. 13-14 is
#' absent): \eqn{e = y_s q} up to \eqn{q_1 = (x_u - x_t)/y_s - \gamma} (their Eqs. 11-12), then
#' \eqn{e = x_u - (x_u - e_1)\exp[-K(q - q_1)/(1 + \gamma K)]} (their Eq. 25); with no solubility limit
#' \eqn{e = x_u[1 - \exp(-Kq/(1+\gamma K))]}.
#' \item Plug flow (no axial dispersion, solved along the characteristics): the partition front crosses the bed at
#' \eqn{t_f = 1/(q'\beta)}, i.e. \eqn{q_f = 1/K + \gamma}. While the outlet still sees the unswept bed (\eqn{t \le t_c}),
#' \eqn{e = q'\int_0^t \min(y_s, \beta P_R)\,d\tau} with \eqn{P_R = Gx_u + (1-G)x_u(1 - e^{-k_i\tau})}; afterwards
#' \deqn{e = x_u - (1-G)x_u\frac{q'\beta}{k_i}\left[e^{-k_i(t - t_f)} - e^{-k_i t}\right].} Without a saturated zone
#' \eqn{t_c = t_f}; otherwise the front is a slower shock and \eqn{t_c} closes the mass balance (root finding). With
#' \eqn{G = 1} the first period is \eqn{e = Kx_uq/(1+\gamma K)} (Sovova et al. 2016, Eq. 8 for \eqn{\gamma = 0}), and the
#' two periods are the straight line \eqn{e = C_0 q} and the exponential \eqn{e = x_u[1 - C_1\exp(-k_i t)]} of the simplified
#' evaluation of Sovova (2005) applied by Coelho et al. (2012, Eqs. 8-9), with \eqn{C_0 = KGx_u/(1+\gamma K)}.
#' }
#' \strong{Basis of \eqn{K}, \eqn{\gamma} and \eqn{x_t}.} Here \eqn{K} relates \eqn{y} to the broken-cell solute per kg feed,
#' \eqn{x_b} (\eqn{x_{b,0} = Gx_u}): the \eqn{K} and \eqn{x} of Sovova et al. (2016, Eq. 4 and Abbreviations), where
#' \eqn{G = 1}. Sovova (2005, Eqs. 2, 6, 11, 53) refers \eqn{K} to the local broken-cell concentration and \eqn{x_u}, \eqn{q},
#' \eqn{e} and \eqn{\gamma} to the insoluble solid: \eqn{K_{2005} = G(1 - c_u)K} (\eqn{c_u} = solute mass fraction of the feed;
#' about \eqn{GK}, the derived \code{K_2005}), \eqn{\gamma_{2005} = \gamma/(1 - c_u)} and \eqn{x_{u,2005} = x_u/(1 - x_u)}
#' (\eqn{x_u} as a mass fraction). The initial slope \eqn{KGx_u/(1+\gamma K)} then equals that of Sovova (2005, Eq. 62),
#' \eqn{Kx_u/(1 + K\gamma/r)} (printed under the heading Type C; it is the initial slope of the Type D state of Eq. 11).
#' Examples: pennyroyal (Sovova 2005, Table 5: \eqn{K} = 0.063, \eqn{r} = 0.88, \eqn{x_u} = 0.026) corresponds to
#' \eqn{G} = 0.88 and \eqn{K} = 0.073 (0.072 without the \eqn{1 - c_u} factor); orange naveline (Example 2: \eqn{K} = 0.09,
#' \eqn{r} = 0.70, \eqn{x_u} = 0.126) to \eqn{K} = 0.145. The mass-related \eqn{K_m} of Sovova (2012, Eq. 2) equals \eqn{GK} when
#' read from the plug-flow Eq. 20 (\eqn{t_1 = G/(K_m q'[1 - \exp(-1/\Theta_f)])}) but \eqn{K} in the mixed-cell Eq. 20a
#' (term \eqn{G\exp(-q'K_m t/(1+\Theta_f))}): check which equation a literature \eqn{K_m} came from before converting. The
#' solid/fluid coefficient of Coelho et al. (2012, Eq. 12), \eqn{K' = q_0/C_0 - \gamma/r} referred to the broken-cell
#' matter, is \eqn{1/(GK)}. The derived \code{x_t} \eqn{= y_s/K} is the continuous-limit transition content of broken-cell
#' solute per kg feed (\eqn{= r x_t} of Sovova 2005, whose \eqn{x_t} is per kg insoluble solid in the broken cells); it equals
#' \eqn{G(1 - c_u)} times Sovova's \eqn{x_t} only when Sovova's equilibrium is continuous (\eqn{y_s = Kx_t}), so it is not
#' comparable with Type B/C values such as \eqn{x_t} = 0.052 for orange (Sovova 2005, Example 2). \eqn{\gamma} is the solvent
#' held in the bed per kg feed, \eqn{\gamma = \rho_f\varepsilon/[\rho_p(1-\varepsilon)]} (\eqn{\rho_p}: feed particle density;
#' Sovova 2012). With the default \eqn{\gamma = 0} the fitted \eqn{K} is the apparent \eqn{\beta = K/(1+\gamma K)}, from which
#' \eqn{K = \beta/(1 - \gamma\beta)} when \eqn{\gamma} is known: pass \code{gamma} when comparing \eqn{K} with the literature.
#' \strong{Fluid-phase resistance.} Local equilibrium means zero external (film) resistance, \eqn{\Theta_e = 0}, with
#' \eqn{\Theta_e = \varepsilon/(k_f a_0 t_r) = \varepsilon\dot{Q}/(\gamma k_f a_0 N_m)} (Sovova 2005, Eqs. 15, 54)
#' \eqn{= u_s/(k_f a_0 H)}, where \eqn{u_s} is the superficial velocity, \eqn{H} the bed length and
#' \eqn{a_0 = 6(1-\varepsilon)/d_p} for spheres (\eqn{k_f} from \code{\link{mt_correlation}}; \eqn{u_s} and the residence time
#' from \code{\link{sfe_bed_hydraulics}}). With \eqn{\Theta_e > 0} the initial slope is reduced by \eqn{R_s = 1/(1+\Theta_e)}
#' (ideal mixing, Eq. 31) or \eqn{R_s = 1 - \exp(-1/\Theta_e)} (plug flow, Eq. 40). The equilibrium model is valid: for free
#' (solubility-limited) solute in plug flow, for \eqn{\Theta_e < 0.2} (slope reduced by less than 1%, p.43); in ideal mixing,
#' with a slope reduced by 2% at \eqn{\Theta_e} = 0.02 and 17% at 0.2; for solute-matrix interaction (partition \eqn{K}) in
#' plug flow, only for \eqn{\Theta_e < 0.02}, as the curve shape changes already at small \eqn{\Theta_e} (the mixer model
#' applies above \eqn{\Theta_e} = 2 and the complete model in between; Poletto and Reverchon, as cited by Sovova 2005,
#' p.43-44 and Eq. 42). \eqn{\Theta_e} is usually below 0.2 in SFE (p.46). Outside these limits the fitted \eqn{K} and an
#' imposed \code{y_sat} are apparent, flow-dependent values: in ideal mixing \eqn{K_{app} = K/(1+\Theta_e)} and
#' \eqn{y_{s,app} = y_s/(1+\Theta_e)}, with no visible lack of fit; in plug flow the fitted \eqn{K} is about 0.8, 0.62,
#' 0.49 and 0.38 times the true one at \eqn{\Theta_e} = 0.2, 0.5, 1 and 2, with visible lack of fit. As \eqn{\Theta_e} grows
#' with the flow (\eqn{\propto \dot{Q}/k_f}, \eqn{k_f \propto u^{0.5-0.8}}), the apparent \eqn{K} falls as the flow rises:
#' Coelho et al. (2020, Table 7) report \eqn{K} = 0.536, 0.294 and 0.202 kg/kg at 1.5, 1.8 and 2.2 g/min (40 MPa, 313 K;
#' their model already includes \eqn{k_f}). Then set \code{y_sat} to the apparent solubility (the initial slope) rather than
#' the thermodynamic solubility, check the regime by comparing runs at different \eqn{\Theta_e} (flow, charge or particle
#' size; Sovova 2005, p.46-47; \code{\link{kin_regime}}), and do not use \eqn{K} to scale up at another superficial velocity.
#' \strong{Seed oils and essential oils.} When the solute content is high, as for vegetable oil in seeds, the fluid
#' concentration equals the solubility (Type A; Sovova 2005, p.35, p.47 and Example 1, p.48): give \code{y_sat}, e.g. from
#' the initial straight section (Eq. 55, \eqn{e = q y_s}) or the apparent solubility of \code{\link{kin_regime}}, or use
#' \code{\link{bicmod}}; \eqn{K} is then hardly identifiable, as Type A curves do not depend on the solute-matrix interaction
#' (p.47). Without \code{y_sat} the model is pure partition (Type D: \eqn{y_0} well below \eqn{y_s}), meant for solute-matrix
#' interaction at a solute content of a few per cent or less, typically essential oils (Sovova 2005, Example 3, pennyroyal:
#' \eqn{y_0} = 0.0015, \eqn{K} = 0.063); fitted to a seed oil, \eqn{K} is only an apparent constant.
#' \strong{Correspondence with the complete BIC model} (\code{\link{bicmod}}; Sovova 2005, Eq. 58, Type A,
#' \eqn{\Theta_e \to 0}): \code{"sovova_plug"} with \eqn{K \to \infty}, \eqn{\gamma = 0}, \code{y_sat} \eqn{= y_s}, \eqn{G = r}
#' and \eqn{k_i = k_s a_0/(1-\varepsilon)} per unit time (\eqn{= 1/t_s}, Sovova 2017, Eq. 29, \eqn{= k_s a_s/((1-r)(1-\varepsilon))}).
#' The two agree on the constant-rate period but not after it: at equal parameters (\eqn{x_u} = 0.25, \eqn{y_s} = 0.005,
#' \eqn{r} = 0.3-0.9) the largest difference is about 0.5-14% of \eqn{x_u}, largest at \eqn{q} about 1.0-1.5 \eqn{q_n} for low
#' \eqn{r} and \eqn{\beta_{58} = \gamma\Theta_i y_s/x_u} about 0.3-1; far down the tail the decay rates are equal but Eq. 58
#' lags by \eqn{\Delta q = \gamma\Theta_i\ln[\beta_{58}(e^{1/\beta_{58}} - 1)] + q_m}. Fitted \eqn{G} and \eqn{k_i} therefore
#' match \code{bicmod}'s \eqn{r} and \eqn{k_s a_0} only when \eqn{\beta_{58} \gg 1}. \code{bicmod} works per kg insoluble solid
#' (\eqn{N_m = (1-c_u)m_{in}(1 - w)}, \eqn{x_u = c_u/(1-c_u)}), \code{kin_fit} per kg loaded feed \eqn{m_{in}}:
#' \eqn{q_{bic} = q\,m_{in}/N_m}, \eqn{e_{bic} = e\,m_{in}/N_m} (yield in g/g feed), \eqn{\gamma = \gamma_{bic}N_m/m_{in}}.
#' The \code{ksas} of the simplified model (Eq. 57) is \eqn{k_s a_s} (\eqn{k_i = } ksas\eqn{/((1-r)(1-\varepsilon))}); the complete
#' model reports \eqn{k_s a_0} as \code{ksa0} (\eqn{k_i = } ksa0\eqn{/(1-\varepsilon)}; \code{ksas_equiv} \eqn{= k_s a_0(1-r)}).
#' \strong{Parameters:} \eqn{x_u} (yield units), \eqn{G} (0-1), \eqn{K} (kg feed/kg solvent) and \eqn{k_i} (1/abscissa unit).
#' For \eqn{G = 1} and \eqn{\gamma = 0} the ideal-mixing form equals the continuous \code{"kubatova"} model with
#' \eqn{K_D = 1/K}. Derived: \code{y0} (initial outlet concentration, yield units per unit \eqn{q}), \code{slope0} (initial
#' rate per abscissa unit), \code{q_front}, \code{x_front} (front transit / elution time constant), \code{x_t} (see above),
#' \code{K_D_equiv} (\eqn{1/K}) and \code{K_2005} (\eqn{GK}).}
#' \item{\code{"kubatova"}}{Thermodynamic elution model of Kubatova et al. (2002) for extraction controlled by fast partitioning of
#' the solute between matrix and solvent, \eqn{K_D} = concentration in the matrix / concentration in the fluid (mass basis).
#' Each collected fraction (solvent volume \eqn{V_a} to \eqn{V_b}) is in equilibrium with the sample (mass \eqn{m}, fluid
#' density \eqn{\rho}), giving the published stepwise form (Kubatova et al. 2002, Eq. 1, p.178; also Kim and Lim 2020, Eq. 1;
#' Jamaludin et al. 2021, Eq. 1):
#' \deqn{\frac{S_b}{S_0} = \frac{S_a}{S_0} + \frac{1 - S_a/S_0}{K_D m/[\rho(V_b - V_a)] + 1}}
#' where \eqn{(V_b, S_b)} is the data point following \eqn{(V_a, S_a)}. With \eqn{q = \rho V/m} (solvent-to-feed mass ratio) the
#' remaining fraction is multiplied by \eqn{K_D/(K_D + \Delta q)} per fraction. \code{kd_form = "stepwise"} (default) is this
#' published form: the fraction boundaries are \code{fractions} or, by default, the data abscissae, stored in the fit so that
#' the fitted curve and \code{\link{kin_predict}} use them (between boundaries the same expression is used with \eqn{V_b} at the
#' requested abscissa; beyond the last boundary the collection continues with fractions of the size of the last one, so that
#' extrapolations keep the sampling scheme of the data instead of treating the rest as one single fraction). Its limit for very small fractions (\code{kd_form = "continuous"}) is
#' \deqn{e = S_0\left[1 - \exp(-q/K_D)\right].} For equal fractions \eqn{\Delta q = \rho\Delta V/m} the two forms coincide at the
#' fraction boundaries when \eqn{K_{D,cont} = \Delta q/\ln(1 + \Delta q/K_{D,step}) \approx K_{D,step} + \Delta q/2}: a continuous
#' \eqn{K_D} exceeds the published one by about half a fraction, which matters when \eqn{K_D} is of the order of one fraction
#' (Jamaludin et al. 2021, scopoletin, 100 C, 2 mL/min, 2 g: 10.6 continuous, 8.95 stepwise, published 9.1 +/- 0.5; a
#' \eqn{K_D} of 2.2 with 2 g soil and 5-20 mL fractions is fitted as 3.2 by the continuous form). Every published \eqn{K_D}
#' was fitted with the stepwise equation (Kubatova et al. 2002, p.179 and Table 1, footnote b; Kim and Lim 2020; Jamaludin et
#' al. 2021). Use the continuous form for curves whose points are not the collected fractions (on-line measurements,
#' digitised curves) or for data pooled from runs with different sampling; the derived \code{K_D_continuous} (stepwise fits)
#' or \code{K_D_stepwise} (continuous fits) converts between the forms at the mean fraction size \code{dq_mean}.
#' \strong{Known content \eqn{S_0}.} In the published model \eqn{S_0} is the measured total content of the analyte (extract
#' plus exhaustive extraction of the residue; Kubatova et al. 2002, p.177, and Eq. 1, p.178) and \eqn{K_D} is the only fitted
#' parameter ("The parameter of fit was KD", p.179); likewise Kim and Lim (2020, Eq. 1: \eqn{C_0} = initial solute content),
#' Jamaludin et al. (2021, Eq. 1: initial solute in the raw material) and Barrera Vazquez et al. (2015, \eqn{m_0} = 24 mg/g
#' fixed). To reproduce literature values use \code{fixed = c(S0 = C0)}. With \eqn{S_0} free the model is a one-site
#' first-order curve in \eqn{q}: \eqn{S_0} absorbs any unextracted or slowly desorbing fraction and \eqn{K_D} is not
#' comparable with published values. Example (\code{swex$kim}, hesperidin, 120 C, 1.5 mL/min water, 1.0 g, mass-basis
#' \eqn{q}): \eqn{K_D} = 62.6 with \eqn{S_0} fixed at the content, 50027 ppm (Kim and Lim 2020, Table 1: 62.2 +/- 2.6), but
#' about 11 with \eqn{S_0} free (fitted \eqn{S_0} = 42% of the content). Give the measured content as \code{const$c0} to obtain
#' the derived ratio \code{S0_C0} and a warning when the fitted \eqn{S_0} is below 90% of it.
#' \strong{Units and density.} \eqn{K_D} is dimensionless on a mass basis (kg solvent/kg feed). With a time abscissa
#' \eqn{q = q't}, \eqn{q'} = solvent mass flow/loaded mass; for a volume abscissa use \eqn{q = \rho V/m}. Published
#' subcritical-water \eqn{K_D} values use the water density at the extraction conditions (Kim and Lim 2020 and Jamaludin et
#' al. 2021, Eq. 1, \eqn{\rho} in mg/mL): enter the mass flow \eqn{Q_V\rho_w(T, P)} (\code{\link{h2o_dens}}/1000 g/mL). A volume
#' flow in mL/min gives \eqn{K_D} in mL/g, \eqn{1/\rho_w} times (4-11% above) the published value at 100-180 C. Kubatova et al.
#' (2002, p.178) measured the CO2 flow as liquid at the pump and do not state the density used for their CO2 \eqn{K_D}.
#' \strong{Related forms.} The "measured" \eqn{K_D} of Kubatova et al. (2002, Table 1, footnote a), from the initial slope at
#' the lowest flow, is the stepwise equation for one first fraction, \eqn{K_D = q_1(S_0 - e_1)/e_1}. Partition with external
#' mass transfer (Khajenoori et al. 2009, Eq. 9; Kim and Lim 2019, Eq. 3), \eqn{S_t/S_0 = 1 - \exp(-k_{eap}t/K_D)}, is the
#' single exponential in time (\code{"zekovic"} with \eqn{k = k_{eap}/K_D}); the two-site kinetic model of Kubatova et al.
#' (2002, Eq. 2, printed without the minus sign of the second exponent) is \code{"pkm"} (see also \code{\link{ktsmod}}).
#' \strong{Parameters:} \eqn{K_D} (kg solvent/kg feed) and \eqn{S_0} (yield units). Derived: \code{q_half}, \code{x_half}
#' (\eqn{K_D\ln 2}, continuous form), \code{K_equiv} (\eqn{1/K_D}), \code{dq_mean}, \code{K_D_continuous} or
#' \code{K_D_stepwise}, and \code{S0_C0} (with \code{c0}).}
#' }
#' Information criteria use \eqn{K = k + 1} (the error variance counts): \eqn{AIC = n\ln(SSE/n) + 2K},
#' \eqn{AIC_c = AIC + 2K(K+1)/(n-K-1)}, \eqn{BIC = n\ln(SSE/n) + K\ln n}. AARD, RMSE and R2 are from \code{\link{moderr}}.
#'
#' @references
#' Akgun, M., Akgun, N.A., Dincer, S. (2000), 'Extraction and modeling of lavender flower essential oil using supercritical carbon dioxide', \emph{Industrial & Engineering Chemistry Research} \strong{39} (2), pp. 473-477, DOI: \url{https://doi.org/10.1021/ie990570i}.
#'
#' Barrera Vazquez, M.F., Comini, L.R., Milanesio, J.M., Nunez Montoya, S.C., Cabrera, J.L., Bottini, S., Martini, R.E. (2015), 'Pressurized hot water extraction of anthraquinones from Heterophyllaea pustulata Hook f. (Rubiaceae)', \emph{The Journal of Supercritical Fluids} \strong{101}, pp. 170-175, DOI: \url{https://doi.org/10.1016/j.supflu.2015.02.029}.
#'
#' Bartle, K.D., Clifford, A.A., Hawthorne, S.B., Langenfeld, J.J., Miller, D.J., Robinson, R. (1990), 'A model for dynamic extraction using a supercritical fluid', \emph{The Journal of Supercritical Fluids} \strong{3} (3), pp. 143-149, DOI: \url{https://doi.org/10.1016/0896-8446(90)90039-O}.
#'
#' Coelho, J.P., Cristino, A.F., Matos, P.G., Rauter, A.P., Nobre, B.P., Mendes, R.L., Barroso, J.G., Mainar, A., Urieta, J.S., Fareleira, J.M.N.A., Sovova, H., Palavra, A.F. (2012), 'Extraction of volatile oil from aromatic plants with supercritical carbon dioxide: experiments and modeling', \emph{Molecules} \strong{17} (9), pp. 10550-10573, DOI: \url{https://doi.org/10.3390/molecules170910550}.
#'
#' Coelho, J.P., Filipe, R.M., Robalo, M.P., Boyadzhieva, S., Cholakov, G.St., Stateva, R.P. (2020), 'Supercritical CO2 extraction of spent coffee grounds. Influence of co-solvents and characterization of the extracts', \emph{The Journal of Supercritical Fluids} \strong{161}, article 104825, DOI: \url{https://doi.org/10.1016/j.supflu.2020.104825}.
#'
#' Crank, J. (1975), \emph{The Mathematics of Diffusion}, 2nd ed., Oxford University Press, Oxford (Chapter 6, sphere).
#'
#' Esquivel, M.M., Bernardo-Gil, M.G., King, M.B. (1999), 'Mathematical models for supercritical extraction of olive husk oil', \emph{The Journal of Supercritical Fluids} \strong{16} (1), pp. 43-58, DOI: \url{https://doi.org/10.1016/S0896-8446(99)00014-5}.
#'
#' Goto, M., Roy, B.C., Kodama, A., Hirose, T. (1998), 'Modeling supercritical fluid extraction process involving solute-solid interaction', \emph{Journal of Chemical Engineering of Japan} \strong{31} (2), pp. 171-177.
#'
#' Haghighi Asl, A., Khajenoori, M. (2013), 'Subcritical water extraction', In: \emph{Mass Transfer - Advances in Sustainable Energy and Environment Oriented Numerical Modeling}, InTech, Rijeka, DOI: \url{https://doi.org/10.5772/54993}.
#'
#' Jamaludin, R., Kim, D.-S., Salleh, L.M., Lim, S.-B. (2021), 'Kinetic study of subcritical water extraction of scopoletin, alizarin, and rutin from Morinda citrifolia', \emph{Foods} \strong{10} (10), article 2260, DOI: \url{https://doi.org/10.3390/foods10102260}.
#'
#' Khajenoori, M., Haghighi Asl, A., Hormozi, F. (2009), 'Proposed models for subcritical water extraction of essential oils', \emph{Chinese Journal of Chemical Engineering} \strong{17} (3), pp. 359-365.
#'
#' Kim, D.-S., Lim, S.-B. (2019), 'Subcritical water extraction of rutin from the aerial parts of common buckwheat', \emph{The Journal of Supercritical Fluids} \strong{152}, article 104561.
#'
#' Kim, D.-S., Lim, S.-B. (2020), 'Kinetic study of subcritical water extraction of flavonoids from citrus unshiu peel', \emph{Separation and Purification Technology} \strong{250}, article 117259, DOI: \url{https://doi.org/10.1016/j.seppur.2020.117259}.
#'
#' Kubatova, A., Jansen, B., Vaudoisot, J.-F., Hawthorne, S.B. (2002), 'Thermodynamic and kinetic models for the extraction of essential oil from savory and polycyclic aromatic hydrocarbons from soil with hot (subcritical) water and supercritical CO2', \emph{Journal of Chromatography A} \strong{975} (1), pp. 175-188, DOI: \url{https://doi.org/10.1016/S0021-9673(02)01329-8}.
#'
#' Kitzberger, C.S.G., Lomonaco, R.H., Michielin, E.M.Z., Danielski, L., Correia, J., Ferreira, S.R.S. (2009), 'Supercritical fluid extraction of shiitake oil: curve modeling and extract composition', \emph{Journal of Food Engineering} \strong{90} (1), pp. 35-43.
#'
#' Martinez, J., Monteiro, A.R., Rosa, P.T.V., Marques, M.O.M., Meireles, M.A.A. (2003), 'Multicomponent model to describe extraction of ginger oleoresin with supercritical carbon dioxide', \emph{Industrial & Engineering Chemistry Research} \strong{42} (5), pp. 1057-1063, DOI: \url{https://doi.org/10.1021/ie020694f}.
#'
#' Mouahid, A., Bombarda, I., Claeys-Bruno, M., Amat, S., Myotte, E., Nisteron, J.-P., Crampon, C., Badens, E. (2021), 'Supercritical CO2 extraction of Moroccan argan (Argania spinosa L.) oil: extraction kinetics and solubility determination', \emph{Journal of CO2 Utilization} \strong{46}, article 101458.
#'
#' Patricelli, A., Assogna, A., Casalaina, A., Emmi, E., Sodini, G. (1979), 'Fattori che influenzano l'estrazione dei lipidi da semi decorticati di girasole mediante anidride carbonica supercritica', \emph{La Rivista Italiana delle Sostanze Grasse} \strong{56}, pp. 151-154.
#'
#' Perrut, M., Clavier, J.Y., Poletto, M., Reverchon, E. (1997), 'Mathematical modeling of sunflower seed extraction by supercritical CO2', \emph{Industrial & Engineering Chemistry Research} \strong{36} (2), pp. 430-435.
#'
#' Rodrigues, V.M., Sousa, E.M.B.D., Monteiro, A.R., Chiavone-Filho, O., Marques, M.O.M., Meireles, M.A.A. (2002), 'Determination of the solubility of extracts from vegetable raw material in pressurized CO2: a pseudo-ternary mixture formed by cellulosic structure + solute + solvent', \emph{The Journal of Supercritical Fluids} \strong{22} (1), pp. 21-36, DOI: \url{https://doi.org/10.1016/S0896-8446(01)00104-8}.
#'
#' Roy, B.C., Goto, M., Hirose, T. (1996), 'Extraction of ginger oil with supercritical carbon dioxide: experiments and modeling', \emph{Industrial & Engineering Chemistry Research} \strong{35} (2), pp. 607-612, DOI: \url{https://doi.org/10.1021/ie950357p}.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2012), 'Steps of supercritical fluid extraction of natural products and their characteristic times', \emph{The Journal of Supercritical Fluids} \strong{66}, pp. 73-79, DOI: \url{https://doi.org/10.1016/j.supflu.2011.11.004}.
#'
#' Sovova, H., Nobre, B.P., Palavra, A. (2016), 'Modeling of the kinetics of supercritical fluid extraction of lipids from microalgae with emphasis on extract desorption', \emph{Materials} \strong{9} (6), article 423, DOI: \url{https://doi.org/10.3390/ma9060423}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' Zekovic, Z., Lepojevic, Z., Milosevic, S., Tolic, A. (2003), 'Modeling of the thyme-supercritical carbon dioxide extraction system. I. The influence of CO2 flow rate and grinding degree of thyme', \emph{Separation Science and Technology} \strong{38} (3), pp. 541-552.
#'
#' @examples
#' oec <- sfex[["dimic"]][["data"]]
#' fit <- kin_fit(oec$time_min, oec$yield_percent, model = "zekovic")
#' fit$pars
#' fit$metrics
#'
#' #One-parameter Zekovic form with a known extractable content
#' kin_fit(oec$time_min, oec$yield_percent, model = "zekovic", fixed = c(e_lim = 6))$pars
#'
#' #Hot-ball diffusion model (particle diameter 1 mm)
#' hb <- kin_fit(oec$time_min, oec$yield_percent, model = "hot_ball", const = list(dp = 0.001))
#' hb$pars
#'
#' #Partition models after Sovova (2005) on the solvent-to-feed ratio q (kg CO2/kg feed). Cherry seed oil is a
#' #seed oil: free (solubility-limited) solute, Type A of Sovova (2005), initial slope y0 ~ y_s. Give the
#' #solubility from the initial straight section (Sovova 2005, Eq. 55: e = q*y_s), in yield units per unit q:
#' q <- oec$solvent_kg / 0.130
#' ys <- unname(coef(lm(yield_percent ~ 0 + q, data = data.frame(q = q, oec)[2:4, ])))  # ~1.12 %, i.e. 0.0112 g/g
#' sv <- kin_fit(q, oec$yield_percent, model = "sovova_plug", x_type = "q", const = list(y_sat = ys))
#' sv$pars     # K is hardly identifiable for Type A curves (Sovova 2005, p.47)
#' sv$derived
#' #Without y_sat the model is pure partition (Type D: y0 = K*G*x_u, well below y_s), meant for essential oils
#' #(Sovova 2005, Example 3, pennyroyal: y0 = 0.0015, K = 0.063); on seed oils K is then an apparent constant.
#'
#' #Kubatova et al. (2002) K_D model (published stepwise form, the default), validated against Kim and Lim (2020):
#' #hesperidin from citrus peel, 120 C, 1.5 mL/min water, 1.0 g, 50 bar (swex$kim). Mass-basis specific flow:
#' kw <- swex[["kim"]]
#' qp <- 1.5 * h2o_dens(temp = 120, pres = 50) / 1000 / 1.0      # g water per g feed per min
#' kd <- kin_fit(kw$data$Time_min, kw$data$Yield_120C, model = "kubatova", const = list(qprime = qp),
#'               fixed = c(S0 = kw$input_pars[["c0"]]))
#' kd$pars     # K_D ~ 62.6 (Kim and Lim 2020, Table 1: 62.2 +/- 2.6); S0 fixed at the measured content
#' #With S0 free, S0 absorbs the slowly extracted fraction and K_D is not the published quantity:
#' kin_fit(kw$data$Time_min, kw$data$Yield_120C, model = "kubatova",
#'         const = list(qprime = qp, c0 = kw$input_pars[["c0"]]))$derived
#'
#' @seealso \code{\link{kin_models}}, \code{\link{kin_compare}}, \code{\link{kin_global_fit}},
#' \code{\link{kin_uncertainty}}, \code{\link{kin_predict}}, \code{\link{kin_pt_model}}, \code{\link{bicmod}}, \code{\link{ktsmod}}
kin_fit <- function(x, y = NULL, model = "logistic", data = NULL, x_type = c("time", "q"), const = list(),
                    fixed = NULL, start = NULL, lower = NULL, upper = NULL, weights = NULL, cumulative = TRUE,
                    nstart = 50, nlocal = NULL, seed = 1, npred = 200, xmax = NA) {
  x_type <- match.arg(x_type)
  def <- .kin_def(model)
  if (def$needs_time && x_type != "time") stop("Model '", model, "' requires a time abscissa (x_type = 'time')!")
  if (!is.list(const)) stop("Argument 'const' must be a named list!")
  xy <- .kin_xy(x, y, data, weights, cumulative)
  if (!is.null(fixed)) {
    if (is.null(names(fixed)) || !all(names(fixed) %in% def$pars))
      stop("'fixed' must be a named vector with names among: ", paste(def$pars, collapse = ", "))
    fixed <- stats::setNames(as.numeric(fixed), names(fixed))
  }
  free <- setdiff(def$pars, names(fixed))
  if (!length(free)) stop("No free parameters left to fit!")
  n <- length(xy$x)
  if (n <= length(free)) stop("Model '", model, "' has ", length(free), " free parameters but only ", n, " data points!")
  if (is.na(xmax)) xmax <- kin_axlim(xy$x)
  #Models whose equations depend on the abscissa type (partition models) receive it via 'const'
  if (!is.null(def$const_hook)) const <- def$const_hook(const, x_type, xy$x)
  cc <- def$prep(const)
  if (model == "shrinking_core" && is.null(cc$tmax)) cc$tmax <- max(xmax, max(xy$x))
  ini <- def$init(xy$x, xy$y, cc)
  lw <- ini$lower; up <- ini$upper
  if (!is.null(lower)) lw[names(lower)[names(lower) %in% names(lw)]] <- lower[names(lower) %in% names(lw)]
  if (!is.null(upper)) up[names(upper)[names(upper) %in% names(up)]] <- upper[names(upper) %in% names(up)]
  trans <- def$trans
  if (any(lw[trans == "log"] <= 0)) stop("Lower bounds of log-scaled parameters must be positive!")
  if (is.null(nlocal)) nlocal <- if (model == "shrinking_core") 3 else 6
  spec <- list(type = "single", model = model,
               curves = list(list(x = xy$x, y = xy$y, w = xy$w, const = cc)),
               fixed = fixed, free = free, gnames = free, map = list(stats::setNames(free, free)),
               trans = trans[free], lower_t = .kin_to_t(lw[free], trans[free]),
               upper_t = .kin_to_t(up[free], trans[free]))
  names(spec$lower_t) <- names(spec$upper_t) <- free
  prob <- .kin_prob(spec)
  starts <- .kin_grid_starts(ini$grid, free, trans, start)
  fitter <- if (!is.null(def$fitter)) {
    function() .kin_to_t(def$fitter(xy$x, xy$y, prob$sw, fixed, lw, up, free), trans[free])
  } else NULL
  sol <- .kin_with_seed(seed, .kin_solve(prob, starts, nstart = nstart, nlocal = nlocal, fitter = fitter))
  pn <- prob$back(sol$theta)
  pall <- c(pn, fixed)[def$pars]
  if (!is.null(def$post)) {
    pall <- def$post(pall, free)
    sol$theta <- stats::setNames(.kin_to_t(pall[free], trans[free]), free)
  }
  .kin_fit_output(def, model, pall, free, fixed, xy, cc, const, x_type, sol, spec, npred, xmax, match.call())
}

# Assemble a 'kin_fit' object
.kin_fit_output <- function(def, model, pall, free, fixed, xy, cc, const, x_type, sol, spec, npred, xmax, call) {
  pred <- def$fun(xy$x, pall, cc)
  xs <- seq(min(0, min(xy$x)), xmax, length.out = npred)
  curve <- data.frame(x = xs, y = def$fun(xs, pall, cc))
  met <- .kin_metrics(xy$y, pred, length(free), xy$w)
  dat <- data.frame(x = xy$x, y = xy$y, pred = pred, resid = xy$y - pred)
  plt <- ggplot2::ggplot() +
    ggplot2::geom_line(data = curve, ggplot2::aes(x = .data[["x"]], y = .data[["y"]]), colour = "steelblue4", linewidth = 0.9) +
    ggplot2::geom_point(data = dat, ggplot2::aes(x = .data[["x"]], y = .data[["y"]]), size = 2.4) +
    ggplot2::labs(title = def$label, subtitle = sprintf("R2 = %.4f, AARD = %.2f%%", met[["r2"]], met[["aard"]]),
                  x = .kin_xlab(x_type, .kin_or(cc$time_unit, "min")), y = "Yield") +
    ggplot2::theme_bw()
  structure(list(model = model, label = def$label, equation = def$equation,
                 pars = pall, fit_pars = free, fixed = fixed,
                 derived = tryCatch(def$derived(pall, cc, xy$x), error = function(e) NULL),
                 data = dat, curve = curve, metrics = met, convergence = sol$convergence,
                 x_type = x_type, theta = sol$theta, spec = spec, const = cc, const_input = const,
                 plot = plt, call = call),
            class = c("kin_fit", "list"))
}

#' @export
print.kin_fit <- function(x, ...) {
  cat("Extraction kinetics fit:", x$label, "\n")
  cat("  ", x$equation, "\n", sep = "")
  cat("Parameters", if (length(x$fixed)) paste0("(fixed: ", paste(names(x$fixed), collapse = ", "), ")"), ":\n")
  print(signif(x$pars, 6))
  cat("Metrics:\n")
  print(signif(x$metrics, 5))
  cat("Converged:", x$convergence$converged, "| local runs at best optimum:",
      x$convergence$n_at_best, "of", x$convergence$n_local, "\n")
  invisible(x)
}

#' @title Predict extraction curves from fitted kinetic models
#'
#' @description Evaluates a model fitted by \code{\link{kin_fit}} or \code{\link{kin_global_fit}} at new abscissa values.
#'
#' @param fit A \code{"kin_fit"} or \code{"kin_global_fit"} object.
#' @param newx A \code{numeric} vector of abscissa values (same type and unit as used for fitting).
#' @param curve For global fits, the name(s) of the curve(s) to predict (default all).
#'
#' @return For \code{"kin_fit"}, a \code{data.frame} with \code{x} and predicted \code{y}; for global fits the same
#' with an additional \code{curve} column.
#' @export
#'
#' @examples
#' oec <- sfex[["dimic"]][["data"]]
#' fit <- kin_fit(oec$time_min, oec$yield_percent, model = "logistic")
#' kin_predict(fit, c(30, 300, 600))
#'
#' @seealso \code{\link{kin_fit}}, \code{\link{kin_global_fit}}
kin_predict <- function(fit, newx, curve = NULL) {
  def <- .kin_def(fit$model)
  if (inherits(fit, "kin_fit")) {
    return(data.frame(x = newx, y = def$fun(newx, fit$pars, fit$const)))
  }
  if (inherits(fit, "kin_global_fit")) {
    cn <- .kin_or(curve, rownames(fit$pars))
    out <- lapply(cn, function(cv) {
      p <- unlist(fit$pars[cv, def$pars, drop = TRUE])
      data.frame(curve = cv, x = newx, y = def$fun(newx, p, fit$const[[cv]]))
    })
    return(do.call(rbind, out))
  }
  stop("'fit' must be a 'kin_fit' or 'kin_global_fit' object!")
}

#' @title Compare extraction-kinetics models on one extraction curve
#'
#' @description Fits several models of \code{\link{kin_fit}} to the same overall extraction curve, optionally adds
#' the Sovova simplified BIC model (via \code{\link{bicmod}}) and the two-site desorption model (via \code{\link{ktsmod}}),
#' and ranks them by an information criterion or error metric.
#'
#' @param x,y,data Curve specification as in \code{\link{kin_fit}}. May be omitted when \code{bic_args} or
#' \code{tws_args} is given, in which case the curve processed by that workflow is used (BIC: fractional yield
#' \eqn{e} in kg/kg insoluble solid against time or \eqn{q}; TWS: cumulative yield in the response units).
#' @param models \code{character} vector of \code{\link{kin_fit}} models. Defaults to \code{"logistic"},
#' \code{"esquivel"}, \code{"zekovic"}, \code{"pkm"} and \code{"spline"}, plus \code{"hot_ball"} and/or
#' \code{"shrinking_core"} when \code{const} contains what they need and \code{x_type = "time"}.
#' Models with too many parameters for the number of points are skipped.
#' @param x_type \code{"time"} (default) or \code{"q"}.
#' @param const Named \code{list} of constants passed to every model (see \code{\link{kin_fit}}).
#' @param fixed Optional named \code{list} of fixed-parameter vectors per model, e.g. \code{list(hot_ball = c(y_inf = 5))}.
#' @param bic_args Optional named \code{list} of arguments to \code{\link{bicmod}} (at least \code{oec}, \code{oec_vars},
#' \code{pars}); only the simplified model (\code{modtype = "sim"}) is built. Counted with \eqn{k = 3} (\eqn{C_1}, \eqn{C_2}, \eqn{y_s}).
#' @param tws_args Optional named \code{list} of arguments to \code{\link{ktsmod}}. Counted with \eqn{k} = number of fitted TWS parameters.
#' @param rank_by One of \code{"aicc"} (default; recommended for the small number of points of typical OECs),
#' \code{"aic"}, \code{"bic"}, \code{"aard"} or \code{"rmse"}.
#' @param cumulative,seed,nstart Passed to \code{\link{kin_fit}}.
#' @param draw Should the overlay plot be printed? Defaults to \code{FALSE}.
#'
#' @return A \code{list} with \strong{$table} (one row per model: \code{k}, \code{n}, \code{sse}, \code{aard}, \code{rmse},
#' \code{r2}, \code{aic}, \code{aicc}, \code{bic}, \code{delta} and Akaike \code{weight} (on the ranking criterion when it is an
#' information criterion, else on AICc), and \code{rank}), \strong{$best} (name of the best model), \strong{$fits}
#' (\code{"kin_fit"} objects and the raw BIC/TWS outputs), \strong{$plot} (overlay \code{ggplot}) and \strong{$call}.
#' External models (BIC/TWS) are mapped onto the comparison curve only when their response is a constant multiple of
#' it (same data in other units); otherwise they are skipped with a warning.
#' @export
#'
#' @examples
#' oec <- sfex[["dimic"]][["data"]]
#' cmp <- kin_compare(oec$time_min, oec$yield_percent, const = list(dp = 0.001))
#' cmp$table
#'
#' @seealso \code{\link{kin_fit}}, \code{\link{bicmod}}, \code{\link{ktsmod}}
kin_compare <- function(x = NULL, y = NULL, models = NULL, data = NULL, x_type = c("time", "q"), const = list(),
                        fixed = list(), bic_args = NULL, tws_args = NULL,
                        rank_by = c("aicc", "aic", "bic", "aard", "rmse"),
                        cumulative = TRUE, seed = 1, nstart = 50, draw = FALSE) {
  x_type <- match.arg(x_type)
  rank_by <- match.arg(rank_by)
  ext <- list()
  quiet_run <- function(fun, args) {
    res <- NULL
    utils::capture.output(res <- suppressWarnings(do.call(fun, args)))
    res
  }
  if (!is.null(bic_args)) {
    args <- utils::modifyList(bic_args, list(modtype = "sim", draw = FALSE, silent = TRUE))
    r <- tryCatch(quiet_run(bicmod, args), error = function(e) { warning("BIC model failed: ", conditionMessage(e)); NULL })
    if (!is.null(r) && !is.null(r$sim)) {
      od <- r$sim$ordt; md <- r$sim$mdt
      ext$bic_sim <- list(raw = r, label = "Simplified BIC (Sovova 2005)", k = 3,
                          ex = if (x_type == "time") od$t else od$x, ey = od$y, epred = od$mod_y,
                          mx = if (x_type == "time") md$t else md$x, my = md$y)
    }
  }
  if (!is.null(tws_args)) {
    args <- utils::modifyList(tws_args, list(draw = FALSE, silent = TRUE))
    r <- tryCatch(quiet_run(ktsmod, args), error = function(e) { warning("TWS model failed: ", conditionMessage(e)); NULL })
    if (!is.null(r) && !is.null(r$tws)) {
      od <- r$tws$ordt; md <- r$tws$mdt
      if (x_type == "q" && is.null(od$q)) {
        warning("TWS output has no q values; TWS model skipped.")
      } else {
        ext$tws <- list(raw = r, label = "Two-site desorption (ktsmod)", k = length(r$tws$fit_pars),
                        ex = if (x_type == "time") od$x else od$q, ey = od$y, epred = od$pred_y,
                        mx = if (x_type == "time") md$x else md$q, my = md$y)
      }
    }
  }
  if (is.null(x) && is.null(data)) {
    if (!length(ext)) stop("Provide 'x' and 'y' (or 'data'), or 'bic_args'/'tws_args'!")
    x <- ext[[1]]$ex; y <- ext[[1]]$ey
  }
  xy <- .kin_xy(x, y, data, NULL, cumulative)
  n <- length(xy$x)
  if (is.null(models)) {
    models <- c("logistic", "esquivel", "zekovic", "pkm", "spline")
    if (x_type == "time") {
      if (!is.null(const$r) || !is.null(const$dp)) models <- c(models, "hot_ball")
      if (!inherits(try(.kin_prep_sc(const), silent = TRUE), "try-error")) models <- c(models, "shrinking_core")
    }
  }
  fits <- list(); rows <- list(); curves <- list()
  for (m in models) {
    def <- .kin_def(m)
    fx <- fixed[[m]]
    kfree <- length(setdiff(def$pars, names(fx)))
    if (kfree >= n - 1) { message("Skipping '", m, "': ", kfree, " parameters for ", n, " points."); next }
    f <- tryCatch(kin_fit(xy$x, xy$y, model = m, x_type = x_type, const = const, fixed = fx,
                          seed = seed, nstart = nstart),
                  error = function(e) { warning("Model '", m, "' failed: ", conditionMessage(e)); NULL })
    if (is.null(f)) next
    fits[[m]] <- f
    rows[[m]] <- data.frame(model = m, label = f$label, t(f$metrics), stringsAsFactors = FALSE)
    curves[[m]] <- data.frame(model = m, f$curve)
  }
  #External (BIC/TWS) models mapped onto the comparison curve
  cfac <- function(u, e) {
    idx <- which(abs(u) > 0 & abs(e) > 0)
    if (!length(idx)) return(NA)
    fac <- u[idx] / e[idx]
    if (stats::sd(fac) / abs(mean(fac)) > 1e-4 && length(fac) > 1) NA else mean(fac)
  }
  for (nm in names(ext)) {
    e <- ext[[nm]]
    ok <- length(e$ey) == n
    yf <- if (ok) cfac(xy$y, e$ey) else NA
    if (is.na(yf)) { warning("External model '", nm, "' uses a different curve and was not compared."); next }
    pred <- e$epred * yf
    met <- .kin_metrics(xy$y, pred, e$k)
    fits[[nm]] <- e$raw
    rows[[nm]] <- data.frame(model = nm, label = e$label, t(met), stringsAsFactors = FALSE)
    xf <- cfac(xy$x, e$ex)
    curves[[nm]] <- if (!is.na(xf) && !is.null(e$mx)) data.frame(model = nm, x = e$mx * xf, y = e$my * yf)
                    else data.frame(model = nm, x = xy$x, y = pred)
  }
  if (!length(rows)) stop("No model could be fitted!")
  tab <- do.call(rbind, rows)
  crit <- tab[[rank_by]]
  ic <- if (rank_by %in% c("aic", "aicc", "bic")) rank_by else "aicc"
  icv <- tab[[ic]]
  tab$delta <- icv - min(icv[is.finite(icv)])
  wts <- exp(-0.5 * tab$delta); wts[!is.finite(wts)] <- 0
  tab$weight <- wts / sum(wts)
  tab$rank <- rank(crit, ties.method = "first", na.last = TRUE)
  tab <- tab[order(tab$rank), ]
  rownames(tab) <- NULL
  cdf <- do.call(rbind, curves)
  cdf$model <- factor(cdf$model, levels = tab$model)
  pts <- data.frame(x = xy$x, y = xy$y)
  plt <- ggplot2::ggplot() +
    ggplot2::geom_line(data = cdf, ggplot2::aes(x = .data[["x"]], y = .data[["y"]], colour = .data[["model"]]), linewidth = 0.8) +
    ggplot2::geom_point(data = pts, ggplot2::aes(x = .data[["x"]], y = .data[["y"]]), size = 2.4) +
    ggplot2::labs(title = "Extraction kinetics model comparison",
                  subtitle = paste0("Ranked by ", toupper(rank_by), "; best: ", tab$model[1]),
                  x = .kin_xlab(x_type, .kin_or(const$time_unit, "min")), y = "Yield", colour = "Model") +
    ggplot2::theme_bw()
  if (draw) print(plt)
  list(table = tab, best = tab$model[1], fits = fits, plot = plt, call = match.call())
}

#' @title Global (multi-curve) fitting of extraction-kinetics models
#'
#' @description Fits one kinetic model simultaneously to several overall extraction curves (e.g. runs at different
#' pressures, temperatures, flow rates or particle sizes), with some parameters shared by all curves and the others
#' curve-specific. Starting values come from individual \code{\link{kin_fit}} fits of each curve (shared parameters
#' start at the median of the individual estimates on the fitting scale), plus seeded random perturbations.
#'
#' @param curves A named \code{list} of curves; each element a \code{data.frame} with the columns named in \code{x} and
#' \code{y}, or a \code{list(x = , y = )}.
#' @param model One of \code{"logistic"}, \code{"esquivel"}, \code{"zekovic"}, \code{"pkm"}, \code{"hot_ball"},
#' \code{"shrinking_core"}, \code{"sovova_plug"}, \code{"sovova_mix"}, \code{"kubatova"} (the spline is not supported).
#' @param shared \code{character} vector of parameters common to all curves (e.g. \code{"De"}); others are curve-specific.
#' @param x,y Column names of the abscissa and response in each curve (defaults \code{"x"}, \code{"y"}).
#' @param x_type \code{"time"} (default) or \code{"q"}.
#' @param const Either a named \code{list} of constants used for all curves, or a \code{list} of such lists named as \code{curves}
#' (e.g. different particle radii per curve).
#' @param fixed Optional named \code{numeric} vector of parameters fixed for all curves. For the one-\eqn{K_D} test of
#' Kubatova et al. (2002) with the content known (Eq. 1, p.178-179: "The parameter of fit was KD"; Table 1, p.183, gives
#' per-flow \eqn{K_D}; Fig. 5, p.184, predicts all flows with one \eqn{K_D}), as also done by Kim and Lim (2020, Eq. 1,
#' Table 1) and Jamaludin et al. (2021, Eq. 1, Table 2), use \code{model = "kubatova"}, \code{shared = "K_D"} and
#' \code{fixed = c(S0 = C0)} (\eqn{C_0}: measured content in yield units); the sharing F-test then tests whether \eqn{K_D} is the same at
#' all flows (with per-curve \code{const} holding each run's \code{qprime}).
#' @param scale_curves If \code{TRUE}, residuals of each curve are divided by its maximum response so that curves of very
#' different magnitude contribute comparably. Defaults to \code{FALSE}.
#' @param cumulative Are responses cumulative? (default \code{TRUE}).
#' @param nstart Number of random perturbations of the starting vector (default 30).
#' @param nlocal Number of local searches from the best candidates (default 4).
#' @param seed Random seed (default 1); the global RNG state is restored.
#' @param npred Points per dense fitted curve (default 200).
#'
#' @return An object of class \code{"kin_global_fit"}: a \code{list} with \strong{$pars} (\code{data.frame}, one row per
#' curve, all model parameters), \strong{$estimates} (named vector of the fitted global parameters; curve-specific ones are
#' named \code{par[curve]}), \strong{$shared}, \strong{$metrics} (overall), \strong{$curve_metrics} (per curve),
#' \strong{$data} (points with predictions), \strong{$curve} (dense curves), \strong{$individual} (the individual fits),
#' \strong{$sharing_test} (extra-sum-of-squares F-test of the shared model against separate fits: \code{F}, \code{df1},
#' \code{df2}, \code{p_value}, plus both AICc values), \strong{$convergence}, \strong{$plot} and \strong{$call}, plus internals
#' for \code{\link{kin_uncertainty}}.
#' @export
#'
#' @examples
#' sw <- swex[["duba1"]][["data"]]
#' cl <- list(T80 = data.frame(x = sw$Time_min, y = sw$Yield_80C),
#'            T100 = data.frame(x = sw$Time_min, y = sw$Yield_100C),
#'            T120 = data.frame(x = sw$Time_min, y = sw$Yield_120C))
#' gf <- kin_global_fit(cl, model = "zekovic", shared = "k")
#' gf$pars
#' gf$sharing_test
#'
#' @seealso \code{\link{kin_fit}}, \code{\link{kin_uncertainty}}, \code{\link{kin_pt_model}}
kin_global_fit <- function(curves, model, shared = character(0), x = "x", y = "y", x_type = c("time", "q"),
                           const = list(), fixed = NULL, scale_curves = FALSE, cumulative = TRUE,
                           nstart = 30, nlocal = 4, seed = 1, npred = 200) {
  x_type <- match.arg(x_type)
  def <- .kin_def(model)
  if (!is.null(def$fitter)) stop("Model '", model, "' is not supported by kin_global_fit()!")
  if (!is.list(curves) || length(curves) < 2) stop("'curves' must be a list of at least two curves!")
  if (is.null(names(curves)) || any(names(curves) == "")) names(curves) <- paste0("curve", seq_along(curves))
  if (anyDuplicated(names(curves))) stop("Curve names must be unique!")
  cn <- names(curves)
  if (!is.null(fixed)) fixed <- stats::setNames(as.numeric(fixed), names(fixed))
  free <- setdiff(def$pars, names(fixed))
  if (length(shared) && !all(shared %in% free))
    stop("'shared' must name free parameters of model '", model, "': ", paste(free, collapse = ", "))
  per_curve_const <- length(const) && all(cn %in% names(const)) && all(vapply(const[cn], is.list, TRUE))
  consts <- lapply(cn, function(nm) if (per_curve_const) const[[nm]] else const)
  names(consts) <- cn
  xys <- lapply(cn, function(nm) {
    cv <- curves[[nm]]
    if (is.data.frame(cv)) .kin_xy(x, y, cv, NULL, cumulative) else .kin_xy(cv$x, cv$y, NULL, NULL, cumulative)
  })
  names(xys) <- cn
  if (!is.null(def$const_hook)) {
    consts <- lapply(cn, function(nm) def$const_hook(consts[[nm]], x_type, xys[[nm]]$x))
    names(consts) <- cn
  }
  #Individual fits for starting values and the sharing test
  indiv <- lapply(cn, function(nm) {
    tryCatch(kin_fit(xys[[nm]]$x, xys[[nm]]$y, model = model, x_type = x_type, const = consts[[nm]],
                     fixed = fixed, seed = seed, nstart = 30),
             error = function(e) { warning("Individual fit of curve '", nm, "' failed: ", conditionMessage(e)); NULL })
  })
  names(indiv) <- cn
  xmaxs <- vapply(xys, function(v) kin_axlim(v$x), 1)
  ccs <- lapply(cn, function(nm) {
    cc <- def$prep(consts[[nm]])
    if (model == "shrinking_core" && is.null(cc$tmax)) cc$tmax <- max(xmaxs)
    cc
  })
  names(ccs) <- cn
  inis <- lapply(cn, function(nm) def$init(xys[[nm]]$x, xys[[nm]]$y, ccs[[nm]]))
  lw <- do.call(pmin, lapply(inis, `[[`, "lower"))
  up <- do.call(pmax, lapply(inis, `[[`, "upper"))
  trans <- def$trans
  spec_names <- setdiff(free, shared)
  gnames <- c(shared, unlist(lapply(spec_names, function(p) paste0(p, "[", cn, "]"))))
  gtrans <- c(trans[shared], rep(trans[spec_names], each = length(cn)))
  gpar <- c(shared, rep(spec_names, each = length(cn)))
  map <- lapply(cn, function(nm) {
    v <- c(stats::setNames(shared, shared), stats::setNames(paste0(spec_names, "[", nm, "]"), spec_names))
    v[free]
  })
  lower_t <- stats::setNames(.kin_to_t(lw[gpar], gtrans), gnames)
  upper_t <- stats::setNames(.kin_to_t(up[gpar], gtrans), gnames)
  scl <- if (scale_curves) vapply(xys, function(v) max(abs(v$y)), 1) else stats::setNames(rep(1, length(cn)), cn)
  spec <- list(type = "global", model = model,
               curves = lapply(cn, function(nm) list(x = xys[[nm]]$x, y = xys[[nm]]$y, w = xys[[nm]]$w,
                                                    const = ccs[[nm]], scale = scl[[nm]], name = nm)),
               fixed = fixed, free = free, shared = shared, gnames = gnames, map = map, trans = gtrans,
               lower_t = lower_t, upper_t = upper_t)
  prob <- .kin_prob(spec)
  #Starting vector from individual fits
  indt <- sapply(cn, function(nm) {
    f <- indiv[[nm]]
    p <- if (!is.null(f)) f$pars[free] else {
      g <- inis[[which(cn == nm)]]$grid
      vapply(free, function(q) g[[q]][1], 1)
    }
    .kin_to_t(p, trans[free])
  })
  indt <- matrix(indt, nrow = length(free), dimnames = list(free, cn))
  th0 <- c(if (length(shared)) apply(indt[shared, , drop = FALSE], 1, stats::median) else NULL,
           unlist(lapply(spec_names, function(p) indt[p, ])))
  th0 <- pmin(pmax(th0, lower_t), upper_t)
  sol <- .kin_with_seed(seed, {
    sdv <- 0.25 * pmin(upper_t - lower_t, 4)
    #Row-wise (one start per row): same random draws in the same order as before, and an nstart x 1 matrix when a
    #single global parameter is fitted (e.g. a shared K_D with S0 fixed)
    pert <- matrix(replicate(nstart, th0 + stats::rnorm(length(th0), 0, sdv)), nrow = nstart, byrow = TRUE)
    starts <- rbind(th0, pert)
    colnames(starts) <- gnames
    .kin_solve(prob, starts, nstart = 0, nlocal = nlocal)
  })
  est <- prob$back(sol$theta)
  ptab <- do.call(rbind, lapply(seq_along(cn), function(i) {
    p <- stats::setNames(as.numeric(est[map[[i]]]), free)
    as.data.frame(t(c(p, fixed)[def$pars]))
  }))
  rownames(ptab) <- cn
  dat <- do.call(rbind, lapply(cn, function(nm) {
    p <- unlist(ptab[nm, def$pars])
    pr <- def$fun(xys[[nm]]$x, p, ccs[[nm]])
    data.frame(curve = nm, x = xys[[nm]]$x, y = xys[[nm]]$y, pred = pr, resid = xys[[nm]]$y - pr)
  }))
  dense <- do.call(rbind, lapply(cn, function(nm) {
    xs <- seq(min(0, min(xys[[nm]]$x)), xmaxs[[nm]], length.out = npred)
    data.frame(curve = nm, x = xs, y = def$fun(xs, unlist(ptab[nm, def$pars]), ccs[[nm]]))
  }))
  wv <- unlist(lapply(cn, function(nm) xys[[nm]]$w / scl[[nm]]^2), use.names = FALSE)
  met <- .kin_metrics(dat$y, dat$pred, length(gnames), wv)
  cmet <- do.call(rbind, lapply(cn, function(nm) {
    d <- dat[dat$curve == nm, ]
    data.frame(curve = nm, t(suppressWarnings(moderr(d$y, d$pred))), sse = sum(d$resid^2))
  }))
  #Extra-sum-of-squares test: shared vs separate fits
  stest <- NULL
  if (length(shared) && all(!vapply(indiv, is.null, TRUE))) {
    sse_sep <- sum(vapply(cn, function(nm) sum(xys[[nm]]$w / scl[[nm]]^2 * indiv[[nm]]$data$resid^2), 1))
    k_sep <- length(free) * length(cn)
    k_glob <- length(gnames)
    nn <- nrow(dat)
    df1 <- k_sep - k_glob; df2 <- nn - k_sep
    sse_g <- sum(wv * dat$resid^2)
    Fv <- if (df2 > 0 && sse_sep > 0) ((sse_g - sse_sep) / df1) / (sse_sep / df2) else NA
    pv <- if (is.finite(Fv)) stats::pf(max(Fv, 0), df1, df2, lower.tail = FALSE) else NA
    aicc_sep <- .kin_metrics(dat$y, unlist(lapply(cn, function(nm) indiv[[nm]]$data$pred)), k_sep, wv)[["aicc"]]
    stest <- c(F = Fv, df1 = df1, df2 = df2, p_value = pv, sse_shared = sse_g, sse_separate = sse_sep,
               aicc_shared = met[["aicc"]], aicc_separate = aicc_sep)
  }
  tu <- .kin_or(ccs[[1]]$time_unit, "min")
  plt <- ggplot2::ggplot() +
    ggplot2::geom_line(data = dense, ggplot2::aes(x = .data[["x"]], y = .data[["y"]], colour = .data[["curve"]]), linewidth = 0.8) +
    ggplot2::geom_point(data = dat, ggplot2::aes(x = .data[["x"]], y = .data[["y"]], colour = .data[["curve"]]), size = 2.2) +
    ggplot2::labs(title = paste0("Global fit: ", def$label),
                  subtitle = if (length(shared)) paste0("Shared: ", paste(shared, collapse = ", ")) else "No shared parameters",
                  x = .kin_xlab(x_type, tu), y = "Yield", colour = "Curve") +
    ggplot2::theme_bw()
  structure(list(model = model, label = def$label, equation = def$equation, pars = ptab, estimates = est,
                 shared = if (length(shared)) est[shared] else numeric(0), fixed = fixed,
                 metrics = met, curve_metrics = cmet, data = dat, curve = dense, individual = indiv,
                 sharing_test = stest, convergence = sol$convergence, x_type = x_type,
                 theta = sol$theta, spec = spec, const = ccs, const_input = consts, plot = plt, call = match.call()),
            class = c("kin_global_fit", "list"))
}

#' @export
print.kin_global_fit <- function(x, ...) {
  cat("Global extraction kinetics fit:", x$label, "\n")
  cat("Shared parameters:", if (length(x$shared)) paste(names(x$shared), signif(x$shared, 5), sep = " = ", collapse = "; ") else "none", "\n")
  print(signif(as.matrix(x$pars), 5))
  cat("Overall metrics:\n")
  print(signif(x$metrics, 5))
  invisible(x)
}

#' @title Predictive extraction kinetics over pressure and temperature
#'
#' @description Following the idea of Mouahid et al. (2024), fitted kinetic-model parameters of several runs at
#' different pressures and temperatures (e.g. a design of experiments) are each described by a response surface in
#' \eqn{P} and \eqn{T} (ordinary least squares via \code{\link[stats]{lm}}), which is then used to predict the full extraction
#' curve at new conditions.
#'
#' @param fits Optional \code{list} of \code{"kin_fit"} objects (same model) for the runs.
#' @param pres,temp \code{numeric} vectors of run pressures (bar) and temperatures (degC). When \code{fits} are given and these
#' are \code{NULL}, they are taken from each fit's \code{const} (\code{pres}, \code{temp}); when \code{pars} is given they may be
#' columns \code{pres} and \code{temp} of it.
#' @param pars Alternatively to \code{fits}, a \code{data.frame} of parameter values (one row per run, columns named as the model
#' parameters, see \code{\link{kin_models}}).
#' @param model Model name; required with \code{pars}, taken from \code{fits} otherwise.
#' @param new_pres,new_temp \code{numeric} vectors (same length) of conditions at which to predict curves. If \code{NULL}, only the
#' surfaces are returned.
#' @param surface \code{"quadratic"} (default: \eqn{\beta_0 + \beta_1P + \beta_2T + \beta_3P^2 + \beta_4T^2 + \beta_5PT}),
#' \code{"interaction"} (no squared terms) or \code{"linear"}. Terms that cannot be estimated (fewer than 3 levels for a squared
#' term, too few runs) are dropped with a message.
#' @param transform \code{"none"} (default) or \code{"log"}: model the logarithm of strictly positive parameters (guarantees positive
#' predictions; recommended for rate constants and diffusivities).
#' @param x Abscissa values for predicted curves. Defaults to 200 points from 0 to the largest fitted-curve abscissa of \code{fits}.
#' @param const Constants for predicting curves of the physical models (defaults to those of the first fit). For
#' \code{"shrinking_core"}, \code{pres}/\code{temp} are set to the new conditions so that the CO2 density is recomputed with
#' \code{\link{co2dens}}; other condition-dependent constants (e.g. the solubility \code{ys}) are not adapted.
#'
#' @return A \code{list} with \strong{$model}, \strong{$formula}, \strong{$surfaces} (\code{lm} objects per parameter; \code{NULL} for
#' constant parameters), \strong{$fit_stats} (\code{data.frame}: \code{r2}, \code{adj_r2}, leave-one-out \code{q2} and residual
#' \code{rmse} per parameter), \strong{$coefficients}, \strong{$runs} (the run table), \strong{$predicted_pars}, \strong{$curves}
#' (\code{data.frame} of predicted curves with \code{pres}, \code{temp}, \code{x}, \code{y}), \strong{$extrapolation}
#' (\code{in_range}, \code{in_hull} per new point), \strong{$plot} and \strong{$call}. A warning is issued for new conditions
#' outside the range or the convex hull of the runs, or when a surface is saturated (no residual degrees of freedom).
#' @export
#'
#' @references
#' Mouahid, A., Claeys-Bruno, M., Bombarda, I., Amat, S., Myotte, E., Nisteron, J.-P., Crampon, C., Badens, E. (2024),
#' 'Predictive kinetics of supercritical CO2 extraction over pressure and temperature', \emph{Processes} \strong{12} (9), article 1865.
#'
#' @examples
#' #Synthetic DoE: Zekovic parameters as known functions of P and T
#' runs <- expand.grid(pres = c(150, 250, 350), temp = c(40, 50, 60))
#' pars <- data.frame(e_lim = 2 + 0.01 * runs$pres - 0.02 * runs$temp,
#'                    k = 0.01 + 5e-5 * runs$pres + 1e-4 * runs$temp)
#' pt <- kin_pt_model(pars = cbind(runs, pars), model = "zekovic",
#'                    new_pres = 300, new_temp = 45, x = seq(0, 300, 10))
#' pt$fit_stats
#' head(pt$curves)
#'
#' @seealso \code{\link{kin_fit}}, \code{\link{kin_global_fit}}
kin_pt_model <- function(fits = NULL, pres = NULL, temp = NULL, pars = NULL, model = NULL,
                         new_pres = NULL, new_temp = NULL, surface = c("quadratic", "interaction", "linear"),
                         transform = c("none", "log"), x = NULL, const = NULL) {
  surface <- match.arg(surface)
  transform <- match.arg(transform)
  if (!is.null(fits)) {
    if (inherits(fits, "kin_fit")) stop("'fits' must be a list of 'kin_fit' objects!")
    if (!all(vapply(fits, inherits, TRUE, what = "kin_fit"))) stop("All elements of 'fits' must be 'kin_fit' objects!")
    mods <- unique(vapply(fits, `[[`, "", "model"))
    if (length(mods) != 1) stop("All fits must use the same model!")
    model <- mods
    ptab <- as.data.frame(do.call(rbind, lapply(fits, `[[`, "pars")))
    if (is.null(pres)) pres <- vapply(fits, function(f) .kin_or(f$const_input$pres, NA_real_), 1)
    if (is.null(temp)) temp <- vapply(fits, function(f) .kin_or(f$const_input$temp, NA_real_), 1)
    if (is.null(const)) const <- fits[[1]]$const_input
    if (is.null(x)) x <- seq(0, max(vapply(fits, function(f) max(f$curve$x), 1)), length.out = 200)
  } else {
    if (is.null(pars) || is.null(model)) stop("Provide either 'fits' or both 'pars' and 'model'!")
    ptab <- as.data.frame(pars)
    if (is.null(pres)) pres <- ptab[["pres"]]
    if (is.null(temp)) temp <- ptab[["temp"]]
    if (is.null(const)) const <- list()
  }
  def <- .kin_def(model)
  if (!all(def$pars %in% colnames(ptab))) stop("Parameter table must contain columns: ", paste(def$pars, collapse = ", "))
  if (is.null(pres) || is.null(temp) || any(!is.finite(c(pres, temp))) || length(pres) != nrow(ptab) || length(temp) != nrow(ptab))
    stop("Run pressures and temperatures ('pres', 'temp') are required, one per run!")
  runs <- data.frame(pres = pres, temp = temp, ptab[, def$pars, drop = FALSE])
  nr <- nrow(runs)
  nP <- length(unique(pres)); nT <- length(unique(temp))
  terms <- c(if (nP > 1) "pres", if (nT > 1) "temp")
  if (!length(terms)) stop("At least two distinct pressures or temperatures are needed!")
  if (surface == "quadratic") terms <- c(terms, if (nP >= 3) "I(pres^2)", if (nT >= 3) "I(temp^2)")
  if (surface %in% c("quadratic", "interaction") && nP > 1 && nT > 1) terms <- c(terms, "pres:temp")
  #Drop terms if not enough runs (keep main effects first)
  drop_order <- c("pres:temp", "I(temp^2)", "I(pres^2)")
  while (length(terms) + 1 > nr && any(drop_order %in% terms)) {
    d <- drop_order[drop_order %in% terms][1]
    message("Dropping term '", d, "': not enough runs.")
    terms <- setdiff(terms, d)
  }
  if (length(terms) + 1 > nr) stop("Not enough runs to fit even a linear surface!")
  saturated <- length(terms) + 1 == nr
  if (saturated) warning("Response surfaces are saturated (as many coefficients as runs): R2 is trivially 1 and predictions are not validated.")
  fml_rhs <- paste(terms, collapse = " + ")
  surfaces <- list(); stats_rows <- list(); coefs <- list(); tr <- list()
  for (p in def$pars) {
    v <- runs[[p]]
    if (stats::sd(v) <= 1e-12 * max(1, abs(mean(v)))) {
      surfaces[p] <- list(NULL); tr[[p]] <- "const"
      stats_rows[[p]] <- data.frame(parameter = p, transform = "const", r2 = NA, adj_r2 = NA, q2 = NA, rmse = 0)
      next
    }
    uselog <- transform == "log" && all(v > 0)
    tr[[p]] <- if (uselog) "log" else "none"
    d <- runs; d$.v <- if (uselog) log(v) else v
    fm <- stats::lm(stats::as.formula(paste(".v ~", fml_rhs)), data = d)
    surfaces[[p]] <- fm
    sm <- suppressWarnings(summary(fm))
    h <- stats::hatvalues(fm)
    press <- if (all(h < 1 - 1e-10)) sum((stats::residuals(fm) / (1 - h))^2) else NA
    sst <- sum((d$.v - mean(d$.v))^2)
    stats_rows[[p]] <- data.frame(parameter = p, transform = tr[[p]], r2 = sm$r.squared,
                                  adj_r2 = if (saturated) NA else sm$adj.r.squared,
                                  q2 = if (is.na(press)) NA else 1 - press / sst,
                                  rmse = sqrt(sum(stats::residuals(fm)^2) / max(nr - length(terms) - 1, 1)))
    coefs[[p]] <- stats::coef(fm)
  }
  fstats <- do.call(rbind, stats_rows); rownames(fstats) <- NULL
  out <- list(model = model, formula = paste("parameter ~", fml_rhs), surfaces = surfaces, fit_stats = fstats,
              coefficients = coefs, runs = runs, predicted_pars = NULL, curves = NULL, extrapolation = NULL,
              plot = NULL, call = match.call())
  if (is.null(new_pres) && is.null(new_temp)) return(out)
  if (is.null(new_pres)) new_pres <- rep(stats::median(pres), length(new_temp))
  if (is.null(new_temp)) new_temp <- rep(stats::median(temp), length(new_pres))
  if (length(new_pres) != length(new_temp)) stop("'new_pres' and 'new_temp' must have the same length!")
  nd <- data.frame(pres = new_pres, temp = new_temp)
  pp <- sapply(def$pars, function(p) {
    if (tr[[p]] == "const") return(rep(runs[[p]][1], nrow(nd)))
    v <- stats::predict(surfaces[[p]], newdata = nd)
    if (tr[[p]] == "log") exp(v) else v
  })
  pp <- matrix(pp, nrow = nrow(nd), dimnames = list(NULL, def$pars))
  bad <- def$pars[def$trans[def$pars] == "log" & apply(pp, 2, function(v) any(v <= 0))]
  if (length(bad)) warning("Predicted non-positive values for parameter(s) ", paste(bad, collapse = ", "),
                           "; consider transform = 'log'.")
  #Extrapolation checks
  in_range <- new_pres >= min(pres) & new_pres <= max(pres) & new_temp >= min(temp) & new_temp <= max(temp)
  in_hull <- vapply(seq_len(nrow(nd)), function(i) .kin_in_hull(new_pres[i], new_temp[i], pres, temp), NA)
  extra <- data.frame(pres = new_pres, temp = new_temp, in_range = in_range, in_hull = in_hull)
  outside <- !in_range | (!is.na(in_hull) & !in_hull)
  if (any(outside)) warning("Prediction at (P, T) = ",
                            paste0("(", new_pres[outside], ", ", new_temp[outside], ")", collapse = ", "),
                            " extrapolates outside the ", ifelse(any(!in_range[outside]), "range", "convex hull"),
                            " of the runs; treat with caution.")
  if (is.null(x)) stop("Abscissa values 'x' are required to predict curves when 'pars' is used!")
  curves <- do.call(rbind, lapply(seq_len(nrow(nd)), function(i) {
    ci <- const
    if (model == "shrinking_core") {
      if (!is.null(ci$rho)) warning("Explicit 'rho' in 'const' is not adapted to the new conditions.")
      else { ci$pres <- new_pres[i]; ci$temp <- new_temp[i] }
    }
    cc <- def$prep(ci)
    if (model == "shrinking_core" && is.null(cc$tmax)) cc$tmax <- max(x)
    data.frame(pres = new_pres[i], temp = new_temp[i],
               condition = paste0(new_pres[i], " bar, ", new_temp[i], " C"),
               x = x, y = def$fun(x, pp[i, ], cc))
  }))
  out$predicted_pars <- cbind(nd, as.data.frame(pp))
  out$curves <- curves
  out$extrapolation <- extra
  out$plot <- ggplot2::ggplot(curves, ggplot2::aes(x = .data[["x"]], y = .data[["y"]], colour = .data[["condition"]])) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::labs(title = paste0("Predicted extraction curves: ", def$label), x = "x", y = "Yield", colour = "Condition") +
    ggplot2::theme_bw()
  out
}

# Point-in-convex-hull test on range-normalised coordinates (NA when the hull is degenerate)
.kin_in_hull <- function(px, py, hx, hy, tol = 1e-9) {
  sx <- diff(range(hx)); sy <- diff(range(hy))
  if (sx == 0 || sy == 0) return(NA)
  X <- (hx - min(hx)) / sx; Y <- (hy - min(hy)) / sy
  qx <- (px - min(hx)) / sx; qy <- (py - min(hy)) / sy
  h <- grDevices::chull(X, Y)
  if (length(h) < 3) return(NA)
  vx <- X[h]; vy <- Y[h]; m <- length(h)
  cr <- vapply(seq_len(m), function(i) {
    j <- i %% m + 1
    (vx[j] - vx[i]) * (qy - vy[i]) - (vy[j] - vy[i]) * (qx - vx[i])
  }, 1)
  all(cr >= -tol) || all(cr <= tol)
}
