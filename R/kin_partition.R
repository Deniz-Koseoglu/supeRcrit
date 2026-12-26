#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Partition-regime models of overall extraction curves, registered in the
# kinetics library (R/kin_models.R: .kin_defs()):
#  - broken/intact-cell partition model after Sovova (2005): local solid-fluid
#    equilibrium of the broken-cell solute (linear partition coefficient K,
#    optional solubility limit ys; continuous limit x_t = ys/K of the
#    discontinuous isotherm, i.e. extraction-curve Types A and D only) and
#    first-order intact-cell release from t = 0 (a simplification of Sovova's
#    js = ks*as*rho_s*(x2 - x1)), for plug flow ("sovova_plug") and ideal mixing
#    ("sovova_mix") of the solvent; fluid-film resistance neglected (Theta_e = 0);
#  - Kubatova et al. (2002) thermodynamic partition (K_D) elution model
#    ("kubatova"), stepwise (published, default) and continuous forms.
# The equations, parameter bases and validity limits are documented in ?kin_fit
# (Details).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Specific solvent flow q' (kg solvent per kg feed per unit of the abscissa).
# With a solvent-amount abscissa (x_type = "q") the abscissa IS q, so q' = 1.
.kin_qprime <- function(const, model) {
  xt <- .kin_or(const$x_type, "time")
  if (!xt %in% c("time", "q")) stop("'x_type' in 'const' must be 'time' or 'q'!")
  if (identical(xt, "q")) return(list(qp = 1, x_type = "q"))
  qp <- const$qprime
  if (is.null(qp)) {
    if (is.null(const$flow) || is.null(const$mass_in))
      stop("Model '", model, "' with a time abscissa needs the specific solvent flow 'qprime' (kg solvent per kg feed ",
           "per time unit) or the solvent mass flow 'flow' (g/min) and the loaded mass 'mass_in' (g) in 'const' ",
           "(or use a solvent-to-feed abscissa, x_type = 'q')!")
    qp <- const$flow / const$mass_in * .kin_tfac(const$time_unit) / 60
  }
  qp <- as.numeric(qp)[1]
  if (!is.finite(qp) || qp <= 0) stop("The specific solvent flow of model '", model, "' must be positive!")
  list(qp = qp, x_type = "time")
}

# Constants of the Sovova partition models
.kin_prep_sov <- function(const, model) {
  q <- .kin_qprime(const, model)
  gam <- as.numeric(.kin_or(const$gamma, 0))[1]
  if (!is.finite(gam) || gam < 0) stop("'gamma' (solvent in the bed per unit feed mass) must be zero or positive!")
  ys <- as.numeric(.kin_or(const$y_sat, Inf))[1]
  if (is.na(ys) || ys <= 0) stop("The solubility limit 'y_sat' must be positive (omit it for no solubility limit)!")
  list(qp = q$qp, x_type = q$x_type, gamma = gam, ys = ys,
       time_unit = .kin_or(const$time_unit, "min"))
}

# Constants of the Kubatova K_D model. The published (stepwise) form is the default; kin_fit() and
# kin_global_fit() supply the data abscissae as fraction boundaries when 'fractions' is not given
# (const_hook). Evaluated without data and without 'fractions' (e.g. kin_pt_model() from a parameter
# table), the default falls back to the continuous form with a warning.
.kin_prep_kd <- function(const) {
  q <- .kin_qprime(const, "kubatova")
  form <- const$kd_form
  fr <- const$fractions
  if (is.null(form)) {
    form <- "stepwise"
    if (is.null(fr)) {
      warning("No fraction boundaries ('fractions') for the stepwise K_D model (default): the continuous form ",
              "e = S0*(1 - exp(-q/K_D)) is used. Give 'fractions' or kd_form = 'continuous' to silence this warning.",
              call. = FALSE)
      form <- "continuous"
    }
  }
  if (length(form) != 1 || !form %in% c("continuous", "stepwise")) stop("'kd_form' must be 'continuous' or 'stepwise'!")
  qb <- NULL
  if (form == "stepwise") {
    if (is.null(fr)) stop("The stepwise K_D model needs the abscissa values at which the fractions were collected ('fractions')!")
    fr <- sort(unique(as.numeric(fr[is.finite(fr) & fr > 0])))
    if (!length(fr)) stop("'fractions' must contain positive abscissa values!")
    qb <- fr * q$qp
  }
  c0 <- suppressWarnings(as.numeric(.kin_or(const$c0, NA_real_))[1])
  if (!is.finite(c0) || c0 <= 0) c0 <- NA_real_
  list(qp = q$qp, x_type = q$x_type, form = form, qb = qb, c0 = c0, time_unit = .kin_or(const$time_unit, "min"))
}

# Derived quantities of the Kubatova K_D model. dq_mean: mean fraction size in q units (the fraction
# boundaries of the stepwise form, or the spacing of the data abscissae for the continuous form).
# For equal fractions dq the two forms coincide at the fraction boundaries when
# K_D,cont = dq/ln(1 + dq/K_D,step) (about K_D,step + dq/2), which converts between them.
.kin_kd_derived <- function(p, cc, x) {
  KD <- p[["K_D"]]
  b <- if (identical(cc$form, "stepwise") && length(cc$qb)) c(0, cc$qb)
       else sort(unique(c(0, as.numeric(x[is.finite(x) & x > 0]) * cc$qp)))
  dq <- if (length(b) >= 2) mean(diff(b)) else NA_real_
  out <- c(e_inf = p[["S0"]], q_half = log(2) * KD, x_half = log(2) * KD / cc$qp, K_equiv = 1 / KD, dq_mean = dq)
  if (identical(cc$form, "stepwise")) {
    out <- c(out, K_D_continuous = if (is.finite(dq)) dq / log1p(dq / KD) else NA_real_)
  } else {
    out <- c(out, K_D_stepwise = if (is.finite(dq)) dq / expm1(dq / KD) else NA_real_)
  }
  c0 <- .kin_or(cc$c0, NA_real_)
  if (is.finite(c0)) {
    r <- p[["S0"]] / c0
    out <- c(out, S0_C0 = r)
    if (r < 0.9)
      warning(sprintf(paste0("The fitted S0 is %.0f%% of the measured content c0: the K_D obtained with S0 free is not the ",
                             "Kubatova et al. (2002) K_D (the slow fraction is probably kinetically controlled). Fix S0 = c0 ",
                             "(fixed = c(S0 = c0)) or use a two-site or Sovova model."), 100 * r), call. = FALSE)
  }
  out
}

# Fraction extracted by the K_D model at solvent-to-feed ratios q (mass basis, q = rho*V/m).
# Continuous: F = 1 - exp(-q/K_D). Stepwise (Kubatova et al. 2002): each collected fraction
# (V_a -> V_b) equilibrates once with the matrix,
#   S_b/S_0 = S_a/S_0 + (1 - S_a/S_0) / (1 + K_D*m/(rho*(V_b - V_a))),
# i.e. the remaining fraction is multiplied by K_D/(K_D + dq) per fraction; between two
# boundaries the same expression is used with V_b = the requested abscissa. Beyond the last
# boundary the collection is continued with fractions of the size of the last one (closed form:
# n complete further fractions, then a partial one), not one single ever-growing fraction.
.kin_kd_frac <- function(q, KD, form = "continuous", qb = NULL) {
  q <- pmax(as.numeric(q), 0)
  if (form == "continuous" || is.null(qb)) return(-expm1(-q / KD))
  b <- c(0, qb)
  nb <- length(b)
  lstep <- log(KD / (KD + diff(b)))                   # log factor of the remaining fraction per fraction
  lrem <- c(0, cumsum(lstep))                         # log remaining fraction at each boundary
  j <- findInterval(q, b)                             # last boundary <= q
  lr <- lrem[j]
  dq <- q - b[j]
  far <- !is.na(j) & j == nb & dq > 0                 # beyond the last boundary
  if (any(far)) {
    dl <- b[nb] - b[nb - 1]
    n <- floor(dq[far] / dl)
    lr[far] <- lr[far] + n * lstep[nb - 1]
    dq[far] <- dq[far] - n * dl
  }
  1 - exp(lr) * KD / (KD + dq)
}

# Partition model after Sovova (2005), plug flow, local solid-fluid equilibrium (fluid-phase
# resistance neglected, Theta_e = 0: valid for Theta_e < 0.02-0.2, Sovova 2005 p.43-44).
# t: abscissa (time with specific flow qp, or q with qp = 1).
# Broken-cell pool P = x_b + gamma*y (per unit feed); y = min(ys, beta*P), beta = K/(1+gamma*K)
# (continuous limit x_t = ys/K of the discontinuous isotherm of Sovova 2005 Eq. 6).
# Intact cells release (1-G)*x_u first-order with rate k into the pool from t = 0 (Sovova 2005
# second-period approximation, Eq. 45, applied to the whole run).
.kin_sov_plug <- function(t, xu, G, K, k, qp, gam, ys) {
  t <- pmax(as.numeric(t), 0)
  Xk0 <- (1 - G) * xu; P0 <- G * xu
  beta <- K / (1 + gam * K)
  cfr <- qp * beta                       # 1/cfr = transit time of the partition front
  tf <- 1 / cfr
  Pt <- if (is.finite(ys)) ys / beta else Inf
  # onset of saturation of the not-yet-swept bed (pool grows by intact-cell release)
  ts <- if (P0 >= Pt) 0 else if (Xk0 > 0 && (Pt - P0) < Xk0) -log1p(-(Pt - P0) / Xk0) / k else Inf
  eout <- function(tt) { # yield while the outlet still sees the initial (unswept) zone
    tp <- pmin(tt, ts)
    v <- qp * beta * (P0 * tp + Xk0 * (tp + expm1(-k * tp) / k))
    if (is.finite(ts)) v <- v + qp * ys * pmax(tt - ts, 0)
    v
  }
  tail_e <- function(tt) xu - Xk0 * (cfr / k) * (exp(-k * (tt - tf)) - exp(-k * tt))
  tc <- tf
  if (ts < tf) {
    # the swept zone is followed by a saturated zone (slower shock): the front leaves when the
    # mass balance closes, g(tc) = 0; g is concave, g(tf) > 0 and g(ts + x_u/(qp*ys)) <= 0
    g <- function(tt) tail_e(tt) - eout(tt)
    hi <- ts + xu / (qp * ys)
    if (hi <= tf) hi <- tf * (1 + 1e-9) + 1e-12
    gt <- g(tf)
    if (is.finite(gt) && gt > 0) {
      tc <- stats::uniroot(g, c(tf, hi), tol = 1e-12 * max(1, hi), extendInt = "downX")$root
    }
  }
  ifelse(t <= tc, eout(t), tail_e(t))
}

# Sovova partition model, ideal mixing (lumped parameter), local equilibrium.
# Saturated phase (P >= Pt): dP/dt = s(t) - qp*ys; partition phase: dP/dt = s(t) - a*P, a = qp*beta;
# s(t) = (1-G)*x_u*k*exp(-k*t). Yield e = x_u - P - (1-G)*x_u*exp(-k*t).
.kin_sov_mix <- function(t, xu, G, K, k, qp, gam, ys) {
  t <- pmax(as.numeric(t), 0)
  Xk0 <- (1 - G) * xu; P0 <- G * xu
  beta <- K / (1 + gam * K)
  a <- qp * beta
  Pt <- if (is.finite(ys)) ys / beta else Inf
  Ppart <- function(tt, ta, Pa) {
    tau <- tt - ta
    d <- a - k
    src <- if (Xk0 == 0) 0
           else if (abs(d) <= 1e-9 * max(a, k)) Xk0 * k * tau * exp(-k * tt)
           else if (d > 0) Xk0 * k * exp(-k * tt) * (-expm1(-d * tau)) / d
           else Xk0 * k * exp(-k * ta - a * tau) * expm1(d * tau) / d
    Pa * exp(-a * tau) + src
  }
  Psat <- function(tt, ta, Pa) Pa + Xk0 * (exp(-k * ta) - exp(-k * tt)) - qp * ys * (tt - ta)
  # End of a saturated phase entered at (ta, Pa >= Pt)
  sat_end <- function(ta, Pa) {
    tm <- if (Xk0 > 0 && Xk0 * k > qp * ys) max(ta, log(Xk0 * k / (qp * ys)) / k) else ta
    f <- function(tt) Psat(tt, ta, Pa) - Pt
    if (f(tm) <= 0) return(tm)
    hi <- ta + (Pa + Xk0 * exp(-k * ta) - Pt) / (qp * ys)
    hi <- max(hi, tm * (1 + 1e-9) + 1e-12)
    stats::uniroot(f, c(tm, hi), tol = 1e-12 * max(1, hi), extendInt = "downX")$root
  }
  # Phases: data.frame of start time, type and pool at the start
  ph <- list()
  if (P0 > Pt) {
    t1 <- sat_end(0, P0)
    ph <- list(c(0, 1, P0), c(t1, 0, Pt))
  } else {
    ph <- list(c(0, 0, P0))
    if (is.finite(Pt) && Xk0 > 0 && Xk0 * k > a * P0) {
      # the pool first grows (intact-cell release faster than elution): may it reach saturation?
      dP <- function(tt) Xk0 * k * exp(-k * tt) - a * Ppart(tt, 0, P0)
      hi <- 1 / min(a, k); it <- 0
      while (dP(hi) > 0 && it < 80) { hi <- hi * 2; it <- it + 1 }
      tstar <- stats::uniroot(dP, c(0, hi), tol = 1e-12 * max(1, hi))$root
      if (Ppart(tstar, 0, P0) > Pt) {
        tup <- stats::uniroot(function(tt) Ppart(tt, 0, P0) - Pt, c(0, tstar), tol = 1e-12 * max(1, tstar))$root
        tdn <- sat_end(tup, Pt)
        ph <- list(c(0, 0, P0), c(tup, 1, Pt), c(tdn, 0, Pt))
      }
    }
  }
  starts <- vapply(ph, `[`, 1, 1)
  P <- numeric(length(t))
  idx <- findInterval(t, starts, rightmost.closed = FALSE)
  idx[idx < 1] <- 1
  for (j in unique(idx)) {
    w <- idx == j
    s <- ph[[j]]
    P[w] <- if (s[2] == 1) Psat(t[w], s[1], s[3]) else Ppart(t[w], s[1], s[3])
  }
  xu - P - Xk0 * exp(-k * t)
}

# Wrapper used by the registry: parameters x_u, G, K, k_i
.kin_sov_fun <- function(x, p, cc, flow) {
  f <- if (flow == "plug") .kin_sov_plug else .kin_sov_mix
  f(x, p[["x_u"]], min(max(p[["G"]], 0), 1), p[["K"]], p[["k_i"]], cc$qp, cc$gamma, cc$ys)
}

# Starting grid and bounds of the Sovova partition models
.kin_sov_init <- function(x, y, cc) {
  xm <- max(x); qm <- xm * cc$qp; ym <- max(y)
  list(grid = list(x_u = ym * c(1.05, 1.5, 3), G = c(0.3, 0.6, 0.9), K = c(0.5, 2, 8, 30) / qm,
                   k_i = c(0.2, 1, 5) / xm),
       lower = c(x_u = 1e-3 * ym, G = 0, K = 1e-3 / qm, k_i = 1e-4 / xm),
       upper = c(x_u = 1e2 * ym, G = 1, K = 1e4 / qm, k_i = 1e3 / xm))
}

# Derived quantities of the Sovova partition models (x units = abscissa units). x_t is the
# continuous-limit transition content ys/K of broken-cell solute per unit feed (= r*xt of Sovova 2005);
# K_2005 = G*K approximates K on the Sovova (2005) basis (exactly G*(1 - c_u)*K, c_u = solute mass
# fraction of the feed; see ?kin_fit).
.kin_sov_derived <- function(p, cc, x, flow) {
  K <- p[["K"]]; gam <- cc$gamma
  beta <- K / (1 + gam * K)
  y0 <- min(cc$ys, beta * p[["G"]] * p[["x_u"]])
  c(e_inf = p[["x_u"]], t_i = 1 / p[["k_i"]], y0 = y0, slope0 = y0 * cc$qp,
    q_front = 1 / beta, x_front = 1 / (beta * cc$qp),
    x_t = if (is.finite(cc$ys)) cc$ys / K else NA_real_,
    K_D_equiv = 1 / K, K_2005 = p[["G"]] * K)
}

# Model definitions appended to .kin_defs()
.kin_partition_defs <- function() {
  xhook <- function(const, x_type, x) { const$x_type <- x_type; const }
  list(
    sovova_plug = list(
      name = "sovova_plug", label = "Broken/intact-cell partition model after Sovova (2005), first-order intact-cell release, plug flow",
      pars = c("x_u", "G", "K", "k_i"), trans = c(x_u = "log", G = "id", K = "log", k_i = "log"), needs_time = FALSE,
      equation = "broken cells: y = min(ys, K*x_b) eluted in plug flow; intact cells: first-order release k_i (see ?kin_fit)",
      prep = function(const) .kin_prep_sov(const, "sovova_plug"),
      const_hook = xhook,
      fun = function(x, p, cc) .kin_sov_fun(x, p, cc, "plug"),
      init = .kin_sov_init,
      derived = function(p, cc, x) .kin_sov_derived(p, cc, x, "plug")
    ),
    sovova_mix = list(
      name = "sovova_mix", label = "Broken/intact-cell partition model after Sovova (2005), first-order intact-cell release, ideal mixing",
      pars = c("x_u", "G", "K", "k_i"), trans = c(x_u = "log", G = "id", K = "log", k_i = "log"), needs_time = FALSE,
      equation = "broken cells: y = min(ys, K*x_b) eluted from an ideal mixer; intact cells: first-order release k_i (see ?kin_fit)",
      prep = function(const) .kin_prep_sov(const, "sovova_mix"),
      const_hook = xhook,
      fun = function(x, p, cc) .kin_sov_fun(x, p, cc, "mix"),
      init = .kin_sov_init,
      derived = function(p, cc, x) .kin_sov_derived(p, cc, x, "mix")
    ),
    kubatova = list(
      name = "kubatova", label = "Thermodynamic partition K_D (Kubatova et al. 2002)",
      pars = c("K_D", "S0"), trans = c(K_D = "log", S0 = "log"), needs_time = FALSE,
      equation = "stepwise (default): S_b/S0 = S_a/S0 + (1 - S_a/S0)/(1 + K_D/(q_b - q_a)), q = S/F, fractions at the data points; continuous: e = S0*(1 - exp(-q/K_D))",
      prep = .kin_prep_kd,
      # The published stepwise form is the default: unless 'fractions' are given, the data abscissae are the
      # fraction boundaries. They are stored in the constants of the fit, so predictions on any grid use them.
      const_hook = function(const, x_type, x) {
        const$x_type <- x_type
        if (is.null(const$kd_form)) const$kd_form <- "stepwise"
        if (identical(const$kd_form, "stepwise") && is.null(const$fractions)) const$fractions <- x[x > 0]
        const
      },
      fun = function(x, p, cc) p[["S0"]] * .kin_kd_frac(as.numeric(x) * cc$qp, p[["K_D"]], cc$form, cc$qb),
      init = function(x, y, cc) {
        qm <- max(x) * cc$qp; ym <- max(y)
        list(grid = list(K_D = qm * c(0.05, 0.2, 0.7, 2.5), S0 = ym * c(1.05, 1.5, 3)),
             lower = c(K_D = 1e-4 * qm, S0 = 1e-3 * ym), upper = c(K_D = 1e3 * qm, S0 = 1e3 * ym))
      },
      derived = .kin_kd_derived
    )
  )
}
