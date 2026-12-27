#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Global sensitivity analysis of the cost model: Morris elementary-effects
# screening and variance-based Sobol indices (Saltelli 2010 first-order and
# Jansen 1999 total-effect estimators, bootstrap confidence intervals).
# Native base-R implementation; the model is evaluated through the same
# machinery as com_sensitivity() / com_montecarlo() (R/com_finance.R).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# ---- internal: quantile functions of the input distributions -----------------
# `spec` uses the com_montecarlo() conventions (dist = "uniform" / "triangular" / "normal",
# optional relative = TRUE for multipliers of `base`, nonneg = FALSE to allow negative normal
# values). Returns function(u) mapping probabilities u in [0, 1] to input values. Attribute
# "bounded" is FALSE for the normal distribution (no finite upper quantile).
.gsa_qfun <- function(spec, base = 1) {
  d <- spec$dist
  if (is.null(d)) stop("Each distribution needs a 'dist' element ('normal', 'uniform' or 'triangular').")
  sc <- if (isTRUE(spec$relative)) base else 1
  if (!isTRUE(is.finite(sc))) stop("The base value of a relative distribution is not available.")
  f <- switch(d,
    uniform = {
      a <- spec$min; b <- spec$max
      if (is.null(a) || is.null(b) || !is.finite(a) || !is.finite(b) || b < a) stop("uniform needs finite 'min' <= 'max'.")
      function(u) (a + u * (b - a)) * sc
    },
    triangular = {
      a <- spec$min; b <- spec$max; cc <- spec$mode
      if (is.null(a) || is.null(b) || is.null(cc) || !(a <= cc && cc <= b && a < b)) stop("triangular needs min <= mode <= max (min < max).")
      fc <- (cc - a) / (b - a)
      function(u) ifelse(u < fc, a + sqrt(u * (b - a) * (cc - a)), b - sqrt((1 - u) * (b - a) * (b - cc))) * sc
    },
    normal = {
      m <- spec$mean; s <- spec$sd
      if (is.null(m) || is.null(s) || !is.finite(s) || s <= 0) stop("normal needs 'mean' and 'sd' > 0.")
      p0 <- if (!isFALSE(spec$nonneg)) stats::pnorm(0, m, s) else 0      # truncated at zero, as com_montecarlo()
      function(u) stats::qnorm(p0 + u * (1 - p0), m, s) * sc
    },
    stop(sprintf("Unknown distribution '%s'.", d)))
  attr(f, "bounded") <- d != "normal"
  f
}

# Percentile bootstrap interval of the rows of a (statistic x replicate) matrix
.gsa_ci <- function(bs, conf) {
  a <- (1 - conf) / 2
  if (is.null(bs)) return(list(low = NA_real_, high = NA_real_))
  q <- apply(bs, 1, function(v) if (all(!is.finite(v))) c(NA_real_, NA_real_) else
    stats::quantile(v, c(a, 1 - a), na.rm = TRUE, names = FALSE))
  list(low = q[1, ], high = q[2, ])
}

# ---- internal: Sobol / Saltelli design and estimators ------------------------
# fun: function(data.frame of input values, columns named as `qf`) returning a data.frame (or matrix)
# with one numeric column per model output. qf: named list of quantile functions (.gsa_qfun).
# Design (Saltelli 2010): two independent N x k matrices A and B of uniforms and the k matrices A_B^(i)
# (A with column i taken from B): N (k + 2) model runs. Estimators per output:
#   V   = var(f(A), f(B))
#   S1i = mean(f(B) (f(A_B^i) - f(A))) / V              (Saltelli et al. 2010, Table 2 (b); f(B) centred)
#   STi = mean((f(A) - f(A_B^i))^2) / (2 V)             (Jansen 1999; Saltelli et al. 2010, Table 2 (f))
# A and B are pseudo-random (iid rows, as the bootstrap over rows requires), not a quasi-random Sobol' sequence.
.gsa_sobol <- function(fun, qf, n, boot = 500, conf = 0.95) {
  k <- length(qf); nm <- names(qf)
  if (is.null(nm) || any(nm == "")) stop("The input list must be named.")
  A <- matrix(stats::runif(n * k), n, k)
  B <- matrix(stats::runif(n * k), n, k)
  U <- do.call(rbind, c(list(A, B), lapply(seq_len(k), function(i) { m <- A; m[, i] <- B[, i]; m })))
  X <- as.data.frame(lapply(seq_len(k), function(i) qf[[i]](U[, i])))
  names(X) <- nm
  Y <- as.data.frame(fun(X))
  if (nrow(Y) != nrow(X)) stop("The model returned ", nrow(Y), " rows for ", nrow(X), " input rows.")
  idx <- lapply(names(Y), function(o) {
    y <- as.numeric(Y[[o]])
    yA <- y[seq_len(n)]; yB <- y[n + seq_len(n)]
    YAB <- matrix(y[2 * n + seq_len(n * k)], n, k)
    est <- function(j) {
      a <- yA[j]; b <- yB[j]; ab <- YAB[j, , drop = FALSE]
      V <- stats::var(c(a, b))
      if (!isTRUE(is.finite(V)) || V <= 0) return(rep(NA_real_, 2 * k))
      # f(B) centred on the sample mean: exactly invariant to a shift of the output and a much lower variance
      # when the output mean is large compared with its spread (e.g. the specific cost), at the price of a small
      # O(1/N) bias: E[numerator] = V_i + (V_Ti - V_i)/(2N), i.e. at most 1/(2N) in index units (the
      # uncentred numerator is unbiased)
      bc <- b - mean(c(a, b))
      c(colMeans(bc * (ab - a)) / V, colMeans((a - ab)^2) / (2 * V))
    }
    pt <- est(seq_len(n))
    bs <- if (boot > 0) matrix(vapply(seq_len(boot), function(b) est(sample.int(n, n, replace = TRUE)), numeric(2 * k)), ncol = boot) else NULL
    ci <- .gsa_ci(bs, conf)
    data.frame(output = o, variable = nm,
               S1 = pt[seq_len(k)], S1_low = rep_len(ci$low[seq_len(k)], k), S1_high = rep_len(ci$high[seq_len(k)], k),
               ST = pt[k + seq_len(k)], ST_low = rep_len(ci$low[k + seq_len(k)], k), ST_high = rep_len(ci$high[k + seq_len(k)], k),
               mean = mean(c(yA, yB)), variance = stats::var(c(yA, yB)), stringsAsFactors = FALSE)
  })
  ind <- do.call(rbind, idx); rownames(ind) <- NULL
  block <- c(rep("A", n), rep("B", n), rep(paste0("AB_", nm), each = n))
  list(indices = ind, design = cbind(data.frame(block = block, stringsAsFactors = FALSE), X, Y), n_eval = nrow(X))
}

# ---- internal: Morris elementary effects --------------------------------------
# r random one-at-a-time trajectories on a p-level grid of the unit hypercube (Morris 1991), step
# Delta = p / (2 (p - 1)) with p even. Each trajectory starts at a random grid point and moves every factor once by
# +Delta or -Delta, in random order: r (k + 1) model runs. The unit coordinates are mapped to input values
# through the quantile functions (the 0.5-99.5% quantiles for unbounded distributions), so an elementary
# effect EE = (f(x + Delta e_i) - f(x)) / Delta is the output change per full input range.
# mu* = mean |EE| (Campolongo et al. 2007), sigma = sd(EE); bootstrap over trajectories gives the CI of mu*.
# Only for even p is Delta = (p/2)/(p - 1) a whole number of grid steps (Campolongo et al. 2007, Sec. 2:
# Delta in {1/(p-1), ..., 1 - 1/(p-1)}): the base levels are then the first p/2 grid points, each paired with the
# level p/2 steps higher, so every level is visited equally often. For odd p the points leave the grid and the
# top of each input range is never sampled. Trajectories are drawn at random (no optimised selection).
.gsa_morris <- function(fun, qf, r, levels = 4, boot = 500, conf = 0.95) {
  k <- length(qf); nm <- names(qf); p <- levels
  if (is.null(nm) || any(nm == "")) stop("The input list must be named.")
  if (!is.numeric(p) || length(p) != 1 || p < 2 || p != round(p) || p %% 2 != 0)
    stop("Morris grid levels p must be even (Delta = p/[2(p-1)] lies on the grid only for even p).")
  delta <- p / (2 * (p - 1))
  grid <- (0:(p - 1)) / (p - 1)
  base_lv <- grid[grid <= 1 - delta + 1e-12]
  U <- matrix(NA_real_, r * (k + 1), k)
  moved <- matrix(NA_integer_, r, k); sgn <- matrix(NA_real_, r, k)
  for (t in seq_len(r)) {
    xs <- base_lv[sample.int(length(base_lv), k, replace = TRUE)]
    d <- sample(c(-1, 1), k, replace = TRUE)
    x <- xs + delta * (d < 0)
    ord <- sample.int(k)
    rows <- (t - 1) * (k + 1) + seq_len(k + 1)
    U[rows[1], ] <- x
    for (j in seq_len(k)) {
      i <- ord[j]
      x[i] <- x[i] + d[i] * delta
      U[rows[j + 1], ] <- x
    }
    moved[t, ] <- ord; sgn[t, ] <- d[ord]
  }
  U <- pmin(pmax(U, 0), 1)                                              # remove rounding noise
  X <- as.data.frame(lapply(seq_len(k), function(i) {
    lo <- if (isTRUE(attr(qf[[i]], "bounded"))) 0 else 0.005
    qf[[i]](lo + U[, i] * (1 - 2 * lo))
  }))
  names(X) <- nm
  Y <- as.data.frame(fun(X))
  if (nrow(Y) != nrow(X)) stop("The model returned ", nrow(Y), " rows for ", nrow(X), " input rows.")
  idx <- lapply(names(Y), function(o) {
    y <- as.numeric(Y[[o]])
    EE <- matrix(NA_real_, r, k)                                          # trajectory x factor
    for (t in seq_len(r)) {
      yt <- y[(t - 1) * (k + 1) + seq_len(k + 1)]
      EE[t, moved[t, ]] <- diff(yt) / (sgn[t, ] * delta)
    }
    mus <- function(rr) colMeans(abs(EE[rr, , drop = FALSE]))
    bs <- if (boot > 0 && r > 1) matrix(vapply(seq_len(boot), function(b) mus(sample.int(r, r, replace = TRUE)), numeric(k)), ncol = boot) else NULL
    ci <- .gsa_ci(bs, conf)
    ms <- colMeans(abs(EE))
    data.frame(output = o, variable = nm, mu = colMeans(EE), mu_star = ms,
               sigma = if (r > 1) apply(EE, 2, stats::sd) else rep(NA_real_, k),
               mu_star_low = rep_len(ci$low, k), mu_star_high = rep_len(ci$high, k),
               mu_star_rel = if (isTRUE(max(ms) > 0)) ms / max(ms) else rep(NA_real_, k),
               stringsAsFactors = FALSE)
  })
  ind <- do.call(rbind, idx); rownames(ind) <- NULL
  des <- data.frame(trajectory = rep(seq_len(r), each = k + 1), step = rep(0:k, r))
  list(indices = ind, design = cbind(des, X, Y), n_eval = nrow(X), delta = delta)
}

# ---- internal: plot of the indices of one output ------------------------------
.gsa_plot <- function(ind, method, metric, labels = NULL) {
  d <- ind[ind$output == metric, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  lab <- if (!is.null(labels)) labels[d$variable] else d$variable
  lab[is.na(lab)] <- d$variable[is.na(lab)]
  ylab <- c(NPV = "NPV (USD)", SC_per_kg = "Specific cost (USD/kg extract)", monthly_profit = "Monthly profit (USD)")
  ylab <- if (metric %in% names(ylab)) ylab[[metric]] else metric
  if (method == "sobol") {
    lv <- lab[order(d$ST, na.last = FALSE)]
    lng <- rbind(data.frame(variable = lab, index = "First-order (S1)", value = d$S1, low = d$S1_low, high = d$S1_high),
                 data.frame(variable = lab, index = "Total effect (ST)", value = d$ST, low = d$ST_low, high = d$ST_high))
    lng$variable <- factor(lng$variable, levels = unique(lv))
    lng$index <- factor(lng$index, levels = c("First-order (S1)", "Total effect (ST)"))
    pd <- position_dodge(width = 0.75)
    ggplot(lng, aes(x = .data[["variable"]], y = .data[["value"]], fill = .data[["index"]])) +
      geom_col(position = pd, width = 0.7) +
      geom_errorbar(aes(ymin = .data[["low"]], ymax = .data[["high"]]), position = pd, width = 0.25, na.rm = TRUE) +
      geom_hline(yintercept = 0, linewidth = 0.3) +
      coord_flip() +
      scale_fill_manual(values = c("#2C7FB8", "#D95F0E")) +
      labs(x = NULL, y = "Sobol index", fill = NULL, title = paste("Sobol sensitivity indices:", metric)) +
      theme_minimal(base_size = 11) + theme(legend.position = "bottom")
  } else {
    d$label <- lab
    ggplot(d, aes(x = .data[["mu_star"]], y = .data[["sigma"]])) +
      geom_point(colour = "#2C7FB8", size = 2.6) +
      ggrepel::geom_text_repel(aes(label = .data[["label"]]), size = 3.2, min.segment.length = 0,
                               segment.colour = "grey60", seed = 1) +
      labs(x = bquote(mu^"*" * ", " * .(ylab)), y = bquote(sigma * ", " * .(ylab)),   # plotmath: any pdf() device
           title = paste("Morris elementary effects:", metric)) +
      scale_x_continuous(expand = expansion(mult = c(0.05, 0.15))) +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.2))) +
      theme_minimal(base_size = 11)
  }
}

#' @title Global sensitivity analysis (Morris, Sobol) of COM, profit and NPV
#'
#' @description Variance-based (Sobol) and elementary-effects (Morris) global sensitivity
#' analysis of the specific cost (COM per kg of extract), monthly profit and NPV of a
#' \code{\link{calcom}} scenario. Unlike the one-at-a-time tornado of \code{\link{com_sensitivity}},
#' all inputs vary together over their whole ranges, so interactions (e.g. yield x sale price) are
#' captured. The inputs, their ranges or distributions and the evaluation of the cost model are those
#' of \code{\link{com_sensitivity}} and \code{\link{com_montecarlo}}.
#'
#' @param x A list of \code{calcom()} arguments or a \code{calcom()} result (see \code{\link{com_sensitivity}}).
#' @param vars Inputs to vary, written as in \code{\link{com_sensitivity}} (\code{"gen.pr_sale"},
#' \code{"yield"}, \code{"crm.pr_mat"}, \code{"cut.pr_kwh"}, \code{"fin.rate"}, ...). Each is varied
#' uniformly between base x (1 - \code{delta}) and base x (1 + \code{delta}) unless \code{ranges} gives
#' its limits. Ignored when \code{dists} is given. Defaults to the usual price and yield drivers present in \code{x}.
#' @param dists Optional named list of input distributions in the format of \code{\link{com_montecarlo}}
#' (\code{"uniform"}: \code{min}, \code{max}; \code{"triangular"}: \code{min}, \code{mode}, \code{max};
#' \code{"normal"}: \code{mean}, \code{sd}, truncated at zero unless \code{nonneg = FALSE}; optional
#' \code{relative = TRUE}). When given, it replaces \code{vars}, \code{delta} and \code{ranges}.
#' @param delta Relative half-width (fraction) of the uniform ranges built from \code{vars}.
#' @param ranges Optional named list of \code{c(low, high)} absolute limits (multipliers for \code{"yield"}).
#' @param method \code{"sobol"} (default: first-order and total-effect indices) or \code{"morris"}
#' (elementary-effects screening: \eqn{\mu}, \eqn{\mu^*}, \eqn{\sigma}).
#' @param n Sobol base sample size \eqn{N}; the analysis needs \eqn{N(k+2)} model evaluations for
#' \eqn{k} inputs. Default 512 with the fast engine and 64 with the full one.
#' @param r Number of Morris trajectories (\eqn{r(k+1)} model evaluations; default 20).
#' @param levels Number of grid levels \eqn{p} of the Morris design: an even whole number >= 2 (default 4;
#' 4-8 is typical). The step \eqn{\Delta = p/[2(p-1)]} lies on the \eqn{p}-level grid only for even \eqn{p}
#' (Campolongo et al. 2007, Sec. 2, p. 1510); an odd value is an error.
#' @param boot Number of bootstrap resamples for the confidence intervals (default 500; 0 to skip).
#' The bootstrap re-uses the model evaluations, so it costs no extra model runs.
#' @param conf Confidence level of the bootstrap percentile intervals (default 0.95).
#' @param seed Optional random seed; the global RNG state is restored on exit (as in \code{\link{com_montecarlo}}).
#' @param time Extraction time for an extraction-curve input (\code{NULL}: base-case time with the highest NPV).
#' @param metric Output shown in \code{$plot}: \code{"NPV"}, \code{"SC_per_kg"} or \code{"monthly_profit"}.
#' The indices of all three outputs are always returned (they come from the same model runs).
#' @param cf_args Named list of \code{\link{com_cashflow}} arguments (life, rate, tax, ...).
#' @param engine \code{"auto"} (default), \code{"fast"} or \code{"full"}: how the cost model is evaluated,
#' exactly as the \code{method} argument of \code{\link{com_montecarlo}} (the vectorised fast path for
#' price, yield, wage, capital, main-power and \code{fin.*} inputs; full \code{calcom} re-runs otherwise).
#' @param progress Optional function called with the completed fraction (0-1) during the model evaluations
#' (e.g. to update a progress bar).
#' @param envir Environment in which to evaluate the call of a \code{calcom()} result.
#'
#' @details
#' Each input \eqn{X_i} is sampled through its quantile function \eqn{X_i = F_i^{-1}(u_i)},
#' \eqn{u_i \sim U(0, 1)}, independently of the others.
#'
#' \strong{Sobol indices.} For an output \eqn{Y}, the first-order index \eqn{S_i = V[E(Y|X_i)]/V(Y)} is
#' the share of the output variance explained by \eqn{X_i} alone, and the total-effect index
#' \eqn{S_{Ti} = E[V(Y|X_{\sim i})]/V(Y)} adds all its interactions; \eqn{S_{Ti} - S_i} measures
#' interactions and \eqn{\sum_i S_i \le 1} (equality for an additive model). With two independent
#' \eqn{N \times k} sample matrices \eqn{A} and \eqn{B} and the matrices \eqn{A_B^{(i)}} (column \eqn{i}
#' from \eqn{B}, the others from \eqn{A}), the estimators are (Saltelli et al. 2010, Table 2):
#' \deqn{S_i = \frac{1}{N V}\sum_{j=1}^{N} f(B)_j \left[f(A_B^{(i)})_j - f(A)_j\right]}
#' \deqn{S_{Ti} = \frac{1}{2 N V}\sum_{j=1}^{N} \left[f(A)_j - f(A_B^{(i)})_j\right]^2}
#' (the total-effect estimator of Jansen 1999), with \eqn{V} the sample variance of \eqn{f(A)} and \eqn{f(B)} together: \eqn{N(k+2)} model
#' evaluations. \eqn{f(B)} is centred on the sample mean of \eqn{f(A)} and \eqn{f(B)} in the first-order
#' estimator. This makes the estimate exactly invariant to a shift of the output and greatly reduces its
#' variance when the output mean is large compared with its spread (as for the specific cost; the standard
#' deviation of \eqn{S_i} fell by 30-50 percent on test functions), at the price of a small bias: the centred
#' numerator has the expectation \eqn{V_i + (V_{Ti} - V_i)/(2N)}, so the estimator is asymptotically unbiased
#' with an \eqn{O(1/N)} bias of at most \eqn{1/(2N)} in index units (the uncentred estimator of Saltelli et al.
#' 2010 is unbiased but not shift-invariant). Confidence intervals are bootstrap percentile intervals over the
#' \eqn{N} rows. \eqn{A} and \eqn{B} are pseudo-random samples (independent rows, as the bootstrap requires);
#' quasi-random Sobol' sequences, recommended by Saltelli et al. (2010) and the default of the \pkg{sensobol}
#' package (Puy et al. 2022), converge faster, so a pseudo-random design needs a larger \eqn{N} for the same
#' precision. With a small \eqn{N} the first-order indices can sum to more than 1 or exceed the total-effect
#' indices within their sampling noise.
#' Indices are \code{NA} for an output that does not vary (e.g. the specific cost when only
#' \code{fin.*} inputs vary).
#'
#' \strong{Morris screening.} \eqn{r} trajectories on a \eqn{p}-level grid (\eqn{p} even) of the unit hypercube
#' with step \eqn{\Delta = p/[2(p-1)]}; each moves every input once, giving one elementary effect per input and
#' trajectory, \eqn{EE_i = [f(\mathbf{u} + \Delta \mathbf{e}_i) - f(\mathbf{u})]/\Delta} (Morris 1991),
#' in output units per full input range (unit coordinates are mapped to values through the quantile
#' functions; the 0.5-99.5% quantiles for normal inputs). \eqn{\mu^* = \mathrm{mean}|EE_i|} ranks the
#' overall influence (Campolongo et al. 2007), \eqn{\sigma = \mathrm{sd}(EE_i)} flags non-linear or
#' interacting inputs, \eqn{\mu} the sign of the effect: \eqn{r(k+1)} evaluations. With even \eqn{p} the base
#' points are the first \eqn{p/2} grid levels, each paired with the level \eqn{p/2} steps higher, so every level
#' of every input is visited equally often. The trajectories are drawn at random; the optimised selection of
#' well-spread trajectories of Campolongo et al. (2007) is not implemented, so use a larger \eqn{r} for better
#' coverage. Morris is a cheap screen; Sobol quantifies variance shares.
#'
#' \strong{Run time.} One full \code{calcom} evaluation takes roughly 0.01-0.1 s; the fast engine
#' evaluates about 3000 points per second. The number of evaluations is returned in \code{$n_eval}.
#'
#' @return A list: \code{$indices} (tidy \code{data.frame}, one row per output and input: \code{S1},
#' \code{S1_low}, \code{S1_high}, \code{ST}, \code{ST_low}, \code{ST_high}, \code{mean}, \code{variance}
#' for Sobol; \code{mu}, \code{mu_star}, \code{sigma}, \code{mu_star_low}, \code{mu_star_high},
#' \code{mu_star_rel} for Morris), \code{$inputs} (input distributions and the 5th/50th/95th percentiles
#' of each), \code{$design} (all sampled inputs and model outputs), \code{$base} (base-case outputs),
#' \code{$method}, \code{$engine}, \code{$n_eval}, \code{$n} or \code{$r} and \code{$levels},
#' \code{$boot}, \code{$conf}, \code{$time}, \code{$metric} and \code{$plot} (ggplot of \code{metric}:
#' S1/ST bars with confidence intervals, or the Morris \eqn{\mu^*}-\eqn{\sigma} plane).
#' @export
#'
#' @references
#' Saltelli, A., Annoni, P., Azzini, I., Campolongo, F., Ratto, M., Tarantola, S. (2010), 'Variance based
#' sensitivity analysis of model output. Design and estimator for the total sensitivity index',
#' \emph{Comput. Phys. Commun.} \strong{181} (2), pp. 259-270, DOI: \url{https://doi.org/10.1016/j.cpc.2009.09.018}.
#'
#' Jansen, M.J.W. (1999), 'Analysis of variance designs for model output', \emph{Comput. Phys. Commun.}
#' \strong{117}, pp. 35-43, DOI: \url{https://doi.org/10.1016/S0010-4655(98)00154-4}.
#'
#' Sobol', I.M. (2001), 'Global sensitivity indices for nonlinear mathematical models and their Monte Carlo
#' estimates', \emph{Math. Comput. Simul.} \strong{55} (1-3), pp. 271-280, DOI: \url{https://doi.org/10.1016/S0378-4754(00)00270-6}.
#'
#' Morris, M.D. (1991), 'Factorial sampling plans for preliminary computational experiments',
#' \emph{Technometrics} \strong{33} (2), pp. 161-174, DOI: \url{https://doi.org/10.1080/00401706.1991.10484804}.
#'
#' Campolongo, F., Cariboni, J., Saltelli, A. (2007), 'An effective screening design for sensitivity analysis
#' of large models', \emph{Environ. Model. Softw.} \strong{22} (10), pp. 1509-1518, DOI: \url{https://doi.org/10.1016/j.envsoft.2006.10.004}.
#'
#' Puy, A., Lo Piano, S., Saltelli, A., Levin, S.A. (2022), 'sensobol: An R package to compute variance-based
#' sensitivity indices', \emph{J. Stat. Softw.} \strong{102} (5), pp. 1-37, DOI: \url{https://doi.org/10.18637/jss.v102.i05}.
#'
#' Todd, R., Baroutian, S. (2017), 'A techno-economic comparison of subcritical water, supercritical CO2 and
#' organic solvent extraction of bioactives from grape marc', \emph{J. Clean. Prod.} \strong{158},
#' pp. 349-358, DOI: \url{https://doi.org/10.1016/j.jclepro.2017.05.043} (case used in the examples).
#'
#' @examples
#' # SWE plant of Todd & Baroutian (2017): 100 t/y of grape-marc extract, 125 degC, 100 bar,
#' # 30-min batches of 505.05 kg dry marc + 30 min turnaround (7920 cycles/y), 20 kg water per kg
#' # feed, 2.5 % yield; prices, labour and capital from their Tables 4 and 6 (NZ$). calcom() gives
#' # their unit cost, NZ$89.6/kg.
#' # Only the unit cost is the paper's: the NPV here (com_cashflow; cash cost = Turton COM_d incl. the
#' # 2.73 COL and 0.204 FCI overheads) is about -NZ$1.6 M, not the paper's NZ$6.8 M (Sec. 4), whose
#' # cash flow uses its operating cost (about NZ$5.5 M/y).
#' # Volume and bed size are assumed; the main power is the electricity-equivalent of all their
#' # utilities.
#' args <- list(input = c(time = 30, yield = 2.5),
#'   gen = c(volex = 1500, load = 505.05, pres = 100, temp = 125, flow = 336700, extime = 30,
#'           csol_flow = 0, dilfac = 1, pr_sale = 100),
#'   crm = c(bh = 190, id = 100, pr_mat = 0.05, pr_msol = 0.0015, pr_csol = 0),
#'   cut = c(pw_main = 1240.3, pr_kwh = 0.60, pw_dry = 0, pw_com = 0, pw_evap = 0,
#'           cap_dry = 1, cap_com = 1, cap_evap = 1),
#'   col = c(oper = 2, whr = 8, shifts = 3, wage = 16805.56, wdays = 27.5),
#'   fci = c(capex = 5389000, maint = 0, other = 0, depr = 0.05),
#'   comode = "swe", mass_flow = TRUE, use_coefs = TRUE, taxrate = 28)
#' # Todd & Baroutian varied the sale price, the equipment cost and the utility price (their
#' # Sec. 3.3); here all vary together (+/-20 %) with the yield. n = 512 (3072 runs, about 1 s): the
#' # indices still carry sampling noise of a few hundredths (S1 can exceed ST or sum to slightly
#' # more than 1; see the CIs in g$indices); raise n for tighter values (with n = 128 an index can
#' # be off by 0.1 or more).
#' g <- com_gsa(args, vars = c("gen.pr_sale", "yield", "fci.capex", "cut.pr_kwh"),
#'              n = 512, boot = 100, seed = 1, cf_args = list(life = 20, rate = 0.25, tax = 0.28))
#' g$indices[g$indices$output == "NPV", c("variable", "S1", "ST")]
#' m <- com_gsa(args, vars = c("gen.pr_sale", "yield", "fci.capex", "cut.pr_kwh"),
#'              method = "morris", r = 20, levels = 4, seed = 1)
#' m$plot
#'
#' @seealso \code{\link{com_sensitivity}}, \code{\link{com_montecarlo}}, \code{\link{com_cashflow}}
#' @import ggplot2
com_gsa <- function(x, vars = NULL, dists = NULL, delta = 0.2, ranges = NULL,
                    method = c("sobol", "morris"), n = NULL, r = 20, levels = 4,
                    boot = 500, conf = 0.95, seed = NULL, time = NULL,
                    metric = c("NPV", "SC_per_kg", "monthly_profit"), cf_args = list(),
                    engine = c("auto", "fast", "full"), progress = NULL, envir = parent.frame()) {
  method <- match.arg(method)
  metric <- match.arg(metric)
  engine <- match.arg(engine)
  if (!is.numeric(conf) || length(conf) != 1 || conf <= 0 || conf >= 1) stop("'conf' must be a fraction in (0, 1)!")
  if (!is.numeric(boot) || length(boot) != 1 || boot < 0) stop("'boot' must be a non-negative number!")
  boot <- as.integer(round(boot))
  if (!is.numeric(r) || length(r) != 1 || r < 2) stop("'r' (Morris trajectories) must be >= 2!")
  if (!is.numeric(levels) || length(levels) != 1 || !is.finite(levels) || levels < 2 || levels != round(levels))
    stop("'levels' must be a whole number >= 2 (and even for method = 'morris')!")
  if (method == "morris" && levels %% 2 != 0)
    stop("'levels' must be an even whole number >= 2 (Morris 1991: p even, Delta = p/[2(p-1)])!")
  if (!is.null(n) && (!is.numeric(n) || length(n) != 1 || n < 4)) stop("'n' (Sobol base sample) must be >= 4!")
  if (!is.null(progress) && !is.function(progress)) stop("'progress' must be a function or NULL!")
  args <- .calcom_args(x, envir)
  fin <- .fin_defaults(cf_args)

  # ---- input distributions: com_montecarlo() format, or uniform ranges as in com_sensitivity()
  if (is.null(dists)) {
    if (!is.numeric(delta) || length(delta) != 1 || delta <= 0 || delta >= 1) stop("'delta' must be a fraction in (0, 1)!")
    if (is.null(vars)) {
      cand <- c("gen.pr_sale", "yield", "crm.pr_mat", "crm.pr_msol", "crm.pr_csol", "cut.pr_kwh", "cut.pw_main",
                "col.wage", "fci.capex", paste0("auxpr.", names(args$auxpr)))
      vars <- cand[vapply(cand, function(v) isTRUE(tryCatch(is.finite(.par_get(args, fin, v)) && .par_get(args, fin, v) != 0,
                                                            error = function(e) FALSE)), logical(1))]
    }
    vars <- unique(c(vars, names(ranges)))
    dists <- stats::setNames(lapply(vars, function(v) {
      lh <- ranges[[v]]
      if (!is.null(lh)) {
        if (length(lh) != 2 || any(!is.finite(lh))) stop(sprintf("ranges[['%s']] must be c(low, high)!", v))
        list(dist = "uniform", min = min(lh), max = max(lh))
      } else list(dist = "uniform", min = 1 - delta, max = 1 + delta, relative = TRUE)
    }), vars)
  }
  if (!is.list(dists) || !length(dists) || is.null(names(dists)) || any(names(dists) == "")) stop("'dists' must be a non-empty named list!")
  vn <- names(dists)
  k <- length(vn)
  qf <- stats::setNames(lapply(vn, function(v) {
    spec <- dists[[v]]
    if (v == "yield") spec$relative <- TRUE                              # yield is always a multiplier
    .gsa_qfun(spec, .par_get(args, fin, v))
  }), vn)

  fastok <- all(.fast_vars(vn)) && is.null(args$additional_responses) && !identical(args$comode, "cc_sfe")
  if (engine == "auto") engine <- if (fastok) "fast" else "full"
  if (engine == "fast" && !fastok) stop("engine = 'fast' supports only price/yield/capital/wage/pw_main and fin.* inputs ",
                                        "without additional responses; use engine = 'full'.")
  if (is.null(n)) n <- if (engine == "fast") 512 else 64
  n <- as.integer(round(n)); r <- as.integer(round(r))

  if (!is.null(seed)) {
    had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    old <- if (had) get(".Random.seed", envir = globalenv(), inherits = FALSE) else NULL
    on.exit({
      if (had) assign(".Random.seed", old, envir = globalenv())
      else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
    }, add = TRUE)
    set.seed(seed)
  }
  st <- .select_time(args, fin, time)
  so <- st$res$simple_output
  i0 <- which.min(abs(so[[1]] - st$time))
  base <- c(SC_per_kg = so$SC_per_kg[i0], monthly_profit = so$monthly_profit[i0],
            NPV = do.call(com_cashflow, c(list(x = st$res, time = st$time), fin))$metrics$npv)

  # ---- the cost model: data.frame of input values -> SC_per_kg, monthly_profit, NPV
  n_tot <- if (method == "sobol") n * (k + 2) else r * (k + 1)
  done <- 0
  tick <- function(m) { done <<- done + m; if (is.function(progress)) progress(min(1, done / n_tot)) }
  model <- function(X) {
    nr <- nrow(X)
    if (engine == "fast") {
      ch <- split(seq_len(nr), ceiling(seq_len(nr) / 1000))
      out <- lapply(ch, function(ix) { o <- .fast_eval(args, st$res, st$time, X[ix, , drop = FALSE], fin); tick(length(ix)); o })
    } else {
      step <- max(1L, nr %/% 100L)
      out <- lapply(seq_len(nr), function(j) {
        a <- args; f <- fin
        for (v in vn) { s <- .par_set(a, f, v, X[[v]][j]); a <- s$args; f <- s$fin }
        o <- .eval_point(a, f, st$time)
        if (j %% step == 0 || j == nr) tick(if (j %% step == 0) step else j %% step)
        as.data.frame(as.list(o))
      })
    }
    res <- do.call(rbind, out); rownames(res) <- NULL
    res[, c("SC_per_kg", "monthly_profit", "NPV")]
  }

  run <- if (method == "sobol") .gsa_sobol(model, qf, n, boot = boot, conf = conf) else
    .gsa_morris(model, qf, r, levels = levels, boot = boot, conf = conf)
  q <- function(f, u) tryCatch(f(u), error = function(e) NA_real_)
  inputs <- data.frame(variable = vn,
                       dist = vapply(dists, function(s) s$dist, character(1)),
                       relative = vapply(vn, function(v) v == "yield" || isTRUE(dists[[v]]$relative), logical(1)),
                       base = vapply(vn, function(v) .par_get(args, fin, v), numeric(1)),
                       p5 = vapply(qf, q, numeric(1), u = 0.05), p50 = vapply(qf, q, numeric(1), u = 0.5),
                       p95 = vapply(qf, q, numeric(1), u = 0.95), stringsAsFactors = FALSE, row.names = NULL)
  out <- list(method = method, indices = run$indices, inputs = inputs, design = run$design, base = base,
              engine = engine, n_eval = run$n_eval, boot = boot, conf = conf, time = st$time, metric = metric)
  if (method == "sobol") out$n <- n else { out$r <- r; out$levels <- as.integer(levels); out$delta <- run$delta }
  out$plot <- .gsa_plot(run$indices, method, metric)
  out
}
