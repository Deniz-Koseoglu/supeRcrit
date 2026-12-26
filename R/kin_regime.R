#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Two-flow-rate regime diagnostic: do extraction curves run at different solvent
# flow rates superimpose against the solvent-to-feed ratio (partition/solubility
# control) or against time (kinetic/diffusion control)?
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Model-free superposition distance: mean over curve pairs of the RMS difference between linearly
# interpolated curves on their common abscissa range (points at the origin excluded), divided by
# the largest yield.
.kin_overlap_rms <- function(cl, ymax) {
  nc <- length(cl)
  d <- c()
  for (i in seq_len(nc - 1)) for (j in (i + 1):nc) {
    a <- cl[[i]]; b <- cl[[j]]
    lo <- max(min(a$x), min(b$x)); hi <- min(max(a$x), max(b$x))
    if (!(hi > lo)) next
    xs <- sort(unique(c(a$x, b$x)))
    xs <- xs[xs >= lo & xs <= hi & xs > 0]
    if (length(xs) < 2) next
    ya <- stats::approx(a$x, a$y, xout = xs, ties = mean)$y
    yb <- stats::approx(b$x, b$y, xout = xs, ties = mean)$y
    d <- c(d, sqrt(mean((ya - yb)^2)))
  }
  if (!length(d)) return(NA_real_)
  100 * mean(d) / ymax
}

# End of the initial period of a curve on the S/F abscissa: the last point below frac * final yield
# (or the first positive point)
.kin_init_end <- function(x, y, frac) {
  ok <- x > 0
  if (!any(ok)) return(NA_real_)
  x <- x[ok]; y <- y[ok]
  use <- y <= frac * max(y)
  if (any(use)) max(x[use]) else min(x)
}

# Least-squares slope through the origin over the points of a curve with 0 < x <= xwin
.kin_init_slope <- function(x, y, xwin) {
  use <- x > 0 & x <= xwin * (1 + 1e-9)
  if (!any(use)) { use <- x > 0; use[use] <- x[use] == min(x[use]) }
  if (!any(use)) return(c(slope = NA_real_, n = 0))
  c(slope = sum(x[use] * y[use]) / sum(x[use]^2), n = sum(use))
}

#' @title Two-flow-rate regime test of extraction curves (S/F versus time superposition)
#'
#' @description Tests whether overall extraction curves of the same material run at two or more solvent flow rates superimpose
#' when plotted against the solvent-to-feed ratio \eqn{S/F} (extraction controlled by partition/solubility equilibrium, the
#' "thermodynamic elution" regime: scale up at constant \eqn{S/F}) or against time (controlled by internal diffusion or
#' desorption kinetics: scale up at constant residence/extraction time), or neither (mixed regime). Returns the verdict, the
#' supporting statistics and the data of a two-panel plot.
#'
#' @param curves A named \code{list} of at least two curves; each a \code{data.frame} with the columns named in \code{x}
#' and \code{y}, or a \code{list(x = , y = , flow = , mass = )}.
#' @param flow \code{numeric} vector of solvent flow rates, one per curve (mass or volume per unit of the time abscissa,
#' e.g. g/min or mL/min with time in min). May be omitted when every element of \code{curves} has a \code{flow} element.
#' @param mass \code{numeric} vector (or single value) of the charge (feed) masses, one per curve, in the mass unit of
#' \code{flow}. May be omitted when every element of \code{curves} has a \code{mass} element.
#' @param x,y Column names of the abscissa and the cumulative yield in each curve (defaults \code{"x"}, \code{"y"}).
#' @param x_type \code{"time"} (default) if the abscissa is the extraction time, or \code{"q"} if it is already the
#' solvent-to-feed ratio (\code{flow}/\code{mass} consistent with it); the other abscissa is computed as
#' \eqn{q = Q t/m} or \eqn{t = q m/Q}.
#' @param model Empirical model used for the common and separate fits: \code{"auto"} (default: \code{"pkm"} when every curve has
#' at least 7 points, else \code{"zekovic"}), \code{"pkm"}, \code{"logistic"}, \code{"zekovic"} or \code{"esquivel"}. These
#' models are invariant to a rescaling of the abscissa, so the separate fits are the same on both abscissas.
#' @param alpha Significance level of the superposition F-tests (default 0.05).
#' @param ratio_min Ratio of the residual sums of squares of the two common fits regarded as a clear preference for one
#' abscissa (default 2).
#' @param ratio_strong Ratio regarded as decisive when the F-test rejects the superposition on both abscissas (default 10).
#' @param initial_frac Fraction of each curve's final yield delimiting the initial period used for the initial slopes
#' (default 0.4).
#' @param cumulative Are the yields cumulative? (default \code{TRUE}).
#' @param time_unit Label of the time unit (default \code{"min"}).
#' @param seed,nstart Passed to \code{\link{kin_global_fit}} (defaults 1 and 30).
#' @param dead_volume Void volume between the extraction cell and the collection vessel, in the volume (or mass) unit of
#' \code{flow} (default 0: no correction). Each curve's time axis is shifted by \eqn{V_d/Q_i} (its \eqn{S/F} axis by
#' \eqn{V_d/m_i}) before the test; points before the shift are dropped and an origin is added.
#' @param kf_exponent Exponent \eqn{\delta} of the film coefficient, \eqn{k_f \propto U^{\delta}}, used by the zero-flow
#' extrapolation of the solubility (\code{ys_extrapolated}): \code{NA} (default) assumes a flow-independent mass-transfer
#' time \eqn{t_c}; e.g. 0.8 (Sovova et al. 2016, Eqs. 21-22; literature range 0.54-0.83, Sovova 2005, p.47) assumes
#' \eqn{t_c \propto Q^{-\delta}}. See \strong{Details}.
#'
#' @return An object of class \code{"kin_regime"}: a \code{list} with
#' \enumerate{
#' \item \strong{$verdict}: \code{"partition"} (curves superimpose on \eqn{S/F}), \code{"kinetic"} (on time), \code{"mixed"}
#' (on neither) or \code{"inconclusive"}; \strong{$leaning} (for \code{"mixed"}: the abscissa that superimposes better, or
#' \code{"none"}); \strong{$scaleup}: the recommended scale-up criterion (\code{"S/F"}, \code{"time"} or \code{NA});
#' \strong{$explanation}: a sentence explaining the verdict.
#' \item \strong{$stats}: one row per abscissa (\code{"S/F"}, \code{"time"}) with the residual sums of squares of the common
#' and the separate fits, the F statistic, \code{df1}, \code{df2}, \code{p_value}, both AICc values, \code{r2_common}, the
#' model-free superposition distance \code{overlap_rms} (% of the largest yield) and the decision \code{superimposes}.
#' \item \strong{$sse_ratio}: \eqn{SSE_{common,time}/SSE_{common,S/F}} (> 1 favours \eqn{S/F}).
#' \item \strong{$initial}: per curve the flow, mass, specific flow \eqn{q'}, the initial slopes \eqn{de/dq} and \eqn{de/dt} and
#' the number of points used; \strong{$initial_exponent}: \eqn{n} in \eqn{de/dq \propto q'^{-n}}; \strong{$ys_extrapolated}:
#' the zero-flow intercept of \eqn{1/s} against \eqn{q'} (ideal mixer; flow-independent \eqn{t_c} unless \code{kf_exponent}
#' is given; see \strong{Details}), or \code{NA}.
#' \item \strong{$data}: long \code{data.frame} (\code{curve}, \code{flow}, \code{mass}, \code{qprime}, \code{time}, \code{sf},
#' \code{y}); \strong{$fit_curves}: the common fitted curve on each abscissa (\code{panel}, \code{x}, \code{y});
#' \strong{$fits}: the two \code{\link{kin_global_fit}} objects; \strong{$model}, \strong{$messages}, \strong{$plot} (two-panel
#' \code{ggplot}) and \strong{$call}.
#' }
#' @export
#'
#' @details
#' \strong{Principle.} If extraction is controlled by fast partitioning between matrix and solvent (or by the solubility),
#' the extract leaving the bed is at (or near) equilibrium and the yield depends only on the amount of solvent passed:
#' doubling the flow doubles the extraction rate and the curves at all flow rates overlap when plotted against the solvent
#' amount. If it is controlled by intraparticle diffusion or desorption kinetics, the yield depends on time and the curves
#' overlap against time (Kubatova et al. 2002, as summarised by Haghighi Asl and Khajenoori 2013). Sovova (2012) uses two runs
#' at different residence times (flow-to-feed ratios) to check whether the initial extract is saturated: the initial slopes of
#' \eqn{e(q)} are then equal. The interpretation of the \eqn{S/F} superposition follows Kubatova et al. (2002): thermodynamic
#' partition (or solubility) control. Some authors attribute the same superposition to external mass transfer (Jamaludin et al.
#' 2021, Sec. 3.2, Fig. 3b), while Barrera Vazquez et al. (2015) and Khajenoori et al. (2009) associate a rate that increases with
#' the flow, but less than proportionally, with external film transfer.
#'
#' \strong{Abscissas.} For curve \eqn{i} with flow \eqn{Q_i} and charge \eqn{m_i}, \eqn{q = S/F = Q_i t/m_i} (specific flow
#' \eqn{q'_i = Q_i/m_i}). Flows in volume units give \eqn{q} proportional to the mass ratio at constant density, which does not
#' affect the test.
#'
#' \strong{Criterion.} On each abscissa \eqn{A} (\eqn{S/F} and time) one \code{model} curve with all parameters shared is fitted to
#' all runs together (\code{\link{kin_global_fit}}), and compared with separate fits of the same model to each run by the
#' extra-sum-of-squares F-test
#' \deqn{F_A = \frac{(SSE_{common,A} - SSE_{sep})/[(c-1)k]}{SSE_{sep}/(n - ck)}}
#' (\eqn{c} curves, \eqn{k} parameters, \eqn{n} points; AICc values are reported as well). As the models are invariant to a
#' rescaling of the abscissa, \eqn{SSE_{sep}} is the same on both abscissas and the comparison isolates the lack of
#' superposition. The curves superimpose on \eqn{A} (\code{superimposes}) when \eqn{p_A \ge \alpha}. With
#' \eqn{R = SSE_{common,time}/SSE_{common,S/F}}:
#' \itemize{
#' \item \code{"partition"}: superposition on \eqn{S/F} only; or on both with \eqn{R \ge} \code{ratio_min}; or on neither
#' with \eqn{R \ge} \code{ratio_strong} (small but significant deviations when the noise is small);
#' \item \code{"kinetic"}: the same with time and \eqn{1/R};
#' \item \code{"mixed"}: superposition on neither and \eqn{1/}\code{ratio_strong} \eqn{< R <} \code{ratio_strong};
#' \code{leaning} names the abscissa favoured by \eqn{R} beyond \code{ratio_min}. Typical when the early
#' (solubility-limited) and late (diffusion-limited) periods follow different abscissas;
#' \item \code{"inconclusive"}: superposition on both without a clear \eqn{R}, or specific flows differing by less than 20%.
#' }
#' The model-free distance \code{overlap_rms} (mean RMS difference between interpolated curves on their common range) is
#' reported as a check that does not depend on the fitted model. Points at the origin (\eqn{x = 0}, \eqn{y = 0}) carry no
#' information (every model passes through the origin) and are excluded from the fits and from \eqn{n}. The F-tests and the
#' thresholds \code{ratio_min} and \code{ratio_strong} are conventions of this package, not of the literature, and cumulative
#' yields have autocorrelated errors, so the p-values are anti-conservative: read them as a ranking of the two abscissas
#' rather than as exact significance levels. The literature criteria are visual overlap against the solvent amount and a
#' \eqn{K_D} that is statistically the same at every flow rate (Kubatova et al. 2002, Table 1; Kim and Lim 2020, Table 1;
#' Jamaludin et al. 2021, Table 2); the latter is tested by \code{\link{kin_global_fit}} with \code{model = "kubatova"},
#' \code{shared = "K_D"}, \code{fixed = c(S0 = C0)} (measured content) and each run's \code{qprime} in a per-curve \code{const}.
#'
#' \strong{Dead volume.} A void volume \eqn{V_d} between the cell and the collector delays every curve by \eqn{V_d/Q_i} on the
#' time axis but by a constant \eqn{V_d/m_i} on the \eqn{S/F} axis, so an uncorrected void volume breaks the time
#' superposition only and biases the verdict towards \code{"partition"}. Kubatova et al. (2002, p.178) shifted their curves for a
#' 1.25 mL void volume (by 5 min at 0.25 mL/min and 0.6 min at 2 mL/min); Khajenoori et al. (2009) discarded the first 20 mL.
#' Give \code{dead_volume} or correct the times beforehand.
#'
#' \strong{Initial slopes.} The initial slope \eqn{s_i = de/dq} (least squares through the origin over a common \eqn{S/F}
#' window: up to the smallest \eqn{S/F} at which a curve passes \code{initial_frac} of its final yield, widened if needed to
#' include the first point of every curve) and the exponent \eqn{n} of \eqn{s \propto q'^{-n}} (log-log regression) summarise the
#' first period: \eqn{n \approx 0} means the initial extract is saturated (equal slopes, Sovova 2012; apparent solubility
#' \eqn{= s}), \eqn{n \approx 1} means a time-controlled rate. For an ideal mixer the first period is
#' \eqn{e = y_s q/(1 + t_c/t_r)} (Sovova et al. 2016, Eq. 11; Sovova 2012, J. Supercrit. Fluids, Eq. 15a), where
#' \eqn{t_r = M/Q'} is the residence time and \eqn{\gamma = M/N = q't_r} the CO2 held in the bed per unit feed (Sovova et al.
#' 2016, Notation). Then \eqn{1/s = 1/y_s + (t_c/(\gamma y_s))\,q'}, which is linear in \eqn{q'} only if \eqn{t_c} and
#' \eqn{\gamma} are the same in all runs; its intercept gives \code{ys_extrapolated} (reported when the slopes decrease with the
#' flow). In practice \eqn{t_c = t_i + t_f} with \eqn{t_f = \varepsilon/(k_f a_0)} (Sovova 2012, J. Supercrit. Fluids, Eq. 8)
#' and \eqn{k_f \propto U^{\delta}}, \eqn{\delta} = 0.8 from \eqn{Sh = 0.206Re^{0.8}Sc^{0.33}} (Sovova et al. 2016, Eqs. 21-22) and
#' 0.54-0.83 in the literature (Sovova 2005, p.47). When \eqn{q'} is varied through the flow rate,
#' \eqn{1/s = 1/y_s + (t_i/(\gamma y_s))q' + Cq'^{1-\delta}} is concave, the linear intercept is too high and
#' \code{ys_extrapolated} is biased low (e.g. -16% for \eqn{\delta} = 0.8 with flows 0.35/0.70/1.40 g/min, 1.25 g,
#' \eqn{t_r} = 4.7 min and \eqn{t_c} = 1 min). With \code{kf_exponent} = \eqn{\delta}, \eqn{1/s} is regressed on
#' \eqn{z = q'(Q/Q_{min})^{-\delta}}, which is exact for a mixer with \eqn{t_c = t_f} and reduces to the default when all flows
#' are equal. For plug flow \eqn{s = y_s[1 - \exp(-t_r/t_c)]} (Sovova et al. 2016, Eq. 7; Sovova 2012, J. Supercrit. Fluids,
#' Eq. 15) is convex in \eqn{q'} with a large-\eqn{q'} intercept of \eqn{1/(2y_s)}, so the linear estimate is biased high, up to a
#' factor of 2 (+19% at \eqn{t_r/t_c} = 4.7, +69% at 1). The extrapolation is exact only for an ideal mixer when \eqn{q'} was
#' varied through the charge at constant flow and packing, as recommended by Sovova (2005, p.47). Likewise, near-equal slopes
#' (\eqn{n \approx 0}) obtained by varying the flow do not prove saturation: with \eqn{k_f \propto U^{0.8}} the slopes change
#' only weakly (\eqn{n} = 0.04 while \eqn{s} = 0.82 \eqn{y_s}).
#'
#' \strong{Scale-up.} Partition/solubility control: keep \eqn{S/F} constant (extraction time then follows from the industrial
#' specific flow). Kinetic control: keep the residence/extraction time (and particle size) constant; a higher flow mostly
#' wastes solvent. Mixed: neither criterion alone is exact; fit a mechanistic model (e.g. \code{"sovova_plug"} or
#' \code{"sovova_mix"} in \code{\link{kin_fit}}) to both runs. See \code{\link{sfe_scaleup}}.
#'
#' \strong{Examples and tests.} Two real multi-flow data sets are bundled: \code{swex$vasquez} (measured; anthraquinones from
#' 1 g of \emph{Heterophyllaea pustulata} at 3, 5 and 7 mL/min, Barrera Vazquez et al. 2015, p.171: verdict \code{"mixed"}),
#' and \code{extdata/examples/kin_regime_jamaludin2021_scopoletin.csv} (scopoletin from 2 g of noni fruit at 140 C, 5 MPa,
#' 1, 2 and 3 mL/min, regenerated from the published two-site fit parameters of Jamaludin et al. 2021, Table S1, not
#' measured points: verdict \code{"partition"}, as the curves of their Fig. 3b overlap against the water volume). No
#' tabulated real kinetically controlled multi-flow case exists in these sources (the kinetic conclusion of Kubatova et al.
#' 2002 for SFE rests on a figure-only 0.25 mL/min run), so the kinetic verdict is tested on synthetic curves.
#'
#' @references
#' Haghighi Asl, A., Khajenoori, M. (2013), 'Subcritical water extraction', In: \emph{Mass Transfer - Advances in Sustainable Energy and Environment Oriented Numerical Modeling}, InTech, Rijeka, DOI: \url{https://doi.org/10.5772/54993}.
#'
#' Barrera Vazquez, M.F., Comini, L.R., Milanesio, J.M., Nunez Montoya, S.C., Cabrera, J.L., Bottini, S., Martini, R.E. (2015), 'Pressurized hot water extraction of anthraquinones from Heterophyllaea pustulata Hook f. (Rubiaceae)', \emph{The Journal of Supercritical Fluids} \strong{101}, pp. 170-175, DOI: \url{https://doi.org/10.1016/j.supflu.2015.02.029}.
#'
#' Jamaludin, R., Kim, D.-S., Salleh, L.M., Lim, S.-B. (2021), 'Kinetic study of subcritical water extraction of scopoletin, alizarin, and rutin from Morinda citrifolia', \emph{Foods} \strong{10} (10), article 2260, DOI: \url{https://doi.org/10.3390/foods10102260}.
#'
#' Khajenoori, M., Haghighi Asl, A., Hormozi, F. (2009), 'Proposed models for subcritical water extraction of essential oils', \emph{Chinese Journal of Chemical Engineering} \strong{17} (3), pp. 359-365.
#'
#' Kim, D.-S., Lim, S.-B. (2020), 'Kinetic study of subcritical water extraction of flavonoids from citrus unshiu peel', \emph{Separation and Purification Technology} \strong{250}, article 117259, DOI: \url{https://doi.org/10.1016/j.seppur.2020.117259}.
#'
#' Kubatova, A., Jansen, B., Vaudoisot, J.-F., Hawthorne, S.B. (2002), 'Thermodynamic and kinetic models for the extraction of essential oil from savory and polycyclic aromatic hydrocarbons from soil with hot (subcritical) water and supercritical CO2', \emph{Journal of Chromatography A} \strong{975} (1), pp. 175-188, DOI: \url{https://doi.org/10.1016/S0021-9673(02)01329-8}.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2012), 'Steps of supercritical fluid extraction of natural products and their characteristic times', \emph{The Journal of Supercritical Fluids} \strong{66}, pp. 73-79, DOI: \url{https://doi.org/10.1016/j.supflu.2011.11.004}.
#'
#' Sovova, H. (2012), 'Apparent solubility of natural products extracted with near-critical carbon dioxide', \emph{American Journal of Analytical Chemistry} \strong{3} (12A), pp. 958-965, DOI: \url{https://doi.org/10.4236/ajac.2012.312A127}.
#'
#' Sovova, H., Nobre, B.P., Palavra, A. (2016), 'Modeling of the kinetics of supercritical fluid extraction of lipids from microalgae with emphasis on extract desorption', \emph{Materials} \strong{9} (6), article 423, DOI: \url{https://doi.org/10.3390/ma9060423}.
#'
#' @examples
#' #Subcritical water extraction of anthraquinones at 3, 5 and 7 mL/min, 1 g charge (swex$vasquez)
#' d <- swex[["vasquez"]][["data"]]
#' cl <- lapply(c("Yield_3mL", "Yield_5mL", "Yield_7mL"), function(cc) {
#'   ok <- !is.na(d[[cc]])
#'   data.frame(x = d$Time_min[ok], y = d[[cc]][ok])
#' })
#' names(cl) <- c("3 mL/min", "5 mL/min", "7 mL/min")
#' rg <- kin_regime(cl, flow = c(3, 5, 7), mass = 1, model = "zekovic", nstart = 10)
#' rg$verdict
#' rg$stats
#'
#' #Partition-controlled example: scopoletin, 140 C, 2 g, 1/2/3 mL/min (Jamaludin et al. 2021), REGENERATED from
#' #the published two-site fit parameters (Table S1), not measured points. Mass flows: mL/min x water density.
#' f <- system.file("extdata", "examples", "kin_regime_jamaludin2021_scopoletin.csv", package = "supeRcrit")
#' if (nzchar(f)) {
#'   jd <- utils::read.csv(f, comment.char = "#")
#'   cj <- lapply(c("Yield_1mL", "Yield_2mL", "Yield_3mL"), function(cc) data.frame(x = jd$Time_min, y = jd[[cc]]))
#'   names(cj) <- c("1 mL/min", "2 mL/min", "3 mL/min")
#'   rj <- kin_regime(cj, flow = c(1, 2, 3) * h2o_dens(temp = 140, pres = 50) / 1000, mass = 2, nstart = 10)
#'   rj$verdict
#' }
#'
#' @seealso \code{\link{kin_global_fit}}, \code{\link{kin_fit}}, \code{\link{sfe_scaleup}}
kin_regime <- function(curves, flow = NULL, mass = NULL, x = "x", y = "y", x_type = c("time", "q"),
                       model = c("auto", "pkm", "logistic", "zekovic", "esquivel"), alpha = 0.05, ratio_min = 2,
                       ratio_strong = 10, initial_frac = 0.4, cumulative = TRUE, time_unit = "min", seed = 1, nstart = 30,
                       dead_volume = 0, kf_exponent = NA) {
  x_type <- match.arg(x_type)
  model <- match.arg(model)
  if (!is.list(curves) || is.data.frame(curves) || length(curves) < 2) stop("'curves' must be a list of at least two curves!")
  if (is.null(names(curves)) || any(names(curves) == "")) names(curves) <- paste0("curve", seq_along(curves))
  if (anyDuplicated(names(curves))) stop("Curve names must be unique!")
  cn <- names(curves)
  nc <- length(cn)
  getv <- function(arg, el) {
    if (!is.null(arg)) {
      v <- as.numeric(arg)
      if (length(v) == 1) v <- rep(v, nc)
      if (length(v) != nc) stop("'", el, "' must have one value per curve (or a single value)!")
      return(v)
    }
    vapply(curves, function(cv) if (!is.data.frame(cv) && !is.null(cv[[el]])) as.numeric(cv[[el]])[1] else NA_real_, 1)
  }
  Q <- getv(flow, "flow"); m <- getv(mass, "mass")
  if (any(!is.finite(Q) | Q <= 0)) stop("A positive solvent flow rate is needed for every curve ('flow')!")
  if (any(!is.finite(m) | m <= 0)) stop("A positive charge mass is needed for every curve ('mass')!")
  if (!(alpha > 0 && alpha < 1)) stop("'alpha' must lie between 0 and 1!")
  if (!(ratio_min >= 1)) stop("'ratio_min' must be at least 1!")
  if (!(ratio_strong >= ratio_min)) stop("'ratio_strong' must be at least 'ratio_min'!")
  dead_volume <- suppressWarnings(as.numeric(dead_volume))
  if (length(dead_volume) != 1 || !is.finite(dead_volume) || dead_volume < 0) stop("'dead_volume' must be a single non-negative number!")
  kf_exponent <- suppressWarnings(as.numeric(kf_exponent))
  if (length(kf_exponent) != 1 || (!is.na(kf_exponent) && !(kf_exponent >= 0 && kf_exponent <= 1)))
    stop("'kf_exponent' must be NA or a number between 0 and 1!")
  qp <- Q / m
  names(Q) <- names(m) <- names(qp) <- cn
  xys <- lapply(cn, function(nm) {
    cv <- curves[[nm]]
    if (is.data.frame(cv)) .kin_xy(x, y, cv, NULL, cumulative) else .kin_xy(cv$x, cv$y, NULL, NULL, cumulative)
  })
  names(xys) <- cn
  msgs <- character(0)
  dat <- do.call(rbind, lapply(cn, function(nm) {
    v <- xys[[nm]]
    tt <- if (x_type == "time") v$x else v$x / qp[[nm]]
    yy <- v$y
    if (dead_volume > 0) {
      #Void volume between the cell and the collector: shift the time axis by V_d/Q (Kubatova et al. 2002, p.178)
      tt <- tt - dead_volume / Q[[nm]]
      keep <- tt > 0
      if (any(!keep & abs(yy) > 0.01 * max(abs(yy))))
        msgs <<- c(msgs, sprintf("Curve '%s': points with a non-zero yield before the dead-volume lag (%.3g %s) were dropped.",
                                 nm, dead_volume / Q[[nm]], time_unit))
      tt <- c(0, tt[keep]); yy <- c(0, yy[keep])
    }
    data.frame(curve = nm, flow = Q[[nm]], mass = m[[nm]], qprime = qp[[nm]], time = tt, sf = tt * qp[[nm]], y = yy,
               stringsAsFactors = FALSE)
  }))
  rownames(dat) <- NULL
  #Points at the origin carry no information (every model passes through it): excluded from the fits and from n
  dat_fit <- dat[!(dat$time == 0 & dat$y == 0), , drop = FALSE]
  npts <- vapply(cn, function(nm) sum(dat$curve == nm), 1L)
  nfit <- vapply(cn, function(nm) sum(dat_fit$curve == nm), 1L)
  if (model == "auto") model <- if (min(npts) >= 7) "pkm" else "zekovic"
  def <- .kin_def(model)
  k <- length(def$pars)
  if (any(nfit <= k)) stop("Each curve needs more than ", k, " points (besides the origin) for model '", model, "'!")
  spread <- max(qp) / min(qp)
  if (spread < 1.2) msgs <- c(msgs, sprintf("The specific flow rates differ by a factor of only %.2f: the test cannot discriminate the regimes (use a factor of 2 or more).", spread))
  #Common (all parameters shared) and separate fits on each abscissa
  run_dom <- function(dom) {
    cl <- lapply(cn, function(nm) { d <- dat_fit[dat_fit$curve == nm, ]; data.frame(x = if (dom == "sf") d$sf else d$time, y = d$y) })
    names(cl) <- cn
    res <- NULL
    w <- character(0)
    res <- withCallingHandlers(
      kin_global_fit(cl, model = model, shared = def$pars, x_type = if (dom == "sf") "q" else "time",
                     const = list(time_unit = time_unit), cumulative = TRUE, seed = seed, nstart = nstart),
      warning = function(wn) { w <<- c(w, conditionMessage(wn)); invokeRestart("muffleWarning") })
    list(fit = res, cl = cl, warnings = w)
  }
  doms <- list(sf = run_dom("sf"), time = run_dom("time"))
  for (dd in names(doms)) if (length(doms[[dd]]$warnings))
    msgs <- c(msgs, paste0("[", if (dd == "sf") "S/F" else "time", "] ", doms[[dd]]$warnings))
  ymax <- max(abs(dat$y))
  row_of <- function(dd) {
    g <- doms[[dd]]$fit
    s <- g$sharing_test
    if (is.null(s)) s <- c(F = NA, df1 = NA, df2 = NA, p_value = NA, sse_shared = sum(g$data$resid^2), sse_separate = NA,
                           aicc_shared = g$metrics[["aicc"]], aicc_separate = NA)
    data.frame(abscissa = if (dd == "sf") "S/F" else "time", sse_common = s[["sse_shared"]], sse_separate = s[["sse_separate"]],
               F = s[["F"]], df1 = s[["df1"]], df2 = s[["df2"]], p_value = s[["p_value"]],
               aicc_common = s[["aicc_shared"]], aicc_separate = s[["aicc_separate"]],
               r2_common = g$metrics[["r2"]], overlap_rms = .kin_overlap_rms(doms[[dd]]$cl, ymax),
               stringsAsFactors = FALSE)
  }
  stats_tab <- rbind(row_of("sf"), row_of("time"))
  R <- stats_tab$sse_common[2] / max(stats_tab$sse_common[1], 1e-300)
  pq <- stats_tab$p_value[1]; pt <- stats_tab$p_value[2]
  stats_tab$superimposes <- is.finite(stats_tab$p_value) & stats_tab$p_value >= alpha
  okq <- stats_tab$superimposes[1]; okt <- stats_tab$superimposes[2]
  leaning <- if (R >= ratio_min) "S/F" else if (R <= 1 / ratio_min) "time" else "none"
  verdict <- if (spread < 1.2 || (is.na(pq) && is.na(pt))) "inconclusive"
             else if (okq && !okt) "partition"
             else if (okt && !okq) "kinetic"
             else if (okq && okt) { if (leaning == "S/F") "partition" else if (leaning == "time") "kinetic" else "inconclusive" }
             else if (R >= ratio_strong) "partition"
             else if (R <= 1 / ratio_strong) "kinetic"
             else "mixed"
  if (!okq && !okt && verdict %in% c("partition", "kinetic"))
    msgs <- c(msgs, sprintf("Both superpositions are rejected by the F-test, but the common fit on %s is %.3g times better: the deviations from superposition are small compared with the difference between the abscissas.",
                            if (verdict == "partition") "S/F" else "time", if (verdict == "partition") R else 1 / R))
  scaleup <- switch(verdict, partition = "S/F", kinetic = "time", NA_character_)
  explanation <- switch(verdict,
    partition = "The curves superimpose when plotted against the solvent-to-feed ratio but not against time: extraction is controlled by partition (thermodynamic elution) or solubility equilibrium. Scale up at constant S/F; a higher flow rate shortens the extraction proportionally.",
    kinetic = "The curves superimpose when plotted against time but not against the solvent-to-feed ratio: extraction is controlled by internal diffusion or desorption kinetics. Scale up at constant residence (extraction) time and particle size; a higher flow rate mostly wastes solvent.",
    mixed = paste0("The curves superimpose on neither abscissa: the regime is mixed (e.g. an equilibrium-limited first period followed by a diffusion-limited one, or external mass transfer). ",
                   if (leaning == "S/F") "S/F is the better of the two criteria. " else if (leaning == "time") "Time is the better of the two criteria. " else "",
                   "Fit a mechanistic model (Sovova partition model) to both runs before scaling up."),
    inconclusive = "The test cannot discriminate the regimes (the curves superimpose equally on both abscissas or the flow rates are too similar). Use flow rates differing by a factor of 2 or more and more points.")
  #Initial slopes (Sovova 2012 two-residence-time check)
  #Common S/F window: all curves still in their initial period, but at least one point of each curve
  ends <- vapply(cn, function(nm) { d <- dat[dat$curve == nm, ]; .kin_init_end(d$sf, d$y, initial_frac) }, 1)
  firsts <- vapply(cn, function(nm) { d <- dat[dat$curve == nm, ]; if (any(d$sf > 0)) min(d$sf[d$sf > 0]) else NA_real_ }, 1)
  qwin <- max(min(ends, na.rm = TRUE), max(firsts, na.rm = TRUE))
  init <- do.call(rbind, lapply(cn, function(nm) {
    d <- dat[dat$curve == nm, ]
    s <- .kin_init_slope(d$sf, d$y, qwin)
    data.frame(curve = nm, flow = Q[[nm]], mass = m[[nm]], qprime = qp[[nm]], slope_sf = s[["slope"]],
               slope_time = s[["slope"]] * qp[[nm]], n_points = as.integer(s[["n"]]), stringsAsFactors = FALSE)
  }))
  rownames(init) <- NULL
  okk <- is.finite(init$slope_sf) & init$slope_sf > 0
  n_exp <- NA_real_; ys0 <- NA_real_
  if (sum(okk) >= 2 && length(unique(init$qprime[okk])) >= 2) {
    n_exp <- -unname(stats::coef(stats::lm(log(init$slope_sf[okk]) ~ log(init$qprime[okk])))[2])
    #Zero-flow extrapolation of 1/s (ideal mixer, Sovova et al. 2016 Eq. 11); with kf_exponent the mass-transfer time
    #scales as Q^-delta (film coefficient k_f ~ U^delta)
    zz <- init$qprime[okk]
    if (is.finite(kf_exponent)) zz <- zz * (init$flow[okk] / min(init$flow[okk]))^(-kf_exponent)
    cf <- stats::coef(stats::lm(I(1 / init$slope_sf[okk]) ~ zz))
    if (is.finite(cf[1]) && cf[1] > 0 && is.finite(cf[2]) && cf[2] >= 0) ys0 <- 1 / unname(cf[1])
    if (is.finite(ys0) && max(init$flow[okk]) / min(init$flow[okk]) > 1.2)
      msgs <- c(msgs, if (is.na(kf_exponent))
        "ys_extrapolated assumes an ideal mixer and a flow-independent mass-transfer time: with plug flow it overestimates the solubility (up to 2x), and with a film coefficient rising with the flow it underestimates it (set kf_exponent, e.g. 0.8)."
        else "ys_extrapolated assumes an ideal mixer with a mass-transfer time proportional to Q^-kf_exponent: with plug flow it overestimates the solubility (up to 2x).")
  }
  #Common fitted curves and the two-panel plot
  fitc <- do.call(rbind, lapply(names(doms), function(dd) {
    g <- doms[[dd]]$fit
    xm <- max(if (dd == "sf") dat$sf else dat$time)
    xs <- seq(0, 1.05 * xm, length.out = 200)
    p <- unlist(g$pars[1, def$pars])
    data.frame(panel = if (dd == "sf") "S/F" else "time", x = xs, y = def$fun(xs, p, g$const[[1]]), stringsAsFactors = FALSE)
  }))
  pl <- rbind(data.frame(panel = "S/F", curve = dat$curve, x = dat$sf, y = dat$y, stringsAsFactors = FALSE),
              data.frame(panel = "time", curve = dat$curve, x = dat$time, y = dat$y, stringsAsFactors = FALSE))
  plab <- c("S/F" = "Solvent-to-feed ratio S/F", time = paste0("Time (", time_unit, ")"))
  pl$panel <- factor(plab[pl$panel], levels = plab); fp <- fitc; fp$panel <- factor(plab[fp$panel], levels = plab)
  plt <- ggplot2::ggplot() +
    ggplot2::geom_line(data = fp, ggplot2::aes(x = .data[["x"]], y = .data[["y"]]), colour = "grey40", linetype = "dashed") +
    ggplot2::geom_line(data = pl, ggplot2::aes(x = .data[["x"]], y = .data[["y"]], colour = .data[["curve"]]), linewidth = 0.6) +
    ggplot2::geom_point(data = pl, ggplot2::aes(x = .data[["x"]], y = .data[["y"]], colour = .data[["curve"]]), size = 2.2) +
    ggplot2::facet_wrap(~panel, scales = "free_x") +
    ggplot2::labs(title = "Two-flow-rate regime test", subtitle = paste0("Verdict: ", verdict, "; SSE(time)/SSE(S/F) = ", signif(R, 3)),
                  x = NULL, y = "Yield", colour = "Curve") +
    ggplot2::theme_bw()
  structure(list(verdict = verdict, leaning = leaning, scaleup = scaleup, explanation = explanation,
                 stats = stats_tab, sse_ratio = R, initial = init, initial_exponent = n_exp, ys_extrapolated = ys0,
                 data = dat, fit_curves = fitc, fits = list(sf = doms$sf$fit, time = doms$time$fit), model = model,
                 alpha = alpha, ratio_min = ratio_min, ratio_strong = ratio_strong, messages = unique(msgs), plot = plt, call = match.call()),
            class = c("kin_regime", "list"))
}

#' @export
print.kin_regime <- function(x, ...) {
  cat("Two-flow-rate regime test (model: ", x$model, ")\n", sep = "")
  cat("Verdict: ", x$verdict, if (identical(x$verdict, "mixed")) paste0(" (leaning: ", x$leaning, ")"), "\n", sep = "")
  cat(strwrap(x$explanation, prefix = "  "), sep = "\n")
  print(x$stats, digits = 4, row.names = FALSE)
  cat("SSE(time)/SSE(S/F) =", signif(x$sse_ratio, 4), "| initial-slope exponent n =", signif(x$initial_exponent, 3), "\n")
  if (length(x$messages)) cat("Messages:\n", paste0("  - ", x$messages, collapse = "\n"), "\n")
  invisible(x)
}
