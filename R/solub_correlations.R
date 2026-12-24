#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Semi-empirical density-based solubility correlations for user data + engine calibration
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# All correlations are fitted on the MOLE-FRACTION basis (y = solute mole fraction, mol/mol), i.e. the
# same basis as chrastil_db() / chrastil_fit() and the predictive engines (CSP, openCOSMO-RS-Phi,
# Makarov ML). rho is the CO2 density in g/L (= kg/m3) from co2dens() (Span-Wagner by default, the
# basis of the bundled Chrastil database). Every model is linear in its parameters once written for
# ln y, so all of them are fitted by ordinary least squares on ln y (lm on internally rescaled
# columns for numerical conditioning; coefficients and standard errors are mapped back to the
# physical scale). Pressures in bar, temperatures in K.

utils::globalVariables(".data")   # ggplot2 data-mask pronoun used in solub_corr_compare()

# ---- model registry ------------------------------------------------------------------------------
# Each entry: coefficient names, a design builder (columns in the coefficient order) and an offset
# (known part of ln y, e.g. -ln P for the MST / Bartle forms), an equation string, a reference.
.sc_models <- function() {
  list(
    chrastil = list(
      coef = c("k", "A", "B"), needs_x = FALSE,
      X = function(d) cbind(k = log(d$rho), A = 1 / d$T, B = 1),
      offset = function(d) 0,
      eq = "ln y = k ln(rho) + A/T + B",
      ref = "Chrastil, J. (1982) J. Phys. Chem. 86, 3016-3021 (mol/mol form: Chrastil revisited, J. Supercrit. Fluids 168 (2021) 105065)"),
    chrastil_cs = list(
      coef = c("k", "A", "B", "C"), needs_x = TRUE,
      X = function(d) cbind(k = log(d$rho), A = 1 / d$T, B = 1, C = log(d$x_cs)),
      offset = function(d) 0,
      eq = "ln y = k ln(rho) + A/T + B + C ln(x_cs)",
      ref = "Gonzalez, J.C., Vieytes, M.R., Botana, A.M., Vieites, J.M., Botana, L.M. (2001) J. Chromatogr. A 910, 119-125"),
    del_valle_aguilera = list(
      coef = c("k", "a", "b", "c"), needs_x = FALSE,
      X = function(d) cbind(k = log(d$rho), a = 1, b = 1 / d$T, c = 1 / d$T^2),
      offset = function(d) 0,
      eq = "ln y = k ln(rho) + a + b/T + c/T^2",
      ref = "del Valle, J.M., Aguilera, J.M. (1988) Ind. Eng. Chem. Res. 27, 1551-1553"),
    adachi_lu = list(
      coef = c("e0", "e1", "e2", "A", "B"), needs_x = FALSE,
      X = function(d) { L <- log(d$rho); cbind(e0 = L, e1 = d$rho * L, e2 = d$rho^2 * L, A = 1 / d$T, B = 1) },
      offset = function(d) 0,
      eq = "ln y = (e0 + e1 rho + e2 rho^2) ln(rho) + A/T + B",
      ref = "Adachi, Y., Lu, B.C.-Y. (1983) Fluid Phase Equilib. 14, 147-156"),
    mst = list(
      coef = c("A", "B", "C"), needs_x = FALSE, x_coef = "D",
      X = function(d) cbind(A = 1 / d$T, B = d$rho / d$T, C = 1),
      Xx = function(d) cbind(D = d$x_cs / d$T),
      offset = function(d) -log(d$P),
      eq = "T ln(y P) = A + B rho + C T",
      eq_x = "T ln(y P) = A + B rho + C T + D x_cs",
      ref = "Mendez-Santiago, J., Teja, A.S. (1999) Fluid Phase Equilib. 158-160, 501-510; co-solvent term: Sauceau, M., Letourneau, J.-J., Richon, D., Fages, J. (2003) Fluid Phase Equilib. 208, 99-113"),
    bartle = list(
      coef = c("A", "B", "C"), needs_x = FALSE,
      X = function(d) cbind(A = 1, B = 1 / d$T, C = d$rho - 700),
      offset = function(d) -log(d$P / 1),
      eq = "ln(y P / 1 bar) = A + B/T + C (rho - 700)",
      ref = "Bartle, K.D., Clifford, A.A., Jafar, S.A., Shilstone, G.F. (1991) J. Phys. Chem. Ref. Data 20, 713-756"),
    kumar_johnston = list(
      coef = c("a", "b", "c"), needs_x = FALSE,
      X = function(d) cbind(a = 1, b = d$rho, c = 1 / d$T),
      offset = function(d) 0,
      eq = "ln y = a + b rho + c/T",
      ref = "Kumar, S.K., Johnston, K.P. (1988) J. Supercrit. Fluids 1, 15-22")
  )
}

#' @title Names of the available semi-empirical solubility correlations
#' @description Lists the model keys accepted by \code{\link{solub_corr_fit}} with their equation
#'   (mole-fraction basis, \eqn{\rho} in g/L, \eqn{T} in K, \eqn{P} in bar) and reference.
#' @return A \code{data.frame} with columns \code{model}, \code{equation}, \code{n_par},
#'   \code{needs_cosolvent} and \code{reference}.
#' @seealso \code{\link{solub_corr_fit}}
#' @export
solub_corr_models <- function() {
  m <- .sc_models()
  data.frame(model = names(m),
             equation = vapply(m, function(z) if (!is.null(z$eq_x)) paste0(z$eq, "  [+ D x_cs/T with co-solvent: ", z$eq_x, "]") else z$eq, ""),
             n_par = vapply(m, function(z) length(z$coef), 1L),
             needs_cosolvent = vapply(m, function(z) z$needs_x, TRUE),
             reference = vapply(m, function(z) z$ref, ""),
             stringsAsFactors = FALSE, row.names = NULL)
}

# ---- data preparation ----------------------------------------------------------------------------
.sc_pick <- function(d, cands) { hit <- intersect(cands, names(d)); if (length(hit)) hit[1] else NULL }

# CO2 density (g/L) at each (T [K], P [bar]); unique states only; one summary warning for any
# Span-Wagner -> Bender fallbacks (sub-critical temperatures).
.sc_rho <- function(T, P, eos = "spanwagner") {
  key <- paste(signif(T, 10), signif(P, 10))
  u <- !duplicated(key)
  nwarn <- 0L
  r <- withCallingHandlers(
    mapply(function(p, t) unname(co2dens(p, t - 273.15, "g/L", eos)[["rho"]]), P[u], T[u]),
    warning = function(w) { nwarn <<- nwarn + 1L; invokeRestart("muffleWarning") })
  if (nwarn) warning(sprintf("CO2 density: %d state(s) outside the Span-Wagner range used Bender instead.", nwarn),
                     call. = FALSE)
  unname(r[match(key, key[u])])
}

# Normalise user data to T (K), P (bar), y, x_cs, rho (g/L).
.sc_prep <- function(data, T_unit = "K", eos = "spanwagner", need_y = TRUE) {
  d <- as.data.frame(data)
  if (!nrow(d)) stop("`data` has no rows.", call. = FALSE)
  tc <- .sc_pick(d, c("T", "T_K", "temp_K", "temp"))
  if (is.null(tc) && "temp_C" %in% names(d)) { tc <- "temp_C"; T_unit <- "C" }
  if (is.null(tc)) stop("`data` needs a temperature column ('T', 'T_K', 'temp' or 'temp_C').", call. = FALSE)
  pc <- .sc_pick(d, c("P", "P_bar", "pres", "pres_bar"))
  if (is.null(pc)) stop("`data` needs a pressure column in bar ('P', 'P_bar', 'pres' or 'pres_bar').", call. = FALSE)
  Tk <- as.numeric(d[[tc]]); if (T_unit == "C") Tk <- Tk + 273.15
  out <- data.frame(T = Tk, P = as.numeric(d[[pc]]))
  if (need_y) {
    yc <- .sc_pick(d, c("y", "y2", "mole_frac", "y_molmol"))
    if (is.null(yc)) stop("`data` needs a mole-fraction solubility column ('y', 'y2', 'mole_frac' or 'y_molmol').", call. = FALSE)
    out$y <- as.numeric(d[[yc]])
  }
  xc <- .sc_pick(d, c("x_cs", "x"))
  out$x_cs <- if (is.null(xc)) 0 else as.numeric(d[[xc]])
  out$x_cs[is.na(out$x_cs)] <- 0
  if ("rho" %in% names(d)) out$rho <- as.numeric(d$rho) else out$rho <- NA_real_
  ok <- is.finite(out$T) & is.finite(out$P) & out$T > 0 & out$P > 0
  if (need_y) ok <- ok & is.finite(out$y) & out$y > 0 & out$y < 1
  if (any(!ok)) {
    if (need_y) message(sprintf("solub_corr: dropped %d row(s) with missing/non-positive T, P or y.", sum(!ok)))
    else stop("All temperatures and pressures must be finite and positive.", call. = FALSE)
    out <- out[ok, , drop = FALSE]
    if (!nrow(out)) stop("No valid data points (need finite T, P > 0 and 0 < y < 1).", call. = FALSE)
  }
  miss <- !is.finite(out$rho)
  if (any(miss)) out$rho[miss] <- .sc_rho(out$T[miss], out$P[miss], eos)
  if (any(!is.finite(out$rho) | out$rho <= 0)) stop("Could not compute a positive CO2 density for every point.", call. = FALSE)
  out
}

# ---- fitting -------------------------------------------------------------------------------------

#' @title Fit a semi-empirical solubility correlation to measured scCO2 data
#'
#' @description Fits one of the standard density-based correlations to the user's own measured
#'   solubilities (pure CO2 or CO2 + co-solvent) by least squares on \eqn{\ln y}. All models are
#'   written for the solute \strong{mole fraction} \eqn{y} (mol/mol, the basis of
#'   \code{\link{chrastil_db}} and of the predictive engines); \eqn{\rho} is the CO2 density in
#'   g/L (= kg/m3), \eqn{T} in K and \eqn{P} in bar.
#'
#' @details Implemented forms (all linear in their parameters for \eqn{\ln y}):
#'   \describe{
#'     \item{\code{"chrastil"}}{\eqn{\ln y = k\ln\rho + A/T + B} (Chrastil 1982, mol/mol form of
#'       "Chrastil revisited" 2021; identical to \code{\link{chrastil_fit}} with \code{S = y}).}
#'     \item{\code{"chrastil_cs"}}{\eqn{\ln y = k\ln\rho + A/T + B + C\ln x_{cs}} - the
#'       mass-action-law co-solvent extension of Chrastil by Gonzalez et al. (2001), written here
#'       with the co-solvent mole fraction \eqn{x_{cs}} (mol/mol, solute-free) as the entrainer
#'       concentration. A mass fraction can be supplied instead: when it is proportional to the mole
#'       fraction only \eqn{B} changes. Every point needs \eqn{x_{cs} > 0}.}
#'     \item{\code{"del_valle_aguilera"}}{\eqn{\ln y = k\ln\rho + a + b/T + c/T^2} (del Valle and
#'       Aguilera 1988). The original is on a g/L basis; on that basis
#'       \eqn{k_{g/L} = k + 1} and \eqn{a_{g/L} = a + \ln(MW/44.01)}.}
#'     \item{\code{"adachi_lu"}}{\eqn{\ln y = (e_0 + e_1\rho + e_2\rho^2)\ln\rho + A/T + B} (Adachi
#'       and Lu 1983: density-dependent association number).}
#'     \item{\code{"mst"}}{\eqn{T\ln(yP) = A + B\rho + CT} (Mendez-Santiago and Teja 1999, \eqn{P} in
#'       bar). When the data carry a co-solvent (\code{x_cs} not all zero) the linear co-solvent term
#'       \eqn{+ D\,x_{cs}} is added, following the co-solvent-extended density models of Sauceau
#'       et al. (2003); set \code{cosolvent_term = FALSE} to suppress it. The model is fitted on
#'       \eqn{\ln y = (A + B\rho + Dx_{cs})/T + C - \ln P} (least squares on \eqn{\ln y}, not on
#'       \eqn{T\ln(yP)} as in the original paper; noise-free data give identical coefficients).}
#'     \item{\code{"bartle"}}{\eqn{\ln(yP/P_{ref}) = A + B/T + C(\rho - \rho_{ref})},
#'       \eqn{P_{ref} = 1} bar, \eqn{\rho_{ref} = 700} kg/m3 (Bartle et al. 1991).}
#'     \item{\code{"kumar_johnston"}}{\eqn{\ln y = a + b\rho + c/T} (Kumar and Johnston 1988; with a
#'       single isotherm the \eqn{c/T} term is not identifiable and the original isothermal form
#'       \eqn{\ln y = a + b\rho} is fitted).}
#'   }
#'   The Sovova (2001) correlation is not implemented: its exact form could not be established
#'   reliably from the available sources.
#'
#'   \strong{Density.} \eqn{\rho} is the pure-CO2 density from \code{\link{co2dens}} (Span-Wagner by
#'   default; sub-critical states fall back to Bender with a warning). With a co-solvent the
#'   \emph{pure-CO2} density at the same \eqn{T, P} is used (the usual convention when the
#'   co-solvent fraction is small); supply a \code{rho} column (g/L) to use measured or mixture
#'   densities instead.
#'
#'   \strong{Identifiability.} Terms that the data cannot resolve (e.g. \eqn{A/T} with a single
#'   isotherm, \eqn{C\ln x_{cs}} with a single co-solvent level) are fixed at zero with a warning.
#'
#' @param data A \code{data.frame} with temperature (\code{T}, \code{T_K}, \code{temp} - unit set by
#'   \code{T_unit} - or \code{temp_C}), pressure in bar (\code{P}, \code{P_bar}, \code{pres} or
#'   \code{pres_bar}), mole-fraction solubility (\code{y}, \code{y2}, \code{mole_frac} or
#'   \code{y_molmol}), and optionally the co-solvent mole (or mass) fraction (\code{x_cs} or
#'   \code{x}) and the density \code{rho} (g/L). A subset of \code{\link{solubility_source_data}()}
#'   (columns \code{T_K}, \code{P_bar}, \code{y}) can be passed directly.
#' @param model One of \code{"chrastil"}, \code{"chrastil_cs"}, \code{"del_valle_aguilera"},
#'   \code{"adachi_lu"}, \code{"mst"}, \code{"bartle"}, \code{"kumar_johnston"} (see
#'   \code{\link{solub_corr_models}}).
#' @param T_unit Unit of the temperature column: \code{"K"} (default) or \code{"C"}.
#' @param eos CO2 density EoS for \code{\link{co2dens}}: \code{"spanwagner"} (default) or \code{"bender"}.
#' @param cosolvent_term For \code{"mst"} only: add the \eqn{D x_{cs}} term? \code{NULL} (default)
#'   adds it when the data contain non-zero \code{x_cs}.
#' @param ... Unused.
#'
#' @return An object of class \code{"solub_corr"}: a \code{list} with \code{model}, \code{equation},
#'   \code{reference}, \code{coefficients} (named), \code{se} (standard errors), \code{vcov},
#'   \code{aard} (% on \eqn{y}), \code{r2} (on \eqn{\ln y}), \code{aic} (Gaussian on \eqn{\ln y};
#'   comparable across models fitted to the same data), \code{n}, \code{n_par}, \code{range}
#'   (fitted \code{T}, \code{P}, \code{rho}, \code{x_cs} ranges), \code{data} (the points with
#'   \code{rho}, \code{y_fit}, \code{resid_ln}, \code{rel_dev}), \code{residuals} (\eqn{\ln y}
#'   residuals), \code{eos} and \code{predict}, a function \code{(T, P, x_cs = 0, rho = NULL)}
#'   returning \eqn{y} (see also \code{\link{solub_corr_predict}}).
#'
#' @references
#' Chrastil, J. (1982) Solubility of solids and liquids in supercritical gases. \emph{J. Phys. Chem.}
#'   86, 3016-3021.
#'
#' Gonzalez, J.C., Vieytes, M.R., Botana, A.M., Vieites, J.M., Botana, L.M. (2001) Modified mass action
#'   law-based model to correlate the solubility of solids and liquids in entrained supercritical carbon
#'   dioxide. \emph{J. Chromatogr. A} 910, 119-125.
#'
#' del Valle, J.M., Aguilera, J.M. (1988) An improved equation for predicting the solubility of
#'   vegetable oils in supercritical CO2. \emph{Ind. Eng. Chem. Res.} 27, 1551-1553.
#'
#' Adachi, Y., Lu, B.C.-Y. (1983) Supercritical fluid extraction with carbon dioxide and ethylene.
#'   \emph{Fluid Phase Equilib.} 14, 147-156.
#'
#' Mendez-Santiago, J., Teja, A.S. (1999) The solubility of solids in supercritical fluids.
#'   \emph{Fluid Phase Equilib.} 158-160, 501-510.
#'
#' Sauceau, M., Letourneau, J.-J., Richon, D., Fages, J. (2003) Enhanced density-based models for solid
#'   compound solubilities in supercritical carbon dioxide with cosolvents. \emph{Fluid Phase Equilib.}
#'   208, 99-113.
#'
#' Bartle, K.D., Clifford, A.A., Jafar, S.A., Shilstone, G.F. (1991) Solubilities of solids and liquids of
#'   low volatility in supercritical carbon dioxide. \emph{J. Phys. Chem. Ref. Data} 20, 713-756.
#'
#' Kumar, S.K., Johnston, K.P. (1988) Modelling the solubility of solids in supercritical fluids with
#'   density as the independent variable. \emph{J. Supercrit. Fluids} 1, 15-22.
#'
#' @examples
#' \dontrun{
#' d <- solubility_source_data()
#' fl <- d[which(d$matched_name == "Fluoranthene" & is.na(d$cosolvent)), c("T_K", "P_bar", "y")]
#' fit <- solub_corr_fit(fl, "mst")
#' fit$coefficients; fit$aard
#' solub_corr_predict(fit, T = 318.15, P = c(150, 250, 450))
#' }
#' @seealso \code{\link{solub_corr_compare}}, \code{\link{solub_corr_predict}},
#'   \code{\link{chrastil_fit}}, \code{\link{solub_calibrate}}
#' @export
solub_corr_fit <- function(data, model = c("chrastil", "chrastil_cs", "del_valle_aguilera", "adachi_lu",
                                           "mst", "bartle", "kumar_johnston"),
                           T_unit = c("K", "C"), eos = c("spanwagner", "bender"),
                           cosolvent_term = NULL, ...) {
  model <- match.arg(model); T_unit <- match.arg(T_unit); eos <- match.arg(eos)
  spec <- .sc_models()[[model]]
  d <- .sc_prep(data, T_unit, eos)
  has_x <- any(d$x_cs > 0)
  if (spec$needs_x) {
    if (!has_x || any(d$x_cs <= 0))
      stop(sprintf("Model '%s' needs a positive co-solvent fraction 'x_cs' for every point.", model), call. = FALSE)
  }
  use_x <- model == "mst" && (if (is.null(cosolvent_term)) has_x else isTRUE(cosolvent_term))
  X <- spec$X(d)
  if (use_x) X <- cbind(X, spec$Xx(d))
  cn <- colnames(X); p <- ncol(X)
  if (nrow(d) <= p) stop(sprintf("Model '%s' has %d parameters but only %d valid points.", model, p, nrow(d)), call. = FALSE)

  # Rescale columns (max |value| = 1) for conditioning; map back afterwards.
  sc <- apply(X, 2, function(v) { m <- max(abs(v)); if (m > 0) m else 1 })
  Xs <- sweep(X, 2, sc, "/")
  off <- rep_len(spec$offset(d), nrow(d))
  df <- data.frame(lny = log(d$y), off = off, Xs, check.names = FALSE)
  names(df)[-(1:2)] <- paste0("v", seq_len(p))
  fml <- stats::as.formula(paste("lny ~ 0 +", paste(paste0("v", seq_len(p)), collapse = " + "), "+ offset(off)"))
  fit <- stats::lm(fml, data = df)
  cs <- stats::coef(fit)
  na <- is.na(cs)
  if (any(na)) {
    warning(sprintf("Model '%s': term(s) %s not identifiable from these data (e.g. a single isotherm / co-solvent level); fixed at 0.",
                    model, paste(cn[na], collapse = ", ")), call. = FALSE)
    cs[na] <- 0
  }
  coefs <- stats::setNames(unname(cs / sc), cn)
  V <- matrix(NA_real_, p, p, dimnames = list(cn, cn))
  vc <- tryCatch(suppressWarnings(stats::vcov(fit, complete = FALSE)), error = function(e) NULL)
  if (!is.null(vc)) {
    keep <- which(!na)
    V[keep, keep] <- vc / outer(sc[keep], sc[keep])
  }
  se <- sqrt(pmax(diag(V), 0)); names(se) <- cn

  lnfit <- as.numeric(X %*% coefs) + off
  y_fit <- exp(lnfit)
  d$y_fit <- y_fit; d$resid_ln <- log(d$y) - lnfit; d$rel_dev <- (y_fit - d$y) / d$y
  ss_res <- sum(d$resid_ln^2); ss_tot <- sum((log(d$y) - mean(log(d$y)))^2)
  n <- nrow(d); k_eff <- sum(!na)
  rng <- list(T = range(d$T), P = range(d$P), rho = range(d$rho), x_cs = range(d$x_cs))

  pred <- local({
    spec <- spec; coefs <- coefs; use_x <- use_x; eos <- eos
    function(T, P, x_cs = 0, rho = NULL) {
      n <- max(length(T), length(P), length(x_cs))
      nd <- data.frame(T = rep_len(as.numeric(T), n), P = rep_len(as.numeric(P), n),
                       x_cs = rep_len(as.numeric(x_cs), n))
      nd$rho <- if (is.null(rho)) .sc_rho(nd$T, nd$P, eos) else rep_len(as.numeric(rho), n)
      if (spec$needs_x && any(!(nd$x_cs > 0))) stop("This model needs x_cs > 0.", call. = FALSE)
      Xn <- spec$X(nd); if (use_x) Xn <- cbind(Xn, spec$Xx(nd))
      exp(as.numeric(Xn %*% coefs) + rep_len(spec$offset(nd), n))
    }
  })

  structure(list(
    model = model,
    equation = if (use_x) spec$eq_x else spec$eq,
    reference = spec$ref,
    coefficients = coefs, se = se, vcov = V,
    aard = 100 * mean(abs(d$rel_dev)),
    r2 = if (ss_tot > 0) 1 - ss_res / ss_tot else NA_real_,
    aic = n * log(ss_res / n) + 2 * (k_eff + 1),
    n = n, n_par = k_eff, range = rng, data = d, residuals = d$resid_ln,
    cosolvent_term = use_x, eos = eos, units = c(T = "K", P = "bar", rho = "g/L (kg/m3)", y = "mol/mol"),
    lm = fit, predict = pred), class = "solub_corr")
}

#' @title Print a fitted solubility correlation
#' @param x A \code{"solub_corr"} object from \code{\link{solub_corr_fit}}.
#' @param ... Unused.
#' @return \code{x}, invisibly.
#' @export
print.solub_corr <- function(x, ...) {
  cat(sprintf("Solubility correlation '%s' (mole-fraction basis)\n  %s\n", x$model, x$equation))
  tab <- data.frame(estimate = x$coefficients, std_error = x$se)
  print(signif(tab, 5))
  cat(sprintf("  n = %d, AARD = %.2f %%, R2(ln y) = %.4f, AIC = %.2f\n", x$n, x$aard, x$r2, x$aic))
  cat(sprintf("  fitted range: T %.1f-%.1f K, P %.1f-%.1f bar, rho %.0f-%.0f g/L%s\n",
              x$range$T[1], x$range$T[2], x$range$P[1], x$range$P[2], x$range$rho[1], x$range$rho[2],
              if (any(x$range$x_cs > 0)) sprintf(", x_cs %.4g-%.4g", x$range$x_cs[1], x$range$x_cs[2]) else ""))
  invisible(x)
}

# ---- prediction ----------------------------------------------------------------------------------

#' @title Predict solubility from a fitted correlation, flagging extrapolation
#' @description Evaluates a \code{\link{solub_corr_fit}} correlation at new conditions and flags
#'   every point outside the fitted temperature, pressure, density or co-solvent range.
#' @param fit A \code{"solub_corr"} object.
#' @param T Temperature(s) (unit \code{T_unit}).
#' @param P Pressure(s) in bar (recycled with \code{T}).
#' @param x_cs Co-solvent fraction(s) (same basis as in the fit; default 0 = pure CO2).
#' @param rho Optional CO2 density (g/L); computed with \code{\link{co2dens}} (the fit's EoS) when \code{NULL}.
#' @param T_unit \code{"K"} (default) or \code{"C"}.
#' @return A \code{data.frame} with \code{T} (K), \code{P} (bar), \code{x_cs}, \code{rho} (g/L),
#'   \code{y} (predicted mole fraction), \code{in_range} (logical) and \code{flag} (which variables
#'   are outside the fitted range; \code{""} when inside).
#' @seealso \code{\link{solub_corr_fit}}
#' @export
solub_corr_predict <- function(fit, T, P, x_cs = 0, rho = NULL, T_unit = c("K", "C")) {
  if (!inherits(fit, "solub_corr")) stop("`fit` must come from solub_corr_fit().", call. = FALSE)
  T_unit <- match.arg(T_unit)
  n <- max(length(T), length(P), length(x_cs), if (is.null(rho)) 0L else length(rho))
  Tk <- rep_len(as.numeric(T), n); if (T_unit == "C") Tk <- Tk + 273.15
  P <- rep_len(as.numeric(P), n); x_cs <- rep_len(as.numeric(x_cs), n)
  r <- if (is.null(rho)) .sc_rho(Tk, P, fit$eos) else rep_len(as.numeric(rho), n)
  y <- fit$predict(Tk, P, x_cs, r)
  out_of <- function(v, rg) { tol <- 1e-9 * max(1, abs(rg)); v < rg[1] - tol | v > rg[2] + tol }
  fl <- cbind(T = out_of(Tk, fit$range$T), P = out_of(P, fit$range$P),
              rho = out_of(r, fit$range$rho), x_cs = out_of(x_cs, fit$range$x_cs))
  flag <- apply(fl, 1, function(z) if (any(z)) paste(colnames(fl)[z], collapse = ",") else "")
  data.frame(T = Tk, P = P, x_cs = x_cs, rho = r, y = y, in_range = !apply(fl, 1, any),
             flag = paste0(ifelse(nzchar(flag), "outside fitted ", ""), flag), stringsAsFactors = FALSE)
}

#' @title Predict method for fitted solubility correlations
#' @param object A \code{"solub_corr"} object.
#' @param newdata Optional \code{data.frame} with temperature (K, or \code{temp_C}), pressure (bar)
#'   and optionally \code{x_cs} / \code{rho} columns (same names as accepted by
#'   \code{\link{solub_corr_fit}}). Defaults to the fitted data.
#' @param ... Passed to \code{\link{solub_corr_predict}} (e.g. \code{T_unit}).
#' @return The \code{data.frame} of \code{\link{solub_corr_predict}}.
#' @export
predict.solub_corr <- function(object, newdata = NULL, ...) {
  if (is.null(newdata)) {
    d <- object$data
    return(solub_corr_predict(object, d$T, d$P, d$x_cs, d$rho))
  }
  nd <- .sc_prep(newdata, "K", object$eos, need_y = FALSE)
  dots <- list(...)
  if (identical(dots$T_unit, "C") && !"temp_C" %in% names(newdata)) {
    nd$T <- nd$T + 273.15; nd$rho <- .sc_rho(nd$T, nd$P, object$eos)
  }
  solub_corr_predict(object, nd$T, nd$P, nd$x_cs, nd$rho)
}

# ---- comparison ----------------------------------------------------------------------------------

#' @title Fit and compare several solubility correlations on the same data
#' @description Fits each requested model with \code{\link{solub_corr_fit}}, ranks them by AARD and
#'   by AIC (both on the same \eqn{\ln y} data, so AIC is comparable) and draws a log-log parity plot
#'   and per-temperature isotherms (measured points + fitted curves).
#' @param data Measured data, as for \code{\link{solub_corr_fit}}.
#' @param models Character vector of model keys. \code{NULL} (default) uses every pure-CO2 model,
#'   plus \code{"chrastil_cs"} when every point has a positive co-solvent fraction.
#' @param T_unit,eos As for \code{\link{solub_corr_fit}}.
#' @param n_grid Number of pressure points per fitted isotherm curve.
#' @return A \code{list}: \code{table} (one row per model: \code{model}, \code{n}, \code{n_par},
#'   \code{aard}, \code{r2}, \code{aic}, \code{delta_aic}, \code{rank_aard}, \code{rank_aic},
#'   \code{equation}, \code{note} - fit warnings such as unidentifiable terms or density-EoS
#'   fallbacks), \code{fits} (named list of \code{"solub_corr"} objects), \code{errors}
#'   (models that failed, with the message), \code{parity} and \code{isotherms} (\code{ggplot}s).
#' @examples
#' \dontrun{
#' d <- solubility_source_data()
#' cf <- d[which(d$matched_name == "caffeine" & is.na(d$cosolvent)), c("T_K", "P_bar", "y")]
#' cmp <- solub_corr_compare(cf)
#' cmp$table; cmp$parity; cmp$isotherms
#' }
#' @seealso \code{\link{solub_corr_fit}}
#' @export
solub_corr_compare <- function(data, models = NULL, T_unit = c("K", "C"),
                               eos = c("spanwagner", "bender"), n_grid = 40) {
  T_unit <- match.arg(T_unit); eos <- match.arg(eos)
  d0 <- .sc_prep(data, T_unit, eos)   # compute density once; pass it on via `rho`
  if (is.null(models)) {
    models <- setdiff(names(.sc_models()), "chrastil_cs")
    if (all(d0$x_cs > 0)) models <- c(models, "chrastil_cs")
  }
  models <- unique(models)
  fits <- list(); errs <- character(0); notes <- character(0)
  for (m in models) {
    w <- character(0)
    f <- tryCatch(withCallingHandlers(suppressMessages(solub_corr_fit(d0, m, eos = eos)),
                                      warning = function(cnd) { w <<- c(w, conditionMessage(cnd)); invokeRestart("muffleWarning") }),
                  error = function(e) e)
    if (inherits(f, "error")) errs[m] <- conditionMessage(f) else { fits[[m]] <- f; notes[m] <- paste(w, collapse = " ") }
  }
  if (!length(fits)) stop("No model could be fitted: ", paste(names(errs), errs, sep = ": ", collapse = "; "), call. = FALSE)
  tab <- data.frame(model = names(fits),
                    n = vapply(fits, `[[`, 1L, "n"),
                    n_par = vapply(fits, `[[`, 1, "n_par"),
                    aard = vapply(fits, `[[`, 1, "aard"),
                    r2 = vapply(fits, `[[`, 1, "r2"),
                    aic = vapply(fits, `[[`, 1, "aic"),
                    equation = vapply(fits, `[[`, "", "equation"),
                    note = unname(notes[names(fits)]),
                    stringsAsFactors = FALSE, row.names = NULL)
  tab$delta_aic <- tab$aic - min(tab$aic)
  tab$rank_aard <- rank(tab$aard, ties.method = "min")
  tab$rank_aic <- rank(tab$aic, ties.method = "min")
  tab <- tab[order(tab$rank_aic, tab$rank_aard), c("model", "n", "n_par", "aard", "r2", "aic",
                                                    "delta_aic", "rank_aard", "rank_aic", "equation", "note")]
  rownames(tab) <- NULL

  # Parity data
  par_df <- do.call(rbind, lapply(names(fits), function(m)
    data.frame(model = m, measured = fits[[m]]$data$y, predicted = fits[[m]]$data$y_fit)))
  par_df$model <- factor(par_df$model, levels = tab$model)
  lims <- range(c(par_df$measured, par_df$predicted))
  parity <- ggplot2::ggplot(par_df, ggplot2::aes(x = .data$measured, y = .data$predicted, colour = .data$model)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey40") +
    ggplot2::geom_point(alpha = 0.75, size = 1.8) +
    ggplot2::scale_x_log10(limits = lims) + ggplot2::scale_y_log10(limits = lims) +
    ggplot2::labs(x = "Measured y (mol/mol)", y = "Correlated y (mol/mol)", colour = "Model",
                  title = "Parity (log-log)") +
    ggplot2::theme_bw()

  # Isotherms: one curve per (T, x_cs) group over that group's measured pressure range
  d0$group <- paste0(signif(d0$T, 5), " K", ifelse(d0$x_cs > 0, paste0(", x_cs=", signif(d0$x_cs, 3)), ""))
  grp <- unique(d0[, c("T", "x_cs", "group")])
  grid <- do.call(rbind, lapply(seq_len(nrow(grp)), function(i) {
    pr <- range(d0$P[d0$group == grp$group[i]])
    data.frame(T = grp$T[i], x_cs = grp$x_cs[i], group = grp$group[i],
               P = seq(pr[1], pr[2], length.out = n_grid))
  }))
  grid$rho <- .sc_rho(grid$T, grid$P, eos)
  curves <- do.call(rbind, lapply(names(fits), function(m)
    data.frame(grid, model = m, y = fits[[m]]$predict(grid$T, grid$P, grid$x_cs, grid$rho))))
  curves$model <- factor(curves$model, levels = tab$model)
  isotherms <- ggplot2::ggplot() +
    ggplot2::geom_line(data = curves, ggplot2::aes(x = .data$P, y = .data$y, colour = .data$group,
                                                   group = .data$group)) +
    ggplot2::geom_point(data = d0, ggplot2::aes(x = .data$P, y = .data$y, colour = .data$group), size = 1.6) +
    ggplot2::facet_wrap(~model) +
    ggplot2::scale_y_log10() +
    ggplot2::labs(x = "Pressure (bar)", y = "y (mol/mol)", colour = "Isotherm",
                  title = "Measured (points) vs correlated (lines)") +
    ggplot2::theme_bw()

  list(table = tab, fits = fits, errors = errs, parity = parity, isotherms = isotherms)
}

# ---- engine calibration --------------------------------------------------------------------------

# Resolve a Makarov (predict_solubility) solute: a bundled compound name -> its SMILES, else as given.
.sc_makarov_smiles <- function(solute) {
  od <- tryCatch(ocrsphi_data(), error = function(e) NULL)
  if (!is.null(od) && !is.null(od$meta$smiles)) {
    hit <- which(tolower(od$meta$compound) == tolower(solute))
    if (length(hit) && !is.na(od$meta$smiles[hit[1]]) && nzchar(od$meta$smiles[hit[1]])) return(od$meta$smiles[hit[1]])
  }
  solute
}

# Build an engine function (T, P, cosolvent, x) -> y for a named engine or a user function.
.sc_engine <- function(engine, solute, engine_args = list()) {
  if (is.function(engine)) {
    f <- engine
    return(list(name = "custom", fun = function(T, P, cosolvent = NULL, x = 0) {
      a <- c(list(T = T, P = P), engine_args)
      if (!is.null(cosolvent)) { a$cosolvent <- cosolvent; a$x <- x }
      as.numeric(do.call(f, a))
    }))
  }
  engine <- match.arg(tolower(engine), c("csp", "ocrsphi", "makarov"))
  if (is.null(solute) || length(solute) != 1L || is.na(solute) || !nzchar(solute))
    stop("`solute` must be a single compound name (CSP / openCOSMO-RS-Phi) or SMILES (Makarov).", call. = FALSE)
  switch(engine,
    csp = {
      if (is.null(.csp_match(solute, csp_dataset())))
        stop(sprintf("'%s' is not in the CSP database; see csp_compounds().", solute), call. = FALSE)
      list(name = "csp", fun = function(T, P, cosolvent = NULL, x = 0)
        do.call(csp_solubility, c(list(compound = solute, T = T, P = P, cosolvent = cosolvent, x = x), engine_args)))
    },
    ocrsphi = {
      if (is.na(.ocrsphi_resolve(solute)))
        stop(sprintf("'%s' is not in the openCOSMO-RS-Phi bundle; see ocrsphi_data()$meta$compound.", solute), call. = FALSE)
      list(name = "ocrsphi", fun = function(T, P, cosolvent = NULL, x = 0)
        do.call(ocrsphi_solubility, c(list(compound = solute, T = T, P = P, cosolvent = cosolvent, x = x), engine_args)))
    },
    makarov = {
      smi <- .sc_makarov_smiles(solute)
      list(name = "makarov", fun = function(T, P, cosolvent = NULL, x = 0)
        do.call(predict_solubility, c(list(solute = smi, temp = T, pres = P, cosolvent = cosolvent, x = x),
                                      engine_args))$mole_frac)
    })
}

#' @title Anchor a predictive solubility engine to measured point(s)
#'
#' @description COSMOquick-style calibration: evaluates a predictive engine at the measured state(s)
#'   and corrects it so that it reproduces the measurement(s). With one anchor point (or
#'   \code{method = "shift"}) a constant log-shift is applied,
#'   \deqn{\ln y_{cal} = \ln y_{eng} + \delta,\quad \delta = \overline{\ln y_{ref} - \ln y_{eng}},}
#'   so a single anchor is reproduced exactly. With three or more anchors (\code{method = "linear"},
#'   the default \code{"auto"} choice) an ln-linear correction
#'   \eqn{\ln y_{cal} = a + b\ln y_{eng}} is fitted by least squares, which also corrects a wrong
#'   pressure/temperature slope of the engine.
#'
#' @param engine \code{"csp"} (\code{\link{csp_solubility}}), \code{"ocrsphi"}
#'   (\code{\link{ocrsphi_solubility}}), \code{"makarov"} (\code{\link{predict_solubility}}), or a
#'   function \code{(T, P, ...)} returning mole fractions (called with \code{cosolvent}/\code{x} only
#'   when a co-solvent is given).
#' @param solute Compound name for \code{"csp"}/\code{"ocrsphi"} (must be in \code{\link{csp_compounds}()}
#'   / \code{ocrsphi_data()$meta}); a SMILES or a bundled openCOSMO-RS-Phi compound name for
#'   \code{"makarov"}. Ignored for a function engine.
#' @param T_ref Measured temperature(s), K.
#' @param P_ref Measured pressure(s), bar (recycled with \code{T_ref}).
#' @param y_ref Measured mole-fraction solubility(ies).
#' @param cosolvent,x Optional co-solvent name(s)/SMILES and mole fraction(s) of the measurement,
#'   passed to the engine; also the default for later predictions.
#' @param method \code{"auto"} (shift for fewer than 3 anchors, else linear), \code{"shift"} or
#'   \code{"linear"}.
#' @param engine_args Named list of extra arguments for the engine (e.g. \code{list(model = "2019")}
#'   for CSP, \code{list(Tm = 400)} for Makarov).
#'
#' @return An object of class \code{"solub_calib"}: a \code{list} with \code{engine}, \code{solute},
#'   \code{method}, \code{correction} (\code{c(a, b)}; \code{b = 1} for a shift, \code{a} then being
#'   \eqn{\delta}), \code{anchors} (\code{T}, \code{P}, \code{y_ref}, \code{y_engine}, \code{y_cal}),
#'   \code{aard_anchor_before}/\code{aard_anchor_after} (%) and \code{predict}, a function
#'   \code{(T, P, cosolvent, x)} returning a \code{data.frame} with \code{T}, \code{P},
#'   \code{y_engine} and the calibrated \code{y}.
#' @examples
#' \dontrun{
#' cal <- solub_calibrate("csp", "FLUORANTHENE", T_ref = 328.15, P_ref = 200, y_ref = 3.1e-4)
#' cal$predict(T = 328.15, P = c(120, 200, 300))
#' }
#' @seealso \code{\link{solub_corr_fit}} for correlating a full data set.
#' @export
solub_calibrate <- function(engine, solute = NULL, T_ref, P_ref, y_ref, cosolvent = NULL, x = 0,
                            method = c("auto", "shift", "linear"), engine_args = list()) {
  method <- match.arg(method)
  eng <- .sc_engine(engine, solute, engine_args)
  n <- max(length(T_ref), length(P_ref), length(y_ref))
  T_ref <- rep_len(as.numeric(T_ref), n); P_ref <- rep_len(as.numeric(P_ref), n); y_ref <- rep_len(as.numeric(y_ref), n)
  if (any(!is.finite(y_ref) | y_ref <= 0)) stop("`y_ref` must be positive mole fractions.", call. = FALSE)
  y_eng <- as.numeric(eng$fun(T_ref, P_ref, cosolvent, x))
  bad <- !is.finite(y_eng) | y_eng <= 0
  if (all(bad)) stop(sprintf("Engine '%s' returned no valid prediction at the anchor point(s).", eng$name), call. = FALSE)
  if (any(bad)) warning(sprintf("Engine '%s' failed at %d anchor point(s); they are ignored.", eng$name, sum(bad)), call. = FALSE)
  ok <- !bad
  le <- log(y_eng[ok]); lr <- log(y_ref[ok])
  if (method == "auto") method <- if (sum(ok) >= 3 && stats::sd(le) > 1e-6) "linear" else "shift"
  if (method == "linear") {
    if (sum(ok) < 3) stop("method = 'linear' needs at least 3 valid anchor points.", call. = FALSE)
    cf <- stats::coef(stats::lm(lr ~ le)); corr <- c(a = unname(cf[1]), b = unname(cf[2]))
    if (!is.finite(corr[["b"]])) stop("Anchors do not span the engine's range; use method = 'shift'.", call. = FALSE)
    if (corr[["b"]] < 0.2 || corr[["b"]] > 5)
      warning(sprintf("Fitted slope b = %.3g is far from 1: the correction may extrapolate poorly.", corr[["b"]]), call. = FALSE)
  } else {
    corr <- c(a = mean(lr - le), b = 1)
  }
  apply_corr <- function(y) exp(corr[["a"]] + corr[["b"]] * log(y))
  y_cal <- rep(NA_real_, n); y_cal[ok] <- apply_corr(y_eng[ok])
  cs_def <- cosolvent; x_def <- x; f <- eng$fun
  predict_fun <- function(T, P, cosolvent = cs_def, x = x_def) {
    m <- max(length(T), length(P)); T <- rep_len(as.numeric(T), m); P <- rep_len(as.numeric(P), m)
    ye <- as.numeric(f(T, P, cosolvent, x))
    data.frame(T = T, P = P, y_engine = ye, y = ifelse(is.finite(ye) & ye > 0, apply_corr(ye), NA_real_))
  }
  structure(list(
    engine = eng$name, solute = solute, method = method, correction = corr,
    anchors = data.frame(T = T_ref, P = P_ref, y_ref = y_ref, y_engine = y_eng, y_cal = y_cal),
    aard_anchor_before = 100 * mean(abs(y_eng[ok] - y_ref[ok]) / y_ref[ok]),
    aard_anchor_after = 100 * mean(abs(y_cal[ok] - y_ref[ok]) / y_ref[ok]),
    cosolvent = cosolvent, x = x, predict = predict_fun), class = "solub_calib")
}

#' @title Predict with a calibrated engine
#' @param object A \code{"solub_calib"} object from \code{\link{solub_calibrate}}.
#' @param T Temperature(s), K.
#' @param P Pressure(s), bar.
#' @param ... Optional \code{cosolvent} / \code{x} overriding the calibration's.
#' @return A \code{data.frame} with \code{T}, \code{P}, \code{y_engine} and calibrated \code{y}.
#' @export
predict.solub_calib <- function(object, T, P, ...) object$predict(T, P, ...)

#' @title Print a calibrated engine
#' @param x A \code{"solub_calib"} object.
#' @param ... Unused.
#' @return \code{x}, invisibly.
#' @export
print.solub_calib <- function(x, ...) {
  cat(sprintf("Calibrated '%s' engine for %s (%s correction: ln y = %.4g + %.4g ln y_engine)\n",
              x$engine, if (is.null(x$solute)) "custom solute" else x$solute, x$method,
              x$correction[["a"]], x$correction[["b"]]))
  cat(sprintf("  %d anchor(s); AARD at anchors %.1f %% -> %.1f %%\n", nrow(x$anchors),
              x$aard_anchor_before, x$aard_anchor_after))
  invisible(x)
}
