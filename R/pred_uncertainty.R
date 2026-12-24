# =====================================================================================================
# EMPIRICAL PREDICTION INTERVALS for the package's property and solubility predictors.
#
# Every predictor (group-contribution property methods, the Chickos-Acree fusion GCM, the ML melting-point /
# vaporisation / Makarov solubility models, the Chrastil GCM, CSP-2021 and openCOSMO-RS-Phi) has a bundled
# set of validation residuals: predicted vs measured values for compounds with experimental data. An interval
# for a new prediction is the prediction shifted by the lower / upper quantiles of the SIGNED residuals of that
# method, on the scale where the errors are roughly homogeneous:
#
#   absolute     T (K) and Hansen parameters (MPa^0.5):     r = exp - pred           -> [v + q_lo, v + q_hi]
#   relative     Pc, Vc, VDW volume, dHvap, dHfus (%):      r = 100 (exp/pred - 1)   -> [v (1 + q_lo/100), v (1 + q_hi/100)]
#   log10        solubility (mole fraction):                r = log10(exp/pred)      -> [v 10^q_lo, v 10^q_hi]
#
# Signed quantiles carry the method's systematic bias into the interval (an under-predicting method gets an
# asymmetric band shifted upwards). Quantiles are weighted 1/n_c per compound so that a compound measured at 90
# (T, P) points does not dominate one measured at 5.
#
# Residual sources:
#   * GCM properties, Chrastil GCM, Chickos-Acree dHfus -> gcm_validation() (in-domain points only: categories
#     "Valid" + "High error"; "Missing atoms" / "Out of domain" / "Voided" / "Failed" are outside the method's
#     applicability domain, which the app already flags separately).
#   * ML Tm / dHvap / Makarov solubility                -> inst/extdata/properties/ml_validation.rds (held-out sets).
#   * openCOSMO-RS-Phi                                  -> ocrsphi_validation(): raw-solubility-route HOLDOUT points
#     and the Psat-route EXTERNAL points (compounds fitted to vapour pressure only), excluding "Fusion unknown" and
#     "Failed".
#   * CSP-2021                                          -> no residual set is bundled with the engine, so one is derived
#     from solubility_source_data() pure-CO2 points of compounds in csp_compounds() with experimental fusion data
#     (CSP parameters were fitted to Psat / liquid volume, not to these solubilities). Computing it takes ~1-2 min,
#     so it is cached in inst/extdata/properties/pred_uncertainty_residuals.rds (built by pred_uncertainty_build()).
#     The same file carries the Chickos-Acree reliability tier of every dHfus validation compound.
# =====================================================================================================

.pu_cache <- new.env(parent = emptyenv())
`%pu_or%` <- function(a, b) if (is.null(a)) b else a   # NULL default (base %||% needs R >= 4.4)

# Property -> error scale. Temperatures and HSP on an absolute scale, magnitudes spanning orders of magnitude on a
# relative scale, solubilities on log10.
.pu_scale_of <- function(property) {
  switch(property,
         Tb = , Tc = , Tm = , dD = , dP = , dHB = "absolute",
         Pc = , Vc = , VDW = , Hvap = , Hfus = "relative",
         solubility = "log10",
         NA_character_)
}

.pu_unit_of <- function(property) {
  switch(property, Tb = , Tc = , Tm = "K", dD = , dP = , dHB = "MPa^0.5", Pc = , Vc = , VDW = , Hvap = , Hfus = "%",
         solubility = "log10 units", "")
}

# Canonicalise user-facing property / method names.
.pu_canon_property <- function(property) {
  p <- as.character(property)[1]
  low <- tolower(p)
  if (low %in% c("solubility", "log10_solubility", "y", "y2", "s", "sol")) return("solubility")
  map <- c(tb = "Tb", tc = "Tc", tm = "Tm", pc = "Pc", vc = "Vc", vdw = "VDW", dd = "dD", dp = "dP", dhb = "dHB",
           hvap = "Hvap", hfus = "Hfus", dhvap = "Hvap", dhfus = "Hfus")
  if (low %in% names(map)) return(unname(map[[low]]))
  p
}

.pu_canon_method <- function(method, property) {
  m <- as.character(method)[1]; low <- tolower(gsub("[^A-Za-z0-9]", "", m))
  if (property == "solubility") {
    if (low %in% c("makarov", "predictsolubility", "ml", "makarovml", "timl")) return("makarov")
    if (low %in% c("csp", "csp21", "csp2021", "cspsolubility", "cosmosacphi")) return("csp")
    if (low %in% c("ocrsphi", "opencosmorsphi", "ocrsphisolubility")) return("ocrsphi")
    if (low %in% c("ocrsphiraw", "ocrsphiziniraw")) return("ocrsphi_raw")
    if (low %in% c("ocrsphipsat", "ocrsphi4parpsat")) return("ocrsphi_psat")
    if (low %in% c("chrastil", "chrastilgcm", "gcmchrastil")) return("CHRASTIL")
    return(m)
  }
  if (property == "Tm" && low %in% c("gcmmp", "ml", "mp", "bradley", "bradleyml")) return("gcm_mp")
  if (property == "Hvap" && low %in% c("gcmhvap", "ml", "hvapml")) return("gcm_hvap")
  if (property == "Hfus" && low %in% c("chickosfus", "gcmfusion", "chickos", "chickosacree")) return("CHICKOS_FUS")
  m
}

# ---- auxiliary cached residual data (CSP residuals + dHfus tiers) ----------------------------------------
.pu_aux_path <- function() {
  f <- system.file("extdata", "properties", "pred_uncertainty_residuals.rds", package = "supeRcrit")
  if (!nzchar(f)) f <- file.path("inst", "extdata", "properties", "pred_uncertainty_residuals.rds")   # dev fallback
  f
}

.pu_aux <- function() {
  if (is.null(.pu_cache$aux)) {
    f <- .pu_aux_path()
    .pu_cache$aux <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) list()) else list()
  }
  .pu_cache$aux
}

.pu_ml <- function() {
  if (is.null(.pu_cache$ml)) {
    f <- system.file("extdata", "properties", "ml_validation.rds", package = "supeRcrit")
    if (!nzchar(f)) f <- file.path("inst", "extdata", "properties", "ml_validation.rds")
    .pu_cache$ml <- if (file.exists(f)) readRDS(f) else list()
  }
  .pu_cache$ml
}

.pu_gcm <- function() {
  if (is.null(.pu_cache$gcm)) .pu_cache$gcm <- suppressWarnings(gcm_validation()) %pu_or% list()
  .pu_cache$gcm
}

.pu_ocr <- function() {
  if (is.null(.pu_cache$ocr)) .pu_cache$ocr <- suppressWarnings(ocrsphi_validation()) %pu_or% list()
  .pu_cache$ocr
}

#' Derive the CSP-2021 solubility residual set from the bundled source data (slow; ~1-2 min)
#'
#' Evaluates \code{\link{csp_solubility}} at every pure-CO2, solid-fluid (\code{phase} = SFV or unspecified)
#' measurement in \code{\link{solubility_source_data}} whose solute resolves to a \code{\link{csp_compounds}}
#' entry with CSP-2021 parameters and complete EXPERIMENTAL fusion data (Tm, dHfus, solid volume).
#' @param model CSP model, \code{"2021"} (default, the one the app uses) or \code{"2019"}.
#' @return data.frame: compound, source, T_K, P_bar, experimental, predicted (both log10 mole fraction).
#' @keywords internal
#' @noRd
.pu_csp_residuals_compute <- function(model = "2021") {
  s <- solubility_source_data()
  s <- s[is.na(s$cosolvent) & is.finite(s$y) & s$y > 0 & s$y < 1 & is.finite(s$T_K) & is.finite(s$P_bar) &
           (is.na(s$phase) | s$phase == "SFV"), , drop = FALSE]
  d <- csp_dataset()
  keyof <- function(x) {
    ux <- unique(x[!is.na(x) & nzchar(x)])
    k <- vapply(ux, function(n) { r <- .csp_match(n, d); if (is.null(r)) NA_character_ else r }, character(1))
    unname(k[match(x, ux)])
  }
  km <- keyof(s$matched_name); ks <- keyof(s$solute)
  s$key <- ifelse(!is.na(km), km, ks)
  cc <- csp_compounds()
  hasp <- if (model == "2021") cc$has_csp21 else cc$has_csp19
  ok <- cc$jcosmo[hasp & is.finite(cc$Tm) & is.finite(cc$dHfus) & is.finite(cc$vs)]
  s <- s[!is.na(s$key) & s$key %in% ok, , drop = FALSE]
  out <- lapply(split(s, s$key), function(g) {
    y <- tryCatch(suppressWarnings(csp_solubility(g$key[1], g$T_K, g$P_bar, model = model)),
                  error = function(e) rep(NA_real_, nrow(g)))
    data.frame(compound = g$key, source = g$source, T_K = g$T_K, P_bar = g$P_bar,
               experimental = log10(g$y), predicted = suppressWarnings(log10(y)), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out); rownames(out) <- NULL
  out[is.finite(out$experimental) & is.finite(out$predicted), , drop = FALSE]
}

#' Build the cached prediction-uncertainty residual file
#'
#' Computes the slow parts of the residual sets used by \code{\link{pred_interval}} — the CSP-2021 solubility
#' residuals (from \code{\link{solubility_source_data}}) and the Chickos-Acree reliability tier of each
#' dHfus validation compound (\code{\link{gcm_fusion}}) — and saves them to \code{file}. Package maintainers
#' run this after the CSP parameter set or the source data change.
#' @param file output path (default: the package's \code{inst/extdata/properties/pred_uncertainty_residuals.rds}
#'   when run from the source tree).
#' @param tiers also compute the dHfus reliability tiers (several minutes; needs rJava/CDK).
#' @return the saved list, invisibly.
#' @keywords internal
#' @noRd
pred_uncertainty_build <- function(file = file.path("inst", "extdata", "properties", "pred_uncertainty_residuals.rds"),
                                   tiers = TRUE) {
  csp <- .pu_csp_residuals_compute("2021")
  hf <- NULL
  if (isTRUE(tiers)) {
    g <- .pu_gcm()$predictions
    h <- unique(g$smiles[g$property == "Hfus" & g$status == "ok"])
    tier <- vapply(h, function(smi) tryCatch(gcm_fusion(smi, 300)$reliability %pu_or% NA_character_,
                                             error = function(e) NA_character_), character(1))
    hf <- data.frame(smiles = h, tier = unname(tier), stringsAsFactors = FALSE)
  }
  res <- list(csp = csp, hfus_tier = hf,
              meta = list(generated = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                          csp_model = "2021",
                          note = paste("CSP: csp_solubility() vs solubility_source_data() pure-CO2 SFV points of",
                                       "csp_compounds() with experimental fusion data. hfus_tier: gcm_fusion()$reliability",
                                       "(tier depends on dS_tpce only, so Tm = 300 K was used).")))
  saveRDS(res, file, compress = "xz")
  .pu_cache$aux <- NULL; .pu_cache$sets <- NULL
  invisible(res)
}

# ---- residual-set assembly --------------------------------------------------------------------------------
# Returns data.frame(compound, experimental, predicted, resid, stratum) on the property's error scale, or NULL.
.pu_make <- function(compound, exp, pred, scale, stratum = NA_character_) {
  ok <- is.finite(exp) & is.finite(pred)
  if (scale == "relative") ok <- ok & pred > 0 & exp > 0
  if (!any(ok)) return(NULL)
  resid <- switch(scale,
                  absolute = exp - pred,
                  relative = 100 * (exp / pred - 1),
                  log10 = exp - pred)            # log10 sets are stored already on the log10 scale
  data.frame(compound = as.character(compound), experimental = exp, predicted = pred, resid = resid,
             stratum = rep_len(as.character(stratum), length(exp)), stringsAsFactors = FALSE)[ok, , drop = FALSE]
}

.pu_build_set <- function(property, method) {
  scale <- .pu_scale_of(property)
  if (is.na(scale)) return(NULL)
  # ---- ML models (held-out sets) ----
  if ((property == "Tm" && method == "gcm_mp") || (property == "Hvap" && method == "gcm_hvap")) {
    ml <- .pu_ml(); x <- if (property == "Tm") ml$mp else ml$hvap
    if (is.null(x)) return(NULL)
    return(.pu_make(ifelse(is.na(x$name), x$smiles, x$name), x$obs, x$pred, scale))
  }
  if (property == "solubility" && method == "makarov") {
    x <- .pu_ml()$solubility; if (is.null(x)) return(NULL)
    return(.pu_make(x$smiles, x$log_obs, x$log_pred, scale))
  }
  # ---- openCOSMO-RS-Phi ----
  if (property == "solubility" && method %in% c("ocrsphi_raw", "ocrsphi_psat")) {
    p <- .pu_ocr()$predictions; if (is.null(p)) return(NULL)
    sel <- if (method == "ocrsphi_raw") p$method == "ocrsphi_zini_raw" & p$evaluation_role == "holdout"
           else p$method == "ocrsphi_4par_psat" & p$evaluation_role == "external"
    p <- p[sel & p$category %in% c("Valid", "High error"), , drop = FALSE]
    return(.pu_make(p$name, p$experimental, p$predicted, scale))
  }
  # ---- CSP-2021 (derived, cached) ----
  if (property == "solubility" && method == "csp") {
    x <- .pu_aux()$csp
    if (is.null(x)) {
      x <- .pu_csp_residuals_compute("2021")
      a <- .pu_aux(); a$csp <- x; .pu_cache$aux <- a
    }
    return(.pu_make(x$compound, x$experimental, x$predicted, scale))
  }
  # ---- gcm_validation(): GCM properties, Chrastil GCM, Chickos-Acree dHfus ----
  g <- .pu_gcm()$predictions; if (is.null(g)) return(NULL)
  gprop <- if (property == "solubility") "Solubility" else property
  x <- g[g$property == gprop & g$method == method & g$status == "ok" &
           g$category %in% c("Valid", "High error"), , drop = FALSE]
  if (!nrow(x)) return(NULL)
  strat <- NA_character_
  if (property == "Hfus") {
    ht <- .pu_aux()$hfus_tier
    if (!is.null(ht)) strat <- ht$tier[match(x$smiles, ht$smiles)]
  }
  .pu_make(ifelse(is.na(x$smiles) | !nzchar(x$smiles), x$name, x$smiles), x$experimental, x$predicted, scale, strat)
}

.pu_set <- function(property, method) {
  key <- paste(property, method, sep = "|")
  if (is.null(.pu_cache$sets)) .pu_cache$sets <- list()
  if (!key %in% names(.pu_cache$sets)) .pu_cache$sets[key] <- list(.pu_build_set(property, method))
  .pu_cache$sets[[key]]
}

# Compound-weighted quantile (midpoint weighted ECDF, linear interpolation; = type-5 for equal weights).
.pu_wquantile <- function(x, w, probs) {
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- (cumsum(w) - 0.5 * w) / sum(w)
  stats::approx(cw, x, xout = probs, rule = 2, ties = "ordered")$y
}
.pu_weights <- function(compound) { n <- table(compound); as.numeric(1 / n[compound]) }

.pu_offsets <- function(set, level) {
  a <- (1 - level) / 2
  .pu_wquantile(set$resid, .pu_weights(set$compound), c(a, 1 - a))
}

.pu_apply <- function(value, q, scale) {
  switch(scale,
         absolute = cbind(value + q[1], value + q[2]),
         relative = cbind(value * (1 + q[1] / 100), value * (1 + q[2] / 100)),
         log10 = cbind(value * 10^q[1], value * 10^q[2]))
}

# Route of an openCOSMO-RS-Phi compound: "ocrsphi_raw" when its parameters were fitted to raw solubility data,
# otherwise "ocrsphi_psat" (vapour-pressure route; the majority).
.pu_ocrsphi_route <- function(compound) {
  if (is.null(compound) || !length(compound) || is.na(compound[1]) || !nzchar(compound[1])) return("ocrsphi_psat")
  d <- tryCatch(ocrsphi_data(), error = function(e) NULL)
  if (is.null(d)) return("ocrsphi_psat")
  k <- tryCatch(.ocrsphi_resolve(compound[1], d), error = function(e) NA_character_)
  if (is.na(k)) return("ocrsphi_psat")
  cal <- d$meta$calibration[match(k, d$meta$compound)]
  if (isTRUE(grepl("raw solubility|scCO2-solubility", cal))) "ocrsphi_raw" else "ocrsphi_psat"
}

#' Empirical prediction interval for a predicted property or solubility
#'
#' Returns a lower/upper range around a predicted value from the empirical distribution of the SIGNED
#' validation residuals of the same method and property: the interval is the prediction shifted by the
#' \eqn{(1-level)/2} and \eqn{(1+level)/2} quantiles of (measured - predicted), taken on the scale where that
#' property's errors are roughly homogeneous: absolute kelvin for temperatures (Tb, Tc, Tm) and absolute
#' MPa\eqn{^{0.5}} for Hansen parameters; relative per cent for Pc, Vc, the van der Waals volume and the
#' enthalpies of vaporisation / fusion; log10 units for solubilities. Because the quantiles are signed, a
#' method's systematic bias shifts the interval (it is not centred on the prediction when the method is
#' biased). Quantiles are weighted \eqn{1/n_c} per compound so heavily-measured compounds do not dominate.
#'
#' @section Residual sources:
#' \itemize{
#'   \item GCM properties (Tb, Tc, Pc, Vc, VDW, dD, dP, dHB; methods JR, JR_corr, SB, SB_corr, NL04, NL07,
#'     NL07_robust, SP08, SP12, SP_ENK, ZHAO, BND, SLON), the Chrastil GCM solubility (\code{"CHRASTIL"}) and
#'     the Chickos-Acree fusion enthalpy (\code{"CHICKOS_FUS"}, i.e. \code{\link{gcm_fusion}}):
#'     \code{\link{gcm_validation}}, in-domain points only ("Valid" + "High error"; compounds with uncovered
#'     atoms or uncalibrated groups are excluded because the app flags those separately).
#'   \item ML melting point (\code{"gcm_mp"}), ML enthalpy of vaporisation (\code{"gcm_hvap"}) and the Makarov
#'     solubility model (\code{"makarov"}, \code{\link{predict_solubility}}): the held-out sets in
#'     \code{inst/extdata/properties/ml_validation.rds} (10% random hold-out; leave-15%-solutes-out for solubility).
#'   \item openCOSMO-RS-Phi (\code{"ocrsphi"}): \code{\link{ocrsphi_validation}} — for compounds whose parameters
#'     were fitted to raw solubility data (\code{"ocrsphi_raw"}) the point-holdout residuals; otherwise
#'     (\code{"ocrsphi_psat"}, parameters fitted to vapour pressure) the external residuals. Pass
#'     \code{compound=} to pick the route automatically.
#'   \item CSP-2021 (\code{"csp"}, \code{\link{csp_solubility}}): derived from \code{\link{solubility_source_data}}
#'     pure-CO2 measurements of \code{\link{csp_compounds}} entries with experimental fusion data, cached in
#'     \code{inst/extdata/properties/pred_uncertainty_residuals.rds}.
#' }
#'
#' @section Limitations:
#' These are empirical error ranges of the method over its validation compounds, NOT rigorous prediction
#' intervals for an arbitrary new compound. They assume the new compound is similar to the validation
#' compounds (inside the method's applicability domain); outside it, errors can be much larger. Several sets
#' include training data (the GCM contributions were regressed on overlapping data; the openCOSMO-RS-Phi raw
#' route uses point hold-outs of fitted compounds), so they tend to understate out-of-sample error; the
#' compound-grouped cross-validated coverage in \code{\link{pred_uncertainty_table}} shows how well the
#' nominal level holds for unseen compounds. Solubility residuals are for pure CO2; with a co-solvent the true
#' uncertainty is larger. The dHfus residuals use the experimental melting point — an ML melting point adds
#' its own error. Intervals are marginal (not conditional on T, P or structure), except that dHfus can be
#' stratified by the \code{\link{gcm_fusion}} reliability tier.
#'
#' @param value predicted value(s) on the natural scale (K, bar, cm3/mol, kJ/mol, MPa^0.5, or mole fraction
#'   for solubility). Vectorised.
#' @param property property name: \code{"Tb"}, \code{"Tc"}, \code{"Pc"}, \code{"Vc"}, \code{"VDW"},
#'   \code{"dD"}, \code{"dP"}, \code{"dHB"}, \code{"Tm"}, \code{"Hvap"}, \code{"Hfus"} or \code{"solubility"}.
#' @param method prediction method (see Residual sources), e.g. \code{"JR_corr"}, \code{"SP08"},
#'   \code{"gcm_mp"}, \code{"CHICKOS_FUS"}, \code{"makarov"}, \code{"csp"}, \code{"ocrsphi"}.
#' @param level nominal coverage (default 0.9).
#' @param ... optional: \code{compound} (openCOSMO-RS-Phi route selection), \code{tier} (\code{"good"},
#'   \code{"fair"} or \code{"poor"} — the \code{gcm_fusion()$reliability} tier, used for dHfus when that tier has
#'   at least 20 compounds), \code{log10 = TRUE} when \code{value} is already a log10 solubility (bounds are
#'   then returned on the log10 scale too), and \code{quiet = TRUE} to suppress the warning when no residual
#'   set exists for the method.
#' @return data.frame with one row per \code{value}: \code{value}, \code{lower}, \code{upper}, \code{level},
#'   \code{property}, \code{method} (resolved, e.g. the openCOSMO-RS-Phi route), \code{scale}, \code{n} (number
#'   of residuals used; 0 and \code{NA} bounds when no residual set is available).
#' @examples
#' \dontrun{
#' pred_interval(500, "Tb", "JR_corr")                       # K
#' pred_interval(2.3e-4, "solubility", "csp")                 # mole fraction
#' pred_interval(25, "Hfus", "CHICKOS_FUS", tier = "fair")    # kJ/mol
#' pred_uncertainty_table()
#' }
#' @seealso \code{\link{pred_uncertainty_table}}, \code{\link{pred_residuals}}, \code{\link{gcm_validation}},
#'   \code{\link{ocrsphi_validation}}.
#' @export
pred_interval <- function(value, property, method, level = 0.9, ...) {
  dots <- list(...)
  if (!is.numeric(level) || length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1)
    stop("`level` must be a single number between 0 and 1.", call. = FALSE)
  prop <- .pu_canon_property(property)
  meth <- .pu_canon_method(method, prop)
  if (prop == "solubility" && meth == "ocrsphi") meth <- .pu_ocrsphi_route(dots$compound)
  scale <- .pu_scale_of(prop)
  value <- suppressWarnings(as.numeric(value))
  log_in <- isTRUE(dots$log10) && identical(scale, "log10")
  set <- if (is.na(scale)) NULL else .pu_set(prop, meth)
  tier <- dots$tier
  if (!is.null(set) && prop == "Hfus" && !is.null(tier) && length(tier) && !is.na(tier[1])) {
    st <- set[!is.na(set$stratum) & set$stratum == tier[1], , drop = FALSE]
    if (length(unique(st$compound)) >= 20) set <- st
  }
  out <- data.frame(value = value, lower = NA_real_, upper = NA_real_, level = level, property = prop,
                    method = meth, scale = scale %pu_or% NA_character_, n = if (is.null(set)) 0L else nrow(set),
                    stringsAsFactors = FALSE)
  if (is.null(set) || nrow(set) < 5) {
    if (!isTRUE(dots$quiet))
      warning(sprintf("No validation residuals for property '%s' / method '%s'; see pred_uncertainty_table().",
                      prop, meth), call. = FALSE)
    out$n <- 0L
    return(out)
  }
  q <- .pu_offsets(set, level)
  v <- value
  if (log_in) v <- 10^value
  bad <- !is.finite(v) | (scale %in% c("relative", "log10") & v <= 0)
  b <- .pu_apply(v, q, scale)
  if (log_in) b <- log10(b)
  b[bad, ] <- NA_real_
  out$lower <- b[, 1]; out$upper <- b[, 2]
  out
}

#' Validation residual set behind a prediction interval
#'
#' The point-level predicted-vs-measured data that \code{\link{pred_interval}} uses for a property/method, on
#' the property's error scale.
#' @inheritParams pred_interval
#' @return data.frame: \code{compound}, \code{experimental}, \code{predicted} (natural units; log10 mole
#'   fraction for solubility), \code{resid} (signed residual on the error scale), \code{stratum} (dHfus
#'   reliability tier, else \code{NA}); \code{NULL} when no set exists. For CSP the extra columns
#'   \code{source}, \code{T_K}, \code{P_bar} are included.
#' @seealso \code{\link{pred_interval}}, \code{\link{pred_uncertainty_table}}
#' @export
pred_residuals <- function(property, method) {
  prop <- .pu_canon_property(property); meth <- .pu_canon_method(method, prop)
  if (prop == "solubility" && meth == "ocrsphi") meth <- "ocrsphi_psat"
  set <- .pu_set(prop, meth)
  if (!is.null(set) && prop == "solubility" && meth == "csp") {
    x <- .pu_aux()$csp
    if (!is.null(x) && nrow(x) == nrow(set)) set <- cbind(set, x[, c("source", "T_K", "P_bar")])
  }
  set
}

# Compound-grouped K-fold cross-validated coverage: quantiles from the other folds, coverage on the held-out
# compounds (compound-weighted). Deterministic fold assignment.
.pu_cv_coverage <- function(set, level, k = 5L) {
  comps <- sort(unique(set$compound)); if (length(comps) < 2L * k) return(NA_real_)
  fold <- (match(set$compound, comps) - 1L) %% k
  w <- .pu_weights(set$compound); hit <- numeric(0); ww <- numeric(0)
  for (f in 0:(k - 1L)) {
    tr <- set[fold != f, , drop = FALSE]; te <- fold == f
    q <- .pu_offsets(tr, level)
    hit <- c(hit, set$resid[te] >= q[1] & set$resid[te] <= q[2]); ww <- c(ww, w[te])
  }
  sum(hit * ww) / sum(ww)
}

#' Available prediction-uncertainty sets and their statistics
#'
#' Lists every property x method combination for which \code{\link{pred_interval}} has validation residuals,
#' with the residual statistics and the interval offsets at the requested level.
#' @param level nominal coverage (default 0.9).
#' @param cv compute the compound-grouped 5-fold cross-validated coverage (default \code{TRUE}).
#' @return data.frame: \code{property}, \code{method}, \code{stratum} (dHfus reliability tier rows, else
#'   \code{""}), \code{scale}, \code{unit} (of the residuals / offsets), \code{n} (points),
#'   \code{n_compounds}, \code{bias} (mean signed residual, measured - predicted), \code{rmse},
#'   \code{lower_offset}, \code{upper_offset} (the quantile offsets that define the interval),
#'   \code{half_width} (half the interval width), \code{coverage} (compound-weighted in-sample coverage; equals
#'   the nominal level by construction up to discreteness), \code{cv_coverage} (out-of-sample coverage for
#'   unseen compounds) and \code{source}.
#' @seealso \code{\link{pred_interval}}
#' @export
pred_uncertainty_table <- function(level = 0.9, cv = TRUE) {
  combos <- list()
  g <- .pu_gcm()$predictions
  if (!is.null(g)) {
    pm <- unique(g[g$status == "ok", c("property", "method")])
    pm$property[pm$property == "Solubility"] <- "solubility"
    for (i in seq_len(nrow(pm))) combos[[length(combos) + 1]] <- c(pm$property[i], pm$method[i], "gcm_validation()")
  }
  combos <- c(combos, list(c("Tm", "gcm_mp", "ml_validation.rds (held-out)"),
                           c("Hvap", "gcm_hvap", "ml_validation.rds (held-out)"),
                           c("solubility", "makarov", "ml_validation.rds (leave-solutes-out)"),
                           c("solubility", "ocrsphi_raw", "ocrsphi_validation() holdout"),
                           c("solubility", "ocrsphi_psat", "ocrsphi_validation() external"),
                           c("solubility", "csp", "solubility_source_data() vs csp_solubility()")))
  rows <- list()
  one <- function(prop, meth, set, stratum, src) {
    q <- .pu_offsets(set, level); w <- .pu_weights(set$compound)
    cov <- sum(w * (set$resid >= q[1] & set$resid <= q[2])) / sum(w)
    data.frame(property = prop, method = meth, stratum = stratum, scale = .pu_scale_of(prop),
               unit = .pu_unit_of(prop), n = nrow(set), n_compounds = length(unique(set$compound)),
               bias = mean(set$resid), rmse = sqrt(mean(set$resid^2)),
               lower_offset = q[1], upper_offset = q[2], half_width = (q[2] - q[1]) / 2,
               coverage = cov, cv_coverage = if (isTRUE(cv)) .pu_cv_coverage(set, level) else NA_real_,
               source = src, stringsAsFactors = FALSE)
  }
  for (cb in combos) {
    set <- tryCatch(.pu_set(cb[1], cb[2]), error = function(e) NULL)
    if (is.null(set) || nrow(set) < 5) next
    rows[[length(rows) + 1]] <- one(cb[1], cb[2], set, "", cb[3])
    if (cb[1] == "Hfus" && any(!is.na(set$stratum)))
      for (tr in c("good", "fair", "poor")) {
        st <- set[!is.na(set$stratum) & set$stratum == tr, , drop = FALSE]
        if (nrow(st) >= 5) rows[[length(rows) + 1]] <- one(cb[1], cb[2], st, tr, paste0(cb[3], ", tier ", tr))
      }
  }
  out <- do.call(rbind, rows); rownames(out) <- NULL
  out[order(out$property, out$method, out$stratum), , drop = FALSE]
}
