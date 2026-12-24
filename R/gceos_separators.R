# =============================================================================
# Separator train (cascade depressurisation) with the GC-EOS / GCA-EOS
# =============================================================================
# The CO2-rich extract leaving an extractor (or a fractionation column) is let down through one or more
# separators in series. In each separator the stream is flashed at the separator (P, T); the liquid
# phase(s) are collected as that separator's fraction and the vapour passes on to the next separator.
# The vapour leaving the last separator is the CO2 recycle. Each flash is a full 1/2/3-phase
# equilibrium calculation with the group-contribution EoS (gceos_flash3_solve), so pressure-dependent
# selectivity between solutes is predicted from the same model that drives the phase-behaviour tools.

#' Simulate a separator train (cascade depressurisation) with the GC-EOS
#'
#' Flashes a CO2-rich extract stream through separators in series and reports how each solute is
#' distributed between the separators' liquid fractions and the CO2 recycle. Each separator is an
#' ideal equilibrium stage (no entrainment): the liquid phase(s) formed at its pressure and temperature
#' are collected and the vapour goes on to the next separator.
#'
#' @param z Mole fractions of the stream entering the first separator, named or in the order of \code{comps}
#'   (must include the solvent, normally CO2).
#' @param comps List of GC-EOS components (each \code{list(groups, dc, Tc)}), as for \code{\link{gceos_flash}}.
#' @param stages A \code{data.frame} with one row per separator and columns \code{P_bar} (pressure, bar) and
#'   \code{T_C} (temperature, degrees C), in flow order.
#' @param flow Molar flow of the entering stream (mol/h, default 1, i.e. results per mole of feed).
#' @param model Parameter set: \code{"gceos"} (default), \code{"gcaeos"}, another name accepted by
#'   \code{\link{gceos_params}}, or a parameter-set list.
#' @param solvent Name of the solvent component (default \code{"CO2"}).
#' @param MW Optional named molar masses (g/mol) of the components; when given, mass flows and mass-based
#'   (solvent-free) fraction compositions are reported as well.
#'
#' @return A \code{list} with
#' \itemize{
#'   \item \code{stages}: one row per separator — pressure, temperature, number of phases, liquid
#'     (fraction) molar flow, solvent content of the fraction, and the solvent-free composition of the
#'     fraction (mole %, and mass % when \code{MW} is given);
#'   \item \code{distribution}: fraction of each component's feed recovered in each separator and lost to the
#'     recycle (rows sum to 1);
#'   \item \code{recycle}: flow and composition of the vapour leaving the last separator;
#'   \item \code{plot}: a stacked-bar ggplot of each solute's distribution.
#' }
#' @export
#'
#' @examples
#' \dontrun{
#' diaz <- gceos_params("diaz2005")
#' mk <- function(nm) { g <- diaz$decomp[nm, ]; g <- g[g > 0]
#'   list(groups = g, dc = diaz$components[nm, "dc"], Tc = diaz$components[nm, "Tc"]) }
#' comps <- list(limonene = mk("limonene"), linalool = mk("linalool"), CO2 = mk("CO2"))
#' # extract from a 100 bar / 50 degC extractor, let down through two separators
#' sep <- gceos_separator_train(z = c(limonene = 0.02, linalool = 0.005, CO2 = 0.975), comps = comps,
#'                              stages = data.frame(P_bar = c(80, 50), T_C = c(45, 30)), model = diaz)
#' sep$distribution
#' }
#' @seealso \code{\link{gceos_flash3_solve}}, \code{\link{gceos_separator_scan}}
gceos_separator_train <- function(z, comps, stages, flow = 1, model = "gceos", solvent = "CO2", MW = NULL) {
  nm <- names(comps)
  if (is.null(nm) || any(!nzchar(nm))) stop("'comps' must be a named list of components.", call. = FALSE)
  if (!is.null(names(z))) {
    if (!all(nm %in% names(z))) stop("'z' must contain every component of 'comps'.", call. = FALSE)
    z <- z[nm]
  }
  if (length(z) != length(nm) || any(!is.finite(z)) || any(z < 0) || sum(z) <= 0)
    stop("'z' must be non-negative mole fractions, one per component.", call. = FALSE)
  z <- as.numeric(z) / sum(z); names(z) <- nm
  sidx <- match(solvent, nm)
  if (is.na(sidx)) stop("The solvent '", solvent, "' is not among the components.", call. = FALSE)
  if (!is.data.frame(stages) || !all(c("P_bar", "T_C") %in% names(stages)) || nrow(stages) < 1)
    stop("'stages' must be a data.frame with columns P_bar and T_C.", call. = FALSE)
  if (is.character(model)) model <- gceos_params(model)
  if (!is.null(MW)) {
    if (is.null(names(MW)) || !all(nm %in% names(MW))) stop("'MW' must be named and cover every component.", call. = FALSE)
    MW <- MW[nm]
  }
  atm <- 101325

  feed_mol <- flow * z                       # component molar flows entering the train
  cur <- feed_mol                            # stream entering the current separator
  coll <- matrix(0, nrow(stages), length(nm), dimnames = list(NULL, nm))
  nph <- integer(nrow(stages)); note <- character(nrow(stages))
  for (s in seq_len(nrow(stages))) {
    Ft <- sum(cur)
    if (!is.finite(Ft) || Ft <= 0) { nph[s] <- NA_integer_; note[s] <- "no flow"; next }
    zs <- cur / Ft
    TK <- stages$T_C[s] + 273.15; Patm <- stages$P_bar[s] * 1e5 / atm
    r <- tryCatch(gceos_flash3_solve(TK, Patm, zs, comps, model = model), error = function(e) NULL)
    if (is.null(r) || is.null(r$nphase) || is.na(r$nphase)) {
      nph[s] <- NA_integer_; note[s] <- "flash failed: stream passed on unchanged"; next
    }
    nph[s] <- as.integer(r$nphase)
    if (r$nphase == 1L) {
      # single fluid phase: a solvent-rich fluid passes on; a solvent-lean one is a liquid fraction
      if (zs[sidx] >= 0.5) { note[s] <- "single phase (fluid passes on)" }
      else { coll[s, ] <- cur; cur <- cur * 0; note[s] <- "single phase (all condensed)" }
    } else if (r$nphase == 2L) {
      xl <- as.numeric(r$x[nm]); yv <- as.numeric(r$y[nm])
      # beta is the vapour fraction; take the phase richer in solvent as the vapour
      if (xl[sidx] > yv[sidx]) { tmp <- xl; xl <- yv; yv <- tmp; bv <- 1 - r$beta } else bv <- r$beta
      coll[s, ] <- Ft * (1 - bv) * xl
      cur <- Ft * bv * yv
    } else {
      coll[s, ] <- Ft * (r$beta_L1 * as.numeric(r$x1[nm]) + r$beta_L2 * as.numeric(r$x2[nm]))
      cur <- Ft * r$beta_V * as.numeric(r$y[nm])
    }
    cur <- pmax(cur, 0); names(cur) <- nm
  }

  # Per-separator summary
  sf_comp <- function(v) { v2 <- v; v2[sidx] <- 0; if (sum(v2) > 0) v2 / sum(v2) else v2 * NA }
  st <- data.frame(separator = paste0("S", seq_len(nrow(stages))), P_bar = stages$P_bar, T_C = stages$T_C,
                   n_phases = nph, liquid_mol = rowSums(coll),
                   solvent_in_liquid_mol_pct = ifelse(rowSums(coll) > 0, 100 * coll[, sidx] / rowSums(coll), NA_real_),
                   note = note, stringsAsFactors = FALSE)
  solutes <- nm[-sidx]
  molpct <- t(apply(coll, 1, function(v) 100 * sf_comp(v)))[, solutes, drop = FALSE]
  colnames(molpct) <- paste0(solutes, "_mol_pct")
  st <- cbind(st, molpct)
  if (!is.null(MW)) {
    massc <- sweep(coll, 2, MW, `*`)
    st$liquid_g <- rowSums(massc[, solutes, drop = FALSE])
    wpct <- t(apply(massc, 1, function(v) 100 * sf_comp(v)))[, solutes, drop = FALSE]
    colnames(wpct) <- paste0(solutes, "_wt_pct")
    st <- cbind(st, wpct)
  }

  # Distribution of each component's feed among the separators and the recycle
  dist <- rbind(coll, recycle = cur)
  rownames(dist) <- c(paste0("S", seq_len(nrow(stages))), "recycle")
  dist <- sweep(dist, 2, pmax(feed_mol, 1e-300), `/`)
  distribution <- as.data.frame(t(dist)); distribution$component <- rownames(distribution)
  distribution <- distribution[, c("component", rownames(dist))]; rownames(distribution) <- NULL

  recycle <- list(flow = sum(cur), composition = if (sum(cur) > 0) cur / sum(cur) else cur)

  # Plot: where each solute ends up
  long <- do.call(rbind, lapply(solutes, function(cmp) data.frame(component = cmp, destination = rownames(dist),
                                                                  fraction = dist[, cmp], stringsAsFactors = FALSE)))
  long$destination <- factor(long$destination, levels = rownames(dist))
  plot <- ggplot2::ggplot(long, ggplot2::aes(x = component, y = 100 * fraction, fill = destination)) +
    ggplot2::geom_col(colour = "white", width = 0.7) +
    ggplot2::labs(x = NULL, y = "Share of feed (%)", fill = NULL,
                  title = "Solute distribution in the separator train") +
    ggplot2::theme_bw(base_size = 11) + ggplot2::theme(legend.position = "bottom")

  list(stages = st, distribution = distribution, recycle = recycle, plot = plot,
       input = list(z = z, flow = flow, stages = stages, solvent = solvent))
}

#' Scan the first separator's pressure in a GC-EOS separator train
#'
#' Repeats \code{\link{gceos_separator_train}} over a range of first-separator pressures (other separators
#' fixed) and reports, for each pressure, how much of each solute is recovered in the first separator and the
#' solvent-free purity of a chosen target solute there — a quick way to choose the depressurisation step
#' that splits a heavy fraction (e.g. waxes, carotenoid-rich oil) from a lighter one.
#'
#' @inheritParams gceos_separator_train
#' @param P1_bar Vector of first-separator pressures (bar) to scan.
#' @param target Name of the solute whose recovery/purity in the first separator is tracked.
#'
#' @return A \code{list} with \code{data} (one row per pressure: recovery of every solute in S1, target purity
#'   in S1 in mole %, and mass % when \code{MW} is given) and \code{plot} (recovery and purity vs pressure).
#' @export
#' @seealso \code{\link{gceos_separator_train}}
gceos_separator_scan <- function(z, comps, stages, P1_bar, target, flow = 1, model = "gceos",
                                 solvent = "CO2", MW = NULL) {
  if (!target %in% names(comps)) stop("'target' must be one of the components.", call. = FALSE)
  if (is.character(model)) model <- gceos_params(model)
  rows <- lapply(P1_bar, function(p) {
    st <- stages; st$P_bar[1] <- p
    r <- tryCatch(gceos_separator_train(z, comps, st, flow = flow, model = model, solvent = solvent, MW = MW),
                  error = function(e) NULL)
    if (is.null(r)) return(NULL)
    rec <- stats::setNames(r$distribution$S1, r$distribution$component)
    out <- data.frame(P1_bar = p, t(rec[setdiff(names(rec), solvent)]), check.names = FALSE)
    names(out)[-1] <- paste0("recovery_S1_", names(out)[-1])
    out$target_purity_mol_pct <- r$stages[1, paste0(target, "_mol_pct")]
    if (!is.null(MW)) out$target_purity_wt_pct <- r$stages[1, paste0(target, "_wt_pct")]
    out
  })
  data <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(data) || !nrow(data)) stop("No separator calculation succeeded over the scanned pressures.", call. = FALSE)
  rc <- grep("^recovery_S1_", names(data), value = TRUE)
  long <- do.call(rbind, lapply(rc, function(cn) data.frame(P1_bar = data$P1_bar, series = sub("^recovery_S1_", "", cn),
                                                          value = 100 * data[[cn]], stringsAsFactors = FALSE)))
  pur <- if (!is.null(MW)) data$target_purity_wt_pct else data$target_purity_mol_pct
  long <- rbind(long, data.frame(P1_bar = data$P1_bar, series = paste0(target, " purity in S1"), value = pur))
  plot <- ggplot2::ggplot(long, ggplot2::aes(x = P1_bar, y = value, colour = series)) +
    ggplot2::geom_line() + ggplot2::geom_point(size = 1.4) +
    ggplot2::labs(x = "First separator pressure (bar)", y = "Recovery in S1 / purity (%)", colour = NULL) +
    ggplot2::theme_bw(base_size = 11) + ggplot2::theme(legend.position = "bottom")
  list(data = data, plot = plot)
}
