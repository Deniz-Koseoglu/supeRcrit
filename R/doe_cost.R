#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Cost of manufacturing as a DoE objective: a fast function of the DoE factor settings
#(real units) returning the specific cost (cost per kg extract) computed as in calcom()
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Valid calcom() input names per argument group (as checked by calcom itself)
.cost_valid_targets <- function() {
  list(gen = c("volex", "load", "pres", "temp", "flow", "extime", "csol_flow", "dilfac", "pr_sale"),
       crm = c("bh", "id", "pr_mat", "pr_msol", "recp", "rect", "sept", "pr_csol"),
       cut = c("pw_main", "pr_kwh", "pw_dry", "pw_com", "pw_aux", "pw_evap", "cap_dry", "cap_com", "cap_evap"),
       col = c("oper", "whr", "shifts", "wage", "wdays"),
       fci = c("capex", "depr", "maint", "other"),
       input = "time")
}

#Complete a calcom() argument group with NA for its optional inputs (as calcom does)
.cost_fill_group <- function(v, grp) {
  aux <- list(gen = c("csol_flow", "dilfac", "pr_sale"), crm = c("recp", "rect", "sept", "pr_csol"),
              cut = c("pw_dry", "pw_com", "pw_aux", "pw_evap", "cap_dry", "cap_com", "cap_evap"),
              fci = c("depr", "maint", "other"))[[grp]]
  v <- unlist(v)
  if (length(aux)) for (a in aux) if (!a %in% names(v)) v[[a]] <- NA_real_
  storage.mode(v) <- "double"
  v
}

#Base operating point (time, yield and the extra input columns) of a calcom() argument list
.cost_base_input <- function(args) {
  inp <- args[["input"]]
  if (is.null(inp)) stop("The calcom() arguments must contain 'input' (extraction time and yield)!")
  if (!is.data.frame(inp)) inp <- as.data.frame(t(unlist(inp)))
  iv <- args[["invars"]]
  if (is.null(iv)) iv <- names(inp)[1:2]
  if (length(iv) != 2 || !all(iv %in% names(inp))) stop("The 'invars' of the calcom() arguments are not columns of 'input'!")
  #An extraction curve: the last row (longest time) is the base operating point
  row <- inp[nrow(inp), , drop = FALSE]
  rownames(row) <- NULL
  list(row = row, invars = iv, time = as.numeric(row[[iv[1]]]), yield = as.numeric(row[[iv[2]]]))
}

#Light vectorised re-computation of calcom()'s specific cost (SC_per_kg) for SFE / SWE batch processes.
#'P' is a list of the five argument groups (gen, crm, cut, col, fci), each element a vector over the rows.
#Mirrors calcom() step by step (see its Details); validated against calcom() when the objective is built.
.cost_light <- function(P, tm, resp, a, dens_fun) {
  n <- length(tm)
  g <- function(grp, nm) { v <- P[[grp]][[nm]]; if (length(v) == 1) rep(v, n) else v }
  sfe <- a$comode == "sfe"
  mf <- a$mass_flow
  P_ <- g("gen", "pres"); T_ <- g("gen", "temp")
  #Main and co-solvent mass flows (g/min)
  #(densities at the process conditions, or at fixed 'flowpar' conditions when given)
  fpm <- a$fp_main; fpc <- a$fp_csol
  Pm <- if (is.null(fpm)) P_ else rep(fpm[1], n); Tm <- if (is.null(fpm)) T_ else rep(fpm[2], n)
  Pc <- if (is.null(fpc)) P_ else rep(fpc[1], n); Tc <- if (is.null(fpc)) T_ else rep(fpc[2], n)
  recp <- g("crm", "recp")
  #(SFE with a CO2 recovery line: the main-solvent flow does not enter the cost, so its density is skipped)
  need_main <- !sfe | is.na(recp)
  main_flow <- rep(NA_real_, n)
  if (any(need_main)) {
    i <- which(need_main)
    main_flow[i] <- if (!mf[1]) {
      (if (sfe) dens_fun("co2", Pm[i], Tm[i]) else dens_fun("h2o", Pm[i], Tm[i])) / 1000 * g("gen", "flow")[i]
    } else g("gen", "flow")[i]
  }
  csol <- g("gen", "csol_flow")
  csol_flow <- if (!mf[2]) (if (sfe) rep(a$etoh_rho, n) else dens_fun("co2", Pc, Tc)) / 1000 * csol else csol
  #Response as % of the raw material
  load <- g("gen", "load")
  if (a$response_unit != "percent") {
    dry <- load * (1 - a$moisture_content / 100)
    resp <- (if (a$response_unit == "g") resp / 1000 else resp) / dry * 100
  }
  #Monthly cycles, solvent losses, requirements
  whrd <- g("col", "whr") * g("col", "shifts")
  cycles <- floor(whrd / ((tm + g("gen", "extime")) / 60)) * g("col", "wdays")
  recp <- g("crm", "recp"); sept <- g("crm", "sept"); volex <- g("gen", "volex")
  rec_rho <- ifelse(is.na(recp), NA_real_, dens_fun("co2", recp, sept))
  if (sfe) {
    msol_loss <- ifelse(!is.na(recp), rec_rho / 1000 * volex, main_flow / 1000 * tm)
    csol_loss <- csol_flow / 1000 * tm * a$cosol_loss
  } else {
    msol_loss <- main_flow / 1000 * tm
    csol_loss <- ifelse(!is.na(recp), rec_rho / 1000 * ((csol_flow / (csol_flow + main_flow)) * volex), csol_flow / 1000 * tm)
  }
  raw_req <- load * cycles
  msol_req <- msol_loss * cycles
  csol_req <- csol_loss * cycles
  aux_cost <- rep(0, n)
  if (!a$auxna) for (k in seq_along(a$auxpr)) aux_cost <- aux_cost + (raw_req * (resp / 100)) * a$auxfr[[k]] * a$auxpr[[k]]
  rs <- function(...) { m <- cbind(...); rowSums(m, na.rm = TRUE) }
  CRM <- rs(raw_req * g("crm", "pr_mat"), msol_req * g("crm", "pr_msol"), csol_req * g("crm", "pr_csol"), aux_cost)
  pr_kwh <- g("cut", "pr_kwh")
  pwm_cost <- g("cut", "pw_main") * (tm / 60) * cycles * pr_kwh
  pw_step <- function(x, matype) {
    cap <- g("cut", paste0("cap_", x))
    ifelse(!is.finite(cap) | cap <= 0, NA_real_, g("cut", paste0("pw_", x)) * (matype / cap))
  }
  evap_mat <- if (sfe) csol_req / a$cosol_loss else msol_req
  pwa_req <- rs(rs(pw_step("dry", raw_req), pw_step("com", raw_req), pw_step("evap", evap_mat)), g("cut", "pw_aux"))
  CUT <- rs(pwm_cost, pwa_req * pr_kwh)
  depr <- g("fci", "depr"); capex <- g("fci", "capex")
  FCI <- rs(g("fci", "maint"), g("fci", "other")) + ifelse(is.na(depr), 0, capex * depr / 12)
  COL <- g("col", "wage") * g("col", "oper") * g("col", "shifts")
  COM <- if (a$use_coefs) 1.23 * (CUT + CRM) + 2.73 * COL + 0.304 * capex / 12 else
    a$coefs[["crm"]] * CRM + a$coefs[["cut"]] * CUT + a$coefs[["fci"]] * FCI + a$coefs[["col"]] * COL
  dil <- g("gen", "dilfac")
  extract <- raw_req * (resp / 100) * ifelse(!is.na(dil) & dil > 0, dil, 1)
  sc <- COM / extract
  #Settings calcom() rejects, or without any extract, have no defined cost
  bad <- !is.finite(sc) | extract <= 0 | (sfe & !is.na(recp) & recp > P_)
  sc[bad] <- NA_real_
  sc
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Specific cost of manufacturing as a function of DoE factor settings
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Cost of manufacturing as a DoE / desirability objective
#'
#' @description Builds a function that returns the \strong{specific cost of manufacturing} (cost per kg of extract,
#' \code{SC_per_kg} of \code{\link{calcom}}) at given DoE factor settings (in real units). The factor settings
#' replace the mapped \code{\link{calcom}} inputs (e.g. pressure, temperature, extraction time, flows), the extract
#' yield is predicted by a \code{\link{doe_analyze}} model (or fixed) and all remaining inputs come from a
#' \code{\link{calcom}} argument list. The result can be passed to \code{\link{doe_desir}} (argument \code{cost}) so
#' that the desirability optimum balances yield / quality against cost.
#'
#' @param calcom_args A named \code{list} of \code{\link{calcom}} arguments (\code{input}, \code{gen}, \code{crm},
#' \code{cut}, \code{col}, \code{fci} and optionally \code{invars}, \code{auxpr}, \code{auxfr}, \code{comode},
#' \code{mass_flow}, \code{flowpar}, \code{use_coefs}, \code{coefs}, \code{cosol_loss}, \code{response_unit},
#' \code{moisture_content}, \code{eos}, ...), e.g. as sent by the Cost Analysis module of the app.
#' When \code{input} is an extraction curve, its last row (longest time) is the base operating point.
#' @param factor_map A named \code{character} vector mapping DoE factor (real) names to \code{\link{calcom}} inputs
#' written \code{"group.name"}, e.g. \code{c(P_bar = "gen.pres", T_degC = "gen.temp", Time_min = "input.time",
#' Flow = "gen.flow", EtOH = "gen.csol_flow")}. \code{"input.time"} is the extraction time (the first column of the
#' calcom input); \code{"gen.extime"} is the additional batch (changeover) time. Groups: \code{gen}, \code{crm},
#' \code{cut}, \code{col}, \code{fci}, \code{input}. Factors need the same units as the \code{\link{calcom}} inputs
#' (see \code{factor_scale}).
#' @param yield_model The source of the yield: a \code{\link{doe_analyze}} result (the yield is predicted at the factor
#' settings), a single \code{numeric} (fixed yield) or \code{NULL} (default; the yield in \code{calcom_args$input}).
#' @param yield_response Optional name of the yield response (used by \code{\link{doe_desir}} to pass its own
#' predicted yield instead of re-predicting). Defaults to the response of \code{yield_model}.
#' @param yield_unit Unit of the yield: \code{"percent"} (default; % of the raw material), \code{"g"} or \code{"kg"}
#' (extract mass per batch). Overrides \code{calcom_args$response_unit}.
#' @param model Which model of \code{yield_model} to predict with: \code{"final"} (default) or \code{"initial"}.
#' @param factor_scale Optional named \code{numeric} multipliers converting a factor's real value into the units of
#' its \code{\link{calcom}} input (e.g. \code{c(Time_h = 60)}). Defaults to none.
#' @param digits Significant digits of the memoisation key (and, for the \code{\link{calcom}} path, of the evaluated
#' inputs). \code{NULL} (default) uses 10 for the light path and 5 for the \code{\link{calcom}} path.
#' @param method \code{"auto"} (default), \code{"light"} or \code{"calcom"}. See \strong{Details}.
#'
#' @details
#' A \code{\link{calcom}} call takes about 50-100 ms, too slow for desirability optimisation (thousands of
#' evaluations). The default \code{method = "auto"} therefore uses a \strong{light vectorised re-computation} of
#' calcom's cost chain (cycles, solvent losses, raw-material, utility, labour and fixed costs, extract made) for batch
#' SFE / SWE processes without additional responses. When the objective is built, the
#' light result is compared with \code{\link{calcom}} at the base point and at a perturbed point; on any mismatch
#' (relative difference > 1e-8), for CC-SFE or with additional responses, \code{\link{calcom}}
#' itself is called (rows sharing the same non-time inputs are evaluated in one vectorised call).
#' CO2 / water densities are cached on inputs rounded to 0.01 bar / 0.01 degC, and every evaluation is memoised on
#' its rounded inputs (\code{digits}).
#'
#' Measured on a typical SFE setting (Windows, R 4.5): the light path takes about 0.2 ms per new point (0.03 ms when
#' memoised) and a 2 500-point grid about 0.05 s. When a new CO2 / water density is needed (no CO2 recovery line, or
#' SWE, with volumetric flows at a new pressure / temperature) it takes about 0.7 ms per point (about 1 s per
#' 2 500-point grid). The \code{\link{calcom}} path takes about 20-45 ms per new point, and building the objective
#' (including the check against \code{\link{calcom}}) about 40 ms.
#'
#' Settings that \code{\link{calcom}} rejects (e.g. recovery pressure above the extraction pressure), give no extract
#' (zero cycles or yield <= 0) or fail return \code{NA}; \code{\link{doe_desir}} gives them a cost desirability of 0.
#'
#' @return A \code{function(x, yield = NULL)} of class \code{"doe_cost_fun"}: \code{x} is a named numeric vector,
#' list, matrix or \code{data.frame} of factor settings in real units (one row per point; it must contain every mapped
#' factor and, when the yield is predicted, every factor of \code{yield_model}); \code{yield} optionally gives the
#' yield(s) directly. It returns the specific cost per kg extract (one value per row). Attributes:
#' \code{factor_map}, \code{yield_response}, \code{yield_unit}, \code{method} (path used), \code{base} (base inputs)
#' and \code{check} (light vs calcom validation).
#' @export
#'
#' @examples
#' \donttest{
#' args <- list(input = c(time = 120, yield = 5),
#'   gen = c(volex = 30, load = 9, pres = 300, temp = 40, flow = 3000, extime = 30,
#'           csol_flow = 300, dilfac = 1, pr_sale = 90),
#'   crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8, pr_csol = 2, recp = 60, rect = 10, sept = 55),
#'   cut = c(pw_main = 25, pr_kwh = 0.13, pw_dry = 2, pw_com = 1, pw_evap = 13.3,
#'           cap_dry = 4.16, cap_com = 20, cap_evap = 60),
#'   col = c(oper = 1, whr = 8, shifts = 3, wage = 940, wdays = 24),
#'   fci = c(capex = 150000, maint = 250, other = 1210))
#' cf <- doe_cost_objective(args, factor_map = c(P_bar = "gen.pres", Time_min = "input.time"))
#' cf(c(P_bar = 250, Time_min = 90))
#' cf(data.frame(P_bar = c(200, 300), Time_min = c(60, 180)), yield = c(4, 6))
#' }
#'
#' @seealso \code{\link{calcom}}, \code{\link{doe_desir}}, \code{\link{doe_desir_surface}}
#'
#' @importFrom stats predict setNames
#'
doe_cost_objective <- function(calcom_args, factor_map, yield_model = NULL, yield_response = NULL, yield_unit = "percent",
                               model = "final", factor_scale = NULL, digits = NULL, method = c("auto", "light", "calcom")) {
  method <- match.arg(method)
  #Checks: calcom arguments
  if (is.list(calcom_args) && all(c("simple_output", "call") %in% names(calcom_args))) calcom_args <- .calcom_args(calcom_args, parent.frame())
  if (!is.list(calcom_args) || !all(c("input", "gen", "crm", "cut", "col", "fci") %in% names(calcom_args)))
    stop("'calcom_args' must be a list of calcom() arguments (input, gen, crm, cut, col, fci, ...)!")
  if (!yield_unit %in% c("percent", "g", "kg")) stop("Argument 'yield_unit' must be one of 'percent', 'g' or 'kg'!")
  if (!model %in% c("initial", "final")) stop("Argument 'model' must be one of 'initial' or 'final'!")
  args <- calcom_args
  args$draw <- FALSE
  args$export <- "none"
  args$response_unit <- yield_unit
  base <- .cost_base_input(args)

  #Checks: factor map
  if (!is.character(factor_map) || is.null(names(factor_map)) || any(!nzchar(names(factor_map))) || anyDuplicated(names(factor_map)))
    stop("'factor_map' must be a named character vector (DoE factor name = 'group.name' calcom input)!")
  factor_map <- factor_map[!is.na(factor_map) & nzchar(factor_map)]
  if (anyDuplicated(unname(factor_map))) stop("Each calcom input can be mapped to one DoE factor only!")
  vt <- .cost_valid_targets()
  sp <- strsplit(unname(factor_map), ".", fixed = TRUE)
  ok <- vapply(sp, function(s) length(s) == 2 && s[1] %in% names(vt) && s[2] %in% vt[[s[1]]], logical(1))
  if (!all(ok)) stop("Unrecognised calcom input(s) in 'factor_map': ", paste0(factor_map[!ok], collapse = ", "),
                     ". Use 'group.name' (e.g. 'gen.pres', 'input.time').")
  tgrp <- vapply(sp, `[`, character(1), 1)
  tnm <- vapply(sp, `[`, character(1), 2)
  fscale <- setNames(rep(1, length(factor_map)), names(factor_map))
  if (!is.null(factor_scale)) {
    if (!is.numeric(factor_scale) || is.null(names(factor_scale)) || !all(names(factor_scale) %in% names(factor_map)))
      stop("'factor_scale' must be a numeric vector named after mapped factors!")
    fscale[names(factor_scale)] <- factor_scale
  }

  #Yield source
  yfixed <- NULL
  yfi <- NULL
  if (is.null(yield_model)) {
    yfixed <- base$yield
  } else if (is.numeric(yield_model)) {
    if (length(yield_model) != 1 || !is.finite(yield_model)) stop("A fixed 'yield_model' must be a single finite number!")
    yfixed <- yield_model
  } else if (.doe_is_result(yield_model)) {
    yfi <- .doe_facinfo(yield_model, model)
    if (is.null(yield_response)) yield_response <- as.character(yield_model[["results"]][[model]][["Misc"]][["Response"]])[1]
  } else stop("'yield_model' must be NULL, a single number or an output of doe_analyze()!")
  yield_response <- if (is.null(yield_response)) NA_character_ else as.character(yield_response)[1]

  #Base argument groups
  grps <- c("gen", "crm", "cut", "col", "fci")
  basep <- setNames(lapply(grps, function(gr) if (gr == "col") { v <- unlist(args[[gr]]); storage.mode(v) <- "double"; v } else .cost_fill_group(args[[gr]], gr)), grps)
  a <- list(comode = if (is.null(args$comode)) "sfe" else args$comode,
            mass_flow = if (is.null(args$mass_flow)) FALSE else args$mass_flow,
            cosol_loss = if (is.null(args$cosol_loss)) 0.05 else args$cosol_loss,
            use_coefs = isTRUE(args$use_coefs),
            coefs = { co <- c(fci = 1, col = 1, crm = 1, cut = 1); if (!is.null(args$coefs)) co[names(args$coefs)] <- unlist(args$coefs); co },
            response_unit = yield_unit,
            moisture_content = if (is.null(args$moisture_content) || is.na(args$moisture_content)) 0 else args$moisture_content,
            eos = if (is.null(args$eos)) "bender" else args$eos,
            etoh_rho = etoh_dens(25)[[1]])
  a$mass_flow <- rep_len(as.logical(a$mass_flow), 2)
  fp <- args$flowpar
  if (is.null(fp) || identical(fp, "auto") || isTRUE(all(unlist(fp) == "auto"))) {
    a$fp_main <- a$fp_csol <- NULL
  } else {
    if (!is.list(fp)) fp <- list(fp)
    a$fp_main <- as.numeric(fp[[1]])
    a$fp_csol <- as.numeric(if (length(fp) >= 2) fp[[2]] else fp[[1]])
  }
  a$auxna <- is.null(args$auxpr) || is.null(args$auxfr) || any(is.na(args$auxpr)) || any(is.na(args$auxfr))
  if (!a$auxna) { a$auxpr <- unlist(args$auxpr); a$auxfr <- unlist(args$auxfr)[names(a$auxpr)] }

  #Density cache (0.01 bar / 0.01 degC)
  dcache <- new.env(parent = emptyenv())
  dens_fun <- function(fluid, P, T) {
    out <- rep(NA_real_, length(P))
    okp <- !is.na(P) & !is.na(T)
    keys <- paste(fluid, round(P, 2), round(T, 2))
    for (k in unique(keys[okp])) {
      v <- dcache[[k]]
      if (is.null(v)) {
        idx <- which(keys == k)[1]
        v <- tryCatch(if (fluid == "co2") co2dens(round(P[idx], 2), round(T[idx], 2), eos = a$eos)[[1]] else h2o_dens(temp = round(T[idx], 2), pres = round(P[idx], 2)),
                      error = function(e) NA_real_)
        assign(k, v, envir = dcache)
      }
      out[keys == k] <- v
    }
    out
  }

  #Inputs (per row) for a matrix of mapped real values
  build_P <- function(vals) {
    P <- lapply(basep, as.list)
    for (j in seq_along(factor_map)) if (tgrp[j] != "input") P[[tgrp[j]]][[tnm[j]]] <- vals[, j]
    P
  }
  get_time <- function(vals) {
    j <- which(tgrp == "input")
    if (length(j)) vals[, j[1]] else rep(base$time, nrow(vals))
  }

  #calcom() path (rows with identical non-time inputs share one vectorised call)
  run_calcom <- function(vals, yv) {
    n <- nrow(vals)
    out <- rep(NA_real_, n)
    nt <- which(tgrp != "input")
    gkey <- if (length(nt)) apply(vals[, nt, drop = FALSE], 1, function(r) paste(format(r, digits = 15), collapse = "|")) else rep("all", n)
    tmv <- get_time(vals)
    for (k in unique(gkey)) {
      idx <- which(gkey == k)
      ca <- args
      for (j in nt) {
        grp <- ca[[tgrp[j]]]
        grp[[tnm[j]]] <- vals[idx[1], j]
        ca[[tgrp[j]]] <- grp
      }
      inp <- base$row[rep(1, length(idx)), , drop = FALSE]
      inp[[base$invars[1]]] <- tmv[idx]
      inp[[base$invars[2]]] <- yv[idx]
      rownames(inp) <- NULL
      ca$input <- inp
      ca$invars <- base$invars
      res <- NULL
      utils::capture.output(res <- tryCatch(suppressWarnings(do.call(calcom, ca)), error = function(e) NULL))
      if (!is.null(res) && is.data.frame(res$simple_output) && nrow(res$simple_output) == length(idx)) {
        sc <- as.numeric(res$simple_output$SC_per_kg)
        sc[!is.finite(sc) | as.numeric(res$simple_output$extract_made) <= 0] <- NA_real_
        out[idx] <- sc
      }
    }
    out
  }
  run_light <- function(vals, yv) .cost_light(build_P(vals), get_time(vals), yv, a, dens_fun)

  #Decide the path and validate the light re-computation against calcom()
  light_ok <- a$comode %in% c("sfe", "swe") && is.null(args$additional_responses) &&
    (is.null(a$fp_main) || (length(a$fp_main) == 2 && length(a$fp_csol) == 2 && all(is.finite(c(a$fp_main, a$fp_csol)))))
  check <- NULL
  if (method %in% c("auto", "light") && light_ok) {
    bvals <- matrix(vapply(seq_along(factor_map), function(j) {
      if (tgrp[j] == "input") base$time else as.numeric(basep[[tgrp[j]]][[tnm[j]]])
    }, numeric(1)), nrow = 1)
    #(an unset base input, e.g. no co-solvent, is checked at 1; the perturbed point scales every mapped input)
    bvals[is.na(bvals)] <- 1
    pvals <- bvals * ifelse(tgrp == "input", 0.9, 0.95)
    yb <- if (is.null(yfixed)) base$yield else yfixed
    chk_vals <- rbind(bvals, pvals)
    if (nrow(chk_vals)) {
      lv <- run_light(chk_vals, rep(yb, nrow(chk_vals)))
      cv <- run_calcom(chk_vals, rep(yb, nrow(chk_vals)))
      rel <- abs(lv - cv) / pmax(abs(cv), 1e-12)
      same <- (is.na(lv) & is.na(cv)) | (!is.na(rel) & rel <= 1e-8)
      check <- data.frame(light = lv, calcom = cv, rel_diff = rel)
      if (!all(same)) {
        if (method == "light") warning("The light cost re-computation differs from calcom(): results may be inexact!", call. = FALSE)
        else light_ok <- FALSE
      }
    }
  } else if (method == "light") stop("The light path supports only batch SFE / SWE without additional responses!")
  path <- if (method == "calcom" || !light_ok) "calcom" else "light"
  if (is.null(digits)) digits <- if (path == "light") 10 else 5

  #Memoisation
  memo <- new.env(parent = emptyenv())
  memo_n <- 0L

  #Yield prediction (real-unit factor values -> model scale)
  predict_yield <- function(xdf) {
    info <- yfi[["info"]]
    real_nm <- ifelse(is.na(info[, "real"]), info[, "code"], info[, "real"])
    cdf <- as.data.frame(matrix(NA_real_, nrow = nrow(xdf), ncol = nrow(info), dimnames = list(NULL, info[, "code"])))
    for (i in seq_len(nrow(info))) {
      rn <- real_nm[i]
      if (rn %in% names(xdf)) {
        cdf[, info[i, "code"]] <- .doe_r2c(as.numeric(xdf[[rn]]), info[i, ])
      } else if (info[i, "in_model"]) {
        stop("The yield model needs factor '", rn, "' in 'x'!")
      } else cdf[, info[i, "code"]] <- (info[i, "c_min"] + info[i, "c_max"]) / 2
    }
    .doe_bt_model(yfi[["model"]], unname(predict(yfi[["model"]], newdata = .doe_newdata(cdf, yfi))))
  }

  fmn <- names(factor_map)
  fun <- function(x, yield = NULL) {
    if (is.atomic(x) && is.null(dim(x))) {
      #Single point given as a named vector (the fast path used inside the optimisation)
      if (is.null(names(x)) || !all(fmn %in% names(x))) stop("'x' must be named and contain the factor(s): ", paste0(fmn, collapse = ", "), "!")
      n <- 1L
      vals <- matrix(as.numeric(x[fmn]) * fscale, nrow = 1)
      if (is.null(yield) && is.null(yfixed)) x <- as.data.frame(as.list(x), check.names = FALSE)
    } else {
      if (is.matrix(x)) x <- as.data.frame(x)
      if (is.list(x) && !is.data.frame(x)) x <- as.data.frame(x, check.names = FALSE)
      miss <- setdiff(fmn, names(x))
      if (length(miss)) stop("Missing factor(s) in 'x': ", paste0(miss, collapse = ", "), "!")
      n <- nrow(x)
      vals <- matrix(vapply(fmn, function(f) as.numeric(x[[f]]) * fscale[[f]], numeric(n)), nrow = n)
    }
    yv <- if (!is.null(yield)) rep_len(as.numeric(yield), n) else if (!is.null(yfixed)) rep(yfixed, n) else predict_yield(x)
    if (path == "calcom") vals <- signif(vals, digits)
    keys <- if (n == 1L) paste(signif(c(vals, yv), digits), collapse = "|") else
      apply(signif(cbind(vals, yv), digits), 1, paste, collapse = "|")
    out <- rep(NA_real_, n)
    hit <- vapply(keys, function(k) !is.null(memo[[k]]), logical(1), USE.NAMES = FALSE)
    if (any(hit)) out[hit] <- vapply(keys[hit], function(k) memo[[k]], numeric(1), USE.NAMES = FALSE)
    todo <- which(!hit & !duplicated(keys))
    if (length(todo)) {
      ok <- stats::complete.cases(vals[todo, , drop = FALSE]) & !is.na(yv[todo])
      res <- rep(NA_real_, length(todo))
      if (any(ok)) {
        ti <- todo[ok]
        res[ok] <- if (path == "light") run_light(vals[ti, , drop = FALSE], yv[ti]) else run_calcom(vals[ti, , drop = FALSE], yv[ti])
      }
      #bounded memo (cleared when large)
      if (memo_n > 2e5) { rm(list = ls(memo), envir = memo); memo_n <<- 0L }
      for (k in seq_along(todo)) assign(keys[todo[k]], res[k], envir = memo)
      memo_n <<- memo_n + length(todo)
      out[!hit] <- vapply(keys[!hit], function(k) memo[[k]], numeric(1), USE.NAMES = FALSE)
    }
    out
  }
  base_vals <- setNames(vapply(seq_along(factor_map), function(j) {
    if (tgrp[j] == "input") base$time else as.numeric(basep[[tgrp[j]]][[tnm[j]]])
  }, numeric(1)), names(factor_map))
  structure(fun, class = c("doe_cost_fun", "function"), factor_map = factor_map, yield_response = yield_response,
            yield_unit = yield_unit, method = path, check = check,
            base = list(factors = base_vals / fscale, time = base$time, yield = base$yield, comode = a$comode))
}

#' @export
print.doe_cost_fun <- function(x, ...) {
  fm <- attr(x, "factor_map")
  cat("Specific-cost objective (cost per kg extract, calcom)\n")
  cat("  Factor map: ", paste0(names(fm), " -> ", fm, collapse = ", "), "\n", sep = "")
  yr <- attr(x, "yield_response")
  cat("  Yield: ", if (!is.na(yr)) yr else "fixed", " (", attr(x, "yield_unit"), ")\n", sep = "")
  cat("  Evaluation path: ", attr(x, "method"), "\n", sep = "")
  invisible(x)
}

#Internal: normalise / validate the 'cost' argument of doe_desir()
.desir_cost_spec <- function(cost) {
  if (is.null(cost)) return(NULL)
  if (is.function(cost)) cost <- list(fun = cost)
  if (!is.list(cost) || !is.function(cost[["fun"]])) stop("Argument 'cost' must be a list with element 'fun' (see doe_cost_objective())!")
  goal <- if (is.null(cost[["goal"]])) "min" else as.character(cost[["goal"]])[1]
  if (!goal %in% c("min", "max", "trg")) stop("The cost goal must be one of 'min', 'max' or 'trg'!")
  lim <- cost[["limits"]]
  if (is.null(lim) || !is.numeric(lim) || !length(lim) %in% c(2, 3) || any(!is.finite(lim)))
    stop("The cost 'limits' must be a numeric vector c(low, high) (or c(low, target, high) for goal 'trg')!")
  if (goal == "trg" && length(lim) != 3) stop("A target cost goal needs limits c(low, target, high)!")
  if (goal != "trg") lim <- lim[1:2]
  lim <- sort(lim)
  if (lim[1] >= lim[length(lim)]) stop("The cost limits must have low < high!")
  wt <- cost[["weights"]]
  if (is.null(wt)) wt <- cost[["wts"]]
  if (is.null(wt)) wt <- cost[["shape"]]
  if (is.null(wt)) wt <- 1
  wt <- as.numeric(wt)
  if (any(!is.finite(wt)) || any(wt < 0.1 | wt > 10)) stop("The cost desirability weight(s) must be between 0.1 and 10!")
  if (goal == "trg" && length(wt) == 1) wt <- rep(wt, 2)
  imp <- if (is.null(cost[["importance"]])) 1 else as.numeric(cost[["importance"]])[1]
  if (!is.finite(imp) || imp <= 0) stop("The cost importance must be a positive number!")
  nm <- if (is.null(cost[["name"]])) "SC_per_kg" else as.character(cost[["name"]])[1]
  yr <- if (!is.null(cost[["yield_response"]])) as.character(cost[["yield_response"]])[1] else attr(cost[["fun"]], "yield_response")
  if (is.null(yr)) yr <- NA_character_
  list(fun = cost[["fun"]], goal = goal, limits = lim, wt = wt, importance = imp, name = nm, yield_response = yr)
}

#Internal: coded -> real (uncoded) linear maps of the DoE factors (as doe_decode)
.desir_decoder <- function(doe_df, c_facs, uc_facs) {
  rng <- function(v) range(suppressWarnings(as.numeric(v)), na.rm = TRUE)
  maps <- lapply(seq_along(c_facs), function(i) {
    cr <- rng(doe_df[, c_facs[i]]); ur <- rng(doe_df[, uc_facs[i]])
    c(a = ur[1] - cr[1] * (ur[2] - ur[1]) / (cr[2] - cr[1]), b = (ur[2] - ur[1]) / (cr[2] - cr[1]))
  })
  names(maps) <- c_facs
  function(coded) {
    coded <- coded[c_facs]
    setNames(vapply(seq_along(c_facs), function(i) maps[[i]][["a"]] + maps[[i]][["b"]] * coded[[i]], numeric(1)), uc_facs)
  }
}

#Internal: cost values and their desirabilities for a data.frame of real factor values (one row per point)
.desir_cost_eval <- function(cs, xdf, yield = NULL) {
  n <- if (is.null(dim(xdf))) 1L else nrow(xdf)
  cv <- tryCatch(as.numeric(cs$fun(xdf, yield = yield)), error = function(e) rep(NA_real_, n))
  if (length(cv) != n) cv <- rep(NA_real_, n)
  dv <- rep(0, length(cv))
  okc <- is.finite(cv)
  if (any(okc)) dv[okc] <- desir_calc(cv[okc], goal = cs$goal, lim = cs$limits, wt = cs$wt)
  list(cost = cv, d = dv)
}

#Internal: append the cost row to the response-limits table of doe_desir()
.desir_cost_limrow <- function(resp_df, cs) {
  row <- data.frame(name = cs$name, goal = cs$goal, lower_lim = cs$limits[1],
                    target = if (cs$goal == "trg") cs$limits[2] else NA_real_,
                    upper_lim = cs$limits[length(cs$limits)], lower_wt = cs$wt[1],
                    upper_wt = if (length(cs$wt) > 1) cs$wt[2] else NA_real_,
                    importance = cs$importance, stringsAsFactors = FALSE)
  for (cn in setdiff(names(row), names(resp_df))) if (!all(is.na(row[[cn]]))) resp_df[[cn]] <- NA
  if (!"importance" %in% names(resp_df)) resp_df[["importance"]] <- 1
  ord <- intersect(names(row), names(resp_df))
  resp_df <- resp_df[, c(ord, setdiff(names(resp_df), ord)), drop = FALSE]
  row <- row[, intersect(names(resp_df), names(row)), drop = FALSE]
  for (cn in setdiff(names(resp_df), names(row))) row[[cn]] <- NA
  out <- rbind(resp_df, row[, names(resp_df), drop = FALSE])
  rownames(out) <- NULL
  out
}
