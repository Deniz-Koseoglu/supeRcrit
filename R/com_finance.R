#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Investment appraisal, uncertainty analysis, capital-cost estimation and
# multi-vessel scheduling built on top of calcom().
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# ---- internal: cash-flow engine ---------------------------------------------
# rev, var, fix: MONTHLY revenue, variable cash cost (scales with utilisation) and fixed cash
# cost at full utilisation in year 1 money. Returns list(table, metrics).
.cf_core <- function(rev, var, fix, capex, life, rate, tax, dep_years, wc_frac, salvage,
                     ramp, esc_rev, esc_cost, loss_carry, irr = TRUE) {
  yrs <- seq_len(life)
  util <- rep(1, life)
  nr <- min(length(ramp), life)
  if (nr > 0) util[seq_len(nr)] <- ramp[seq_len(nr)]
  revenue <- 12 * rev * util * (1 + esc_rev)^(yrs - 1)
  var_cost <- 12 * var * util * (1 + esc_cost)^(yrs - 1)
  fix_cost <- 12 * fix * (1 + esc_cost)^(yrs - 1)
  ebitda <- revenue - var_cost - fix_cost
  dep <- ifelse(yrs <= dep_years, (capex - salvage) / dep_years, 0)
  book_end <- capex - sum(dep)
  gain <- c(rep(0, life - 1), salvage - book_end)        # taxable gain (or loss) on disposal
  taxable <- ebitda - dep + gain
  taxes <- numeric(life)
  pool <- 0
  for (t in yrs) {
    if (loss_carry) {
      ti <- taxable[t] - pool
      if (ti > 0) { taxes[t] <- tax * ti; pool <- 0 } else { taxes[t] <- 0; pool <- -ti }
    } else taxes[t] <- tax * taxable[t]
  }
  wc <- wc_frac * revenue
  d_wc <- c(wc[-1], 0) - wc                               # investment for next year (recovery at end)
  d_wc[life] <- -wc[life]
  cf <- ebitda - taxes - d_wc + c(rep(0, life - 1), salvage)
  cf0 <- -capex - wc[1]
  tab <- data.frame(year = 0:life, utilisation = c(NA, util), revenue = c(0, revenue),
                    variable_cost = c(0, var_cost), fixed_cost = c(0, fix_cost), ebitda = c(0, ebitda),
                    depreciation = c(0, dep), taxable_income = c(0, taxable), tax = c(0, taxes),
                    working_capital_change = c(-wc[1], -d_wc), capex_salvage = c(-capex, c(rep(0, life - 1), salvage)),
                    cash_flow = c(cf0, cf))
  allcf <- tab$cash_flow
  disc <- (1 + rate)^-(0:life)
  tab$discounted_cf <- allcf * disc
  tab$cumulative_cf <- cumsum(allcf)
  tab$cumulative_dcf <- cumsum(tab$discounted_cf)
  npv <- sum(tab$discounted_cf)
  pv_in <- sum(tab$discounted_cf[-1])
  pi <- if (allcf[1] < 0) pv_in / -allcf[1] else NA_real_
  ir <- if (irr) .irr(allcf) else list(irr = NA_real_, note = "not computed")
  list(table = tab,
       metrics = list(npv = npv, irr = ir$irr, irr_note = ir$note,
                      payback = .payback(allcf), disc_payback = .payback(tab$discounted_cf),
                      pi = pi, annual_revenue_full = 12 * rev, annual_cash_cost_full = 12 * (var + fix)))
}

# NPV at rate r of cash flows cf[1] (t = 0) ... cf[n] (t = n - 1)
.npv <- function(cf, r) sum(cf / (1 + r)^(seq_along(cf) - 1))

# IRR by uniroot on NPV(r); NA with a reason when there is no sign change
.irr <- function(cf) {
  if (all(cf >= 0) || all(cf <= 0)) return(list(irr = NA_real_, note = "cash flows never change sign: IRR undefined"))
  grid <- c(-0.99, -0.95, -0.9, -0.8, -0.7, -0.6, -0.5, -0.4, -0.3, -0.2, -0.1, -0.05, 0,
            seq(0.025, 1, by = 0.025), 1.25, 1.5, 2, 3, 5, 10, 25, 100)
  v <- vapply(grid, function(r) .npv(cf, r), numeric(1))
  idx <- which(diff(sign(v)) != 0 & is.finite(v[-1]) & is.finite(v[-length(v)]))
  if (length(idx) == 0) return(list(irr = NA_real_, note = "NPV does not change sign between -99% and 10000%: IRR undefined"))
  roots <- vapply(idx, function(i) stats::uniroot(function(r) .npv(cf, r), c(grid[i], grid[i + 1]), tol = 1e-12)$root, numeric(1))
  nchg <- sum(diff(sign(cf[cf != 0])) != 0)
  note <- if (length(roots) > 1) sprintf("multiple IRRs (%s); the lowest is reported", paste(sprintf("%.4f", roots), collapse = ", ")) else
    if (nchg > 1) "non-conventional cash flow (several sign changes); IRR may not be unique" else ""
  list(irr = min(roots), note = note)
}

# Years until the cumulative cash flow turns non-negative (linear interpolation within the year)
.payback <- function(cf) {
  cum <- cumsum(cf)
  if (cum[1] >= 0) return(0)
  k <- which(cum >= 0)
  if (length(k) == 0) return(NA_real_)
  k <- k[1]                                              # index k corresponds to year k - 1
  (k - 2) + (-cum[k - 1]) / cf[k]
}

# Decompose a calcom() result into monthly revenue / variable / fixed CASH costs (no depreciation)
.calcom_decompose <- function(x, capex = NULL, envir = parent.frame()) {
  so <- x$simple_output
  inp <- stats::setNames(x$input$value, x$input$parameter)
  getp <- function(nm) if (nm %in% names(inp)) as.numeric(inp[[nm]]) else NA_real_
  capex0 <- getp("capex")
  if (is.null(capex)) capex <- capex0
  COL <- unname(x$extra[["col"]]); FCI <- unname(x$extra[["fci"]])
  turton <- 1.23 * (so$CRM + so$CUT) + 2.73 * COL + 0.304 * capex0 / 12
  if (isTRUE(all(abs(so$COM - turton) <= 1e-8 * pmax(1, abs(so$COM))))) {
    # Turton et al. (1998): the 0.304 FCI term includes 0.1 FCI/yr straight-line depreciation, so the cash
    # cost (COM without depreciation) is 0.204 FCI + 2.73 COL + 1.23 (CUT + CRM)
    mode <- "turton"
    var <- 1.23 * (so$CRM + so$CUT)
    fix <- rep(2.73 * COL + 0.204 * capex / 12, nrow(so))
  } else {
    mode <- "sum"
    co <- c(fci = 1, col = 1, crm = 1, cut = 1)
    ex <- x$extra
    if (all(paste0("coef_", names(co)) %in% names(ex))) {
      co <- stats::setNames(unname(ex[paste0("coef_", names(co))]), names(co))   # recorded by calcom()
    } else {                                                                   # results from older versions
      cf <- tryCatch(eval(x$call$coefs, envir = envir), error = function(e) NULL)
      if (is.numeric(cf) && all(names(co) %in% names(cf))) co <- cf[names(co)]
    }
    depr <- getp("depr")
    dep_m <- if (is.finite(depr)) capex0 * depr / 12 else 0
    var <- co[["crm"]] * so$CRM + co[["cut"]] * so$CUT
    fix <- rep(co[["col"]] * COL + co[["fci"]] * (FCI - dep_m), nrow(so))
    if (any(abs(var + fix + co[["fci"]] * dep_m - so$COM) > 1e-6 * pmax(1, abs(so$COM))))
      warning("Could not reproduce COM from its components (custom 'coefs' passed as a variable?); ",
              "cash costs assume coefs = 1.", call. = FALSE)
  }
  list(time = so[[1]], revenue = so$sales_volume, var = var, fix = fix, capex = capex, mode = mode)
}

#' @title Investment appraisal (cash flow, NPV, IRR, payback) for a COM scenario
#'
#' @description Builds an annual after-tax cash-flow table from a \code{\link{calcom}} result
#' (or from explicit monthly revenue and cost figures) and computes the net present value (NPV),
#' internal rate of return (IRR), simple and discounted payback and the profitability index.
#'
#' @param x A \code{\link{calcom}} result, or \code{NULL} when \code{revenue}/\code{opex_var} are given.
#' @param time For a \code{calcom} run on an extraction curve (several extraction times): the
#' extraction time to appraise (the nearest available is used). \code{NULL} (default) appraises
#' every time, returns the per-time metrics in \code{$by_time} and details the time with the
#' highest NPV.
#' @param revenue,opex_var,opex_fixed Explicit \strong{monthly} figures at full utilisation (USD/month):
#' sales revenue, variable cash cost (raw materials, utilities; scales with utilisation) and fixed
#' cash cost (labour, maintenance, overheads). Exclude depreciation. Ignored when \code{x} is given.
#' @param capex Fixed capital investment (USD) spent at year 0. Defaults to \code{fci["capex"]} of
#' the \code{calcom} run.
#' @param life Project life (years).
#' @param rate Discount rate (fraction, e.g. 0.10).
#' @param tax Corporate tax rate (fraction, e.g. 0.25).
#' @param dep_years Straight-line depreciation period (years); the depreciable base is
#' \code{capex - salvage}.
#' @param wc_frac Working capital as a fraction of annual revenue. It is invested one year ahead of
#' the revenue it supports (year-0 investment = \code{wc_frac} x year-1 revenue), adjusted every year and
#' recovered at the end of the life.
#' @param salvage Salvage value of the plant at the end of the life (USD); the difference with the
#' book value is taxed (or deducted) in the last year.
#' @param ramp Utilisation in the first year(s): a number or a vector (e.g. \code{c(0.5, 0.8)});
#' later years run at 1. Revenue and variable cost scale with utilisation; fixed cost does not.
#' @param escalation Annual escalation (fraction): one number for both revenue and cost, or
#' \code{c(revenue = , cost = )}.
#' @param loss_carry If \code{TRUE} (default) tax losses are carried forward against later profits;
#' if \code{FALSE} a negative taxable income gives a tax credit (e.g. group relief).
#'
#' @details
#' Cash costs from \code{calcom}: in Turton mode (\code{use_coefs = TRUE}),
#' \eqn{COM = 0.304 FCI + 2.73 COL + 1.23(CRM + CUT)} contains depreciation, so the cash cost is
#' \eqn{COM_d = 0.204 FCI + 2.73 COL + 1.23(CRM + CUT)}: the 0.304 FCI term includes 0.1 FCI per year of
#' straight-line depreciation (variable part \eqn{1.23(CRM+CUT)}).
#' In the default sum mode the cash cost is \eqn{CRM + CUT + COL + FMC} with the depreciation
#' share of FMC (\code{capex x depr / 12}) removed. Revenue is calcom's \code{sales_volume}.
#'
#' For year \eqn{t = 1..N}: \eqn{CF_t = R_t - C_t - Tax_t - \Delta WC_t (+ salvage + WC recovery at
#' N)}, \eqn{Tax_t = tax \times (R_t - C_t - D_t)} (with loss carry-forward), \eqn{CF_0 = -capex -
#' WC_1}. \eqn{NPV = \sum_t CF_t (1+r)^{-t}}; the IRR solves \eqn{NPV(IRR) = 0} (\code{uniroot}
#' over -99% to 10000%; \code{NA} with a reason in \code{irr_note} when the NPV never changes sign);
#' payback is interpolated linearly within the year in which the cumulative (discounted) cash flow
#' turns non-negative (\code{NA} if never); profitability index = PV of years 1..N / initial outlay.
#'
#' @return A list: \code{$cashflow} (annual table for the selected time), \code{$metrics}
#' (\code{npv}, \code{irr}, \code{irr_note}, \code{payback}, \code{disc_payback}, \code{pi}, ...),
#' \code{$by_time} (per-extraction-time metrics or \code{NULL}), \code{$time} (selected time) and
#' \code{$inputs}.
#' @export
#'
#' @references
#' Turton, R., Bailie, R.C., Whiting, W.B., Shaeiwitz, J.A. (1998), \emph{Analysis, Synthesis and
#' Design of Chemical Processes}, Prentice Hall, Upper Saddle River, NJ, USA.
#'
#' @examples
#' # Explicit numbers: 20 kUSD/month revenue, 8 kUSD variable + 5 kUSD fixed cost, 400 kUSD capex
#' cf <- com_cashflow(revenue = 20000, opex_var = 8000, opex_fixed = 5000, capex = 4e5,
#'                    life = 10, rate = 0.1, tax = 0.25, wc_frac = 0.1, ramp = c(0.6, 0.9))
#' cf$metrics[c("npv", "irr", "payback", "disc_payback", "pi")]
#'
#' @seealso \code{\link{calcom}}, \code{\link{com_sensitivity}}, \code{\link{com_montecarlo}}, \code{\link{capex_estimate}}
com_cashflow <- function(x = NULL, time = NULL, revenue = NULL, opex_var = NULL, opex_fixed = 0,
                         capex = NULL, life = 10, rate = 0.10, tax = 0.25, dep_years = life,
                         wc_frac = 0.10, salvage = 0, ramp = 1, escalation = 0, loss_carry = TRUE) {
  # checks
  chk01 <- function(v, nm) if (!is.numeric(v) || length(v) != 1 || !is.finite(v) || v < 0 || v >= 1)
    stop(sprintf("'%s' must be a single fraction in [0, 1) (e.g. 0.1 for 10%%)!", nm))
  chk01(tax, "tax"); chk01(wc_frac, "wc_frac")
  if (!is.numeric(rate) || length(rate) != 1 || rate <= -1 || rate > 1) stop("'rate' must be a fraction (e.g. 0.10)!")
  if (!is.numeric(life) || length(life) != 1 || life < 1 || life != round(life)) stop("'life' must be a whole number of years >= 1!")
  if (!is.numeric(dep_years) || dep_years < 1) stop("'dep_years' must be >= 1!")
  if (any(ramp < 0)) stop("'ramp' must be non-negative!")
  esc <- if (length(escalation) == 1) c(revenue = escalation, cost = escalation) else escalation
  if (!all(c("revenue", "cost") %in% names(esc))) stop("'escalation' must be one number or c(revenue = , cost = )!")

  if (!is.null(x)) {
    if (!is.list(x) || !all(c("simple_output", "input", "extra") %in% names(x))) stop("'x' must be a calcom() result!")
    dec <- .calcom_decompose(x, capex = capex, envir = parent.frame())
  } else {
    if (is.null(revenue) || is.null(opex_var) || is.null(capex)) stop("Without 'x', give 'revenue', 'opex_var' and 'capex'!")
    n <- max(length(revenue), length(opex_var), length(opex_fixed))
    dec <- list(time = if (n > 1) seq_len(n) else NA, revenue = rep_len(revenue, n), var = rep_len(opex_var, n),
                fix = rep_len(opex_fixed, n), capex = capex, mode = "explicit")
  }
  if (!is.finite(dec$capex) || dec$capex < 0) stop("'capex' is missing or negative!")
  if (salvage < 0 || salvage > dec$capex) stop("'salvage' must lie between 0 and capex!")

  run <- function(i, irr = TRUE) .cf_core(dec$revenue[i], dec$var[i], dec$fix[i], dec$capex, life, rate, tax,
                                          dep_years, wc_frac, salvage, ramp, esc[["revenue"]], esc[["cost"]],
                                          loss_carry, irr = irr)
  nt <- length(dec$revenue)
  by_time <- NULL
  if (nt == 1) {
    sel <- 1
  } else if (!is.null(time)) {
    if (!is.numeric(time) || length(time) != 1) stop("'time' must be a single number!")
    sel <- which.min(abs(dec$time - time))
    if (abs(dec$time[sel] - time) > 1e-8) message(sprintf("Using the nearest available time: %g", dec$time[sel]))
  }
  if (nt > 1) {
    res_all <- lapply(seq_len(nt), run)
    by_time <- data.frame(time = dec$time,
                          npv = vapply(res_all, function(r) r$metrics$npv, numeric(1)),
                          irr = vapply(res_all, function(r) r$metrics$irr, numeric(1)),
                          payback = vapply(res_all, function(r) r$metrics$payback, numeric(1)),
                          disc_payback = vapply(res_all, function(r) r$metrics$disc_payback, numeric(1)),
                          pi = vapply(res_all, function(r) r$metrics$pi, numeric(1)))
    if (is.null(time)) sel <- which.max(by_time$npv)
    res <- res_all[[sel]]
  } else res <- run(sel)

  list(cashflow = res$table, metrics = res$metrics, by_time = by_time,
       time = dec$time[sel],
       inputs = list(capex = dec$capex, monthly_revenue = dec$revenue[sel], monthly_var_cost = dec$var[sel],
                     monthly_fixed_cost = dec$fix[sel], cost_basis = dec$mode, life = life, rate = rate, tax = tax,
                     dep_years = dep_years, wc_frac = wc_frac, salvage = salvage, ramp = ramp,
                     escalation = esc, loss_carry = loss_carry))
}

# ---- internal: calcom argument handling for sensitivity / Monte Carlo --------
.calcom_args <- function(x, envir) {
  if (is.list(x) && all(c("simple_output", "call") %in% names(x))) {
    cl <- as.list(x$call)[-1]
    args <- tryCatch(lapply(cl, eval, envir = envir),
                     error = function(e) stop("Could not re-create the calcom() arguments from the result's call (",
                                              conditionMessage(e), "). Pass the list of calcom() arguments instead.", call. = FALSE))
  } else if (is.list(x) && all(c("input", "gen", "crm", "cut", "col", "fci") %in% names(x))) {
    args <- x
  } else stop("'x' must be a list of calcom() arguments (input, gen, crm, cut, col, fci, ...) or a calcom() result.")
  args$draw <- FALSE
  args$export <- "none"
  if (!is.data.frame(args$input)) args$input <- as.data.frame(t(args$input))
  args
}

.run_calcom_quiet <- function(args) {
  res <- NULL
  utils::capture.output(res <- do.call(calcom, args))
  res
}

.par_get <- function(args, fin, v) {
  if (v == "yield") return(1)
  sp <- strsplit(v, ".", fixed = TRUE)[[1]]
  if (length(sp) != 2) stop(sprintf("Variable '%s' must be written as 'group.name' (e.g. 'crm.pr_mat'), 'yield' or 'fin.<arg>'.", v))
  if (sp[1] == "fin") {
    if (!sp[2] %in% names(fin)) stop(sprintf("Unknown com_cashflow() argument '%s'.", sp[2]))
    return(fin[[sp[2]]])
  }
  if (!sp[1] %in% c("gen", "crm", "cut", "col", "fci", "auxpr", "auxfr")) stop(sprintf("Unknown calcom argument group '%s'.", sp[1]))
  g <- args[[sp[1]]]
  if (is.null(g) || !sp[2] %in% names(g) || is.na(g[[sp[2]]])) stop(sprintf("'%s' is not set in the calcom() arguments.", v))
  g[[sp[2]]]
}

.par_set <- function(args, fin, v, value) {
  if (v == "yield") {
    yv <- if (!is.null(args$invars)) args$invars[2] else names(args$input)[2]
    args$input[[yv]] <- args$input[[yv]] * value
  } else {
    sp <- strsplit(v, ".", fixed = TRUE)[[1]]
    if (sp[1] == "fin") fin[[sp[2]]] <- value else args[[sp[1]]][[sp[2]]] <- value
  }
  list(args = args, fin = fin)
}

.fin_defaults <- function(cf_args) {
  fm <- formals(com_cashflow)
  keep <- c("life", "rate", "tax", "wc_frac", "salvage", "ramp", "escalation", "loss_carry")
  bad <- setdiff(names(cf_args), c(keep, "dep_years"))
  if (length(bad) > 0) stop("Unsupported 'cf_args' element(s): ", paste(bad, collapse = ", "))
  d <- lapply(fm[keep], eval)
  d <- utils::modifyList(d, cf_args)
  if (is.null(d$dep_years)) d$dep_years <- d$life
  d
}

# metrics of one calcom run at the chosen time
.eval_point <- function(args, fin, time) {
  res <- .run_calcom_quiet(args)
  so <- res$simple_output
  i <- if (is.null(time)) 1 else which.min(abs(so[[1]] - time))
  cf <- do.call(com_cashflow, c(list(x = res, time = so[[1]][i]), fin))
  c(SC_per_kg = so$SC_per_kg[i], monthly_profit = so$monthly_profit[i], NPV = cf$metrics$npv)
}

.select_time <- function(args, fin, time) {
  base_res <- .run_calcom_quiet(args)
  so <- base_res$simple_output
  if (nrow(so) == 1) return(list(time = so[[1]][1], res = base_res))
  if (is.null(time)) {
    cf <- do.call(com_cashflow, c(list(x = base_res), fin))
    time <- cf$time
  } else time <- so[[1]][which.min(abs(so[[1]] - time))]
  list(time = time, res = base_res)
}

#' @title One-at-a-time (tornado) sensitivity of COM, profit and NPV
#'
#' @description Re-runs \code{\link{calcom}} varying each chosen input by \eqn{\pm}\code{delta}
#' (default 20%) or over user-given ranges, one at a time, and reports the change in specific
#' cost (COM per kg extract), monthly profit and NPV (\code{\link{com_cashflow}}), with a tornado chart.
#'
#' @param x A list of \code{calcom()} arguments (\code{input}, \code{gen}, \code{crm}, \code{cut},
#' \code{col}, \code{fci}, ...) or a \code{calcom()} result (its arguments are re-evaluated from
#' \code{$call} in \code{envir}).
#' @param vars Inputs to vary, written \code{"group.name"} (e.g. \code{"crm.pr_mat"},
#' \code{"gen.pr_sale"}, \code{"cut.pr_kwh"}, \code{"fci.capex"}, \code{"auxpr.oil"}), \code{"yield"}
#' (multiplies the whole response column), or \code{"fin.<arg>"} for a \code{com_cashflow()}
#' argument (e.g. \code{"fin.rate"}; affects NPV only). Defaults to the usual price and yield
#' drivers present in \code{x}.
#' @param delta Relative variation (fraction) applied as base x (1 - delta) and base x (1 + delta).
#' @param ranges Optional named list of \code{c(low, high)} absolute values overriding \code{delta}
#' for those variables (for \code{"yield"} give multipliers, e.g. \code{c(0.8, 1.1)}).
#' @param time Extraction time to evaluate for an extraction-curve input; \code{NULL} uses the
#' base-case time with the highest NPV (kept fixed for all runs).
#' @param metric Metric shown in the tornado plot: \code{"NPV"}, \code{"SC_per_kg"} or \code{"monthly_profit"}.
#' @param cf_args Named list of \code{\link{com_cashflow}} arguments (life, rate, tax, ...).
#' @param envir Environment in which to evaluate the call of a \code{calcom()} result.
#'
#' @return A list: \code{$data} (one row per variable and metric: base/low/high input values,
#' base/low/high results, changes and swing), \code{$base} (base-case metrics), \code{$time} and
#' \code{$plot} (ggplot tornado of \code{metric}, bars sorted by swing).
#' @export
#'
#' @examples
#' \dontrun{
#' args <- list(input = c(time = 120, yield = 6),
#'   gen = c(volex = 30, load = 9, pres = 300, temp = 40, flow = 3000, extime = 120,
#'           csol_flow = 300, dilfac = 2, pr_sale = 90),
#'   crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8, pr_csol = 2,
#'           recp = 60, rect = 10, sept = 55),
#'   cut = c(pw_main = 25, pr_kwh = 0.13),
#'   col = c(oper = 1, whr = 8, shifts = 3, wage = 940, wdays = 24),
#'   fci = c(capex = 150000, maint = 250, other = 1210, depr = 0.1))
#' sens <- com_sensitivity(args, cf_args = list(life = 10, rate = 0.1, tax = 0.25))
#' sens$plot
#' }
#'
#' @seealso \code{\link{com_cashflow}}, \code{\link{com_montecarlo}}
#' @import ggplot2
com_sensitivity <- function(x, vars = NULL, delta = 0.2, ranges = NULL, time = NULL,
                            metric = c("NPV", "SC_per_kg", "monthly_profit"), cf_args = list(),
                            envir = parent.frame()) {
  metric <- match.arg(metric)
  if (!is.numeric(delta) || delta <= 0 || delta >= 1) stop("'delta' must be a fraction in (0, 1)!")
  args <- .calcom_args(x, envir)
  fin <- .fin_defaults(cf_args)
  if (is.null(vars)) {
    cand <- c("gen.pr_sale", "yield", "crm.pr_mat", "crm.pr_msol", "crm.pr_csol", "cut.pr_kwh", "cut.pw_main",
              "col.wage", "fci.capex", paste0("auxpr.", names(args$auxpr)))
    vars <- cand[vapply(cand, function(v) isTRUE(tryCatch(is.finite(.par_get(args, fin, v)) && .par_get(args, fin, v) != 0,
                                                          error = function(e) FALSE)), logical(1))]
  }
  vars <- unique(c(vars, names(ranges)))
  st <- .select_time(args, fin, time)
  base <- .eval_point(args, fin, st$time)

  rows <- lapply(vars, function(v) {
    b <- .par_get(args, fin, v)
    lohi <- if (!is.null(ranges[[v]])) ranges[[v]] else b * c(1 - delta, 1 + delta)
    if (length(lohi) != 2) stop(sprintf("ranges[['%s']] must be c(low, high)!", v))
    out <- lapply(lohi, function(val) { s <- .par_set(args, fin, v, val); .eval_point(s$args, s$fin, st$time) })
    data.frame(variable = v, metric = names(base), base_value = b, low_value = lohi[1], high_value = lohi[2],
               base = unname(base), low = unname(out[[1]]), high = unname(out[[2]]),
               change_low = unname(out[[1]] - base), change_high = unname(out[[2]] - base),
               swing = abs(unname(out[[2]] - out[[1]])), stringsAsFactors = FALSE)
  })
  dat <- do.call(rbind, rows)
  rownames(dat) <- NULL

  pd <- dat[dat$metric == metric, ]
  pd$variable <- factor(pd$variable, levels = pd$variable[order(pd$swing)])
  bl <- unname(base[[metric]])
  lng <- rbind(data.frame(variable = pd$variable, case = sprintf("Low (-%g%% or low range)", 100 * delta),
                          ymin = pmin(bl, pd$low), ymax = pmax(bl, pd$low), val = pd$low),
               data.frame(variable = pd$variable, case = sprintf("High (+%g%% or high range)", 100 * delta),
                          ymin = pmin(bl, pd$high), ymax = pmax(bl, pd$high), val = pd$high))
  ylab <- c(NPV = "NPV (USD)", SC_per_kg = "Specific cost (USD/kg extract)", monthly_profit = "Monthly profit (USD)")[[metric]]
  plt <- ggplot(lng) +
    geom_rect(aes(xmin = .data[["ymin"]], xmax = .data[["ymax"]],
                  ymin = as.numeric(.data[["variable"]]) - 0.38, ymax = as.numeric(.data[["variable"]]) + 0.38,
                  fill = .data[["case"]]), alpha = 0.9) +
    geom_vline(xintercept = bl, linewidth = 0.6) +
    scale_y_continuous(breaks = seq_along(levels(pd$variable)), labels = levels(pd$variable)) +
    scale_fill_manual(values = c("#D95F0E", "#2C7FB8")) +
    labs(x = ylab, y = NULL, fill = NULL, title = paste("Tornado sensitivity:", metric),
         subtitle = sprintf("Base case = %s (extraction time %g)", format(round(bl, 2), big.mark = ","), st$time)) +
    theme_minimal(base_size = 11) + theme(legend.position = "bottom")

  list(data = dat, base = base, time = st$time, plot = plt)
}

# ---- internal: random draws ---------------------------------------------------
.rdist <- function(n, spec, base) {
  d <- spec$dist
  if (is.null(d)) stop("Each distribution needs a 'dist' element ('normal', 'uniform' or 'triangular').")
  rel <- isTRUE(spec$relative)
  sc <- if (rel) base else 1
  v <- switch(d,
    normal = {
      if (is.null(spec$mean) || is.null(spec$sd)) stop("normal needs 'mean' and 'sd'.")
      z <- stats::rnorm(n, spec$mean, spec$sd)
      if (!isFALSE(spec$nonneg)) {                        # truncate at zero by resampling
        k <- 0
        while (any(z < 0) && k < 100) { b <- z < 0; z[b] <- stats::rnorm(sum(b), spec$mean, spec$sd); k <- k + 1 }
        z <- pmax(z, 0)
      }
      z
    },
    uniform = {
      if (is.null(spec$min) || is.null(spec$max)) stop("uniform needs 'min' and 'max'.")
      stats::runif(n, spec$min, spec$max)
    },
    triangular = {
      a <- spec$min; b <- spec$max; cc <- spec$mode
      if (is.null(a) || is.null(b) || is.null(cc) || !(a <= cc && cc <= b && a < b)) stop("triangular needs min <= mode <= max (min < max).")
      u <- stats::runif(n); fc <- (cc - a) / (b - a)
      ifelse(u < fc, a + sqrt(u * (b - a) * (cc - a)), b - sqrt((1 - u) * (b - a) * (b - cc)))
    },
    stop(sprintf("Unknown distribution '%s'.", d)))
  v * sc
}

.fast_vars <- function(v) v %in% c("gen.pr_sale", "yield", "crm.pr_mat", "crm.pr_msol", "crm.pr_csol", "cut.pr_kwh",
                                   "cut.pw_main", "col.wage", "fci.capex", "fci.maint", "fci.other") |
  startsWith(v, "auxpr.") | startsWith(v, "fin.")

# Vectorised recompute of calcom's outputs for price/yield-type inputs, from one base run.
# Exact because these inputs enter calcom linearly (see com_montecarlo details).
.fast_eval <- function(args, base_res, time, draws, fin) {
  so <- base_res$simple_output
  i <- which.min(abs(so[[1]] - time))
  det <- base_res$output
  dcols <- grep("_min$", names(det))
  dv <- function(p) {
    r <- det[det$parameter == p, dcols, drop = FALSE]
    if (nrow(r) == 0 || is.na(r[1, i])) 0 else as.numeric(r[1, i])
  }
  n <- nrow(draws)
  P <- function(v) if (v %in% names(draws)) draws[[v]] else rep(.par_get(args, fin, v), n)
  Pn <- function(v) { r <- tryCatch(P(v), error = function(e) NULL); if (is.null(r)) rep(0, n) else r }
  ym <- if ("yield" %in% names(draws)) draws$yield else rep(1, n)
  raw_req <- dv("raw_req"); msol_req <- dv("msol_req"); csol_req <- dv("csol_req"); pwa_req <- dv("pwa_req")
  resp <- so[[2]][i]
  hours_on <- so[[1]][i] / 60 * so$monthly_cycles[i]
  aux <- rep(0, n)
  if (!any(is.na(args$auxpr)) && !any(is.na(args$auxfr))) {
    for (a in names(args$auxpr)) {
      pr <- if (paste0("auxpr.", a) %in% names(draws)) draws[[paste0("auxpr.", a)]] else args$auxpr[[a]]
      aux <- aux + raw_req * resp / 100 * ym * args$auxfr[[a]] * pr
    }
  }
  CRM <- raw_req * P("crm.pr_mat") + msol_req * P("crm.pr_msol") + csol_req * Pn("crm.pr_csol") + aux
  CUT <- (P("cut.pw_main") * hours_on + pwa_req) * P("cut.pr_kwh")
  COL <- P("col.wage") * args$col[["oper"]] * args$col[["shifts"]]
  capex <- P("fci.capex")
  depr <- if ("depr" %in% names(args$fci)) args$fci[["depr"]] else NA
  maint <- Pn("fci.maint"); other <- Pn("fci.other")
  dep_m <- if (is.finite(depr)) capex * depr / 12 else 0
  FCI <- maint + other + dep_m
  dilfac <- if ("dilfac" %in% names(args$gen)) args$gen[["dilfac"]] else NA
  extract <- raw_req * resp / 100 * ym * (if (!is.null(dilfac) && !is.na(dilfac) && dilfac > 0) dilfac else 1)
  svol <- P("gen.pr_sale") * extract
  if (isTRUE(args$use_coefs)) {
    COM <- 1.23 * (CRM + CUT) + 2.73 * COL + 0.304 * capex / 12
    var <- 1.23 * (CRM + CUT); fix <- 2.73 * COL + 0.204 * capex / 12
  } else {
    co <- c(fci = 1, col = 1, crm = 1, cut = 1)
    if (!is.null(args$coefs)) co[names(args$coefs)] <- args$coefs
    COM <- co[["crm"]] * CRM + co[["cut"]] * CUT + co[["fci"]] * FCI + co[["col"]] * COL
    var <- co[["crm"]] * CRM + co[["cut"]] * CUT; fix <- co[["col"]] * COL + co[["fci"]] * (FCI - dep_m)
  }
  mgp <- svol - COM
  tr <- args$taxrate
  mp <- if (!is.null(tr) && !is.na(tr)) mgp * (1 - tr / 100) else mgp
  npv <- vapply(seq_len(n), function(k) {
    f <- fin
    for (v in names(draws)[startsWith(names(draws), "fin.")]) f[[sub("^fin\\.", "", v)]] <- draws[[v]][k]
    .cf_core(svol[k], var[k], fix[k], capex[k], f$life, f$rate, f$tax, f$dep_years, f$wc_frac, f$salvage, f$ramp,
             .esc(f$escalation)[["revenue"]], .esc(f$escalation)[["cost"]], f$loss_carry, irr = FALSE)$metrics$npv
  }, numeric(1))
  data.frame(SC_per_kg = COM / extract, monthly_profit = mp, NPV = npv)
}

.esc <- function(e) if (length(e) == 1) c(revenue = e, cost = e) else e

#' @title Monte Carlo uncertainty analysis of COM, profit and NPV
#'
#' @description Samples chosen \code{\link{calcom}} inputs (and optionally
#' \code{\link{com_cashflow}} arguments) from normal, uniform or triangular distributions and
#' returns the resulting distributions of specific cost (USD/kg extract), monthly profit and NPV,
#' the probability that the NPV is positive, percentiles, and histogram / CDF plots.
#'
#' @param x A list of \code{calcom()} arguments or a \code{calcom()} result (see \code{\link{com_sensitivity}}).
#' @param dists A named list, one element per uncertain input (names as in
#' \code{\link{com_sensitivity}}: \code{"crm.pr_mat"}, \code{"gen.pr_sale"}, \code{"yield"},
#' \code{"cut.pr_kwh"}, \code{"crm.pr_msol"}, \code{"fin.rate"}, ...). Each element is a list with
#' \code{dist} (\code{"normal"}: \code{mean}, \code{sd}, truncated at zero unless \code{nonneg =
#' FALSE}; \code{"uniform"}: \code{min}, \code{max}; \code{"triangular"}: \code{min}, \code{mode},
#' \code{max}) and optionally \code{relative = TRUE}, meaning the parameters are multipliers of the
#' base value. \code{"yield"} is always a multiplier of the response column.
#' @param n Number of draws (default 1000).
#' @param seed Optional random seed. When given, the global RNG state (\code{.Random.seed}) is
#' restored on exit, so the call does not disturb the user's random stream.
#' @param time Extraction time for an extraction-curve input (\code{NULL}: base-case max-NPV time).
#' @param cf_args Named list of \code{\link{com_cashflow}} arguments.
#' @param method \code{"auto"} (default), \code{"fast"} or \code{"full"}. See Details.
#' @param envir Environment in which to evaluate the call of a \code{calcom()} result.
#'
#' @details
#' \strong{Speed.} A \code{calcom()} call takes roughly 0.05-0.1 s (it also builds its report
#' tables), so 1000 full re-runs would take over a minute. Prices, wages, capital, the main power
#' rating and the yield enter \code{calcom} linearly: CRM = raw x pr_mat + CO2 x pr_msol + co-solvent x
#' pr_csol + aux (proportional to yield x aux price), CUT = (pw_main x on-stream hours + auxiliary
#' kWh) x pr_kwh, extract = raw x yield x dilfac, revenue = pr_sale x extract. The \code{"fast"} path
#' therefore runs \code{calcom} once and recomputes these expressions vectorised for all draws
#' (identical to full re-runs; verified in the tests). Inputs that change process quantities
#' (pressure, flow, times, load, ...) or runs with \code{additional_responses} need
#' \code{method = "full"}, which \code{"auto"} selects automatically.
#'
#' @return A list: \code{$draws} (sampled inputs and outputs), \code{$summary} (mean, sd and 5/10/50/90/95th
#' percentiles of each output), \code{$p_npv_positive}, \code{$time}, \code{$method} and \code{$plots}
#' (\code{hist}: histograms of the three outputs; \code{cdf}: empirical CDF of the NPV).
#' @export
#'
#' @examples
#' \dontrun{
#' mc <- com_montecarlo(args, n = 2000, seed = 1,
#'   dists = list(crm.pr_mat = list(dist = "triangular", min = 0.4, mode = 0.5, max = 0.8),
#'                gen.pr_sale = list(dist = "normal", mean = 90, sd = 10),
#'                yield = list(dist = "uniform", min = 0.85, max = 1.1),
#'                cut.pr_kwh = list(dist = "uniform", min = 0.10, max = 0.18)),
#'   cf_args = list(life = 10, rate = 0.12, tax = 0.25))
#' mc$p_npv_positive; mc$summary; mc$plots$cdf
#' }
#'
#' @seealso \code{\link{com_sensitivity}}, \code{\link{com_cashflow}}
#' @import ggplot2
com_montecarlo <- function(x, dists, n = 1000, seed = NULL, time = NULL, cf_args = list(),
                           method = c("auto", "fast", "full"), envir = parent.frame()) {
  method <- match.arg(method)
  if (!is.list(dists) || is.null(names(dists)) || any(names(dists) == "")) stop("'dists' must be a named list!")
  if (!is.numeric(n) || n < 2) stop("'n' must be >= 2!")
  args <- .calcom_args(x, envir)
  fin <- .fin_defaults(cf_args)
  fastok <- all(.fast_vars(names(dists))) && is.null(args$additional_responses) &&
    !identical(args$comode, "cc_sfe")
  if (method == "auto") method <- if (fastok) "fast" else "full"
  if (method == "fast" && !fastok) stop("method = 'fast' supports only price/yield/capital/wage/pw_main and fin.* inputs ",
                                         "without additional responses; use method = 'full'.")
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
  draws <- as.data.frame(lapply(names(dists), function(v) {
    spec <- dists[[v]]
    if (v == "yield") spec$relative <- TRUE
    .rdist(n, spec, .par_get(args, fin, v))
  }))
  names(draws) <- names(dists)

  out <- if (method == "fast") .fast_eval(args, st$res, st$time, draws, fin) else {
    as.data.frame(do.call(rbind, lapply(seq_len(n), function(k) {
      a <- args; f <- fin
      for (v in names(draws)) { s <- .par_set(a, f, v, draws[[v]][k]); a <- s$args; f <- s$fin }
      .eval_point(a, f, st$time)
    })))
  }
  res <- cbind(draws, out)
  qs <- c(0.05, 0.10, 0.50, 0.90, 0.95)
  summ <- do.call(rbind, lapply(c("SC_per_kg", "monthly_profit", "NPV"), function(m) {
    v <- out[[m]]
    data.frame(output = m, mean = mean(v), sd = stats::sd(v),
               t(stats::setNames(stats::quantile(v, qs, names = FALSE), paste0("p", qs * 100))))
  }))
  p_pos <- mean(out$NPV > 0)

  lng <- data.frame(output = rep(c("Specific cost (USD/kg)", "Monthly profit (USD)", "NPV (USD)"), each = n),
                    value = c(out$SC_per_kg, out$monthly_profit, out$NPV))
  lng$output <- factor(lng$output, levels = unique(lng$output))
  hist_p <- ggplot(lng, aes(x = .data[["value"]])) +
    geom_histogram(bins = 40, fill = "#2C7FB8", colour = "white", linewidth = 0.2) +
    facet_wrap(~ output, scales = "free") +
    labs(x = NULL, y = "Count", title = sprintf("Monte Carlo (%d draws)", n)) +
    theme_minimal(base_size = 11)
  cdf_p <- ggplot(data.frame(NPV = out$NPV), aes(x = .data[["NPV"]])) +
    stat_ecdf(geom = "step", colour = "#2C7FB8", linewidth = 0.8) +
    geom_vline(xintercept = 0, linetype = 2) +
    labs(x = "NPV (USD)", y = "Cumulative probability",
         title = "NPV cumulative distribution", subtitle = sprintf("P(NPV > 0) = %.1f%%", 100 * p_pos)) +
    theme_minimal(base_size = 11)

  list(draws = res, summary = summ, p_npv_positive = p_pos, time = st$time, method = method,
       plots = list(hist = hist_p, cdf = cdf_p))
}

#' @title Chemical Engineering Plant Cost Index (CEPCI) annual values
#'
#' @description Annual-average CEPCI values (1957-59 = 100) used by \code{\link{capex_estimate}} to
#' escalate a reference cost to another year.
#'
#' @return A \code{data.frame} with columns \code{year}, \code{cepci} and \code{note}.
#' @export
#'
#' @details Source: \emph{Chemical Engineering} magazine, annual CEPCI averages (as widely reproduced,
#' e.g. in Turton et al. and Towler & Sinnott). The 2024 and 2025 values are approximate (2024 fell
#' slightly below 2023; 2025 was reported 1.6% above 2024) - replace them with the published figures
#' via the \code{cepci} argument of \code{\link{capex_estimate}} when available.
#'
#' @examples
#' tail(cepci_values())
cepci_values <- function() {
  yr <- 1995:2025
  v <- c(381.1, 381.7, 386.5, 389.5, 390.6, 394.1, 394.3, 395.6, 402.0, 444.2, 468.2, 499.6, 525.4, 575.4,
         521.9, 550.8, 585.7, 584.6, 567.3, 576.1, 556.8, 541.7, 567.5, 603.1, 607.5, 596.2, 708.0, 816.0,
         797.9, 795.0, 808.0)
  data.frame(year = yr, cepci = v, note = ifelse(yr >= 2024, "approximate", "Chemical Engineering annual average"),
             stringsAsFactors = FALSE)
}

#' @title Order-of-magnitude capital cost of an SFE plant
#'
#' @description Scales a reference SFE plant cost to another extractor volume, number of
#' extractors and design pressure with the six-tenths (or user) capacity exponent, escalates it with
#' the CEPCI and optionally applies a Lang/installation factor. The result is a class-5
#' (order-of-magnitude, roughly -30% to +50%) estimate; the default reference is indicative.
#'
#' @param volume_L Volume of one extractor (L).
#' @param n_extractors Number of extractors.
#' @param pressure Design pressure (bar).
#' @param year Target cost year (default 2023, the latest final CEPCI value in \code{\link{cepci_values}}).
#' @param ref Reference plant: list with \code{cost} (USD), \code{volume_L} (per extractor),
#' \code{n} (extractors), \code{pressure} (bar) and \code{year}. Default: 2 x 400 L, 1.65 million USD
#' (mid-point of the 1.5-1.8 million USD quoted for 2006), 300 bar (assumed design pressure),
#' year 2006 - from Meireles (2006). See Details.
#' @param exponent Capacity exponent on total extractor volume (default 0.6).
#' @param pressure_exponent Exponent on the design-pressure ratio (default 0.3; indicative, reflecting
#' that wall thickness - hence vessel mass - grows roughly with pressure while pumps and controls
#' scale more weakly; set 0 to ignore pressure).
#' @param cepci Optional named numeric vector (names = years) adding or overriding CEPCI values.
#' @param lang Installation / Lang factor applied to the scaled cost (default 1: the reference cost is
#' taken as an installed, turnkey skid price). Use e.g. 1.3-2 to add buildings, utilities and
#' installation to a skid quotation, or the classic Lang factors (3.10 solid, 3.63 solid-fluid, 4.74
#' fluid processing plants) when the reference is bare purchased equipment.
#' @param split Named fractions breaking the equipment cost down by item (must sum to 1). The default
#' split is an indicative engineering estimate for packaged SFE plants.
#'
#' @details
#' \deqn{C = C_{ref} \left(\frac{n V}{n_{ref} V_{ref}}\right)^{e} \left(\frac{P}{P_{ref}}\right)^{e_P}
#' \frac{CEPCI_{year}}{CEPCI_{ref}} \times Lang}
#' Reference data: Meireles (2006) reports that an industrial SFE unit with two 400 L extractors (about
#' 200 kg of raw material) cost about US$ 2 million in 1998 and US$ 1.5-1.8 million in 2006, and that a
#' pilot unit with two 5 L extractors costs US$ 100,000-200,000. With the defaults, scaling the
#' industrial reference down to 2 x 5 L gives about US$ 119,000 - inside the quoted pilot range, which
#' supports the six-tenths exponent over this range. The method follows the rapid COM estimation
#' approach of Rosa & Meireles (2005). Real quotations depend strongly on supplier, automation,
#' pressure rating, CO2 recycle design and location; treat the output as indicative only.
#'
#' @return A list: \code{$total} (USD), \code{$breakdown} (data.frame item/share/cost),
#' \code{$factors} (capacity, pressure, CEPCI and Lang factors) and \code{$inputs}.
#' @export
#'
#' @references
#' Meireles, M.A.A. (2006), 'Extracao supercritica: aspectos tecnicos e economicos', \emph{Revista
#' Fitos} \strong{2} (1), pp. 65-73.
#'
#' Rosa, P.T.V., Meireles, M.A.A. (2005), 'Rapid estimation of the manufacturing cost of extracts
#' obtained by supercritical fluid extraction', \emph{J. Food Eng.} \strong{67}, pp. 235-240,
#' DOI: \url{https://doi.org/10.1016/j.jfoodeng.2004.05.064}.
#'
#' Lang, H.J. (1948), 'Simplified approach to preliminary cost estimates', \emph{Chem. Eng.}
#' \strong{55} (6), pp. 112-113.
#'
#' @examples
#' capex_estimate(volume_L = 100, n_extractors = 2, pressure = 400)$total
#'
#' @seealso \code{\link{cepci_values}}, \code{\link{com_cashflow}}, \code{\link{vessel_schedule}}
capex_estimate <- function(volume_L, n_extractors = 2, pressure = 300, year = 2023,
                           ref = list(cost = 1.65e6, volume_L = 400, n = 2, pressure = 300, year = 2006),
                           exponent = 0.6, pressure_exponent = 0.3, cepci = NULL, lang = 1,
                           split = c(extractors = 0.30, separators = 0.10, co2_pump_recycle = 0.15,
                                     heat_exchangers_chiller = 0.12, co2_storage_makeup = 0.05,
                                     piping_valves = 0.10, instrumentation_control = 0.10,
                                     engineering_installation = 0.08)) {
  if (!is.numeric(volume_L) || volume_L <= 0) stop("'volume_L' must be positive!")
  if (!is.numeric(n_extractors) || n_extractors < 1) stop("'n_extractors' must be >= 1!")
  if (!all(c("cost", "volume_L", "n", "pressure", "year") %in% names(ref))) stop("'ref' needs cost, volume_L, n, pressure, year!")
  if (abs(sum(split) - 1) > 1e-6) stop("'split' must sum to 1!")
  tab <- cepci_values()
  ci <- stats::setNames(tab$cepci, tab$year)
  if (!is.null(cepci)) ci[names(cepci)] <- cepci
  getci <- function(y) { v <- ci[as.character(y)]; if (is.na(v)) stop(sprintf("No CEPCI value for %s: supply it via 'cepci'.", y)); unname(v) }
  f_cap <- ((volume_L * n_extractors) / (ref$volume_L * ref$n))^exponent
  f_p <- (pressure / ref$pressure)^pressure_exponent
  f_ci <- getci(year) / getci(ref$year)
  equip <- ref$cost * f_cap * f_p * f_ci
  total <- equip * lang
  bd <- data.frame(item = names(split), share = unname(split), cost = unname(split) * equip, stringsAsFactors = FALSE)
  if (lang != 1) bd <- rbind(bd, data.frame(item = "installation_lang_extra", share = NA, cost = total - equip))
  list(total = total, breakdown = bd,
       factors = c(capacity = f_cap, pressure = f_p, cepci = f_ci, lang = lang),
       inputs = list(volume_L = volume_L, n_extractors = n_extractors, pressure = pressure, year = year,
                     ref = ref, exponent = exponent, pressure_exponent = pressure_exponent))
}

#' @title Multi-extractor scheduling, capacity and optimal extraction time
#'
#' @description For \code{n} extractors sharing one CO2 recycle loop, computes staggered cycles per
#' month, annual raw-material capacity and CO2-pump utilisation; with a yield-vs-time curve it also
#' finds the extraction time that minimises the cost per kg of extract (and maximises profit if a
#' sale price is given).
#'
#' @param n_extractors Number of extractors.
#' @param extime Extraction time (min). Ignored for the optimisation grid when \code{yield_curve} is given.
#' @param changeover Load/unload, pressurise/depressurise time per batch (min).
#' @param hours_per_day,days_per_month,months Operating hours per day, days per month and months per year.
#' @param load_kg Raw material per extractor charge (kg).
#' @param arrangement \code{"staggered"} (default; one extractor on-stream at a time while the others
#' are being changed over, a single pump sized for one vessel) or \code{"parallel"} (all extractors
#' on-stream together and changed over together, pump flow split between them).
#' @param whole_cycles Count only complete batches per day (\code{floor}, as \code{\link{calcom}}
#' does). Default \code{TRUE}.
#' @param yield_curve Optional \code{data.frame} with extraction time (min, first column) and yield
#' (percent of load, second column); interpolated linearly, never extrapolated.
#' @param cost Named monthly cost model for the optimisation: \code{fixed_month} (USD/month: labour,
#' overheads, capital charge), \code{per_batch} (USD per batch: raw material, vented CO2, consumables)
#' and \code{per_hour} (USD per on-stream hour: CO2 make-up, electricity, utilities).
#' @param pr_sale Optional extract sale price (USD/kg) to report the profit-maximising time.
#' @param step Time step (min) of the optimisation grid.
#'
#' @details Staggered: batch interval \eqn{\tau = \max(t_{ex}, (t_{ex}+t_{c})/n)}, pump utilisation
#' \eqn{t_{ex}/\tau}. Parallel: \eqn{n} batches every \eqn{t_{ex}+t_{c}}, utilisation \eqn{t_{ex}/(t_{ex}+t_{c})}.
#' Batches per month = \eqn{\lfloor 60 H/\tau \rfloor \times D} (per vessel group for parallel).
#' With one extractor both reduce to \code{calcom}'s cycle count. Cost per kg = (fixed_month +
#' batches x per_batch + on-stream hours x per_hour) / (batches x load x yield/100); for the
#' parallel arrangement \code{per_hour} is taken per on-stream hour of the whole group.
#'
#' @return A list: \code{$schedule} (one-row data.frame for \code{extime}: batch interval, batches per
#' day/month, annual capacity kg, pump utilisation), \code{$curve} (per extraction time, if
#' \code{yield_curve} given), \code{$optimum} (time minimising cost per kg, and maximising profit if
#' \code{pr_sale}) and \code{$plot}.
#' @export
#'
#' @examples
#' yc <- data.frame(time = c(0, 30, 60, 90, 120, 180, 240), yield = c(0, 3, 4.8, 5.8, 6.3, 6.8, 7))
#' vs <- vessel_schedule(n_extractors = 2, extime = 120, changeover = 45, load_kg = 50,
#'                       yield_curve = yc, cost = c(fixed_month = 20000, per_batch = 60, per_hour = 25))
#' vs$schedule; vs$optimum
#'
#' @seealso \code{\link{calcom}}, \code{\link{capex_estimate}}
#' @import ggplot2
vessel_schedule <- function(n_extractors = 2, extime = 120, changeover = 45, hours_per_day = 24,
                            days_per_month = 24, months = 12, load_kg = NULL,
                            arrangement = c("staggered", "parallel"), whole_cycles = TRUE,
                            yield_curve = NULL, cost = c(fixed_month = 0, per_batch = 0, per_hour = 0),
                            pr_sale = NULL, step = 1) {
  arrangement <- match.arg(arrangement)
  if (n_extractors < 1 || extime <= 0 || changeover < 0) stop("Need n_extractors >= 1, extime > 0, changeover >= 0!")
  sched <- function(t) {
    if (arrangement == "staggered") {
      tau <- pmax(t, (t + changeover) / n_extractors); per <- 1
      util <- t / tau
    } else {
      tau <- t + changeover; per <- n_extractors
      util <- t / tau
    }
    groups_day <- hours_per_day * 60 / tau
    if (whole_cycles) groups_day <- floor(groups_day + 1e-9)
    bd <- groups_day * per
    # on-stream pump hours per day: staggered = one vessel at a time; parallel = whole group at once
    on_h <- groups_day * t / 60
    data.frame(extime = t, batch_interval_min = tau, batches_per_day = bd, batches_per_month = bd * days_per_month,
               pump_hours_per_month = on_h * days_per_month, pump_utilisation = util,
               annual_capacity_kg = if (is.null(load_kg)) NA_real_ else bd * days_per_month * months * load_kg)
  }
  out <- list(schedule = sched(extime))
  if (!is.null(yield_curve)) {
    if (is.null(load_kg)) stop("'load_kg' is needed with 'yield_curve'!")
    yc <- yield_curve[order(yield_curve[[1]]), ]
    cdef <- c(fixed_month = 0, per_batch = 0, per_hour = 0)
    if (!all(names(cost) %in% names(cdef))) stop("'cost' names must be among fixed_month, per_batch, per_hour!")
    cdef[names(cost)] <- cost
    cost <- cdef
    tg <- seq(max(step, min(yc[[1]][yc[[1]] > 0])), max(yc[[1]]), by = step)
    cv <- sched(tg)
    cv$yield_pct <- stats::approx(yc[[1]], yc[[2]], xout = tg, rule = 1)$y
    cv$extract_kg_month <- cv$batches_per_month * load_kg * cv$yield_pct / 100
    cv$cost_month <- cost[["fixed_month"]] + cv$batches_per_month * cost[["per_batch"]] + cv$pump_hours_per_month * cost[["per_hour"]]
    cv$cost_per_kg <- cv$cost_month / cv$extract_kg_month
    if (!is.null(pr_sale)) cv$profit_month <- cv$extract_kg_month * pr_sale - cv$cost_month
    ok <- is.finite(cv$cost_per_kg) & cv$extract_kg_month > 0
    best <- cv[ok, ][which.min(cv$cost_per_kg[ok]), ]
    opt <- c(time_min_cost = best$extime, min_cost_per_kg = best$cost_per_kg)
    if (!is.null(pr_sale)) {
      bp <- cv[ok, ][which.max(cv$profit_month[ok]), ]
      opt <- c(opt, time_max_profit = bp$extime, max_profit_month = bp$profit_month)
    }
    out$curve <- cv
    out$optimum <- opt
    out$plot <- ggplot(cv[ok, ], aes(x = .data[["extime"]], y = .data[["cost_per_kg"]])) +
      geom_line(colour = "#2C7FB8", linewidth = 0.8) +
      geom_vline(xintercept = best$extime, linetype = 2, colour = "darkgreen") +
      labs(x = "Extraction time (min)", y = "Cost (USD/kg extract)",
           title = sprintf("%d extractor(s), %s: cost per kg vs extraction time", n_extractors, arrangement),
           subtitle = sprintf("Minimum %.2f USD/kg at %g min", best$cost_per_kg, best$extime)) +
      theme_minimal(base_size = 11)
  }
  out
}
