# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# FUNCTION: Combine two or more models with same DOE but different responses into a Desirability Function
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Combine models with different responses into a Desirability Function
#'
#' @description Calculates individual and overall desirability function from two or more models (linear or quadratic)
#' output from the \code{\link{doe_analyze}} function.
#' See \strong{Details} and \strong{References} for further information.
#'
#' @param mods A \code{list} of DoE model results output from function \code{\link{doe_analyze}}.
#' @param dsrng A named \code{list} of \code{numeric} vectors of length 2 or 3 specifying lower and upper response limits as well as
#' (\strong{optionally}) the target for each model in \code{mods}. The target can \strong{only} be specified if the
#' corresponding element of \code{obj} is set to \code{"trg"}. The list elements must have names identical to those of responses.
#' @param frng An optional \strong{named} \code{list} of \code{numeric} vectors of length 2 containing lower and upper limits of
#' all factors. Names must correspond to those of \strong{coded} factors (i.e. capital letters).
#' If set to the \code{"default"} value, uses the full range of each factor.
#' @param obj Either a single string or \code{character} vector denoting the objective of desirability function.
#' Each element must be one of: \code{"min"} (response minimization), \code{"max"} (maximization), or \code{"trg"}
#' (a specific response target). When a string is given, the value applies to all models in \code{mods}.
#' @param dtype A \code{character} string specifying whether \code{"coded"} (default) or \code{"uncoded"} factor values should be
#' used for processing. \strong{Note} that ranges in \code{frng} must be provided based on this option.
#' @param wts A \code{list} of desirability weights between \strong{0.1 and 10} where each element corresponds to a model
#' in \code{mods} and its associated \code{obj} and must either be a single \code{numeric} value or a vector of length
#' 2 when the corresponding \code{obj} is set to \code{"trg"} (in such cases, the \strong{first and second} elements are weights
#' used for values \strong{lower and higher} than the target, respectively).
#' @param spts A \code{numeric} vector of length 2 providing the number of desirability optimization starting points
#' to be randomly generated (\strong{element 1}), and those to be retrieved from the original model \code{data.frame} (\strong{element 2}).
#' Defaults to \code{c(100,10)}.
#' @param modbase A \code{character} string specifying which model from each element of \code{mods} should be
#' used for processing. One of \code{"initial"} or \code{"final"} (default).
#' @param optmet optimization method. One of \code{"optim"} (uses the eponymous \code{\link[stats]{optim}} function) or
#' \code{"nlopt"} (uses the \strong{NLopt} library for non-linear optimization).
#' @param kmed The \strong{optional} number of clusters to use for Partitioning Around Medoids (PAM) clustering.
#' May be set to a specific integer, \code{"auto"} for automatic choice of appropriate cluster number, or \code{NA}
#' (\strong{default}, clustering \strong{not run}).
#' @param export An \strong{existing} folder path where a .CSV of the results should be exported.
#' @param silent A \code{logical} specifying whether useful updates in the console during processing should be suppressed.
#' Defaults to \code{FALSE}.
#' @param seed Optional integer seed for the random optimisation starting points, for reproducible results
#' (the global random-number state is restored afterwards). Defaults to \code{NA} (not seeded).
#' @param importance A positive \code{numeric} vector of response importances (Design-Expert style, usually 1 to 5),
#' one per response in the same order as \code{dsrng} (or named by response), or a single value for all. The overall
#' desirability becomes the weighted geometric mean \eqn{D = (\prod d_i^{w_i})^{1/\sum w_i}}. Defaults to equal
#' importances (\code{rep(1, length(mods))}), which gives the unweighted geometric mean (unchanged results).
#' @param cost Optional cost-of-manufacturing objective, added as one more desirability term: a \code{list} with
#' \code{fun} (a function of the real factor values, usually from \code{\link{doe_cost_objective}}), \code{goal}
#' (\code{"min"}, default), \code{limits} (\code{c(low, high)}: full desirability at or below \code{low}, none at or
#' above \code{high}), optional \code{weights} (shape weight, 0.1-10; default 1), \code{importance} (default 1),
#' \code{name} (default \code{"SC_per_kg"}) and \code{yield_response} (defaults to the function's attribute; when it
#' names one of the responses, its predicted value is passed to \code{fun} as the yield). Design factors absent from
#' every model are not optimised: for the cost they are held at the centre of their design range.
#' Defaults to \code{NULL} (no cost term; results identical to a run without it).
#'
#' @details
#' This function retrieves two or more responses from various DoE-derived linear and/or quadratic models analyzed by \code{\link{doe_analyze}}
#' and transforms each response into a desirability function using the approach of Derringer and Suich (1980) for simultaneous
#' optimization of several responses. The overall desirability is then calculated and optimized by non-linear techniques including
#' \code{\link[stats]{optim}} and the \strong{NLopt} library.
#'
#' The process allows for calculation of one of three types of desirability functions including:
#' \enumerate{
#' \item \strong{Larger-The-Best (LTB)}: A maximization function.
#' \item \strong{Smaller-The-Best (STB)}: A minimization function.
#' \item \strong{Nominal-The-Best (NTB)}: A function targeting a specific optimal response value.
#' }
#'
#' The response \eqn{\hat{Y}_i} as well as its minimum (\eqn{Y_{i\ast}}) and maximum (\eqn{Y_{i}^{\ast}}) acceptable values are incorporated
#' into the calculation of a desirability \eqn{d_i} where \eqn{0 \leq d_i \leq 1}. A weight \eqn{0.1 \leq r1 \leq 10} is also added
#' to modify the relative influence of the response value on desirability. When \eqn{r<1}, the desirability increases at a lower rate
#' above \eqn{Y_{i\ast}}, decreasing the relative importance of the response. The reverse is true when \eqn{r>1}, rapidly increasing
#' desirability above \eqn{Y_{i\ast}} and increasing importance of the response. The overall desirability equations for
#' \strong{one-sided transformations} is:
#'
#' \deqn{d_i = 0 \text{ if } \hat{Y}_i \leq Y_{i\ast}}
#' \deqn{d_i = [(\hat{Y}_i - Y_{i\ast})/(Y_i^\ast - Y_{i\ast})]^{r1} \text{ if } Y_{i\ast} < \hat{Y}_i < Y_i^\ast}
#' \deqn{d_i = 1 \text{ if } \hat{Y}_i \geq Y_i^\ast}
#'
#' Upper, lower, or both limits can be set for each response.
#'
#' For two-sided transformations required by the \strong{NLB} approach, the value \eqn{\hat{Y}_i} has both a \strong{minimum and maximum}
#' constraint and the value chosen for \eqn{c_i} is based on maximum desirability provided within the constraints of \eqn{Y_{i\ast}}
#' and \eqn{Y_{i}^{\ast}}. The relative importance of each side of this target value is adjusted by factors \eqn{r1} and \eqn{r2}.
#' The associated equations are as follows:
#'
#' \deqn{d_i = ((\hat{Y}_i - Y_{i\ast})/(c_i - Y_{i\ast}))^{r1} \text{ if } Y_{i\ast} \leq \hat{Y}_i \leq c_i}
#' \deqn{d_i = ((\hat{Y}_i - Y_i^\ast)/(c_i - Y_i^\ast))^{r2} \text{ if } c_i < \hat{Y}_i \leq Y_i^\ast}
#' \deqn{d_i = 0 \text{ if } \hat{Y}_i < Y_{i\ast} \text{ or } \hat{Y}_i > Y_i^\ast}
#'
#' The \strong{overall} desirability \eqn{OD} may then be calculated by taking the \strong{geometric mean} of individual response desirability values:
#'
#' \deqn{OD = (d_1 \times d_2 \times ... \times d_k)^{1/k}}
#'
#' When response \code{importance} values \eqn{w_i} are given, the weighted geometric mean of Derringer and Suich (1980)
#' is used instead: \eqn{OD = (d_1^{w_1} \times ... \times d_k^{w_k})^{1/\sum w_i}}. Importance (how much a response
#' matters relative to the others) is distinct from the shape weights \code{wts}, which change the curvature of each
#' individual desirability function.
#'
#' Both individual and overall desirability may be optimized using \strong{non-linear techniques}.
#'
#' \strong{Categorical factors.} When any model in \code{mods} was fitted with categorical factors (see the
#' \code{cat_facs} argument of \code{\link{doe_analyze}}), every combination of their levels is optimised separately:
#' each model is conditioned on the combination with \code{\link{doe_cat_condition}} (a factor shared by several
#' responses takes the same level in all of them) and the numeric optimisation above is run on the conditioned models
#' (with the same \code{seed} for every combination). The solutions of all combinations are pooled and ranked by
#' overall desirability; the categorical levels are added as extra columns named after the factors. Ranges in
#' \code{frng} apply to the numeric factors only. Models without categorical factors give exactly the same results as
#' before.
#'
#' @references
#' Cardoso, R.P., da Motta Reis, J.S., Silva, D.E.W., de Barros, J.G.M., Sampaio, N.A.S. (2023), 'How to perform a simultaneous optimization with several response variables', \emph{Management and Administrative Professional Review} \strong{14} (1), pp. 564-578, DOI: \url{http://dx.doi.org/10.7769/gesec.v14i1.1536}.
#'
#' Cojocaru, C., Khayet, M., Zakrzewska-Trznadel, G., Jaworska, A. (2009), 'Modeling and multi-response optimization of pervaporation of organic aqueous solutions using desirability function approach', \emph{Journal of Hazardous Materials} \strong{167}, pp. 52-63, DOI: \url{http://dx.doi.org/10.1016/j.jhazmat.2008.12.078}.
#'
#' Derringer, G., Suich, R. (1980), 'Simultaneous Optimization of Several Response Variables', \emph{Journal of Quality Technology} \strong{12} (4), pp. 214-219, DOI: \url{https://doi.org/10.1080/00224065.1980.11980968}.
#'
#' @return A named \code{list} containing the following elements:
#' \enumerate{
#' \item \strong{$factor_lims}: A \code{data.frame} summarizing the names, objectives, and lower/upper limits of all factors from \code{frng}.
#' \item \strong{$response_lims}: A \code{data.frame} with names, desirability function objectives, lower/upper limits, and weights of all
#' responses from \code{dsrng}.
#' \item \strong{$mod_sums}: A \code{data.frame} summarizing key performance metrics from models.
#' \item \strong{$orig_data}: The original input \code{data.frame} used to build the models, including coded and uncoded factor levels,
#' responses, as well as corresponding individual and overall desirability values.
#' \item \strong{$output_data}: The results of local desirability optimization from all starting points specified in \code{spts},
#' including individual and overall desirabilities.
#' \item \strong{$unique_solutions}: A \code{data.frame} of statistically unique solutions derived from \code{$output_data}.
#' \item \strong{$call}: The function call.
#' \item \strong{$cost}: (\strong{only} when \code{cost} is given) the cost settings (\code{name}, \code{goal},
#' \code{limits}, \code{weights}, \code{importance}, \code{yield_response}, \code{factor_map}, \code{method},
#' \code{held}) and the cost function \code{fun}. The predicted cost and its desirability (\code{di_<name>}) are
#' then also columns of \code{$orig_data}, \code{$output_data} and \code{$unique_solutions}, and the cost appears as
#' the last row of \code{$response_lims}.
#' \item \strong{$categorical}, \strong{$combination_summary}, \strong{$by_combination}: (\strong{only} with categorical
#' factors) a \code{data.frame} of the categorical factors and their levels; the best solution of every level
#' combination (levels, overall desirability \code{DO}, factor values, predicted responses, number of unique solutions
#' and a \code{status} that is \code{"ok"} or the error message), ranked by \code{DO}; and the full numeric
#' \code{doe_desir} result of each combination (named \code{"<factor>=<level>, ..."}, with its \code{$levels}). The
#' level columns also appear in \code{$orig_data}, \code{$output_data} and \code{$unique_solutions}.
#' }
#' @export
#'
#' @examples
#' # Calculate overall desirability among 3 responses
#' doe_lst1 <- load_internal("doe_lst1")
#'
#' desires <- doe_desir(
#'   mods = doe_lst1,
#'   dsrng = list(
#'     CarnosicAcid_mgg = c(0, 150),
#'     Carnosol_mgg = c(0, 65), ExtYield = c(1, 7)
#'   ),
#'   frng = list(B = c(40, 60), A = c(10, 30), C = c(1, 3)),
#'   obj = c("max", "max", "max"),
#'   dtype = "uncoded",
#'   wts = rep(1, 3),
#'   spts = c(100, 10),
#'   modbase = "final",
#'   optmet = "nlopt",
#'   kmed = "auto",
#'   export = "none",
#'   silent = FALSE
#' )
#'
#' @seealso \code{\link{doe_analyze}}, \code{\link{get_meq}}
#'
#' @importFrom stats optim setNames
#' @importFrom cluster pam
#' @importFrom factoextra fviz_nbclust
#' @importFrom nloptr nloptr
#'
doe_desir <- function(mods, dsrng, frng = "default", obj = rep("max", length(mods)), dtype = "coded",
                      wts = lapply(obj, function(x) if (x == "trg") rep(1, 2) else 1), spts = c(100, 10),
                      modbase = "final", optmet = "nlopt", kmed = NA, export = "none", # optype = "single" "multi"
                      silent = FALSE, seed = NA, importance = rep(1, length(mods)), cost = NULL) {
  # Models with categorical factors: optimise every level combination separately (numeric models are unaffected)
  cfac <- .desir_cat_factors(mods)
  if (!is.null(cfac)) {
    return(.desir_cat_run(mods, cfac, args = list(dsrng = dsrng, frng = frng, obj = obj, dtype = dtype, wts = wts, spts = spts,
                                                  modbase = modbase, optmet = optmet, kmed = kmed, export = export,
                                                  silent = silent, seed = seed, importance = importance, cost = cost),
                          call = match.call()))
  }
  # Reproducible random starting points when a seed is given (the caller's RNG state is restored on exit)
  if (!is.na(seed)) {
    old_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
    on.exit(if (is.null(old_seed)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
    set.seed(seed)
  }
  # Preliminary checks
  if (!is.logical(silent)) stop("Argument 'silent' must be logical!")
  if (export != "none" & !dir.exists(export)) stop("The chosen export directory does not exist!")
  if (!dtype %in% c("coded", "uncoded")) stop("Data type 'dtype' must be one of 'coded' or 'uncoded'!")
  if (!optmet %in% c("optim", "nlopt")) stop("Optimization method 'optmet' must be one of 'optim' or 'nlopt'!")
  if ((!is.na(kmed) & kmed != "auto" & !is.numeric(kmed)) | length(kmed) != 1) stop("K-medoids control 'kmed' must
                                                                                either be a single numeric value,
                                                                                NA, or set to 'default'!")
  # Extract data from model list
  if (!silent) cat("\nPreparing data...")
  prepres <- desir_prep(mods, modbase, eqbase = modbase)
  # list2env(prepres, envir = environment())
  doe_df <- prepres[["doe_df"]]
  eqs <- prepres[["eqs"]]
  c_facs <- prepres[["c_facs"]]
  uc_facs <- prepres[["uc_facs"]]
  c_tot <- prepres[["c_tot"]]
  uc_tot <- prepres[["uc_tot"]]
  cf_lst <- prepres[["cf_lst"]]
  ucf_lst <- prepres[["ucf_lst"]]
  resps <- prepres[["resps"]]

  relfacs <- if (dtype == "coded") c_facs else uc_facs # Factors relevant for various specific operations

  # Preliminary checks (continued)
  if (length(spts) != 2 | !is.numeric(spts) | spts[2] > nrow(doe_df) | any(spts < 0) | all(spts <= 0)) {
    stop("The starting points of optimization ('spts') must be a numeric vector of length 2.
         The second element must not exceed the number of model data points.")
  }

  trgchk <- which(obj %in% "trg")
  if (!is.list(dsrng) || length(dsrng) != length(mods) || !all(lengths(dsrng) %in% c(2, 3)) || !all(sapply(dsrng, is.numeric)) || !all(names(dsrng) %in% resps)) {
    stop("Argument 'dsrng' must be a list of numeric vectors of length 2 (or 3 for target objectives) containing minimum and maximum limits for responses!")
  } else if (length(trgchk) > 0) {
    for (i in trgchk) if (length(dsrng[[i]]) != 3) stop("When any objective ('obj') is set to target mode ('trg'),
                                                    the corresponding response limit vector ('dsrng') must be of length 3!")
  }

  if (!any(frng %in% "default")) {
    if (!is.list(frng)) {
      stop("The permissible factor ranges 'frng' must be a list of numeric vectors!")
    } else if (!all(sapply(frng, is.numeric)) || any(lengths(frng) != 2)) {
      stop("Each element of 'frng' must be a numeric vector of length 2!")
    }

    if (!all(names(frng) %in% c_facs)) { # relfacs
      # stop("Argument 'frng' must be named with factor names (coded or uncoded)!")
      misnms <- which(!names(frng) %in% c_facs)
      if (!silent) cat("\nRemoving the following ", length(misnms), " unrecognized names from 'frng': ", names(frng)[misnms], "...", sep = "")
      frng <- frng[-misnms]
    }
    # Factors without a specified range use their full range
    misfacs <- which(!c_facs %in% names(frng))
    for (i in misfacs) frng[[c_facs[i]]] <- range(doe_df[, relfacs[i]])
  } else if (length(frng) == 1 & frng == "default") {
    if (!silent) cat("\nSetting default factor limits since specific ranges were not provided...")
    frng <- setNames(lapply(relfacs, function(x) range(doe_df[, x])), c_facs)
  }

  if (!all(obj %in% c("min", "max", "trg"))) stop("All elements of 'obj' must be one of: 'min', 'max', or 'trg'!")
  if (length(obj) != 1 & length(obj) != length(mods)) {
    stop("Vector of objectives 'obj' must either be of length 1 or that of 'mods'!")
  } else if (length(obj) == 1) obj <- rep(obj, length(mods))

  if (!is.list(wts)) wts <- as.list(wts)
  if (any(sapply(wts, function(x) !is.numeric(x)))) stop("The desirability function weights ('wts') must be numeric!")
  if (any(unlist(wts) < 0.1 | unlist(wts) > 10)) stop("Desirability weights 'wts' must all be between 0.1 and 10!")
  if (!any(c(1, length(mods)) %in% length(wts))) {
    stop("The length of 'wts' must either equal 1 or that of 'mods'!")
  } else if (length(wts) == 1) wts <- rep(wts, length(mods))

  if (length(trgchk) > 0) {
    wts <- lapply(seq_along(wts), function(x) {
      if (obj[x] == "trg") {
        if (length(wts[[x]]) == 1) rep(wts[[x]], 2) else wts[[x]]
      } else {
        wts[[x]]
      }
    })
  }

  # Response importances (weighted geometric mean of the individual desirabilities)
  if (is.null(importance)) importance <- rep(1, length(mods))
  if (!is.numeric(importance) || any(!is.finite(importance)) || any(importance <= 0)) stop("Response importances ('importance') must be positive numbers!")
  if (length(importance) == 1) {
    importance <- rep(importance, length(mods))
  } else if (length(importance) != length(mods)) stop("The length of 'importance' must either equal 1 or that of 'mods'!")
  if (!is.null(names(importance)) && all(names(dsrng) %in% names(importance))) importance <- importance[names(dsrng)]
  importance <- unname(importance)

  # Reorder named arguments where necessary to match the order of responses and factors in 'mods'
  respmatch <- match(resps, names(dsrng))
  dsrng <- dsrng[respmatch]
  obj <- obj[respmatch]
  wts <- wts[respmatch]
  importance <- importance[respmatch]
  frng <- frng[match(c_facs, names(frng))]

  # Optional cost objective (an extra desirability term evaluated on the real factor values)
  cs <- .desir_cost_spec(cost)
  if (!is.null(cs)) {
    if (cs$name %in% c(resps, colnames(doe_df))) stop("The cost name '", cs$name, "' clashes with a response or data column!")
    cs$yield_idx <- if (!is.na(cs$yield_response) && cs$yield_response %in% resps) match(cs$yield_response, resps) else NA_integer_
    # Factors not optimised (absent from every model) are held at the centre of their design range
    held_nms <- setdiff(uc_tot[uc_tot %in% colnames(doe_df)], uc_facs)
    held <- vapply(held_nms, function(f) mean(range(suppressWarnings(as.numeric(doe_df[, f])), na.rm = TRUE)), numeric(1))
    dec <- .desir_decoder(doe_df, c_facs, uc_facs)
    cs$xreal <- function(coded) c(dec(coded), held)
    cs$held <- held
  }

  # Begin processing
  # Create master output list
  finres <- list()

  # STEP 1A: Optionally recode factor limits
  if (dtype == "uncoded") {
    if (!silent) cat("\nRecoding factor limits...")
    bckp_nms <- names(frng)
    names(frng) <- uc_facs[match(names(frng), c_facs)]
    frng <- doe_decode(frng, doe_df, c_facs, uc_facs, task = "code", reassemble = TRUE)[["newvals"]]
    names(frng) <- bckp_nms
  }

  # STEP 1B: Compile data frames of factor and response constraints
  if (!silent) cat("\nCompiling model summary data...")
  finres[c("factor_lims", "response_lims")] <- desir_sumlims(doe_df, c_facs, uc_facs, resps, obj, frng, dsrng, wts, imp = importance)
  if (!is.null(cs)) finres[["response_lims"]] <- .desir_cost_limrow(finres[["response_lims"]], cs)

  # STEP 1C: Compile a data frame of various model performance metrics
  finres[["mod_sums"]] <- desir_sumods(mods)

  # STEP 2A: Calculate and append individual desirability values to the main data frame
  dsrng <- lapply(dsrng, sort)
  if (!is.null(cs)) {
    # Cost at the design points (observed yield when the yield response was measured, else predicted / fixed)
    if (!silent) cat("\nCalculating the cost at the design points...")
    xdes <- doe_df[, c(uc_facs, names(cs$held)), drop = FALSE]   # (actual levels of the non-optimised factors)
    ydes <- NULL
    if (!is.na(cs$yield_response) && cs$yield_response %in% colnames(doe_df)) {
      ydes <- suppressWarnings(as.numeric(doe_df[, cs$yield_response]))
      # unmeasured runs: the model prediction
      if (anyNA(ydes) && !is.na(cs$yield_idx)) for (r in which(is.na(ydes))) {
        ydes[r] <- desir_opt(unlist(doe_df[r, c_facs]), eqs[["coded"]], dsrng, wts, obj, opt = "none", imp = importance)[["resp"]][[cs$yield_idx]]
      }
    }
    ce <- .desir_cost_eval(cs, xdes, yield = ydes)
    doe_df[, cs$name] <- ce$cost
  }
  for (i in seq_along(resps)) {
    doe_df[, paste0("di_", resps[i])] <- desir_calc(input = doe_df[, resps[i]], goal = obj[i], lim = dsrng[[i]], wt = wts[[i]])
  }
  dnames <- paste0("di_", resps)
  imp_all <- importance
  if (!is.null(cs)) {
    doe_df[, paste0("di_", cs$name)] <- ce$d
    dnames <- c(dnames, paste0("di_", cs$name))
    imp_all <- c(importance, cs$importance)
  }

  # STEP 2B: Calculate overall desirability
  doe_df[, "DO"] <- sapply(seq(nrow(doe_df)), function(x) {
    vals <- unlist(doe_df[x, dnames]) # d_overall(doe_df[,c(11:13)])
    return(prod(vals^imp_all)^(1 / sum(imp_all)))
  })
  finres[["orig_data"]] <- doe_df

  # STEP 3: Maximize overall desirability via model equations and individual desirability functions
  # Generate random sampling and results data frame (with coded and uncoded factor values)
  if (!silent) cat("\nOptimizing factor values via method: '", optmet, "'...")
  out_df <- desir_sample(doe_df, c_facs, uc_facs, if (is.null(cs)) resps else c(resps, cs$name), spts, frng)

  # Get unique list of parameter vectors
  parlst <- lapply(seq(nrow(out_df)), function(x) {
    # res <- c()
    # if(optype=="multi") {
    #  for(i in cf_lst) res <- append(res, unname(unlist(out_df[x,paste0("str_",i)])))
    # } else if(optype=="single") {
    res <- unlist(out_df[x, grep(paste0("^str_", LETTERS, "$", collapse = "|"), colnames(out_df))])
    names(res) <- gsub("str_", "", names(res), fixed = TRUE)
    # }
    return(res)
  })

  # Run optimization function
  eqs_opt <- eqs[["coded"]]
  # (as double: integer design columns give integer bounds, which nloptr rejects)
  lbds <- as.numeric(unlist(lapply(frng, function(x) x[[1]])))
  ubds <- as.numeric(unlist(lapply(frng, function(x) x[[2]])))

  for (i in seq_along(parlst)) {
    cat_prefix <- if (i == 1) "\n" else "\r"
    if (!silent) cat(cat_prefix, "Working on starting parameter set ", i, " of ", length(parlst), "...", sep = "")
    curpar <- setNames(as.numeric(parlst[[i]]), names(parlst[[i]]))

    if (optmet == "optim") {
      opnm <- "par" # c("par","value")
      optres <- suppressWarnings(try(optim(
        par = curpar, fn = desir_opt, method = "L-BFGS-B", lower = lbds,
        upper = ubds, eqs = eqs_opt, dsrng = dsrng, wts = wts, obj = obj,
        optype = "single", opt = "max", imp = importance, cost = cs, control = list(fnscale = -1, maxit = 1000)
      ), silent = TRUE))
    } else if (optmet == "nlopt") {
      opnm <- "solution" # c("solution","objective")
      nlpm <- c("NLOPT_LN_COBYLA", "NLOPT_LN_BOBYQA", "NLOPT_LN_PRAXIS") # "NLOPT_LN_NEWUOA"
      slst <- list()
      ovec <- c()
      for (j in seq_along(nlpm)) {
        optres <- suppressWarnings(try(nloptr::nloptr(
          x0 = curpar,
          eval_f = desir_opt,
          lb = lbds,
          ub = ubds,
          eqs = eqs_opt,
          dsrng = dsrng,
          wts = wts,
          obj = obj,
          optype = "single",
          opt = "min",
          eqtype = "coded",
          imp = importance,
          cost = cs,
          opts = list(
            "algorithm" = nlpm[j],
            "xtol_rel" = 1.0e-15,
            "maxeval" = 50000
          )
        ), silent = TRUE))
        if (length(nlpm) > 1 & !inherits(optres, "try-error")) {
          slst[[j]] <- optres[[opnm]]
          ovec[j] <- -optres[["objective"]]
        } else {
          next
        }
      }
      # optres[[opnm]] <- slst[[which(ovec==max(ovec))[1]]] #Add the results with the highest overall desirability back to the optimization results
      if (length(slst) > 0 && length(ovec) > 0) {
        optres[[opnm]] <- slst[[which(ovec == max(ovec))[1]]]
      } else {
        next
      }
    }
    errchk <- inherits(optres, "try-error")
    if (errchk) {
      next
    } else {
      optpar <- optres[[opnm]]
      newres <- desir_opt(optpar, eqs_opt, dsrng, wts, obj, opt = "none", optype = "single", imp = importance, cost = cs)
      out_df[i, c(names(curpar), names(newres[["resp"]]), names(newres[["di"]]), "DO")] <- c(optpar, newres[["resp"]], newres[["di"]], newres[["do"]])
    }
  }

  # Decode the optimized output factors
  if (!silent) cat("\nDecoding optimized factor values...")
  out_df[, uc_facs] <- doe_decode(out_df[, c_facs], doe_df, c_facs, uc_facs, task = "decode")[["newvals"]]

  # Optionally run k-medoids clustering on the optimization data and plot the results
  desir_cols <- grep("di_|^DO$", colnames(out_df))
  if (!is.na(kmed)) {
    # Determine the optimum number of clusters
    clust_df <- out_df[, desir_cols]
    if (kmed == "auto") {
      kmed <- fviz_nbclust(clust_df, cluster::pam, method = "silhouette")[["data"]]
      kmed <- kmed[which.max(kmed[, "y"]), "clusters"]
    }
    # PAM clustering (k-medoids)
    pamres <- pam(clust_df, kmed)
    out_df[, "Clustering"] <- pamres[["clustering"]]
  }
  finres[["output_data"]] <- out_df <- out_df[order(out_df[, "DO"], decreasing = TRUE), ]
  finres[["unique_solutions"]] <- out_df[!duplicated(round(out_df[, desir_cols], 2)), ]

  # Save function call
  finres[["call"]] <- match.call()

  # Cost objective settings (only when a cost term was used)
  if (!is.null(cs)) {
    finres[["cost"]] <- list(name = cs$name, goal = cs$goal, limits = cs$limits, weights = cs$wt, importance = cs$importance,
                             yield_response = cs$yield_response, factor_map = attr(cs$fun, "factor_map"),
                             method = attr(cs$fun, "method"), held = cs$held, fun = cs$fun)
  }

  # STEP 5: Export results
  if (export != "none") {
    if (!silent) cat("\nExporting results...")
    desir_export(input = finres, expath = export, detailed = FALSE, silent = FALSE)
  }
  return(finres)
}
