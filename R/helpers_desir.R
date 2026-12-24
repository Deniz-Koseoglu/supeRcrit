#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Extract key data from a list of models
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Extract key data from a list of screening or RSM models
#'
#' @description Part of the \code{\link{doe_desir}} workflow.
#' \strong{This function manual is hidden from the Index}.
#'
#' @param mods A \code{list} of \strong{2 or more} outputs from function \code{\link{doe_analyze}}.
#' @param modbase Which model to retrieve data from for desirability functions? One of \code{"initial"} or \code{"final"} (default), which
#' represent the full model and that with insignificant effects removed, respectively.
#' @param eqbase Which model to retrieve the equation from? One of \code{"initial"} or \code{"final"} (default).
#'
#' @return A named \code{list} containing the following elements:
#' \enumerate{
#' \item \strong{doe_df}: A \code{data.frame} containing the coded and uncoded factor values as well as responses used to build \strong{all} models in \code{mods}.
#' \item \strong{resps}: A \code{character} vector of response variable names used to build \code{mods}.
#' \item \strong{c_tot}: A \code{character} vector of \strong{total} coded factors.
#' \item \strong{uc_tot}: A \code{character} vector of \strong{total un}coded factors.
#' \item \strong{c_facs}: A \code{character} vector of coded factors utilized in \code{mods}.
#' \item \strong{uc_facs}: A \code{character} vector of \strong{un}coded factors utilized in \code{mods}.
#' \item \strong{cf_lst}: A named \code{list} of coded factor names used for \strong{each} model contained in \code{mods}.
#' \item \strong{ucf_lst}: The \strong{un}coded factor equivalent to \strong{cf_lst}.
#' \item \strong{eqs}: A named \code{list} containing both \code{$raw} (for labeling) and \code{$coded} (for calculations) model equations
#' for the models in \code{mods}.
#' }
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{doe_desir}}, \code{\link{get_meq}}
desir_prep <- function(mods, modbase = "final", eqbase = "final") {

  #Preliminary checks
  if(!is.list(mods)|!all(c("models", "results", "plots", "statements", "call") %in% unique(unlist(lapply(mods, names)))))
    stop("The input data 'mods' must be a LIST of 2 or more models output from function 'doe_analyze'!")
  if(!any(c("initial","final") %in% c(modbase,eqbase))) stop("Argument 'modbase' must be one of 'initial' or 'final'!")

  #Retrieve original data frame used to construct models
  #Also get the number and names of coded and uncoded factors
  doe_df <- mods[[1]][["results"]][["initial"]][["Orig_Data"]] #ORIGINAL INPUT DATASET FOR MODELS
  uc_tot <- mods[[1]][["models"]][["initial"]][["realnames"]] #TOTAL UNCODED FACTORS
  c_tot <- LETTERS[seq(length(uc_tot))] #TOTAL CODED FACTORS
  c_facs <- uc_facs <- resps <- c()
  for(i in seq_along(mods)) {
    cdt <- mods[[i]][["models"]][[modbase]][["codenames"]][,"data"]
    c_facs <- sort(unique(append(c_facs, cdt[which(nchar(cdt)==1)]))) #CODED FACTORS
    uc_facs <- unique(append(uc_facs, mods[[i]][["models"]][[modbase]][["realnames"]])) #UNCODED FACTORS
    resps[i] <- mods[[i]][["results"]][[modbase]][["Misc"]][["Response"]]
  }
  uc_facs <- uc_facs[match(uc_facs, uc_tot[uc_tot %in% uc_facs])]
  if(length(uc_facs) == 0 || any(is.na(uc_facs)))
    stop("Desirability optimisation needs models analysed with real (uncoded) factor names: re-run the analyses with uncoded factors assigned!")

  #Responses analysed from separate data files: bring each missing response column into the shared design data
  #(only when that model's design matches the first one row-for-row; otherwise design-point desirabilities are NA)
  for(i in seq_along(mods)) {
    if(!resps[i] %in% colnames(doe_df)) {
      odf <- mods[[i]][["results"]][["initial"]][["Orig_Data"]]
      cfs <- intersect(c_tot, intersect(colnames(odf), colnames(doe_df)))
      same <- !is.null(odf) && nrow(odf) == nrow(doe_df) && length(cfs) > 0 &&
        isTRUE(all.equal(unname(as.matrix(odf[, cfs])), unname(as.matrix(doe_df[, cfs])), check.attributes = FALSE))
      doe_df[, resps[i]] <- if(same && resps[i] %in% colnames(odf)) odf[, resps[i]] else NA_real_
    }
  }

  cf_lst <- lapply(mods, function(x) {        #MODEL-WISE CODED FACTORS (AS LIST)
    df <- x[["models"]][[modbase]][["model"]]
    return(colnames(df)[grep(paste0("^", LETTERS, "$", collapse = "|"), colnames(df))])
  })

  ucf_lst <- lapply(cf_lst, function(x) uc_facs[which(c_facs %in% x)]) #MODEL-WISE UNCODED FACTORS (AS LIST)

  #Retrieve model equations (coded, for convenience of optimization)
  eq_raw <- get_meq(mods, mtype = eqbase, eqtype = "raw")
  eq_coded <- get_meq(mods, mtype = eqbase, eqtype = "coded")
  #Box-Cox transformed models: optimise the back-transformed equation (original response units)
  for(i in seq_along(mods)) {
    eqv <- mods[[i]][["results"]][[eqbase]][["Misc"]][["Equation"]]
    bt <- if("coded_bt" %in% names(eqv)) eqv[["coded_bt"]] else NULL
    if(!is.null(bt) && !is.na(bt) && nzchar(bt)) eq_coded[i] <- bt
  }

  #Cleaning up original input data frame
  fin_df <- cbind.data.frame(doe_df[,1,drop = FALSE], doe_df[,c(c_facs, uc_facs)])
  fin_df <- cbind.data.frame(fin_df, doe_df[,!colnames(doe_df) %in% colnames(fin_df)])
  return(list(doe_df = doe_df, resps = resps, c_tot = c_tot, uc_tot = uc_tot,
              c_facs = c_facs, uc_facs = uc_facs, cf_lst = cf_lst, ucf_lst = ucf_lst, eqs = list(raw = eq_raw, coded = eq_coded)))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Retrieve model equation(s)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Retrieve linear or quadratic model equation
#'
#' @description Retrieves the coded or uncoded model equation from the output of function \code{\link{doe_analyze}}.
#' Part of the \code{\link{doe_desir}} workflow.
#'
#' @param mod The output of function \code{\link{doe_analyze}}.
#' @param mtype Which model to retrieve the equation from? One of \code{"initial"} or \code{"final"} (default).
#' @param eqtype Which type of equation to retrieve from the model of type \code{mtype}? One of \code{"coded"} (default) or
#' \code{"raw"}.
#'
#' @return A named string containing the \strong{raw} or \strong{coded} equation for \code{mod}.
#' @export
#'
#' @examples
#' doe_lst1 <- load_internal("doe_lst1")
#' get_meq(doe_lst1[[1]])
#'
#' @seealso \code{\link{doe_desir}}, \code{\link{desir_prep}}, \code{\link{doe_analyze}}
get_meq <- function(mod, mtype = "final", eqtype = "coded") {

  #Preliminary checks
  if(!any(c("initial", "final") %in% mtype)) stop("Model type for equation retrieval must be one of 'initial' or 'final'!")
  if(!any(c("raw", "coded") %in% eqtype)) stop("Equation type must be one of 'raw' or 'coded'!")

  res <- c()
  smodchk <- all(c("models", "results", "plots", "statements", "call") %in% names(mod))
  loopseq <- if(smodchk) "results" else seq_along(mod)
  for(i in loopseq) {
    x <- if(smodchk) mod[[i]] else mod[[i]][["results"]]
    res <- append(res, x[[mtype]][["Misc"]][["Equation"]][[eqtype]])
  }
  names(res) <- if(smodchk) paste0(eqtype, "_equation") else names(mod)
  return(res)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Summarize key metrics of several DOE models
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Summarize key metrics of several DOE models
#'
#' @description Summarizes performance metrics of 2 or more models output from function \code{\link{doe_analyze}}.
#' Part of the \code{\link{doe_desir}} workflow.
#'
#' @param mods A \code{list} of \strong{2 or more} models output from function \code{\link{doe_analyze}}.
#' @param rm_eqs Should model equations be removed from the final output? Defaults to \code{FALSE} (equations are kept).
#'
#' @return A \code{data.frame} with each row containing key information about a single model, including the \code{$response}
#' name, the \code{$model_type} and \code{$order}, performance metrics including the R2 (\code{$r2}), adjusted R2 (\code{$adj_r2}),
#' residual standard error (\code{$stnd_error}), the F statistic (\code{$F}), degrees of freedom (\code{$DOF_1} and \code{$DOF_2}), and
#' the Lack-of-Fit test p-value (\code{$lof_pvalue}). When \code{rm_eqs} is \code{FALSE}, model equations (\code{model_equation})
#' are also included.
#'
#' @export
#'
#' @seealso \code{\link{doe_desir}}, \code{\link{doe_analyze}}
desir_sumods <- function(mods, rm_eqs = FALSE) {
  msum_df <- lapply(mods, function(x) {
    res <- list()
    eqs <- c()
    tvec <- c("initial", "final")
    for(i in tvec) {
      res[[i]] <- unlist(x[["results"]][[i]][["Model_Metrics"]]
                         [c("Order", "R2", "Adj_R2", "Residual_Stnd_Error", "F_Statistic", "F_DOF_1", "F_DOF_2", "LoF_Pvalue")])
      eqs <- append(eqs, x[["results"]][[i]][["Misc"]][["Equation"]][["raw"]])
    }
    res <- cbind.data.frame(x[["results"]][["initial"]][["Misc"]][["Response"]], tvec, do.call(rbind.data.frame, res), eqs)
    colnames(res) <- c("response", "model_type", "order", "r2", "adj_r2", "stnd_error", "F", "DOF_1", "DOF_2", "lof_pvalue", "model_equation")
    return(res)
  })
  msum_df <- do.call(rbind.data.frame, msum_df)
  #msum_df <- msum_df[order(msum_df[,"model_type"]),]
  rownames(msum_df) <- NULL
  if(rm_eqs) msum_df <- msum_df[,!colnames(msum_df) %in% "model_equation"]
  return(msum_df)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Summarize desirability optimization factor and response limits into 2 data frames
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Summarize desirability optimization factor and response limits
#'
#' @description Summarizes desirability-related metrics and response limits.
#' Part of the \code{\link{doe_desir}} workflow.
#' \strong{This function manual is hidden from the Index}.
#'
#' @param doe_df A \code{data.frame} containing coded and uncoded factors as well as all responses.
#' @param c_facs,uc_facs Both are \code{character} vectors of coded and uncoded factor names, respectively.
#' @param resps A \code{character} vector of response names.
#' @param obj A \code{character} vector of desirability function objectives corresponding to \code{resps}.
#' For possible values, see \code{\link{doe_desir}}.
#' @param frng A named \code{list} of numeric vectors (length 2-3) with names corresponding to those of \strong{coded} factors.
#' Each element must contain minimum, maximum, and (optionally) target values of factors (see \code{\link{doe_desir}}).
#' @param dsrng A named \code{list} with each element named after a response in \code{resps} and containing minimum
#' and maximum limits for that response.
#' @param wts A \code{list} of desirability function weights with length identical to that of \code{resps}.
#' @param imp An optional \code{numeric} vector of response importances (added as column \code{importance}).
#'
#' @return A \code{list} of length 2 containing \code{data.frame} objects summarizing the lower and upper limits of
#' factors (\code{[[1]]}) and responses (\code{[[2]]}).
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{doe_desir}}
#'
#' @importFrom stats setNames
#'
desir_sumlims <- function(doe_df, c_facs, uc_facs, resps, obj, frng, dsrng, wts, imp = NULL) {
  fac_df <- data.frame(codename = c_facs, name = uc_facs, goal = rep("in_range", length(c_facs)),
                       lowlim = sapply(frng, function(x) x[1]), uplim = sapply(frng, function(x) x[2]),
                       row.names = NULL)
  for(i in c("lowlim", "uplim")) fac_df[,paste0(i, "_uncoded")] <- doe_decode(setNames(fac_df[,i], c_facs), doe_df, c_facs, uc_facs, task = "decode")[["newvals"]]

  resp_df <- data.frame(name = resps, goal = obj,
                        lower_lim = sapply(dsrng, function(x) x[1]),
                        target = sapply(dsrng, function(x) if(length(x)>2) x[2] else NA),
                        upper_lim = sapply(dsrng, function(x) if(length(x)>2) x[3] else x[2]),
                        lower_wt = sapply(wts, function(x) x[1]),
                        upper_wt = sapply(wts, function(x) if(length(x)>1) x[2] else NA),
                        row.names = NULL)

  #Remove columns with ALL NAs
  resp_df <- resp_df[,colSums(is.na(resp_df))<nrow(resp_df)]
  if(!is.null(imp)) resp_df[,"importance"] <- as.numeric(imp)
  return(list(fac_df, resp_df))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Random generation/sampling of starting points for desirability optimization
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Generation/sampling of starting points for desirability optimization
#'
#' @description Randomly generates and/or samples starting points for desirability function optimization.
#' Part of the \code{\link{doe_desir}} workflow.
#' \strong{This function manual is hidden from the Index}.
#'
#' @param orig A \code{data.frame} containing coded and uncoded factors as well as all responses.
#' @param c_facs,uc_facs Both are \code{character} vectors of coded and uncoded factor names, respectively.
#' @param resps A \code{character} vector of response names.
#' @param spts A \code{numeric} vector of length 2 providing the number of desirability optimization starting points
#' to be randomly generated (\strong{element 1}), and those to be retrieved from the original model \code{data.frame}
#' (\strong{element 2}).
#' @param frng A \strong{named} \code{list} of \code{numeric} vectors of length 2 containing lower and upper limits of
#' all factors. Names must correspond to those of \strong{coded} factors (i.e. capital letters).
#'
#' @return A \code{data.frame} containing the coded and uncoded starting points to use for desirability optimization.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{doe_desir}}, \code{\link{desir_opt}}
#'
#' @importFrom stats runif setNames
#' @importFrom pracma randsample
#'
desir_sample <- function(orig, c_facs, uc_facs, resps, spts, frng) {

  #Create data frame of randomly generated and sampled factor data
  out_df <- as.data.frame(matrix(NA, ncol = 2 + length(c_facs)*4 + length(resps)*2, nrow = sum(spts)))
  colnames(out_df) <- c("type", paste0("str_", c(c_facs,uc_facs)), c_facs, uc_facs, resps, paste0("di_",resps), "DO")
  out_df[,"type"] <- c(rep("random", spts[1]), rep("design", spts[2]))

  for(i in c_facs) out_df[,paste0("str_",i)] <- c(runif(spts[1], min = frng[[i]][1], max = frng[[i]][2]), #Random sampling
                                                  orig[randsample(seq(nrow(orig)), spts[2]), i]) #Points taken from the design data frame

  #Also add decoded factor values
  out_df[,paste0("str_",uc_facs)] <- doe_decode(setNames(out_df[,paste0("str_",c_facs)], c_facs), orig, c_facs, uc_facs, task = "decode")[["newvals"]]
  return(out_df)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Calculate desirability function based on goal
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Calculate desirability function based on goal
#'
#' @description A wrapper for the \code{\link[desirability2]{d_min}}, \code{\link[desirability2]{d_min}}, and
#' \code{\link[desirability2]{d_target}} for generating desirability functions based on a specific goal of
#' maximization, minimization, or specific target for 2 or more response variables.
#' Part of the \code{\link{doe_desir}} workflow.
#' \strong{This function manual is hidden from the Index}.
#'
#' @param input A \code{numeric} vector of \strong{response} values from which to calculate desirability.
#' @param goal The desirability function objective. One of \code{"min"} (minimize; \strong{default}), \code{"max"} (maximize),
#' or \code{"trg"} (target).
#' @param lim A \code{numeric} vector of length 2 containing the minimum and maximum values of response in \code{input}.
#' @param wt A \code{numeric} value or vector of length 2 containing the desirability weight(s) to use.
#' Possible values range from 0.1 to 10 (defaults to \code{1}).
#' Two weights must be given if \code{goal} is set to \code{"trg"}.
#'
#' @return A \code{numeric} vector of desirability values derived from \code{input}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{doe_desir}}
#'
#' @importFrom desirability2 d_min d_max d_target
desir_calc <- function(input, goal = "min", lim = range(input), wt = 1) {

  #Preliminary checks
  if(!is.atomic(input)|!is.numeric(input)) stop("The input must be an atomic numeric vector!")
  if(!any(c("min","trg","max") %in% goal)) stop("The 'goal' must be one of 'min', 'max', or 'trg'!")
  lim <- sort(lim)

  #Get individual desirability
  out <- if(goal=="min") {
    d_min(input, low = lim[1], high = lim[2], scale = wt[1])
  } else if(goal=="max") {
    d_max(input, low = lim[1], high = lim[2], scale = wt[1])
  } else if(goal=="trg") {
    d_target(input, low = lim[1], target = lim[2], high = lim[3],
             scale_low = wt[1], scale_high = wt[2])
  }
  return(out)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Optimization of overall desirability (maximization)
#Suitable for both 'optim' and 'nlopt'
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Maximization of overall desirability
#'
#' @description Part of the \code{\link{doe_desir}} workflow.
#' \strong{This function manual is hidden from the Index}.
#'
#' @param pars A \code{numeric} vector of factor levels.
#' @param eqs A named \code{character} vector of \strong{coded} equations (see \code{\link{get_meq}}) for each response.
#' @param dsrng A named \code{list} with each element named after a response and containing minimum
#' and maximum limits for that response.
#' @param wts A \code{list} of desirability function weights with length identical to the number of responses.
#' @param obj A \code{character} vector of desirability function objectives of length identical to the number of responses.
#' @param eqtype Which type of equation to retrieve from the model of type \code{mtype}? One of \code{"coded"} (default) or
#' \code{"raw"}.
#' @param opt The objective of optimization (determines the nature of function output).
#' One of \code{"min"}, \code{"max"}, or \code{"none"} (default).
#' @param optype A \strong{deprecated} character value (either the default \code{"single"} or \code{"multi"})
#' @param imp Optional \code{numeric} vector of response importances for the weighted geometric mean
#' \eqn{(\prod d_i^{w_i})^{1/\sum w_i}}; \code{NULL} (default) gives the unweighted geometric mean.
#' @param cost Optional internal cost specification prepared by \code{\link{doe_desir}} (from its \code{cost}
#' argument); adds the cost of manufacturing as one more desirability term. \code{NULL} (default): no cost term.
#'
#' @return If \code{opt != "none"}, the final desirability is returned as a single \code{numeric} value.
#' Otherwise, a \code{list} containing optimized responses (\code{$resp}), corresponding desirability function
#' values (\code{$di}), and the overall desirability calculated via a geometric mean (\code{$do}) is returned.
#' With a cost term, the predicted cost and its desirability are the last elements of \code{$resp} and \code{$di}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{doe_desir}}, \code{\link{get_meq}}
#'
#' @importFrom stringr str_extract_all str_replace_all fixed
#' @importFrom stats setNames
#'
desir_opt <- function(pars, eqs, dsrng, wts, obj, eqtype = "coded", opt = "min", optype = "single", imp = NULL, cost = NULL) {

  #Preliminary checks
  if(!any(c("single", "multi") %in% optype)) stop("The optimization type 'optype' must be either 'single' or 'multi'!")
  if(!any(c("min","max","none") %in% opt)) stop("The optimization mode 'opt' must be one of 'min', 'max', or 'none'!")
  if(!any(c("raw","coded") %in% eqtype)) stop("The equation type 'eqtype' must either be 'raw' or 'coded'!")
  cchk <- eqtype=="coded"
  regpat <- if(cchk) "x\\[[:digit:]\\]" else paste0(LETTERS, collapse = "|")

  #Extract unique model terms from equations
  termlst <- lapply(str_extract_all(eqs, regpat), function(x) {
    res <- sort(unique(x))
    inds <- if(cchk) as.numeric(gsub("^.*([0-9]+).*$", "\\1", res)) else which(LETTERS %in% res)
    letts <- LETTERS[inds]
    codes <- paste0("x[", inds, "]")
    return(list(inds = inds, letts = letts, codes = codes))
  })
  indl <- lapply(termlst, function(x) x[["inds"]])
  letl <- lapply(termlst, function(x) x[["letts"]])
  codl <- lapply(termlst, function(x) x[["codes"]])

  #Rename model terms if a 'raw' equation is provided
  #if(!cchk) eqs <- sapply(seq_along(eqs), function(x) str_replace_all(eqs[x], subl[[x]]))
  if(cchk) eqs <- sapply(seq_along(eqs), function(x) res <- str_replace_all(eqs[x], fixed(setNames(letl[[x]], codl[[x]]))))

  #Derive indices to invoke from 'pars'
  if(optype=="multi") {
    trsum <- cumsum(lengths(indl))
    parlst <- splitAt(pars, trsum[-length(trsum)]+1)
    parlst <- lapply(seq_along(parlst), function(x) setNames(parlst[[x]], letl[[x]]))
  } else if(optype=="single") {
    parlst <- rep(list(setNames(pars, sort(unique(unlist(letl))))),length(indl))
  }

  #Get responses and individual desirabilities
  resps <- dis <- c()
  for(i in seq_along(parlst)) {
    list2env(as.list(parlst[[i]]), envir = environment())
    resps[i] <- curesp <- eval(parse(text = eqs[[i]]))
    dis[i] <- desir_calc(resps[i], goal = obj[i], lim = dsrng[[i]], wt = wts[[i]])
  }

  rnames <- names(dsrng)
  #Optional cost term: cost of manufacturing at the real factor values (yield from the predicted responses)
  if(!is.null(cost)) {
    yld <- if(!is.na(cost[["yield_idx"]])) resps[cost[["yield_idx"]]] else NULL
    ce <- .desir_cost_eval(cost, cost[["xreal"]](parlst[[1]]), yield = yld)
    resps <- c(resps, ce[["cost"]])
    dis <- c(dis, ce[["d"]])
    if(is.null(imp)) imp <- rep(1, length(dis) - 1)
    imp <- c(imp, cost[["importance"]])
    rnames <- c(rnames, cost[["name"]])
  }

  #Get overall desirability
  do <- if(is.null(imp)) prod(dis)^(1/length(dis)) else prod(dis^imp)^(1/sum(imp))

  res <- if(opt=="max") do else if(opt=="min") -do else if(opt=="none") list(resp = setNames(resps, rnames),
                                                                             di = setNames(dis, paste0("di_",rnames)), do = do)
  return(res)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Desirability with categorical factors: enumerate the level combinations, condition every model on a
#combination (doe_cat_condition) and run the numeric desirability optimisation on each one.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Internal: categorical factors of a list of doe_analyze() results (NULL when none). Factors are identified by name
#(uncoded column name, else coded letter), so a factor shared by several responses takes the same level in all of them.
#Returns a named list (by factor name) of list(name, letter, levels).
.desir_cat_factors <- function(mods) {
  if(!is.list(mods)) return(NULL)
  out <- list()
  for(m in mods) {
    ci <- tryCatch(m[["models"]][["initial"]][["cat_info"]], error = function(e) NULL)
    if(is.null(ci)) next
    for(L in names(ci)) {
      nm <- ci[[L]][["name"]]
      lv <- as.character(ci[[L]][["levels"]])
      if(is.null(out[[nm]])) {
        out[[nm]] <- list(name = nm, letter = L, levels = lv)
      } else {
        common <- out[[nm]][["levels"]][out[[nm]][["levels"]] %in% lv]
        if(length(common) == 0) stop("The categorical factor '", nm, "' has no level in common across the models!")
        out[[nm]][["levels"]] <- common
      }
    }
  }
  if(length(out) == 0) NULL else out
}

#Internal: key of a level combination ("C_Solvent=Water, D_Origin=TR")
.desir_cat_key <- function(lv) paste0(names(lv), "=", unlist(lv), collapse = ", ")

#Internal: condition every model with categorical factors on one level combination (named list/vector by factor name)
.desir_cat_condition_mods <- function(mods, lv) {
  lv <- as.list(lv)
  lapply(mods, function(m) {
    ci <- m[["models"]][["initial"]][["cat_info"]]
    if(is.null(ci)) return(m)
    nms <- vapply(ci, function(x) x[["name"]], character(1))
    sel <- stats::setNames(lapply(nms, function(n) lv[[n]]), nms)
    if(any(vapply(sel, is.null, logical(1)))) stop("No level given for categorical factor(s): ", paste0(nms[vapply(sel, is.null, logical(1))], collapse = ", "))
    doe_cat_condition(m, sel)
  })
}

#Internal: insert level columns (named by factor) into a data.frame after the 'after' columns (or at the front)
.desir_cat_addcols <- function(df, lv, after = character(0)) {
  if(!is.data.frame(df)) return(df)
  df <- df[, !colnames(df) %in% names(lv), drop = FALSE]
  lvdf <- as.data.frame(lapply(lv, function(v) rep(as.character(v), nrow(df))), stringsAsFactors = FALSE, optional = TRUE)
  colnames(lvdf) <- names(lv)
  pos <- suppressWarnings(max(c(0L, match(after, colnames(df))), na.rm = TRUE))
  left <- df[, seq_len(pos), drop = FALSE]
  right <- df[, setdiff(seq_len(ncol(df)), seq_len(pos)), drop = FALSE]
  out <- cbind(left, lvdf, right)
  rownames(out) <- rownames(df)
  out
}

#Internal: doe_desir() for models with categorical factors (called by doe_desir; 'args' are its other arguments)
.desir_cat_run <- function(mods, cfac, args, call) {
  silent <- isTRUE(args[["silent"]])
  if(args[["export"]] != "none" && !dir.exists(args[["export"]])) stop("The chosen export directory does not exist!")
  kmed <- args[["kmed"]]
  if((!is.na(kmed) & kmed != "auto" & !is.numeric(kmed)) | length(kmed) != 1) stop("K-medoids control 'kmed' must either be a single numeric value, NA, or set to 'auto'!")
  combos <- expand.grid(lapply(cfac, function(x) x[["levels"]]), KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  colnames(combos) <- names(cfac)
  if(nrow(combos) > 500) stop("Too many categorical level combinations (", nrow(combos), ") for desirability optimisation!")
  if(!silent) cat("\nCategorical factor(s): ", paste0(names(cfac), collapse = ", "), "; optimising ", nrow(combos), " level combination(s)...", sep = "")

  inner <- args
  inner[["kmed"]] <- NA
  inner[["export"]] <- "none"
  inner[["silent"]] <- TRUE
  odf0 <- mods[[1]][["results"]][["initial"]][["Orig_Data"]]
  res <- list()
  status <- character(nrow(combos))
  for(k in seq_len(nrow(combos))) {
    lv <- as.list(combos[k, , drop = FALSE])
    key <- .desir_cat_key(lv)
    if(!silent) cat("\n  Level combination ", k, " of ", nrow(combos), ": ", key, sep = "")
    r <- tryCatch({
      cm <- .desir_cat_condition_mods(mods, lv)
      a <- inner
      nd <- NROW(cm[[1]][["results"]][["initial"]][["Orig_Data"]])
      if(is.numeric(a[["spts"]]) && length(a[["spts"]]) == 2 && nd > 0) a[["spts"]][2] <- min(a[["spts"]][2], nd)
      do.call(doe_desir, c(list(mods = cm), a))
    }, error = function(e) e)
    if(inherits(r, "error")) {
      status[k] <- conditionMessage(r)
      next
    }
    status[k] <- "ok"
    res[[key]] <- list(levels = lv, result = r)
  }
  if(length(res) == 0) stop("Desirability optimisation failed for every categorical level combination: ", status[1])

  first <- res[[1]][["result"]]
  uc_facs <- first[["factor_lims"]][, "name"]
  resps <- first[["response_lims"]][, "name"]
  #Runs of the design at each level combination (by row name of the first model's original data)
  row_lv <- NULL
  if(is.data.frame(odf0) && all(names(cfac) %in% colnames(odf0))) row_lv <- odf0[, names(cfac), drop = FALSE]

  finres <- list()
  finres[["factor_lims"]] <- first[["factor_lims"]]
  finres[["response_lims"]] <- first[["response_lims"]]
  finres[["mod_sums"]] <- tryCatch(desir_sumods(mods), error = function(e) first[["mod_sums"]])
  od <- out <- us <- list()
  for(key in names(res)) {
    lv <- res[[key]][["levels"]]
    r <- res[[key]][["result"]]
    o <- r[["orig_data"]]
    if(!is.null(row_lv)) {
      hit <- rownames(row_lv)[Reduce(`&`, lapply(names(lv), function(n) as.character(row_lv[[n]]) == lv[[n]]))]
      o <- o[rownames(o) %in% hit, , drop = FALSE]
    }
    od[[key]] <- .desir_cat_addcols(o, lv, uc_facs)
    out[[key]] <- .desir_cat_addcols(r[["output_data"]], lv, uc_facs)
    us[[key]] <- .desir_cat_addcols(r[["unique_solutions"]], lv, uc_facs)
  }
  bind <- function(l) {
    cols <- Reduce(union, lapply(l, colnames))
    l <- lapply(l, function(d) { for(cc in setdiff(cols, colnames(d))) d[[cc]] <- rep(NA, nrow(d)); d[, cols, drop = FALSE] })
    b <- do.call(rbind, unname(l))
    b
  }
  odb <- bind(od)
  if(!is.null(row_lv)) {
    odb <- odb[order(match(rownames(odb), rownames(odf0))), , drop = FALSE]
  }
  finres[["orig_data"]] <- odb
  outb <- bind(out)
  outb <- outb[order(outb[, "DO"], decreasing = TRUE), , drop = FALSE]
  desir_cols <- grep("di_|^DO$", colnames(outb))
  if(!is.na(kmed)) {
    clust_df <- outb[stats::complete.cases(outb[, desir_cols]), desir_cols, drop = FALSE]
    if(kmed == "auto") {
      kk <- factoextra::fviz_nbclust(clust_df, cluster::pam, method = "silhouette")[["data"]]
      kmed <- kk[which.max(kk[, "y"]), "clusters"]
    }
    pamres <- cluster::pam(clust_df, kmed)
    outb[, "Clustering"] <- NA_integer_
    outb[rownames(clust_df), "Clustering"] <- pamres[["clustering"]]
  }
  rownames(outb) <- NULL
  finres[["output_data"]] <- outb
  usb <- bind(us)
  usb <- usb[order(usb[, "DO"], decreasing = TRUE), , drop = FALSE]
  rownames(usb) <- NULL
  finres[["unique_solutions"]] <- usb
  finres[["call"]] <- call
  if(!is.null(first[["cost"]])) finres[["cost"]] <- first[["cost"]]

  #Categorical factors and the per-combination summary (best solution of each level combination)
  finres[["categorical"]] <- data.frame(name = names(cfac), codename = vapply(cfac, function(x) x[["letter"]], character(1)),
                                        levels = vapply(cfac, function(x) paste0(x[["levels"]], collapse = ", "), character(1)),
                                        row.names = NULL, stringsAsFactors = FALSE)
  csum <- combos
  csum[, "DO"] <- NA_real_
  rcols <- intersect(c(uc_facs, resps, if(!is.null(first[["cost"]])) first[["cost"]][["name"]]), colnames(usb))
  for(cc in rcols) csum[[cc]] <- NA_real_
  csum[, "n_solutions"] <- 0L
  for(k in seq_len(nrow(combos))) {
    key <- .desir_cat_key(as.list(combos[k, , drop = FALSE]))
    if(is.null(res[[key]])) next
    u <- res[[key]][["result"]][["unique_solutions"]]
    if(!is.data.frame(u) || nrow(u) == 0) next
    u <- u[order(u[, "DO"], decreasing = TRUE), , drop = FALSE]
    csum[k, "DO"] <- u[1, "DO"]
    for(cc in intersect(rcols, colnames(u))) csum[k, cc] <- u[1, cc]
    csum[k, "n_solutions"] <- nrow(u)
  }
  csum[, "status"] <- status
  csum <- csum[order(csum[, "DO"], decreasing = TRUE, na.last = TRUE), , drop = FALSE]
  rownames(csum) <- NULL
  finres[["combination_summary"]] <- csum
  finres[["by_combination"]] <- lapply(res, function(x) { r <- x[["result"]]; r[["levels"]] <- unlist(x[["levels"]]); r })

  if(args[["export"]] != "none") {
    if(!silent) cat("\nExporting results...")
    desir_export(input = finres, expath = args[["export"]], detailed = FALSE, silent = FALSE)
  }
  finres
}

#Internal: pick the level combination of a categorical doe_desir() result for doe_desir_surface(). Categorical
#entries of 'hold' (by factor name or letter) choose the combination (default: that of the best overall solution); the
#numeric entries are returned as the remaining 'hold' ("optimum" of that combination when none are given).
.desir_cat_select <- function(desir, hold) {
  cat_df <- desir[["categorical"]]
  fnames <- cat_df[, "name"]
  us <- desir[["unique_solutions"]]
  lv <- if(is.data.frame(us) && nrow(us) > 0 && all(fnames %in% colnames(us))) as.list(us[1, fnames, drop = FALSE]) else
    as.list(desir[["combination_summary"]][1, fnames, drop = FALSE])
  lv <- lapply(lv, as.character)
  rest <- hold
  if(is.list(hold) || (is.atomic(hold) && !is.null(names(hold)))) {
    hl <- as.list(hold)
    keep <- rep(TRUE, length(hl))
    for(i in seq_along(hl)) {
      nm <- names(hl)[i]
      j <- match(nm, fnames)
      if(is.na(j)) j <- match(nm, cat_df[, "codename"])
      if(is.na(j)) j <- match(nm, sub("^[A-Z]_", "", fnames))
      if(is.na(j)) next
      lv[[fnames[j]]] <- as.character(hl[[i]])
      keep[i] <- FALSE
    }
    rest <- if(any(keep)) hl[keep] else "optimum"
    if(is.list(rest)) rest <- unlist(lapply(rest, as.numeric))
  }
  key <- .desir_cat_key(lv[fnames])
  if(is.null(desir[["by_combination"]][[key]])) stop("No desirability result for the level combination ", key, "!")
  list(levels = unlist(lv[fnames]), key = key, hold = rest)
}
