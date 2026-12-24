#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Mixture designs (co-solvent blends, solvent mixtures): simplex-lattice, simplex-centroid,
#L-pseudocomponents / extreme vertices, Scheffe model fitting and ternary contour plots
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Internal: all compositions of m into q non-negative integer parts (simplex-lattice points times m)
.mix_compositions <- function(q, m) {
  if(q == 1) return(matrix(m, 1, 1))
  do.call(rbind, lapply(m:0, function(a) cbind(a, .mix_compositions(q - 1, m - a))))
}

#Internal: extreme vertices of {L <= x <= U, sum(x) = 1} (McLean and Anderson, 1966)
.mix_vertices <- function(L, U, tol = 1e-9) {
  q <- length(L)
  out <- list()
  for(j in seq_len(q)) {
    others <- setdiff(seq_len(q), j)
    combs <- as.matrix(expand.grid(rep(list(1:2), q - 1)))
    for(r in seq_len(nrow(combs))) {
      x <- numeric(q)
      x[others] <- ifelse(combs[r, ] == 1, L[others], U[others])
      x[j] <- 1 - sum(x[others])
      if(x[j] >= L[j] - tol && x[j] <= U[j] + tol) out[[length(out) + 1]] <- pmin(pmax(x, L), U)
    }
  }
  V <- unique(round(do.call(rbind, out), 10))
  V
}

#Internal: Scheffe model term index sets for q components
.mix_terms <- function(q, model) {
  terms <- as.list(seq_len(q))
  if(model %in% c("quadratic", "special_cubic") && q >= 2) terms <- c(terms, utils::combn(q, 2, simplify = FALSE))
  if(model == "special_cubic" && q >= 3) terms <- c(terms, utils::combn(q, 3, simplify = FALSE))
  terms
}

#Internal: Scheffe model matrix (no intercept) of a proportion matrix
.mix_model_matrix <- function(X, terms, labels) {
  M <- do.call(cbind, lapply(terms, function(t) apply(X[, t, drop = FALSE], 1, prod)))
  M <- matrix(M, nrow = nrow(X))
  colnames(M) <- vapply(terms, function(t) paste0(labels[t], collapse = ":"), character(1))
  M
}

#Internal: predictions of a doe_mixture_fit() model for a matrix/data.frame of component proportions
.mix_predict <- function(fit, newx) {
  newx <- as.matrix(newx)
  if(is.null(colnames(newx))) colnames(newx) <- fit[["components"]]
  newx <- newx[, fit[["components"]], drop = FALSE]
  M <- .mix_model_matrix(newx, fit[["terms"]], fit[["components"]])
  as.vector(M %*% fit[["coefficients"]][, "Estimate"])
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Generate a mixture design
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Generate a mixture (simplex) experimental design
#'
#' @description Generates a simplex-lattice (q, m) or simplex-centroid mixture design for \eqn{q} components
#' whose proportions sum to 1, e.g. co-solvent blends or solvent mixtures. Optional lower (and upper) component bounds
#' are handled with L-pseudocomponents or, when upper bounds make the region irregular, an extreme-vertices design.
#' Axial and/or overall-centroid check points can be added.
#'
#' @param components A \code{character} vector of 2-10 component names (or a single number of components).
#' @param type One of \code{"simplex_lattice"} (default) or \code{"simplex_centroid"}.
#' @param degree For a simplex lattice, the lattice degree \eqn{m} (proportions 0, 1/m, ..., 1; default 2).
#' For a simplex centroid, the largest number of components blended in equal proportions (default: all \eqn{q},
#' i.e. the full \eqn{2^q - 1}-point design; a smaller value keeps blends up to that size plus the overall centroid).
#' @param lower,upper Optional \code{numeric} vectors (length \eqn{q} or 1, may be named by component) of lower and
#' upper proportion bounds. Defaults: 0 and 1.
#' @param augment Check points to add: any of \code{"none"} (default), \code{"axial"} (axial check points halfway
#' between the overall centroid and each vertex) and \code{"centroid"} (the overall centroid, if not already present).
#' @param randomize A \code{logical}: randomise the run order? (\code{TRUE} by default).
#' @param seed Optional integer seed for the randomisation (the global random-number state is restored afterwards).
#'
#' @details
#' A simplex-lattice (q, m) design consists of all blends whose proportions are multiples of \eqn{1/m}
#' ((q+m-1)!/(m!(q-1)!) points) and supports a Scheffe polynomial of degree \eqn{m}. The simplex-centroid design
#' contains the \eqn{2^q - 1} blends of every non-empty subset of components in equal proportions and supports the
#' special-cubic (and higher) Scheffe models (Scheffe, 1958, 1963; Cornell, 2002).
#'
#' With lower bounds \eqn{L_i} (\eqn{\sum L_i < 1}) the feasible region is a smaller simplex. The design is built in
#' L-pseudocomponents \eqn{z_i = (x_i - L_i)/(1 - \sum L)} and converted back to real proportions
#' \eqn{x_i = L_i + (1 - \sum L) z_i}. When upper bounds cut into that simplex the region is a general polytope; its
#' extreme vertices (McLean and Anderson, 1966) are then used, with edge midpoints (degree 2+), the overall centroid and
#' optional interior (axial) check points.
#'
#' The coded columns \code{A, B, C, ...} hold the (pseudo)component proportions and the uncoded columns
#' \code{A_<name>, ...} the actual proportions (summing to 1), consistent with the other \code{doe_*} generators.
#'
#' @return A \code{list} with the design (\code{$doe}, first element a \code{data.frame} with \code{Standard_Order},
#' coded pseudocomponents, actual proportions and a \code{Point_Type} column, then \code{$call}), a \code{$description},
#' the \code{$components}, the applied \code{$lower}/\code{$upper} bounds and the construction \code{$method}.
#' @export
#'
#' @references
#' Cornell, J.A. (2002), \emph{Experiments with Mixtures: Designs, Models, and the Analysis of Mixture Data}, 3rd ed., Wiley, New York.
#'
#' McLean, R.A., Anderson, V.L. (1966), 'Extreme vertices design of mixture experiments', \emph{Technometrics} \strong{8} (3), pp. 447-454.
#'
#' Scheffe, H. (1958), 'Experiments with mixtures', \emph{Journal of the Royal Statistical Society B} \strong{20}, pp. 344-360.
#'
#' @examples
#' #Simplex-lattice (3, 2) for a ternary co-solvent blend
#' mix <- doe_mixture(c("Ethanol", "Water", "Acetone"), type = "simplex_lattice", degree = 2, randomize = FALSE)
#'
#' #Simplex-centroid with at least 10% ethanol, plus axial check points
#' mix2 <- doe_mixture(c("Ethanol", "Water", "Acetone"), type = "simplex_centroid",
#'                     lower = c(0.1, 0, 0), augment = "axial", seed = 1)
#'
#' @seealso \code{\link{doe_mixture_fit}}, \code{\link{doe_mixture_plot}}
doe_mixture <- function(components, type = c("simplex_lattice", "simplex_centroid"), degree = NULL, lower = NULL, upper = NULL,
                        augment = c("none", "axial", "centroid"), randomize = TRUE, seed = NA) {
  cl <- match.call()
  type <- match.arg(type)
  augment <- if(missing(augment) || is.null(augment)) "none" else match.arg(augment, c("none", "axial", "centroid"), several.ok = TRUE)
  augment <- setdiff(augment, "none")
  if(.doe_has_seed(seed)) {
    old_seed <- .doe_save_seed()
    on.exit(.doe_restore_seed(old_seed), add = TRUE)
    set.seed(seed)
  }
  if(is.numeric(components) && length(components) == 1) components <- paste0("X", seq_len(components))
  components <- as.character(components)
  q <- length(components)
  if(q < 2 || q > 10) stop("Mixture designs require 2 to 10 components!")
  if(anyDuplicated(components) || any(!nzchar(components))) stop("Component names must be non-empty and unique!")

  #Bounds (named vectors are matched by component name)
  getb <- function(b, dflt, nm) {
    if(is.null(b)) return(rep(dflt, q))
    if(!is.numeric(b)) stop("Argument '", nm, "' must be numeric!")
    if(!is.null(names(b)) && all(names(b) %in% components)) {
      out <- rep(dflt, q)
      out[match(names(b), components)] <- b
      return(out)
    }
    if(length(b) == 1) return(rep(b, q))
    if(length(b) != q) stop("Argument '", nm, "' must have length 1 or the number of components!")
    as.numeric(b)
  }
  L <- getb(lower, 0, "lower")
  U <- getb(upper, 1, "upper")
  if(any(L < 0) || any(U > 1) || any(L >= U)) stop("Component bounds must satisfy 0 <= lower < upper <= 1!")
  if(sum(L) >= 1) stop("The lower bounds sum to 1 or more: no feasible mixture region!")
  if(sum(U) < 1) stop("The upper bounds sum to less than 1: no feasible mixture region!")
  #Implied (tightened) bounds
  U <- pmin(U, 1 - (sum(L) - L))
  L <- pmax(L, 1 - (sum(U) - U))
  R <- 1 - sum(L)

  if(is.null(degree)) degree <- if(type == "simplex_lattice") 2 else q
  degree <- as.integer(degree)
  if(length(degree) != 1 || is.na(degree) || degree < 1) stop("Argument 'degree' must be a single positive integer!")
  if(type == "simplex_lattice" && degree > 6) stop("Simplex-lattice degrees above 6 are not supported!")
  degree <- min(degree, if(type == "simplex_centroid") q else degree)

  simplex_region <- all(U >= L + R - 1e-9)
  if(simplex_region) {
    #Points in (pseudo)component space
    Z <- if(type == "simplex_lattice") {
      .mix_compositions(q, degree) / degree
    } else {
      do.call(rbind, lapply(seq_len(degree), function(s) {
        t(utils::combn(q, s, function(idx) { z <- numeric(q); z[idx] <- 1 / s; z }))
      }))
    }
    Z <- matrix(Z, ncol = q)
    if(type == "simplex_centroid" && degree < q) Z <- rbind(Z, rep(1 / q, q))
    if("centroid" %in% augment) Z <- rbind(Z, rep(1 / q, q))
    if("axial" %in% augment) Z <- rbind(Z, t(vapply(seq_len(q), function(i) { z <- rep(1 / (2 * q), q); z[i] <- (q + 1) / (2 * q); z }, numeric(q))))
    Z <- unique(round(Z, 10))
    X <- sweep(Z * R, 2, L, "+")
    method <- if(any(L > 0)) "L-pseudocomponents" else "simplex"
    ptype <- apply(Z, 1, function(z) {
      nz <- sum(z > 1e-10)
      if(nz == 1) "Vertex" else if(nz == q && all(abs(z - 1 / q) < 1e-9)) "Overall centroid" else
        if(nz == q && max(z) > (q + 1) / (2 * q) - 1e-9 && max(z) < (q + 1) / (2 * q) + 1e-9) "Axial check" else paste0(nz, "-component blend")
    })
  } else {
    #Extreme-vertices design
    V <- .mix_vertices(L, U)
    pts <- V
    ptype <- rep("Vertex", nrow(V))
    if(degree >= 2 || type == "simplex_centroid") {
      act <- lapply(seq_len(nrow(V)), function(r) c(which(abs(V[r, ] - L) < 1e-9), q + which(abs(V[r, ] - U) < 1e-9)))
      mids <- list()
      for(a in seq_len(nrow(V) - 1)) for(b in (a + 1):nrow(V)) {
        if(length(intersect(act[[a]], act[[b]])) >= q - 2) mids[[length(mids) + 1]] <- (V[a, ] + V[b, ]) / 2
      }
      if(length(mids) > 0) {
        pts <- rbind(pts, do.call(rbind, mids))
        ptype <- c(ptype, rep("Edge midpoint", length(mids)))
      }
    }
    cen <- colMeans(V)
    pts <- rbind(pts, cen)
    ptype <- c(ptype, "Overall centroid")
    if("axial" %in% augment) {
      pts <- rbind(pts, t(apply(V, 1, function(v) (v + cen) / 2)))
      ptype <- c(ptype, rep("Axial check", nrow(V)))
    }
    keep <- !duplicated(round(pts, 10))
    X <- pts[keep, , drop = FALSE]
    ptype <- ptype[keep]
    Z <- sweep(X, 2, L, "-") / R
    method <- "extreme vertices"
  }
  X <- round(X, 12)
  Z <- round(Z, 12)

  doe_df <- data.frame(Standard_Order = seq_len(nrow(X)))
  for(i in seq_len(q)) doe_df[[LETTERS[i]]] <- Z[, i]
  for(i in seq_len(q)) doe_df[[paste0(LETTERS[i], "_", components[i])]] <- X[, i]
  doe_df[["Point_Type"]] <- ptype
  rownames(doe_df) <- NULL
  if(randomize) doe_df <- doe_df[sample(seq_len(nrow(doe_df))), ] else cat("\nRun order randomization is turned off. It is highly recommended that DOE runs are randomized!")

  dname <- if(type == "simplex_lattice") paste0("Mixture_SLD_", q, "_", degree) else paste0("Mixture_SCD_", q)
  if(method == "extreme vertices") dname <- paste0("Mixture_XVD_", q)
  doe <- list(doe_df)
  names(doe) <- dname
  doe[["call"]] <- cl
  desc <- if(method == "extreme vertices") {
    paste0("AN EXTREME-VERTICES MIXTURE DESIGN FOR ", q, " COMPONENTS WITH ", nrow(doe_df), " RUNS")
  } else if(type == "simplex_lattice") {
    paste0("A {", q, ",", degree, "} SIMPLEX-LATTICE MIXTURE DESIGN FOR ", q, " COMPONENTS WITH ", nrow(doe_df), " RUNS")
  } else paste0("A SIMPLEX-CENTROID MIXTURE DESIGN FOR ", q, " COMPONENTS WITH ", nrow(doe_df), " RUNS")
  if(method == "L-pseudocomponents") desc <- paste0(desc, " (L-PSEUDOCOMPONENTS)")
  if(length(augment) > 0) desc <- paste0(desc, " INCLUDING ", paste0(toupper(augment), collapse = " AND "), " CHECK POINTS")
  return(list(doe = doe, description = desc, components = components,
              lower = stats::setNames(L, components), upper = stats::setNames(U, components),
              method = method, type = type, degree = degree))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Fit a Scheffe mixture model
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Fit a Scheffe mixture model
#'
#' @description Fits a Scheffe canonical polynomial (no intercept) to mixture-experiment data: linear, quadratic or
#' special cubic. Returns coefficients, an ANOVA-style summary with sequential (linear / quadratic / cubic blending)
#' sums of squares and lack of fit, and the fit statistics R2, adjusted R2, PRESS and predicted R2.
#'
#' @param data A \code{data.frame} with component proportions and the response, or the output of
#' \code{\link{doe_mixture}} with a response column added to its design \code{data.frame} (\code{$doe[[1]]}).
#' @param components A \code{character} vector of the component columns. Real component names are matched to
#' \code{"A_<name>"} columns. Proportions are re-normalised to sum to 1 per run (e.g. percentages are accepted).
#' Defaults to the actual-proportion columns (\code{A_..., B_..., }) when \code{data} comes from \code{\link{doe_mixture}}.
#' @param response The response column name.
#' @param model One of \code{"linear"} (default), \code{"quadratic"}, \code{"special_cubic"} or \code{"auto"}. With
#' \code{"auto"} every model the design can estimate is fitted and the one with the highest predicted R2 is returned
#' (adjusted R2 when the predicted R2 is unavailable; ties favour the simpler model); the comparison is stored in
#' \code{$model_comparison}.
#'
#' @details
#' Scheffe models: linear \eqn{y = \sum \beta_i x_i}; quadratic adds \eqn{\sum_{i<j} \beta_{ij} x_i x_j}; special cubic
#' adds \eqn{\sum_{i<j<k} \beta_{ijk} x_i x_j x_k}. Because \eqn{\sum x_i = 1} the linear terms absorb the intercept,
#' so R2 is computed from the \strong{corrected} total sum of squares (as in mixture software), the model has
#' \eqn{p - 1} degrees of freedom, and t-tests of the linear blending coefficients test \eqn{\beta_i = 0} (not usually of
#' interest). PRESS is \eqn{\sum (e_i/(1-h_{ii}))^2} and predicted R2 \eqn{= 1 - PRESS/SS_{tot}}. Lack of fit is split
#' from pure error when compositions are replicated.
#'
#' @return A \code{list} of class \code{"doe_mixture_fit"}: \code{$model} (the \code{lm} fit), \code{$coefficients}
#' (\code{Term, Estimate, Std_Error, t_value, p_value}), \code{$anova}, \code{$metrics} (\code{R2, Adj_R2, PRESS,
#' Pred_R2, Residual_Stnd_Error, n, p}), the \code{$equation}, \code{$components}, \code{$response}, \code{$model_type},
#' the term index list \code{$terms}, the fitted \code{$data} and the observed component \code{$range}.
#' @export
#'
#' @references
#' Cornell, J.A. (2002), \emph{Experiments with Mixtures}, 3rd ed., Wiley, New York.
#'
#' Scheffe, H. (1963), 'The simplex-centroid design for experiments with mixtures', \emph{Journal of the Royal Statistical Society B} \strong{25}, pp. 235-263.
#'
#' @examples
#' mix <- doe_mixture(c("EtOH", "Water", "Acetone"), degree = 2, augment = "centroid", randomize = FALSE)
#' d <- mix$doe[[1]]
#' d$Yield <- 10 * d$A_EtOH + 6 * d$B_Water + 4 * d$C_Acetone + 8 * d$A_EtOH * d$B_Water
#' fit <- doe_mixture_fit(d, c("EtOH", "Water", "Acetone"), "Yield", model = "quadratic")
#' fit$coefficients
#' #Automatic choice between the linear, quadratic and special cubic models
#' doe_mixture_fit(d, c("EtOH", "Water", "Acetone"), "Yield", model = "auto")$model_comparison
#'
#' @seealso \code{\link{doe_mixture}}, \code{\link{doe_mixture_plot}}
#'
#' @importFrom stats lm hatvalues pt pf
doe_mixture_fit <- function(data, components = NULL, response, model = c("linear", "quadratic", "special_cubic", "auto")) {
  model <- match.arg(model)
  if(model == "auto") {
    cands <- c("linear", "quadratic", "special_cubic")
    fits <- lapply(cands, function(m) tryCatch(suppressMessages(doe_mixture_fit(data, components, response, model = m)), error = function(e) e))
    names(fits) <- cands
    ok <- vapply(fits, function(f) inherits(f, "doe_mixture_fit"), logical(1))
    if(!any(ok)) stop(conditionMessage(fits[[1]]))
    cmp <- data.frame(Model = cands, Fitted = ok,
                      R2 = vapply(fits, function(f) if(inherits(f, "doe_mixture_fit")) f[["metrics"]][["R2"]] else NA_real_, numeric(1)),
                      Adj_R2 = vapply(fits, function(f) if(inherits(f, "doe_mixture_fit")) f[["metrics"]][["Adj_R2"]] else NA_real_, numeric(1)),
                      Pred_R2 = vapply(fits, function(f) if(inherits(f, "doe_mixture_fit")) f[["metrics"]][["Pred_R2"]] else NA_real_, numeric(1)),
                      Note = vapply(fits, function(f) if(inherits(f, "doe_mixture_fit")) "" else conditionMessage(f), character(1)),
                      stringsAsFactors = FALSE, row.names = NULL)
    crit <- ifelse(is.na(cmp[["Pred_R2"]]), cmp[["Adj_R2"]], cmp[["Pred_R2"]])
    crit[!ok] <- NA
    best <- which(crit >= max(crit, na.rm = TRUE) - 1e-10)[1]
    cmp[["Selected"]] <- seq_len(nrow(cmp)) == best
    res <- fits[[best]]
    res[["model_comparison"]] <- cmp
    res[["selection"]] <- "auto"
    if(any(grepl("re-normalised", unlist(lapply(fits, function(f) if(inherits(f, "doe_mixture_fit")) f[["renormalised"]] else NULL)))))
      message("Component amounts do not sum to 1 in every run: they were re-normalised to proportions.")
    return(res)
  }
  if(is.list(data) && !is.data.frame(data) && is.list(data[["doe"]])) {
    if(is.null(components) && !is.null(data[["components"]])) components <- data[["components"]]
    data <- data[["doe"]][[1]]
  }
  if(!is.data.frame(data)) stop("The 'data' must be a data.frame (or a doe_mixture() output with a response column added)!")
  if(is.null(components)) stop("Argument 'components' must be provided!")
  ccols <- .doe_match_cols(components, data, "components")
  if(length(ccols) < 2) stop("At least 2 mixture components are required!")
  if(missing(response) || length(response) != 1 || !response %in% colnames(data)) stop("The 'response' column was not found in the data!")
  labels <- as.character(components)
  X <- as.matrix(data[, ccols, drop = FALSE])
  storage.mode(X) <- "double"
  y <- as.numeric(data[[response]])
  ok <- stats::complete.cases(X) & !is.na(y)
  X <- X[ok, , drop = FALSE]
  y <- y[ok]
  if(any(X < -1e-9)) stop("Component proportions must be non-negative!")
  rs <- rowSums(X)
  if(any(rs <= 0)) stop("Every run must contain a positive amount of at least one component!")
  renorm <- NULL
  if(any(abs(rs - 1) > 1e-6)) {
    message("Component amounts do not sum to 1 in every run: they were re-normalised to proportions.")
    X <- X / rs
    renorm <- "re-normalised"
  }
  colnames(X) <- labels
  q <- ncol(X)
  if(model == "special_cubic" && q < 3) stop("The special cubic model requires at least 3 components!")
  terms <- .mix_terms(q, model)
  M <- .mix_model_matrix(X, terms, labels)
  n <- length(y)
  p <- ncol(M)
  if(n <= p) stop("Not enough runs (", n, ") to fit the ", model, " Scheffe model with ", p, " terms!")
  vn <- paste0("t", seq_len(p))
  dfit <- as.data.frame(M)
  colnames(dfit) <- vn
  dfit[[".y"]] <- y
  fit <- stats::lm(stats::as.formula(paste0(".y ~ 0 + ", paste0(vn, collapse = " + "))), data = dfit)
  if(any(is.na(stats::coef(fit)))) stop("The design cannot estimate the Scheffe term(s): ", paste0(colnames(M)[is.na(stats::coef(fit))], collapse = ", "),
                                        ". Use a lower-order model or a design with more blends.")
  e <- stats::residuals(fit)
  sse <- sum(e^2)
  sst <- sum((y - mean(y))^2)
  rdf <- n - p
  mse <- sse / rdf
  cf <- suppressWarnings(summary(fit))[["coefficients"]]
  coefs <- data.frame(Term = colnames(M), Estimate = unname(cf[, 1]), Std_Error = unname(cf[, 2]),
                      t_value = unname(cf[, 3]), p_value = unname(cf[, 4]), stringsAsFactors = FALSE)

  #Sequential (blending-order) ANOVA with corrected total
  sse_of <- function(ord) {
    tt <- .mix_terms(q, ord)
    sum(stats::lm.fit(.mix_model_matrix(X, tt, labels), y)[["residuals"]]^2)
  }
  src <- c("Linear mixture")
  ssv <- c(sst - sse_of("linear"))
  dfv <- c(q - 1)
  if(model %in% c("quadratic", "special_cubic")) {
    src <- c(src, "Quadratic blending")
    ssv <- c(ssv, sse_of("linear") - sse_of("quadratic"))
    dfv <- c(dfv, choose(q, 2))
  }
  if(model == "special_cubic") {
    src <- c(src, "Special cubic blending")
    ssv <- c(ssv, sse_of("quadratic") - sse)
    dfv <- c(dfv, choose(q, 3))
  }
  key <- apply(round(X, 8), 1, paste0, collapse = "_")
  pe <- sum(tapply(y, key, function(v) sum((v - mean(v))^2)))
  pe_df <- n - length(unique(key))
  tab <- data.frame(Source = c("Model", src, "Residual"), Df = c(p - 1, dfv, rdf), Sum_Sq = c(sst - sse, ssv, sse),
                    stringsAsFactors = FALSE)
  if(pe_df > 0 && rdf - pe_df > 0) {
    tab <- rbind(tab, data.frame(Source = c("Lack of fit", "Pure error"), Df = c(rdf - pe_df, pe_df), Sum_Sq = c(sse - pe, pe)))
  }
  tab <- rbind(tab, data.frame(Source = "Total (corrected)", Df = n - 1, Sum_Sq = sst))
  tab[["Mean_Sq"]] <- tab[["Sum_Sq"]] / tab[["Df"]]
  tab[["F_value"]] <- NA_real_
  tab[["p_value"]] <- NA_real_
  den_row <- if("Pure error" %in% tab[["Source"]]) "Pure error" else NA
  for(r in seq_len(nrow(tab))) {
    s <- tab[r, "Source"]
    if(s %in% c("Residual", "Pure error", "Total (corrected)") || tab[r, "Df"] <= 0) next
    den <- if(s == "Lack of fit") tab[tab[["Source"]] == den_row, ] else data.frame(Mean_Sq = mse, Df = rdf)
    if(nrow(den) == 0 || is.na(den[["Mean_Sq"]]) || den[["Mean_Sq"]] <= 0) next
    tab[r, "F_value"] <- tab[r, "Mean_Sq"] / den[["Mean_Sq"]]
    tab[r, "p_value"] <- stats::pf(tab[r, "F_value"], tab[r, "Df"], den[["Df"]], lower.tail = FALSE)
  }
  h <- stats::hatvalues(fit)
  press <- if(any(h >= 1 - 1e-10)) NA_real_ else sum((e / (1 - h))^2)
  r2 <- 1 - sse / sst
  metrics <- list(R2 = r2, Adj_R2 = 1 - (sse / rdf) / (sst / (n - 1)), PRESS = press,
                  Pred_R2 = if(is.na(press)) NA_real_ else 1 - press / sst,
                  Residual_Stnd_Error = sqrt(mse), n = n, p = p)
  eq <- paste0(response, " = ", paste0(formatC(coefs[["Estimate"]], digits = 6, format = "g"), "*", gsub(":", "*", coefs[["Term"]]), collapse = " + "))
  eq <- gsub("\\+ -", "- ", eq)
  out_df <- cbind.data.frame(as.data.frame(X), stats::setNames(data.frame(y), response),
                             Fitted = unname(stats::fitted(fit)), Residual = unname(e))
  res <- list(model = fit, coefficients = coefs, anova = tab, metrics = metrics, equation = eq,
              components = labels, response = response, model_type = model, terms = terms, data = out_df,
              range = data.frame(component = labels, min = apply(X, 2, min), max = apply(X, 2, max), row.names = NULL),
              renormalised = renorm)
  rownames(res[["coefficients"]]) <- NULL
  res[["coefficients"]] <- as.data.frame(res[["coefficients"]])
  class(res) <- c("doe_mixture_fit", "list")
  return(res)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Ternary contour plot of a mixture model
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Ternary contour plot of a Scheffe mixture model
#'
#' @description Draws a filled, labelled ternary contour plot of a \code{\link{doe_mixture_fit}} model over three
#' components (any further components are held at fixed proportions). The ternary projection is computed internally
#' with \code{ggplot2} (no extra dependencies).
#'
#' @param fit The output of \code{\link{doe_mixture_fit}}.
#' @param components Optional three component names to plot (default: the first three).
#' @param hold For more than three components: a named \code{numeric} vector of fixed proportions for the remaining
#' components (default: their mean proportion in the data). The plotted components share \eqn{1 - \sum hold}.
#' @param resolution Grid resolution along each axis (default 120).
#' @param bins Approximate number of contour levels (default 10).
#' @param restrict A \code{logical}: blank out blends outside the range of the data (extrapolation; default \code{TRUE}).
#' @param show_points A \code{logical}: overlay the design points (default \code{TRUE}).
#' @param title Optional plot title.
#'
#' @details Ternary coordinates: the first component is the bottom-left vertex, the second the bottom-right and the
#' third the top vertex; a blend \eqn{(x_1, x_2, x_3)} with \eqn{\sum = 1} is plotted at
#' \eqn{(x_2 + x_3/2, x_3\sqrt{3}/2)}. Grid lines mark proportions of 0.2, 0.4, 0.6 and 0.8 of the plotted total.
#'
#' @return A \code{ggplot} object.
#' @export
#'
#' @examples
#' mix <- doe_mixture(c("EtOH", "Water", "Acetone"), degree = 2, augment = "centroid", randomize = FALSE)
#' d <- mix$doe[[1]]
#' d$Yield <- 10 * d$A_EtOH + 6 * d$B_Water + 4 * d$C_Acetone + 8 * d$A_EtOH * d$B_Water
#' fit <- doe_mixture_fit(d, c("EtOH", "Water", "Acetone"), "Yield", model = "quadratic")
#' doe_mixture_plot(fit)
#'
#' @seealso \code{\link{doe_mixture_fit}}, \code{\link{doe_mixture}}
#'
#' @import ggplot2
doe_mixture_plot <- function(fit, components = NULL, hold = NULL, resolution = 120, bins = 10, restrict = TRUE,
                             show_points = TRUE, title = NULL) {
  if(!inherits(fit, "doe_mixture_fit")) stop("The 'fit' must be the output of function 'doe_mixture_fit'!")
  comps <- fit[["components"]]
  q <- length(comps)
  if(q < 3) stop("A ternary plot needs at least 3 mixture components!")
  pc <- if(is.null(components)) comps[1:3] else as.character(components)
  if(length(pc) != 3 || !all(pc %in% comps) || anyDuplicated(pc)) stop("Argument 'components' must name 3 different components of the model!")
  others <- setdiff(comps, pc)
  dat <- fit[["data"]]
  hv <- stats::setNames(numeric(0), character(0))
  if(length(others) > 0) {
    hv <- stats::setNames(vapply(others, function(o) mean(dat[[o]]), numeric(1)), others)
    if(!is.null(hold)) {
      hold <- unlist(hold)
      if(is.null(names(hold)) || !all(names(hold) %in% others)) stop("Argument 'hold' must be named by the non-plotted components: ", paste0(others, collapse = ", "))
      hv[names(hold)] <- hold
    }
  }
  s <- 1 - sum(hv)
  if(s <= 0) stop("The held components leave no room for the plotted ones!")
  resolution <- max(20L, as.integer(resolution))
  h3 <- sqrt(3) / 2
  g <- expand.grid(X = seq(0, 1, length.out = resolution), Y = seq(0, h3, length.out = resolution), KEEP.OUT.ATTRS = FALSE)
  c3 <- g[["Y"]] / h3
  c2 <- g[["X"]] - c3 / 2
  c1 <- 1 - c2 - c3
  inside <- c1 >= -1e-9 & c2 >= -1e-9 & c3 >= -1e-9
  comp <- matrix(0, nrow(g), q, dimnames = list(NULL, comps))
  comp[, pc[1]] <- pmax(c1, 0) * s
  comp[, pc[2]] <- pmax(c2, 0) * s
  comp[, pc[3]] <- pmax(c3, 0) * s
  for(o in others) comp[, o] <- hv[[o]]
  z <- .mix_predict(fit, comp)
  z[!inside] <- NA
  if(restrict) {
    rg <- fit[["range"]]
    for(k in seq_len(nrow(rg))) {
      v <- comp[, rg[k, "component"]]
      z[v < rg[k, "min"] - 1e-6 | v > rg[k, "max"] + 1e-6] <- NA
    }
  }
  g[["z"]] <- z
  zr <- range(z, na.rm = TRUE)
  if(!all(is.finite(zr))) stop("No part of the plotted ternary region lies within the range of the data!")
  breaks <- pretty(zr, n = bins)
  if(diff(zr) == 0) breaks <- c(zr[1] - 0.5, zr[1], zr[1] + 0.5)
  tri <- data.frame(X = c(0, 1, 0.5, 0), Y = c(0, 0, h3, 0))
  proj <- function(a, b, cc) data.frame(X = b + cc / 2, Y = cc * h3)
  gl <- do.call(rbind, lapply(c(0.2, 0.4, 0.6, 0.8), function(v) rbind(
    cbind(proj(c(v, v), c(1 - v, 0), c(0, 1 - v)), grp = paste0("a", v)),
    cbind(proj(c(1 - v, 0), c(v, v), c(0, 1 - v)), grp = paste0("b", v)),
    cbind(proj(c(1 - v, 0), c(0, 1 - v), c(v, v)), grp = paste0("c", v)))))
  vlab <- data.frame(X = c(-0.03, 1.03, 0.5), Y = c(-0.04, -0.04, h3 + 0.05),
                     label = paste0(pc, " (", format(signif(s, 3)), ")"), hjust = c(0.9, 0.1, 0.5))
  p <- ggplot(g, aes(x = .data[["X"]], y = .data[["Y"]])) +
    geom_contour_filled(aes(z = .data[["z"]]), breaks = breaks, alpha = 0.9, na.rm = TRUE) +
    geom_contour(aes(z = .data[["z"]]), breaks = breaks, colour = "grey15", linewidth = 0.3, na.rm = TRUE) +
    geom_path(data = gl, aes(x = .data[["X"]], y = .data[["Y"]], group = .data[["grp"]]), inherit.aes = FALSE,
              colour = "white", linewidth = 0.25, alpha = 0.7) +
    geom_path(data = tri, aes(x = .data[["X"]], y = .data[["Y"]]), inherit.aes = FALSE, colour = "black", linewidth = 0.7) +
    geom_text(data = vlab, aes(x = .data[["X"]], y = .data[["Y"]], label = .data[["label"]], hjust = .data[["hjust"]]),
              inherit.aes = FALSE, size = 3.6, fontface = "bold") +
    coord_equal(xlim = c(-0.25, 1.25), ylim = c(-0.1, h3 + 0.1), expand = FALSE, clip = "off") +
    labs(fill = fit[["response"]], title = if(is.null(title)) paste0(fit[["response"]], " - ", gsub("_", " ", fit[["model_type"]]), " Scheffe model") else title,
         subtitle = if(length(others) > 0) paste0("Held: ", paste0(names(hv), " = ", signif(hv, 3), collapse = ", ")) else NULL,
         caption = "Grid lines at 0.2, 0.4, 0.6, 0.8 of the plotted total.") +
    theme_void() + theme(plot.title = element_text(colour = "black", face = "bold"), legend.position = "right",
                         plot.margin = margin(8, 8, 8, 8), plot.caption = element_text(size = 8, colour = "grey30", hjust = 0))
  if(show_points) {
    tot <- rowSums(dat[, pc, drop = FALSE])
    on <- rep(TRUE, nrow(dat))
    for(o in others) on <- on & abs(dat[[o]] - hv[[o]]) < 1e-6
    if(any(on & tot > 0)) {
      pd <- dat[on & tot > 0, , drop = FALSE]
      tt <- rowSums(pd[, pc, drop = FALSE])
      pts <- proj(pd[[pc[1]]] / tt, pd[[pc[2]]] / tt, pd[[pc[3]]] / tt)
      p <- p + geom_point(data = pts, aes(x = .data[["X"]], y = .data[["Y"]]), inherit.aes = FALSE,
                          shape = 21, size = 2.6, colour = "black", fill = "white", stroke = 0.8)
    }
  }
  p
}

#Internal: feasible bounds (lower/upper per component) of a mixture fit; named vectors override the observed range
.mix_bounds <- function(fit, lower = NULL, upper = NULL) {
  comps <- fit[["components"]]
  rg <- fit[["range"]]
  L <- stats::setNames(rg[["min"]], comps)
  U <- stats::setNames(rg[["max"]], comps)
  setb <- function(b, base, nm) {
    if(is.null(b)) return(base)
    b <- unlist(b)
    if(is.null(names(b))) {
      if(length(b) == 1) b <- stats::setNames(rep(b, length(comps)), comps) else if(length(b) == length(comps)) names(b) <- comps else
        stop("Argument '", nm, "' must be named by component or have one value per component!")
    }
    if(!all(names(b) %in% comps)) stop("Argument '", nm, "' names unknown components: ", paste0(setdiff(names(b), comps), collapse = ", "))
    base[names(b)] <- as.numeric(b)
    base
  }
  L <- setb(lower, L, "lower")
  U <- setb(upper, U, "upper")
  if(any(L < -1e-12) || any(U > 1 + 1e-12) || any(L > U + 1e-12)) stop("Component bounds must satisfy 0 <= lower <= upper <= 1!")
  if(sum(L) > 1 + 1e-9) stop("The lower bounds sum to more than 1: no feasible blend!")
  if(sum(U) < 1 - 1e-9) stop("The upper bounds sum to less than 1: no feasible blend!")
  list(lower = pmax(L, 0), upper = pmin(U, 1))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Trace (Cox) plot of a mixture model
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Trace (Cox-direction) plot of a Scheffe mixture model
#'
#' @description Shows how the predicted response changes when the proportion of each component is varied along the
#' Cox direction through a reference blend (by default the centroid of the experimental region): as component
#' \eqn{i} changes by \eqn{\Delta}, the other components change in proportion to their reference amounts, so their
#' relative ratios stay constant. Steep traces mark influential components, flat traces components with little effect.
#'
#' @param fit The output of \code{\link{doe_mixture_fit}}.
#' @param reference Reference blend: \code{"centroid"} (default; the mean blend of the design runs, i.e. the centroid of
#' the experimental region for simplex and extreme-vertices designs) or a named \code{numeric} vector of proportions
#' (re-normalised to sum to 1).
#' @param n Number of points along each trace (default 101).
#' @param restrict A \code{logical}: limit every trace to blends whose components all stay within the observed range of
#' the data (default \code{TRUE}); otherwise the full simplex (0-1) is traced.
#' @param title Optional plot title.
#'
#' @details Along the Cox direction for component \eqn{i} through the reference \eqn{s}, the blend is
#' \eqn{x_i = s_i + \Delta}, \eqn{x_j = s_j - \Delta s_j/(1 - s_i)} for \eqn{j \ne i} (Cornell, 2002, Section 5.9).
#' The x axis of the plot is the deviation \eqn{\Delta} of the traced component from its reference proportion.
#'
#' @return A \code{list} with \code{$data} (\code{data.frame}: \code{Component}, \code{Deviation}, \code{Proportion},
#' all component proportions and the predicted response \code{Predicted}), \code{$reference} (the reference blend and
#' its predicted response) and \code{$plot} (\code{ggplot}).
#' @export
#'
#' @references
#' Cornell, J.A. (2002), \emph{Experiments with Mixtures}, 3rd ed., Wiley, New York.
#'
#' Cox, D.R. (1971), 'A note on polynomial response functions for mixtures', \emph{Biometrika} \strong{58} (1), pp. 155-159.
#'
#' @examples
#' mix <- doe_mixture(c("EtOH", "Water", "Acetone"), degree = 2, augment = "centroid", randomize = FALSE)
#' d <- mix$doe[[1]]
#' d$Yield <- 10 * d$A_EtOH + 6 * d$B_Water + 4 * d$C_Acetone + 8 * d$A_EtOH * d$B_Water
#' fit <- doe_mixture_fit(d, c("EtOH", "Water", "Acetone"), "Yield", model = "quadratic")
#' tr <- doe_mixture_trace(fit)
#' tr$plot
#'
#' @seealso \code{\link{doe_mixture_fit}}, \code{\link{doe_mixture_plot}}, \code{\link{doe_mixture_optimum}}
#'
#' @import ggplot2
doe_mixture_trace <- function(fit, reference = "centroid", n = 101, restrict = TRUE, title = NULL) {
  if(!inherits(fit, "doe_mixture_fit")) stop("The 'fit' must be the output of function 'doe_mixture_fit'!")
  comps <- fit[["components"]]
  q <- length(comps)
  dat <- fit[["data"]]
  if(identical(reference, "centroid")) {
    s <- colMeans(as.matrix(dat[, comps, drop = FALSE]))
  } else {
    reference <- unlist(reference)
    if(!is.numeric(reference) || is.null(names(reference)) || !all(comps %in% names(reference))) stop("Argument 'reference' must be \"centroid\" or a numeric vector named by all components!")
    s <- reference[comps]
    if(any(s < 0) || sum(s) <= 0) stop("The reference blend must have non-negative proportions!")
    s <- s / sum(s)
  }
  s <- stats::setNames(as.numeric(s), comps)
  rg <- fit[["range"]]
  lo <- if(restrict) stats::setNames(rg[["min"]], comps) else stats::setNames(rep(0, q), comps)
  hi <- if(restrict) stats::setNames(rg[["max"]], comps) else stats::setNames(rep(1, q), comps)
  n <- max(11L, as.integer(n))
  out <- list()
  for(i in seq_len(q)) {
    ci <- comps[i]
    if(s[[ci]] >= 1 - 1e-12) next
    dmin <- -s[[ci]]
    dmax <- 1 - s[[ci]]
    d <- seq(dmin, dmax, length.out = n * 4)
    X <- matrix(rep(s, each = length(d)), ncol = q, dimnames = list(NULL, comps))
    X[, ci] <- s[[ci]] + d
    others <- setdiff(comps, ci)
    for(o in others) X[, o] <- s[[o]] - d * s[[o]] / (1 - s[[ci]])
    keep <- apply(X, 1, function(x) all(x >= lo - 1e-9 & x <= hi + 1e-9))
    if(sum(keep) < 2) next
    dr <- range(d[keep])
    d <- seq(dr[1], dr[2], length.out = n)
    X <- matrix(rep(s, each = length(d)), ncol = q, dimnames = list(NULL, comps))
    X[, ci] <- s[[ci]] + d
    for(o in others) X[, o] <- s[[o]] - d * s[[o]] / (1 - s[[ci]])
    X <- pmax(X, 0)
    out[[ci]] <- cbind.data.frame(Component = ci, Deviation = d, Proportion = X[, ci], as.data.frame(X),
                                  Predicted = .mix_predict(fit, X), stringsAsFactors = FALSE)
  }
  if(length(out) == 0) stop("No component can be varied within the range of the data along the Cox direction!")
  tr <- do.call(rbind, out)
  rownames(tr) <- NULL
  tr[["Component"]] <- factor(tr[["Component"]], levels = comps)
  ref_pred <- .mix_predict(fit, matrix(s, nrow = 1, dimnames = list(NULL, comps)))
  ends <- do.call(rbind, lapply(split(tr, tr[["Component"]]), function(x) if(nrow(x) > 0) x[nrow(x), , drop = FALSE] else NULL))
  p <- ggplot(tr, aes(x = .data[["Deviation"]], y = .data[["Predicted"]], colour = .data[["Component"]])) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55") +
    geom_line(linewidth = 1) +
    geom_point(data = data.frame(Deviation = 0, Predicted = ref_pred), aes(x = .data[["Deviation"]], y = .data[["Predicted"]]),
               inherit.aes = FALSE, shape = 21, size = 3, fill = "white", colour = "black") +
    labs(x = "Deviation from reference blend (proportion)", y = paste0("Predicted ", fit[["response"]]), colour = "Component",
         title = if(is.null(title)) paste0("Trace (Cox) plot - ", fit[["response"]]) else title,
         subtitle = paste0("Reference blend: ", paste0(comps, " = ", signif(s, 3), collapse = ", "))) +
    theme_bw() + theme(plot.title = element_text(colour = "black"), axis.text = element_text(colour = "black"),
                       legend.position = "right")
  list(data = tr, reference = list(blend = s, predicted = ref_pred), plot = p)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Optimum blend of a mixture model
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Optimum blend of a Scheffe mixture model
#'
#' @description Finds the blend that maximises (or minimises) the predicted response of a \code{\link{doe_mixture_fit}}
#' model over the simplex (proportions summing to 1) within lower and upper component bounds, by multi-start
#' constrained optimisation.
#'
#' @param fit The output of \code{\link{doe_mixture_fit}}.
#' @param goal \code{"max"} (default) or \code{"min"}.
#' @param lower,upper Optional component bounds (named by component, or one value per component / a single value).
#' Default: the observed range of each component in the data (no extrapolation).
#' @param n_start Number of starting blends (default 20; the first is the centre of the bounded region, the rest are
#' random feasible blends).
#' @param level Confidence level of the interval around the predicted optimum (default 0.95).
#' @param seed Seed for the random starting blends (default 1; the global random-number state is restored).
#'
#' @details The blend is parameterised by its first \eqn{q-1} proportions (the last one is \eqn{1 - \sum}) and optimised
#' with \code{\link[stats]{constrOptim}} (Nelder-Mead inside the polytope \eqn{L_i \le x_i \le U_i}, \eqn{\sum x_i = 1}).
#' The best of all starts is returned; when the bounded region is a single point, that blend is returned.
#'
#' @return A \code{list}: \code{$blend} (named optimum proportions), \code{$predicted} (predicted response),
#' \code{$interval} (confidence limits of the mean response at the optimum), \code{$goal}, the applied
#' \code{$lower}/\code{$upper} bounds and \code{$table} (a one-row \code{data.frame} for reporting).
#' @export
#'
#' @examples
#' mix <- doe_mixture(c("EtOH", "Water", "Acetone"), degree = 2, augment = "centroid", randomize = FALSE)
#' d <- mix$doe[[1]]
#' d$Yield <- 10 * d$A_EtOH + 6 * d$B_Water + 4 * d$C_Acetone + 8 * d$A_EtOH * d$B_Water
#' fit <- doe_mixture_fit(d, c("EtOH", "Water", "Acetone"), "Yield", model = "quadratic")
#' doe_mixture_optimum(fit, goal = "max")$blend
#'
#' @seealso \code{\link{doe_mixture_fit}}, \code{\link{doe_mixture_trace}}
#'
#' @importFrom stats constrOptim
doe_mixture_optimum <- function(fit, goal = c("max", "min"), lower = NULL, upper = NULL, n_start = 20, level = 0.95, seed = 1) {
  if(!inherits(fit, "doe_mixture_fit")) stop("The 'fit' must be the output of function 'doe_mixture_fit'!")
  goal <- match.arg(goal)
  comps <- fit[["components"]]
  q <- length(comps)
  bd <- .mix_bounds(fit, lower, upper)
  L <- bd[["lower"]]
  U <- bd[["upper"]]
  if(.doe_has_seed(seed)) {
    old_seed <- .doe_save_seed()
    on.exit(.doe_restore_seed(old_seed), add = TRUE)
    set.seed(seed)
  }
  sgn <- if(goal == "max") -1 else 1
  #Fixed components (lower = upper) are removed; the free ones share the remaining total
  fixed <- (U - L) < 1e-9
  free <- comps[!fixed]
  tot <- 1 - sum(L[fixed])
  nf <- length(free)
  full <- function(z) {
    x <- L
    if(nf >= 1) x[free] <- if(nf == 1) tot else c(z, tot - sum(z))
    x
  }
  f <- function(z) sgn * .mix_predict(fit, matrix(full(z), nrow = 1, dimnames = list(NULL, comps)))
  Lf <- L[free]
  Uf <- U[free]
  span <- Uf - Lf
  t0 <- if(sum(span) > 0) (tot - sum(Lf)) / sum(span) else 0
  centre <- Lf + span * t0
  sols <- list()
  if(nf <= 1) {
    sols[[1]] <- list(par = numeric(0), value = f(numeric(0)))
  } else if(nf == 2) {
    #One free direction: bounded line search
    zl <- max(Lf[1], tot - Uf[2])
    zu <- min(Uf[1], tot - Lf[2])
    if(zu - zl < 1e-12) sols[[1]] <- list(par = zl, value = f(zl)) else {
      grid <- seq(zl, zu, length.out = 21)
      gv <- vapply(grid, f, numeric(1))
      j <- which.min(gv)
      r <- stats::optimize(f, lower = grid[max(1, j - 1)], upper = grid[min(21, j + 1)], tol = 1e-10)
      sols[[1]] <- list(par = r[["minimum"]], value = r[["objective"]])
      sols[[2]] <- list(par = grid[j], value = gv[j])
    }
  } else {
    k <- nf - 1
    #Linear constraints ui %*% z - ci >= 0 on the first nf-1 free proportions
    ui <- rbind(diag(k), -diag(k), rep(-1, k), rep(1, k))
    ci <- c(Lf[1:k], -Uf[1:k], Lf[nf] - tot, tot - Uf[nf])
    starts <- list(centre)
    tries <- 0
    while(length(starts) < max(1, n_start) && tries < 200 * n_start) {
      tries <- tries + 1
      w <- stats::rexp(nf)
      x <- Lf + (tot - sum(Lf)) * w / sum(w)
      if(all(x <= Uf + 1e-12)) starts[[length(starts) + 1]] <- x
    }
    interior <- function(x) all(ui %*% x[1:k] - ci > 1e-10)
    shrink <- function(x) { for(a in c(0.999, 0.99, 0.9, 0.5, 0)) { y <- centre + a * (x - centre); if(interior(y)) return(y) }; NULL }
    for(x in starts) {
      x0 <- if(interior(x)) x else shrink(x)
      if(is.null(x0)) { sols[[length(sols) + 1]] <- list(par = x[1:k], value = f(x[1:k])); next }
      r <- tryCatch(stats::constrOptim(x0[1:k], f, grad = NULL, ui = ui, ci = ci, control = list(reltol = 1e-12, maxit = 4000)),
                    error = function(e) NULL)
      if(!is.null(r)) sols[[length(sols) + 1]] <- list(par = r[["par"]], value = r[["value"]])
    }
  }
  if(length(sols) == 0) stop("The constrained optimisation failed; check the component bounds!")
  best <- sols[[which.min(vapply(sols, function(s) s[["value"]], numeric(1)))]]
  blend <- stats::setNames(pmin(pmax(full(best[["par"]]), 0), 1), comps)
  blend <- round(blend / sum(blend), 10)
  blend <- blend / sum(blend)
  pred <- .mix_predict(fit, matrix(blend, nrow = 1, dimnames = list(NULL, comps)))
  M <- .mix_model_matrix(matrix(blend, nrow = 1, dimnames = list(NULL, comps)), fit[["terms"]], comps)
  nd <- stats::setNames(as.data.frame(M), paste0("t", seq_len(ncol(M))))
  iv <- tryCatch(stats::predict(fit[["model"]], newdata = nd, interval = "confidence", level = level), error = function(e) NULL)
  ivv <- if(is.null(iv)) c(lower = NA_real_, upper = NA_real_) else c(lower = unname(iv[1, "lwr"]), upper = unname(iv[1, "upr"]))
  tab <- as.data.frame(as.list(blend), check.names = FALSE)
  tab[["Goal"]] <- goal
  tab[[fit[["response"]]]] <- pred
  tab[["CI_lower"]] <- ivv[["lower"]]
  tab[["CI_upper"]] <- ivv[["upper"]]
  list(blend = blend, predicted = pred, interval = ivv, level = level, goal = goal, lower = L, upper = U, table = tab)
}
