#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#D-optimal designs (modified Fedorov exchange over a constrained candidate set) and
#design evaluation (VIF, leverage, D/A/G-efficiency, condition number, FDS plot)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Internal: modified Fedorov exchange (Cook and Nachtsheim, 1980) maximising |X'X| over candidate rows of C
.dopt_exchange <- function(C, n, start, max_iter = 200, tol = 1e-8) {
  p <- ncol(C)
  idx <- start
  Minv <- tryCatch(solve(crossprod(C[idx, , drop = FALSE])), error = function(e) NULL)
  if(is.null(Minv)) return(list(idx = idx, logdet = -Inf))
  it <- 0
  repeat {
    it <- it + 1
    improved <- FALSE
    for(i in seq_len(n)) {
      xi <- C[idx[i], ]
      CM <- C %*% Minv
      dC <- rowSums(CM * C)
      dij <- as.vector(CM %*% xi)
      di <- sum(xi * (Minv %*% xi))
      delta <- dC - (di * dC - dij^2) - di
      j <- which.max(delta)
      if(delta[j] > tol) {
        idx[i] <- j
        Mnew <- tryCatch(solve(crossprod(C[idx, , drop = FALSE])), error = function(e) NULL)
        if(is.null(Mnew)) { idx[i] <- start[i]; next }
        Minv <- Mnew
        improved <- TRUE
      }
    }
    if(!improved || it >= max_iter) break
  }
  list(idx = idx, logdet = .doe_logdet(C[idx, , drop = FALSE]), iterations = it)
}

#Internal: non-singular starting design (random; sequential maximum-variance build-up when the random one is singular)
.dopt_start <- function(C, n) {
  N <- nrow(C)
  p <- ncol(C)
  idx <- sample.int(N, n, replace = N < n)
  if(qr(C[idx, , drop = FALSE])[["rank"]] == p) return(idx)
  idx <- sample.int(N, 1)
  for(t in 2:n) {
    Minv <- solve(crossprod(C[idx, , drop = FALSE]) + diag(1e-6, p))
    d <- rowSums((C %*% Minv) * C)
    best <- which(d >= max(d) - 1e-9)
    idx <- c(idx, if(length(best) > 1) sample(best, 1) else best)
  }
  idx
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: D-optimal design
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Generate a D-optimal experimental design (with constraints)
#'
#' @description Selects \code{n_runs} points from a candidate set (by default a full grid over the factor ranges,
#' restricted by optional constraints such as pressure x temperature limits) to maximise the determinant of the
#' information matrix \eqn{|X'X|} of a linear, interaction or quadratic model, using a modified Fedorov exchange
#' algorithm with several random starts.
#'
#' @param factors A \strong{named} \code{list} with one element per factor: a \code{numeric} vector of length 2
#' (continuous range), a \code{numeric} vector of 3+ values (discrete numeric levels) or a \code{character} vector of
#' 2 levels (two-level categorical factor, coded -1/+1).
#' @param model One of \code{"linear"} (default), \code{"interaction"} or \code{"quadratic"}. Squared terms are only
#' included for factors with at least 3 levels in the candidate set.
#' @param n_runs Number of runs. Defaults to the number of model parameters + 5.
#' @param candidates Optional \code{data.frame} of candidate points in real units (columns named by factor). Default:
#' a full grid with \code{grid_levels} levels per continuous factor.
#' @param constraints Optional \code{function(x)} receiving a \code{data.frame} of candidate points in real units
#' (columns named by factor) and returning a \code{logical} vector (\code{TRUE} = feasible), e.g.
#' \code{function(x) x$Pressure + 2 * x$Temperature <= 400}. A function returning a single value is applied row-wise.
#' @param n_start Number of random starts of the exchange algorithm (default 10).
#' @param seed Optional integer seed (the global random-number state is restored afterwards).
#' @param grid_levels Levels per continuous factor in the default candidate grid. Default: 5 for quadratic models
#' or when constraints are given, 3 otherwise (reduced to 3 when the grid would exceed 20 000 points).
#' @param randomize A \code{logical}: randomise the run order (\code{TRUE} by default).
#'
#' @details
#' The exchange algorithm (Fedorov, 1972; modified as in Cook and Nachtsheim, 1980) repeatedly replaces each design
#' point by the candidate that most increases \eqn{|X'X|}; the multiplicative change for exchanging design point
#' \eqn{x_i} with candidate \eqn{x_j} is \eqn{1 + \Delta}, with
#' \eqn{\Delta = d(x_j) - [d(x_i)d(x_j) - d(x_i,x_j)^2] - d(x_i)} and \eqn{d(x_i,x_j) = x_i'(X'X)^{-1}x_j}.
#' The best of \code{n_start} random starts is returned. Points may be replicated. The model matrix is built in coded
#' units (-1 to +1 over each factor range). Efficiencies are relative to a hypothetical orthogonal design:
#' \eqn{D = 100|X'X|^{1/p}/n}, \eqn{A = 100p/(n\,\mathrm{tr}(X'X)^{-1})} and the (approximate) G-efficiency
#' \eqn{G = 100p/(n \max d(x))} with the maximum over the candidate set.
#'
#' @return A \code{list} with \code{$doe} (the design \code{data.frame}: \code{Standard_Order}, coded factors
#' \code{A, B, ...}, uncoded \code{A_<name>, ...}; then \code{$call}), \code{$description}, \code{$efficiency}
#' (D-, A-, G-efficiency and log-determinant), the model \code{$terms}, the feasible \code{$candidates} and
#' \code{$factors} (coding information).
#' @export
#'
#' @references
#' Atkinson, A.C., Donev, A.N., Tobias, R.D. (2007), \emph{Optimum Experimental Designs, with SAS}, Oxford University Press.
#'
#' Cook, R.D., Nachtsheim, C.J. (1980), 'A comparison of algorithms for constructing exact D-optimal designs', \emph{Technometrics} \strong{22} (3), pp. 315-324.
#'
#' Fedorov, V.V. (1972), \emph{Theory of Optimal Experiments}, Academic Press, New York.
#'
#' @examples
#' #Quadratic model in pressure and temperature, excluding high-P/high-T corner
#' dop <- doe_doptimal(list(Pressure = c(100, 300), Temperature = c(35, 65)), model = "quadratic",
#'                     n_runs = 10, constraints = function(x) x$Pressure / 300 + x$Temperature / 65 <= 1.8,
#'                     seed = 1)
#' dop$efficiency
#'
#' @seealso \code{\link{doe_evaluate}}, \code{\link{doe_ccd}}
doe_doptimal <- function(factors, model = c("linear", "interaction", "quadratic"), n_runs = NULL, candidates = NULL,
                         constraints = NULL, n_start = 10, seed = NA, grid_levels = NULL, randomize = TRUE) {
  cl <- match.call()
  model <- match.arg(model)
  if(.doe_has_seed(seed)) {
    old_seed <- .doe_save_seed()
    on.exit(.doe_restore_seed(old_seed), add = TRUE)
    set.seed(seed)
  }
  if(!is.list(factors) || is.null(names(factors)) || any(!nzchar(names(factors))) || anyDuplicated(names(factors)))
    stop("Argument 'factors' must be a list with unique, non-empty names!")
  k <- length(factors)
  if(k < 1 || k > 10) stop("D-optimal designs are available for 1 to 10 factors!")
  fnames <- names(factors)
  lets <- LETTERS[seq_len(k)]

  #Factor coding information
  finfo <- lapply(seq_len(k), function(i) {
    f <- factors[[i]]
    if(is.factor(f)) f <- as.character(f)
    if(is.character(f)) {
      f <- unique(f)
      if(length(f) != 2) stop("Categorical factor '", fnames[i], "' must have exactly 2 levels!")
      return(list(type = "categorical", levels = f, lo = -1, hi = 1))
    }
    if(!is.numeric(f) || length(f) < 2 || any(!is.finite(f))) stop("Factor '", fnames[i], "' must be a numeric range/levels or 2 categorical levels!")
    f <- sort(unique(f))
    if(length(f) < 2) stop("Factor '", fnames[i], "' must span a range!")
    list(type = if(length(f) == 2) "continuous" else "discrete", levels = f, lo = min(f), hi = max(f))
  })
  names(finfo) <- fnames
  code_fn <- function(x, fi) if(fi[["type"]] == "categorical") ifelse(x == fi[["levels"]][1], -1, 1) else (as.numeric(x) - (fi[["lo"]] + fi[["hi"]]) / 2) / ((fi[["hi"]] - fi[["lo"]]) / 2)

  #Candidate set (real units)
  if(is.null(candidates)) {
    if(is.null(grid_levels)) grid_levels <- if(model == "quadratic" || !is.null(constraints)) 5 else 3
    grid_levels <- max(2L, as.integer(grid_levels))
    nlev <- vapply(finfo, function(fi) if(fi[["type"]] == "continuous") grid_levels else length(fi[["levels"]]), numeric(1))
    if(prod(nlev) > 20000 && grid_levels > 3) {
      grid_levels <- 3
      nlev <- vapply(finfo, function(fi) if(fi[["type"]] == "continuous") 3 else length(fi[["levels"]]), numeric(1))
    }
    if(prod(nlev) > 60000) stop("The default candidate grid is too large; please supply 'candidates'!")
    lv <- lapply(finfo, function(fi) if(fi[["type"]] == "continuous") seq(fi[["lo"]], fi[["hi"]], length.out = grid_levels) else fi[["levels"]])
    cand <- expand.grid(lv, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  } else {
    if(!is.data.frame(candidates)) stop("Argument 'candidates' must be a data.frame!")
    cand <- candidates
    if(all(lets %in% colnames(cand)) && !all(fnames %in% colnames(cand))) {
      #Coded candidates: convert to real units
      for(i in seq_len(k)) cand[[fnames[i]]] <- if(finfo[[i]][["type"]] == "categorical") ifelse(cand[[lets[i]]] < 0, finfo[[i]][["levels"]][1], finfo[[i]][["levels"]][2]) else
        (finfo[[i]][["lo"]] + finfo[[i]][["hi"]]) / 2 + cand[[lets[i]]] * (finfo[[i]][["hi"]] - finfo[[i]][["lo"]]) / 2
    }
    if(!all(fnames %in% colnames(cand))) stop("The 'candidates' must have one column per factor (named as in 'factors')!")
    cand <- unique(cand[, fnames, drop = FALSE])
  }
  colnames(cand) <- fnames
  if(!is.null(constraints)) {
    if(!is.function(constraints)) stop("Argument 'constraints' must be a function returning TRUE for feasible points!")
    ok <- constraints(cand)
    if(length(ok) == 1 && nrow(cand) > 1) ok <- vapply(seq_len(nrow(cand)), function(r) isTRUE(as.logical(constraints(cand[r, , drop = FALSE]))), logical(1))
    if(length(ok) != nrow(cand)) stop("The 'constraints' function must return one logical value per candidate point!")
    ok <- as.logical(ok)
    ok[is.na(ok)] <- FALSE
    cand <- cand[ok, , drop = FALSE]
  }
  if(nrow(cand) == 0) stop("No candidate point satisfies the constraints!")
  rownames(cand) <- NULL
  ccand <- as.data.frame(stats::setNames(lapply(seq_len(k), function(i) code_fn(cand[[i]], finfo[[i]])), lets))

  #Model
  sq_ok <- lets[vapply(lets, function(L) length(unique(round(ccand[[L]], 8))) >= 3, logical(1))]
  terms <- .doe_model_terms(lets, model, sq_ok = sq_ok)
  C <- .doe_model_matrix(ccand, terms)
  p <- ncol(C)
  if(qr(C)[["rank"]] < p) stop("The candidate set cannot support the ", model, " model (too few distinct levels or too restrictive constraints)!")
  if(is.null(n_runs)) n_runs <- p + 5
  n_runs <- as.integer(n_runs)
  if(length(n_runs) != 1 || is.na(n_runs) || n_runs < p) stop("Argument 'n_runs' must be at least the number of model parameters (", p, ")!")
  n_start <- max(1L, as.integer(n_start))

  best <- NULL
  for(s in seq_len(n_start)) {
    st <- .dopt_start(C, n_runs)
    res <- .dopt_exchange(C, n_runs, st)
    if(is.null(best) || res[["logdet"]] > best[["logdet"]] + 1e-10) best <- res
  }
  if(!is.finite(best[["logdet"]])) stop("Could not find a non-singular design; increase 'n_runs' or relax the constraints!")
  idx <- sort(best[["idx"]])
  X <- C[idx, , drop = FALSE]
  eff <- .doe_efficiency(X, C)

  doe_df <- data.frame(Standard_Order = seq_along(idx))
  for(i in seq_len(k)) doe_df[[lets[i]]] <- round(ccand[idx, i], 10)
  for(i in seq_len(k)) doe_df[[paste0(lets[i], "_", fnames[i])]] <- cand[idx, i]
  rownames(doe_df) <- NULL
  if(randomize) doe_df <- doe_df[sample(seq_len(nrow(doe_df))), ] else cat("\nRun order randomization is turned off. It is highly recommended that DOE runs are randomized!")

  doe <- list(doe_df)
  names(doe) <- paste0("Doptimal_", model, "_", k, "fac_", n_runs, "runs")
  doe[["call"]] <- cl
  desc <- paste0("A D-OPTIMAL DESIGN FOR ", k, " FACTORS (", toupper(model), " MODEL, ", p, " PARAMETERS) WITH ", n_runs,
                 " RUNS SELECTED FROM ", nrow(cand), " CANDIDATE POINTS", if(!is.null(constraints)) " UNDER CONSTRAINTS" else "",
                 "; D-EFFICIENCY ", formatC(eff[["D_efficiency"]], format = "f", digits = 1), "%")
  ccand_out <- cbind.data.frame(ccand, stats::setNames(cand, paste0(lets, "_", fnames)))
  return(list(doe = doe, description = desc, efficiency = eff, model = model, terms = terms,
              candidates = ccand_out, factors = finfo))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Evaluate a design
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Evaluate the statistical properties of an experimental design
#'
#' @description Evaluates a design for a given model before any experiment is run: variance inflation factors (VIF),
#' leverage of each run, D-, A- and (approximate) G-efficiency, the condition number of the model matrix, the scaled
#' prediction variance (SPV) over the design region and a Fraction of Design Space (FDS) plot. Terms that the design
#' cannot estimate (aliased/singular) are reported with their alias relations.
#'
#' @param design The output of a \code{doe_*} design generator (\code{\link{doe_ffd}}, \code{\link{doe_ccd}},
#' \code{\link{doe_doptimal}}, \code{\link{doe_augment}}, ...) or a design \code{data.frame} with coded factor columns
#' named \code{A, B, C, ...}.
#' @param model One of \code{"linear"}, \code{"interaction"} or \code{"quadratic"} (or 1, 1.5, 2).
#' @param region Design region for the SPV/FDS evaluation: \code{"cube"} (default; each coded factor over its range
#' in the design) or \code{"sphere"} (a ball whose radius is the largest distance of a design point from the centre;
#' suitable for rotatable CCDs).
#' @param n_sample Number of random points in the region for the FDS curve (default 5000).
#' @param seed Seed for the random sample (default 1; the global random-number state is restored afterwards).
#'
#' @details
#' \itemize{
#' \item \strong{VIF}: diagonal of the inverse correlation matrix of the model columns, \eqn{1/(1-R_j^2)}; 1 for an
#' orthogonal design, values above 10 indicate serious multicollinearity.
#' \item \strong{Leverage}: diagonal of the hat matrix \eqn{X(X'X)^{-1}X'}; runs with leverage close to 1 are fitted
#' almost exactly and are influential.
#' \item \strong{Efficiencies}: \eqn{D = 100|X'X|^{1/p}/n}, \eqn{A = 100p/(n\,\mathrm{tr}(X'X)^{-1})} and
#' \eqn{G = 100p/(n \max d(x))} (maximum over the sampled region and design points, hence approximate).
#' \item \strong{Condition number}: ratio of the largest to smallest singular value of the model matrix with columns
#' scaled to unit length (1 = orthogonal; above about 100 signals ill-conditioning).
#' \item \strong{SPV / FDS}: \eqn{SPV(x) = n\,x'(X'X)^{-1}x}; the FDS plot shows the fraction of the design region
#' with SPV at or below a given value (Zahran, Anderson-Cook and Myers, 2003). Flatter, lower curves are better.
#' }
#'
#' @return A \code{list} with \code{$efficiency} (a \code{data.frame} of metrics), \code{$vif}, \code{$leverage},
#' \code{$spv} (summary statistics), \code{$fds} (the FDS curve), \code{$plot} (FDS \code{ggplot}), \code{$aliasing}
#' (alias statements for inestimable terms; empty when all terms are estimable), \code{$terms}, \code{$n_runs} and
#' \code{$n_params}.
#' @export
#'
#' @references
#' Myers, R.H., Montgomery, D.C., Anderson-Cook, C.M. (2016), \emph{Response Surface Methodology}, 4th ed., Wiley.
#'
#' Zahran, A., Anderson-Cook, C.M., Myers, R.H. (2003), 'Fraction of design space to assess prediction capability of response surface designs', \emph{Journal of Quality Technology} \strong{35} (4), pp. 377-386.
#'
#' @examples
#' ccd <- doe_ccd(design = "CCC", factors = 3, cpts = 6, fnames = c("P", "T", "F"),
#'                flims = list(c(100, 300), c(35, 65), c(2, 4)), randomize = FALSE)
#' ev <- doe_evaluate(ccd, model = "quadratic", region = "sphere")
#' ev$efficiency
#' ev$plot
#'
#' @seealso \code{\link{doe_doptimal}}, \code{\link{doe_augment}}
#'
#' @import ggplot2
doe_evaluate <- function(design, model = "quadratic", region = c("cube", "sphere"), n_sample = 5000, seed = 1) {
  region <- match.arg(region)
  if(is.numeric(model)) model <- c("1" = "linear", "1.5" = "interaction", "2" = "quadratic")[[as.character(model)]]
  model <- match.arg(model, c("linear", "interaction", "quadratic"))
  if(.doe_has_seed(seed)) {
    old_seed <- .doe_save_seed()
    on.exit(.doe_restore_seed(old_seed), add = TRUE)
    set.seed(seed)
  }
  parts <- .doe_design_parts(design)
  df <- parts[["df"]]
  lets <- parts[["letters"]]
  cdf <- as.data.frame(lapply(df[, lets, drop = FALSE], function(v) suppressWarnings(as.numeric(v))))
  if(any(is.na(as.matrix(cdf)))) stop("All coded factor columns must be numeric!")
  terms <- .doe_model_terms(lets, model)
  X <- .doe_model_matrix(cdf, terms)
  n <- nrow(X)
  p <- ncol(X)

  #Estimability / aliasing
  qx <- qr(X, tol = 1e-7)
  aliasing <- character(0)
  est <- colnames(X)
  if(qx[["rank"]] < p) {
    est <- colnames(X)[sort(qx[["pivot"]][seq_len(qx[["rank"]])])]
    bad <- setdiff(colnames(X), est)
    Xe <- X[, est, drop = FALSE]
    for(b in bad) {
      cf <- qr.coef(qr(Xe), X[, b])
      cf[abs(cf) < 1e-8 | is.na(cf)] <- 0
      nzc <- cf[cf != 0]
      nmz <- sub("^\\(Intercept\\)$", "Intercept", names(nzc))
      cfs <- trimws(formatC(nzc, digits = 4, format = "g"))
      rhs <- if(length(nzc) == 0) "0 (not estimable)" else paste0(ifelse(cfs == "1", "", paste0(cfs, "*")), nmz, collapse = " + ")
      rhs <- gsub("\\+ -", "- ", rhs)
      aliasing <- c(aliasing, paste0(b, " = ", rhs))
    }
    warning("The design cannot estimate all ", model, " model terms. Aliased/singular terms: ", paste0(aliasing, collapse = "; "), call. = FALSE)
    X <- Xe
    p <- ncol(X)
  }
  if(n <= p) warning("The design has no residual degrees of freedom for this model (", n, " runs, ", p, " parameters).", call. = FALSE)
  Minv <- solve(crossprod(X))

  #VIF
  tcols <- setdiff(colnames(X), "(Intercept)")
  vif <- if(length(tcols) == 0) numeric(0) else if(length(tcols) == 1) stats::setNames(1, tcols) else {
    Xt <- X[, tcols, drop = FALSE]
    sds <- apply(Xt, 2, stats::sd)
    v <- stats::setNames(rep(NA_real_, length(tcols)), tcols)
    okc <- sds > 1e-12
    if(sum(okc) == 1) v[okc] <- 1 else if(sum(okc) > 1) v[okc] <- diag(solve(stats::cor(Xt[, okc, drop = FALSE])))
    v
  }
  vif_df <- data.frame(Term = names(vif), VIF = unname(vif), stringsAsFactors = FALSE)

  #Leverage
  lev <- rowSums((X %*% Minv) * X)
  lev_df <- data.frame(Run = seq_len(n), Standard_Order = df[["Standard_Order"]], Leverage = lev)

  #Region sample for SPV / FDS
  rng <- vapply(cdf, range, numeric(2))
  k <- length(lets)
  U <- if(region == "cube") {
    sapply(seq_len(k), function(j) stats::runif(n_sample, rng[1, j], rng[2, j]))
  } else {
    rad <- max(sqrt(rowSums(as.matrix(cdf)^2)))
    Z <- matrix(stats::rnorm(n_sample * k), n_sample, k)
    Z <- Z / sqrt(rowSums(Z^2))
    Z * rad * stats::runif(n_sample)^(1 / k)
  }
  U <- matrix(U, ncol = k)
  colnames(U) <- lets
  XU <- .doe_model_matrix(as.data.frame(U), terms)[, colnames(X), drop = FALSE]
  spv <- n * rowSums((XU %*% Minv) * XU)
  spv_design <- n * lev
  fds <- data.frame(Fraction = seq_len(n_sample) / n_sample, SPV = sort(spv))
  eff <- .doe_efficiency(X, rbind(XU, X))
  kappa_val <- tryCatch(kappa(sweep(X, 2, sqrt(colSums(X^2)), "/"), exact = TRUE), error = function(e) NA_real_)
  eff_df <- data.frame(Metric = c("Runs", "Parameters", "D-efficiency (%)", "A-efficiency (%)", "G-efficiency (%, approx.)",
                                  "log|X'X|", "Condition number", "Max VIF", "Max leverage", "Mean SPV", "Max SPV"),
                       Value = c(n, p, eff[["D_efficiency"]], eff[["A_efficiency"]], eff[["G_efficiency"]], eff[["log_det"]],
                                 kappa_val, if(length(vif) > 0) max(vif, na.rm = TRUE) else NA_real_, max(lev), mean(spv), max(c(spv, spv_design))),
                       stringsAsFactors = FALSE)
  med <- stats::median(spv)
  plt <- ggplot(fds, aes(x = .data[["Fraction"]], y = .data[["SPV"]])) +
    geom_hline(yintercept = p, linetype = "dotted", colour = "grey40") +
    geom_line(colour = "#1565c0", linewidth = 1) +
    scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2), expand = c(0.01, 0)) +
    labs(x = "Fraction of design space", y = "Scaled prediction variance (SPV)",
         title = "Fraction of Design Space (FDS) plot",
         subtitle = paste0(model, " model, ", n, " runs, ", p, " parameters; ", region, " region; median SPV = ", signif(med, 3)),
         caption = "Dotted line: SPV = p (the average SPV of a G-optimal design).") +
    theme_bw() + theme(plot.title = element_text(colour = "black"), axis.text = element_text(colour = "black"),
                       plot.caption = element_text(size = 8, colour = "grey30", hjust = 0))
  return(list(efficiency = eff_df, vif = vif_df, leverage = lev_df,
              spv = list(min = min(spv), median = med, mean = mean(spv), max = max(spv), design_points = spv_design),
              fds = fds, plot = plt, aliasing = aliasing, terms = setdiff(colnames(X), "(Intercept)"), n_runs = n, n_params = p,
              model = model, region = region))
}
