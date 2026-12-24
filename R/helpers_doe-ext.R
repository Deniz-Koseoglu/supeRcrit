#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Internal helpers shared by the extended DoE tools: doe_mixture(), doe_doptimal(),
#doe_augment(), doe_evaluate(), doe_htc_order(), doe_taguchi_sn() and the Box-Cox /
#Type II / blocking upgrades of doe_analyze()
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Internal: save / restore the global random-number state (so a 'seed' argument does not change the caller's stream)
.doe_save_seed <- function() {
  if(exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", envir = globalenv(), inherits = FALSE) else NULL
}
.doe_restore_seed <- function(old) {
  if(is.null(old)) {
    if(exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
  } else assign(".Random.seed", old, envir = globalenv())
}

#Internal: is a single non-missing seed given?
.doe_has_seed <- function(seed) length(seed) == 1 && !is.null(seed) && !is.na(seed)

#Internal: extract the design data.frame and metadata from a doe_* output (list with $doe) or a data.frame
.doe_design_parts <- function(design) {
  conf <- NULL
  if(is.data.frame(design)) {
    df <- design
    nm <- "Design"
    desc <- ""
  } else if(is.list(design) && is.list(design[["doe"]]) && is.data.frame(design[["doe"]][[1]])) {
    df <- design[["doe"]][[1]]
    nm <- names(design[["doe"]])[1]
    desc <- if(is.null(design[["description"]])) "" else as.character(design[["description"]])
    conf <- design[["doe"]][["CONFOUNDING PATTERN"]]
  } else stop("The 'design' must be a design data.frame or the output of one of the doe_* design generators!")
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  if(!"Standard_Order" %in% colnames(df)) df <- cbind.data.frame(Standard_Order = seq_len(nrow(df)), df)
  lets <- LETTERS[LETTERS %in% colnames(df)]
  if(length(lets) == 0) stop("No coded factors (columns named with capital letters A, B, C, ...) were found in the design!")
  real <- vapply(lets, function(L) {
    m <- grep(paste0("^", L, "_"), colnames(df), value = TRUE)
    if(length(m) > 0) m[1] else NA_character_
  }, character(1))
  #Linear coded -> real maps (real = a + b * coded) where the real column is numeric and exactly linear in the coded one
  maps <- lapply(lets, function(L) {
    rc <- real[[L]]
    cv <- suppressWarnings(as.numeric(df[[L]]))
    if(is.na(rc) || !is.numeric(df[[rc]]) || length(unique(stats::na.omit(cv))) < 2) {
      if(!is.na(rc) && !is.numeric(df[[rc]])) {
        #Categorical real column: lookup table coded -> label
        lk <- unique(data.frame(coded = cv, label = as.character(df[[rc]]), stringsAsFactors = FALSE))
        return(list(type = "lookup", table = lk))
      }
      return(NULL)
    }
    fit <- stats::lm.fit(cbind(1, cv), as.numeric(df[[rc]]))
    if(max(abs(fit[["residuals"]])) > 1e-6 * max(1, max(abs(df[[rc]])))) return(NULL)
    list(type = "linear", a = unname(fit[["coefficients"]][1]), b = unname(fit[["coefficients"]][2]))
  })
  names(maps) <- lets
  list(df = df, letters = lets, real = real, maps = maps, name = nm, description = desc, confounding = conf)
}

#Internal: real (uncoded) value(s) for coded value(s) of one factor using a map from .doe_design_parts()
.doe_map_real <- function(map, coded) {
  if(is.null(map)) return(rep(NA_real_, length(coded)))
  if(map[["type"]] == "linear") return(map[["a"]] + map[["b"]] * coded)
  tb <- map[["table"]]
  out <- tb[match(round(coded, 8), round(tb[["coded"]], 8)), "label"]
  if(any(is.na(out))) stop("Coded values outside the levels of a categorical factor cannot be converted to real values!")
  out
}

#Internal: model term labels (in the doe_analyze 'data' convention: "A", "AB", "AA") for coded factor letters
#model: "linear" (1), "interaction" (1.5) or "quadratic" (2); 'sq_ok' = letters allowed a squared term
.doe_model_terms <- function(lets, model = "linear", sq_ok = lets) {
  if(is.numeric(model)) model <- c("1" = "linear", "1.5" = "interaction", "2" = "quadratic")[[as.character(model)]]
  model <- match.arg(model, c("linear", "interaction", "quadratic"))
  terms <- lets
  if(model %in% c("interaction", "quadratic") && length(lets) > 1) {
    terms <- c(terms, utils::combn(lets, 2, paste0, collapse = ""))
  }
  if(model == "quadratic") terms <- c(terms, paste0(intersect(lets, sq_ok), intersect(lets, sq_ok)))
  terms
}

#Internal: model matrix (with intercept) for a data.frame/matrix of coded factor columns and a vector of terms
.doe_model_matrix <- function(cdf, terms, intercept = TRUE) {
  cdf <- as.data.frame(cdf)
  cols <- lapply(terms, function(tm) {
    fs <- strsplit(tm, "")[[1]]
    v <- rep(1, nrow(cdf))
    for(f in fs) v <- v * as.numeric(cdf[[f]])
    v
  })
  X <- if(length(cols) > 0) do.call(cbind, cols) else matrix(numeric(0), nrow = nrow(cdf), ncol = 0)
  colnames(X) <- terms
  if(intercept) X <- cbind("(Intercept)" = 1, X)
  X
}

#Internal: log-determinant of X'X (-Inf when singular)
.doe_logdet <- function(X) {
  M <- crossprod(X)
  ev <- tryCatch(determinant(M, logarithm = TRUE), error = function(e) NULL)
  if(is.null(ev) || ev[["sign"]] <= 0) return(-Inf)
  as.numeric(ev[["modulus"]])
}

#Internal: D-, A- and (approximate) G-efficiency of a design model matrix X, relative to a hypothetical orthogonal
#design on the coded [-1, 1] scale (D = 100 |X'X|^(1/p) / n; A = 100 p / (n trace((X'X)^-1));
#G = 100 p / (n max d(x)), the maximum prediction variance d(x) taken over the rows of 'Xgrid')
.doe_efficiency <- function(X, Xgrid = X) {
  n <- nrow(X)
  p <- ncol(X)
  ld <- .doe_logdet(X)
  if(!is.finite(ld)) return(list(D_efficiency = 0, A_efficiency = 0, G_efficiency = 0, log_det = -Inf))
  Minv <- solve(crossprod(X))
  dmax <- max(rowSums((Xgrid %*% Minv) * Xgrid))
  list(D_efficiency = 100 * exp(ld / p) / n,
       A_efficiency = 100 * p / (n * sum(diag(Minv))),
       G_efficiency = 100 * p / (n * dmax),
       log_det = ld)
}

#Internal: resolve column names given either exactly, as a coded letter, or as the real factor name of an "A_<name>" column
.doe_match_cols <- function(nms, df, argname = "columns") {
  vapply(nms, function(nm) {
    if(nm %in% colnames(df)) return(nm)
    m <- grep(paste0("^[A-Z]_", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", nm), "$"), colnames(df), value = TRUE)
    if(length(m) == 1) return(m)
    stop("Column '", nm, "' given in '", argname, "' was not found in the data!")
  }, character(1), USE.NAMES = FALSE)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Box-Cox transformation of the response (Box and Cox, 1964)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Internal: forward Box-Cox transform y(lambda) = (y^lambda - 1)/lambda, log(y) for lambda = 0 (monotone increasing for all lambda)
.doe_bc_fwd <- function(y, lambda) if(abs(lambda) < 1e-10) log(y) else (y^lambda - 1) / lambda

#Internal: inverse Box-Cox transform (NA where the transformed value is outside the invertible range)
.doe_bc_inv <- function(z, lambda) {
  if(is.null(lambda) || length(lambda) != 1 || is.na(lambda) || abs(lambda - 1) < 1e-12) return(z)
  if(abs(lambda) < 1e-10) return(exp(z))
  b <- lambda * z + 1
  out <- rep(NA_real_, length(z))
  ok <- !is.na(b) & b > 0
  out[ok] <- b[ok]^(1 / lambda)
  if(!is.null(dim(z))) dim(out) <- dim(z)
  out
}

#Internal: R expression (string) of the inverse transform applied to an equation string
.doe_bc_inv_expr <- function(eq, lambda) {
  if(abs(lambda) < 1e-10) paste0("exp(", eq, ")") else paste0("(", format(lambda, digits = 15), "*(", eq, ")+1)^(1/", format(lambda, digits = 15), ")")
}

#Internal: back-transform predictions of a doe_analyze() model (identity unless the model carries a Box-Cox lambda)
.doe_bt_model <- function(mod, values) .doe_bc_inv(values, mod[["boxcox_lambda"]])

#Internal: Box-Cox profile log-likelihood over a lambda grid for a model matrix X, returns the optimum, a 95% CI
#and the lambda actually used (a convenient value inside the CI; 1 = no transformation when 1 is inside the CI)
.doe_boxcox <- function(y, X, lambda = NULL, grid = seq(-3, 3, by = 0.01)) {
  if(any(!is.finite(y)) || any(y <= 0)) stop("The Box-Cox transformation requires a strictly positive response!")
  n <- length(y)
  gm <- exp(mean(log(y)))
  ll <- vapply(grid, function(lam) {
    z <- if(abs(lam) < 1e-10) gm * log(y) else (y^lam - 1) / (lam * gm^(lam - 1))
    rss <- sum(stats::lm.fit(X, z)[["residuals"]]^2)
    -n / 2 * log(rss / n)
  }, numeric(1))
  i_best <- which.max(ll)
  lam_hat <- grid[i_best]
  inside <- ll >= max(ll) - stats::qchisq(0.95, 1) / 2
  ci <- range(grid[inside])
  if(is.null(lambda)) {
    conv <- c(-2, -1, -0.5, 0, 0.5, 1, 2)
    if(ci[1] <= 1 && ci[2] >= 1) {
      lam_use <- 1
    } else {
      cand <- conv[conv >= ci[1] & conv <= ci[2]]
      lam_use <- if(length(cand) > 0) cand[which.min(abs(cand - lam_hat))] else round(lam_hat, 2)
    }
    mode <- "auto"
  } else {
    if(!is.numeric(lambda) || length(lambda) != 1 || !is.finite(lambda)) stop("Argument 'boxcox' must be FALSE, TRUE/\"auto\" or a single numeric lambda!")
    lam_use <- lambda
    mode <- "fixed"
  }
  list(lambda = lam_use, lambda_hat = lam_hat, ci = ci, mode = mode, transformed = abs(lam_use - 1) > 1e-12,
       profile = data.frame(lambda = grid, loglik = ll))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Blocking (fixed block effects removed from the response)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Internal: resolve the block factor of a design ("auto" = column "Block" when present with 2+ levels)
.doe_block_vec <- function(doe, block = "auto") {
  if(is.null(block) || isFALSE(block) || identical(block, "none") || (length(block) == 1 && is.na(block))) return(NULL)
  col <- if(identical(block, "auto") || isTRUE(block)) "Block" else as.character(block)
  if(!col %in% colnames(doe)) {
    if(identical(block, "auto") || isTRUE(block)) return(NULL)
    stop("The block column '", col, "' was not found in the data!")
  }
  b <- doe[[col]]
  if(any(is.na(b))) stop("The block column '", col, "' contains missing values!")
  b <- factor(b)
  if(nlevels(b) < 2) return(NULL)
  attr(b, "column") <- col
  b
}

#Internal: fit y ~ 1 + model terms + blocks (sum-to-zero contrasts) and remove the block effects from y.
#The RSM coefficients of a model fitted to the adjusted response equal those of the full blocked model exactly.
.doe_block_adjust <- function(input, effs_data, blk, y) {
  Xt <- cbind("(Intercept)" = 1, as.matrix(input[, effs_data, drop = FALSE]))
  Z <- stats::model.matrix(~ blk, contrasts.arg = list(blk = "contr.sum"))[, -1, drop = FALSE]
  full <- stats::lm.fit(cbind(Xt, Z), y)
  g <- full[["coefficients"]][(ncol(Xt) + 1):(ncol(Xt) + ncol(Z))]
  g[is.na(g)] <- 0
  beff <- as.vector(Z %*% g)
  red <- stats::lm.fit(Xt, y)
  ss <- sum(red[["residuals"]]^2) - sum(full[["residuals"]]^2)
  eff <- vapply(levels(blk), function(l) beff[which(blk == l)[1]], numeric(1))
  list(y_adj = y - beff, effects = data.frame(Block = levels(blk), Effect = unname(eff), stringsAsFactors = FALSE),
       SS = max(0, ss), df = nlevels(blk) - 1L)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Type I / Type II ANOVA tables of doe_analyze() models
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Internal: does term 'u' contain term 't' (multiset of factor letters, e.g. "AB" and "AA" both contain "A")?
.doe_term_contains <- function(u, t) {
  u <- unname(as.character(u))
  t <- unname(as.character(t))
  if(identical(u, t)) return(FALSE)
  tt <- table(strsplit(t, "")[[1]])
  uu <- table(strsplit(u, "")[[1]])
  all(names(tt) %in% names(uu)) && all(uu[names(tt)] >= tt)
}

#Internal: ANOVA table of a doe_analyze() lm model with Type I (sequential) or Type II (hierarchical, adjusted for all
#terms that do not contain the tested term) sums of squares. Same layout as stats::anova() (terms, then "Residuals").
.doe_anova <- function(model, ss_type = "I") {
  if(identical(ss_type, "I")) return(anova(model))
  X <- stats::model.matrix(model)
  y <- stats::model.response(stats::model.frame(model))
  asg <- attr(X, "assign")
  labs <- attr(stats::terms(model), "term.labels")
  #Map term labels to factor-letter codes ("I(A * B)" -> "AB", "I(A^2)" -> "AA")
  cn <- model[["codenames"]]
  codes <- vapply(labs, function(l) {
    k <- if(!is.null(cn)) match(gsub(" ", "", l), gsub(" ", "", cn[, "formula"])) else NA
    if(!is.na(k)) return(cn[k, "data"])
    l2 <- gsub("[ *:]", "", gsub("^I\\(|\\)$", "", l))
    if(grepl("\\^2$", l2)) paste0(rep(sub("\\^2$", "", l2), 2), collapse = "") else l2
  }, character(1), USE.NAMES = FALSE)
  rss_of <- function(keep_terms) {
    cols <- which(asg == 0 | asg %in% keep_terms)
    sum(stats::lm.fit(X[, cols, drop = FALSE], y)[["residuals"]]^2)
  }
  rss_full <- sum(stats::residuals(model)^2)
  rdf <- stats::df.residual(model)
  nt <- length(labs)
  ss <- dfs <- numeric(nt)
  for(i in seq_len(nt)) {
    cont <- which(vapply(codes, function(u) .doe_term_contains(u, codes[i]), logical(1)))
    base <- setdiff(seq_len(nt), cont)
    ss[i] <- rss_of(setdiff(base, i)) - rss_of(base)
    dfs[i] <- sum(asg == i)
  }
  ss <- pmax(ss, 0)
  ms <- ss / dfs
  mse <- if(rdf > 0) rss_full / rdf else NA_real_
  fv <- ms / mse
  pv <- stats::pf(fv, dfs, rdf, lower.tail = FALSE)
  tab <- data.frame(Df = c(dfs, rdf), "Sum Sq" = c(ss, rss_full), "Mean Sq" = c(ms, mse),
                    "F value" = c(fv, NA), "Pr(>F)" = c(pv, NA), check.names = FALSE)
  rownames(tab) <- c(labs, "Residuals")
  structure(tab, heading = c("Analysis of Variance Table (Type II sums of squares)\n",
                             paste0("Response: ", deparse(stats::formula(model)[[2]]))),
            class = c("anova", "data.frame"))
}
