#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Sequential experimentation: design augmentation (fold-over, axial/star points,
#centre points) and run ordering for hard-to-change factors (split-plot structure)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Internal: rebuild the uncoded columns of new coded rows from the coded -> real maps of the original design
.doe_fill_real <- function(new_df, parts) {
  for(L in parts[["letters"]]) {
    rc <- parts[["real"]][[L]]
    if(is.na(rc)) next
    mp <- parts[["maps"]][[L]]
    if(is.null(mp)) stop("The uncoded column '", rc, "' is not a linear function of coded factor ", L, "; the design cannot be augmented.")
    new_df[[rc]] <- .doe_map_real(mp, new_df[[L]])
  }
  new_df
}

#Internal: append new rows to a design data.frame (shared columns only; others NA) and continue Standard_Order
.doe_append_rows <- function(df, new_df) {
  for(cn in setdiff(colnames(df), colnames(new_df))) new_df[[cn]] <- if(is.character(df[[cn]])) NA_character_ else NA
  new_df <- new_df[, colnames(df), drop = FALSE]
  out <- rbind.data.frame(df, new_df)
  rownames(out) <- NULL
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Augment a design
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Augment an experimental design (fold-over, axial points, centre points)
#'
#' @description Adds runs to an existing design for sequential experimentation:
#' \itemize{
#' \item \code{"foldover"}: the mirror image of a two-level (fractional) factorial, either a full fold-over (all signs
#' reversed; de-aliases main effects from two-factor interactions) or a fold-over on one factor (de-aliases that factor
#' and all its two-factor interactions).
#' \item \code{"axial"}: \eqn{2k} axial (star) points at \eqn{\pm\alpha} plus centre points, turning a two-level
#' factorial into a central composite design (rotatable \eqn{\alpha = F^{1/4}}, face-centred \eqn{\alpha = 1},
#' spherical \eqn{\alpha = \sqrt{k}} or a numeric \eqn{\alpha}).
#' \item \code{"center"}: extra centre points.
#' }
#' Coded and uncoded columns are kept and a \code{Block} column records the augmentation stage (fixed block effect for
#' \code{\link{doe_analyze}}).
#'
#' @param design The output of a \code{doe_*} design generator or a design \code{data.frame} (coded factors \code{A, B, ...},
#' uncoded \code{A_<name>, ...}).
#' @param type One of \code{"foldover"}, \code{"axial"} or \code{"center"}.
#' @param factor For \code{type = "foldover"}: \code{NULL} (default, full fold-over) or a single factor (coded letter or
#' real name) to fold on.
#' @param alpha For \code{type = "axial"}: \code{"rotatable"} (default), \code{"face"}, \code{"spherical"} or a number.
#' @param cpts Number of centre points to add. For \code{"axial"} the default (\code{NULL}) tops the design up to 4
#' (2 factors) or 6 (3+ factors) centre points in total (at least 1 in the axial block); for \code{"center"} the
#' default is 3; for \code{"foldover"} the default is 0.
#' @param new_block A \code{logical}: put the added runs in a new block (default \code{TRUE}).
#' @param randomize A \code{logical}: randomise the order of the added runs within their block (default \code{TRUE}).
#' @param seed Optional integer seed (the global random-number state is restored afterwards).
#'
#' @details
#' For a fold-over of a fractional factorial with a known confounding pattern, the defining words that change sign
#' are removed: all odd-length words for a full fold-over, all words containing the folded factor for a single-factor
#' fold-over (Montgomery, 2017). The fold-over of a \eqn{2^{3-1}} design therefore reproduces the full \eqn{2^3}
#' factorial. The returned confounding pattern is recomputed from the remaining words.
#'
#' Axial points are only added to designs whose factorial runs are at coded \eqn{\pm 1}; the rotatable \eqn{\alpha}
#' uses the number \eqn{F} of factorial runs. Uncoded values of the new runs follow the linear coding of the original
#' design (axial points with \eqn{\alpha > 1} lie outside the original factor range, as in a circumscribed CCD).
#'
#' @return A \code{list} in the format of the other \code{doe_*} generators: \code{$doe} (the augmented design
#' \code{data.frame} with a \code{Block} column, the recomputed \code{CONFOUNDING PATTERN} where applicable, and
#' \code{$call}) and \code{$description}; plus \code{$added} (the number of added runs) and \code{$alpha} (axial only).
#' @export
#'
#' @references
#' Montgomery, D.C. (2017), \emph{Design and Analysis of Experiments}, 9th ed., Wiley, chapters 8 and 11.
#'
#' @examples
#' fr <- doe_frfd(factors = 3, p = 1, fnames = c("P", "T", "F"),
#'                flims = list(c(100, 300), c(35, 65), c(2, 4)), randomize = FALSE)
#' full <- doe_augment(fr, type = "foldover", randomize = FALSE)
#'
#' ff <- doe_ffd(levels = 2, factors = 3, fnames = c("P", "T", "F"),
#'               flims = list(c(100, 300), c(35, 65), c(2, 4)), randomize = FALSE)
#' ccd <- doe_augment(ff, type = "axial", alpha = "rotatable", cpts = 6, randomize = FALSE)
#'
#' @seealso \code{\link{doe_frfd}}, \code{\link{doe_ffd}}, \code{\link{doe_ccd}}, \code{\link{doe_evaluate}}
doe_augment <- function(design, type = c("foldover", "axial", "center"), factor = NULL, alpha = "rotatable", cpts = NULL,
                        new_block = TRUE, randomize = TRUE, seed = NA) {
  cl <- match.call()
  type <- match.arg(type)
  if(.doe_has_seed(seed)) {
    old_seed <- .doe_save_seed()
    on.exit(.doe_restore_seed(old_seed), add = TRUE)
    set.seed(seed)
  }
  parts <- .doe_design_parts(design)
  df <- parts[["df"]]
  lets <- parts[["letters"]]
  k <- length(lets)
  if("Point_Type" %in% colnames(df) && any(grepl("blend|Vertex|centroid", df[["Point_Type"]], ignore.case = TRUE)))
    stop("Mixture designs cannot be augmented with doe_augment()!")
  cm <- as.matrix(as.data.frame(lapply(df[, lets, drop = FALSE], function(v) suppressWarnings(as.numeric(v)))))
  if(any(is.na(cm))) stop("All coded factor columns must be numeric!")
  is_center <- rowSums(abs(cm)) < 1e-9
  is_fact <- apply(abs(abs(cm) - 1) < 1e-9, 1, all)
  if(!"Block" %in% colnames(df)) df[["Block"]] <- 1L
  old_blocks <- suppressWarnings(as.integer(df[["Block"]]))
  next_block <- if(all(is.na(old_blocks))) 2L else max(old_blocks, na.rm = TRUE) + 1L
  if(!isTRUE(new_block)) next_block <- if(all(is.na(old_blocks))) 1L else max(old_blocks, na.rm = TRUE)
  start_so <- max(suppressWarnings(as.numeric(df[["Standard_Order"]])), 0, na.rm = TRUE)
  conf_new <- NULL
  alpha_val <- NA_real_
  n_cp_old <- sum(is_center)

  if(type == "foldover") {
    if(!any(is_fact)) stop("A fold-over requires two-level factorial runs at coded -1/+1!")
    if(!all(is_fact | is_center)) stop("A fold-over is only defined for two-level (fractional) factorial designs (with optional centre points)!")
    fl <- NULL
    if(!is.null(factor)) {
      fl <- if(factor %in% lets) factor else {
        hit <- lets[!is.na(parts[["real"]]) & (parts[["real"]] == factor | sub("^[A-Z]_", "", parts[["real"]]) == factor)]
        if(length(hit) != 1) stop("Factor '", factor, "' was not found in the design!")
        hit
      }
    }
    newc <- cm[is_fact, , drop = FALSE]
    if(is.null(fl)) newc <- -newc else newc[, fl] <- -newc[, fl]
    if(is.null(cpts)) cpts <- 0
    #Confounding pattern of the combined design
    if(is.data.frame(parts[["confounding"]])) {
      words <- sub("^I=", "", grep("^I=", colnames(parts[["confounding"]]), value = TRUE))
      keep <- if(is.null(fl)) words[nchar(words) %% 2 == 0] else words[!grepl(fl, words, fixed = TRUE)]
      keep <- unique(keep[nchar(keep) > 0])
      if(length(keep) > 0) {
        conf_new <- tryCatch({
          utils::capture.output(cc <- confound(as.data.frame(cm), keep))
          cc
        }, error = function(e) NULL)
      }
    }
    what <- if(is.null(fl)) "FULL FOLD-OVER" else paste0("FOLD-OVER ON FACTOR ", fl)
  } else if(type == "axial") {
    if(sum(is_fact) < 2) stop("Axial augmentation requires a two-level factorial portion at coded -1/+1!")
    if(!all(is_fact | is_center)) stop("Axial points can only be added to a two-level (fractional) factorial design (with optional centre points)!")
    nF <- sum(is_fact)
    alpha_val <- if(is.numeric(alpha)) as.numeric(alpha) else switch(match.arg(alpha, c("rotatable", "face", "spherical")),
                                                                    rotatable = nF^0.25, face = 1, spherical = sqrt(k))
    if(length(alpha_val) != 1 || !is.finite(alpha_val) || alpha_val <= 0) stop("Argument 'alpha' must be positive!")
    newc <- matrix(0, 2 * k, k, dimnames = list(NULL, lets))
    for(i in seq_len(k)) newc[2 * i - 1, i] <- -alpha_val
    for(i in seq_len(k)) newc[2 * i, i] <- alpha_val
    if(is.null(cpts)) cpts <- max(1L, (if(k == 2) 4L else 6L) - n_cp_old)
    what <- paste0(2 * k, " AXIAL (STAR) POINTS (ALPHA = ", formatC(alpha_val, format = "f", digits = 3), ")")
  } else {
    if(is.null(cpts)) cpts <- 3
    if(cpts < 1) stop("Argument 'cpts' must be at least 1 for type = 'center'!")
    newc <- matrix(numeric(0), 0, k, dimnames = list(NULL, lets))
    what <- NULL
  }
  cpts <- as.integer(cpts)
  if(cpts > 0) newc <- rbind(newc, matrix(0, cpts, k, dimnames = list(NULL, lets)))
  new_df <- as.data.frame(newc)
  colnames(new_df) <- lets
  new_df[["Standard_Order"]] <- start_so + seq_len(nrow(new_df))
  new_df <- .doe_fill_real(new_df, parts)
  new_df[["Block"]] <- next_block
  if(isTRUE(randomize) && nrow(new_df) > 1) new_df <- new_df[sample(seq_len(nrow(new_df))), , drop = FALSE]
  out <- .doe_append_rows(df, new_df)
  out[["Block"]] <- as.integer(out[["Block"]])
  #Keep Block as the last column
  out <- out[, c(setdiff(colnames(out), "Block"), "Block"), drop = FALSE]

  #Names and description
  base_nm <- parts[["name"]]
  nm <- switch(type, foldover = paste0(base_nm, "_foldover"), axial = paste0("CCD_from_", base_nm), center = paste0(base_nm, "_plus_", cpts, "cp"))
  base_desc <- if(nzchar(parts[["description"]])) parts[["description"]] else paste0("A DESIGN WITH ", nrow(df), " RUNS")
  added <- nrow(new_df)
  nblk <- length(unique(out[["Block"]]))
  desc <- switch(type,
    foldover = paste0(base_desc, "; AUGMENTED BY A ", what, if(cpts > 0) paste0(" AND ", cpts, " CENTER POINTS") else "", " (", added, " RUNS ADDED IN BLOCK ", next_block, "); TOTAL OF ", nrow(out), " RUNS IN ", nblk, " BLOCKS"),
    axial = paste0(base_desc, "; AUGMENTED WITH ", what, " AND ", cpts, " CENTER POINTS INTO A CENTRAL COMPOSITE DESIGN (BLOCK ", next_block, "); TOTAL OF ", nrow(out), " RUNS IN ", nblk, " BLOCKS"),
    center = paste0(base_desc, "; AUGMENTED WITH ", cpts, " CENTER POINTS (BLOCK ", next_block, "); TOTAL OF ", nrow(out), " RUNS IN ", nblk, " BLOCKS"))
  doe <- list(out)
  names(doe) <- nm
  if(type == "foldover") {
    if(is.data.frame(conf_new)) doe[["CONFOUNDING PATTERN"]] <- conf_new
  } else if(is.data.frame(parts[["confounding"]])) doe[["CONFOUNDING PATTERN"]] <- parts[["confounding"]]
  doe[["call"]] <- cl
  res <- list(doe = doe, description = desc, added = added)
  if(type == "axial") res[["alpha"]] <- alpha_val
  return(res)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Hard-to-change factor run ordering
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Order a design into whole plots for hard-to-change factors
#'
#' @description Reorders the runs of a design so that runs sharing the level(s) of one or more hard-to-change (HTC)
#' factors (e.g. extraction temperature or vessel packing) are performed consecutively as whole plots. The order of
#' the whole plots and the order of the runs within each whole plot are randomised.
#'
#' @param design The output of a \code{doe_*} design generator or a design \code{data.frame}.
#' @param htc The hard-to-change factor(s): coded letters (e.g. \code{"A"}), uncoded column names or real factor names.
#' @param max_wp_size Optional maximum number of runs per whole plot: larger groups are split (at random) into
#' several whole plots, i.e. the HTC factor is reset more often. Default \code{NULL} (one whole plot per level).
#' @param seed Optional integer seed (the global random-number state is restored afterwards).
#'
#' @details
#' Restricting the randomisation of HTC factors makes the experiment a \strong{split-plot} design: the HTC factor
#' effects are estimated with whole-plot error, which is usually larger and has fewer degrees of freedom than the
#' run-to-run (subplot) error. Analysing such data as if it were completely randomised (e.g. with
#' \code{\link{doe_analyze}}) understates the standard errors of the HTC effects and may declare them significant
#' too often. \strong{Limitation:} no REML / mixed-model split-plot analysis is provided in this package; treat HTC
#' effect p-values with caution, or analyse the data with a mixed model (whole plot as a random effect) elsewhere.
#'
#' @return A \code{list} in the format of the other \code{doe_*} generators (\code{$doe} with the reordered
#' \code{data.frame} gaining \code{Whole_Plot} and \code{Run_Order} columns, then \code{$call}), a \code{$description},
#' the number of \code{$whole_plots}, the \code{$htc} columns and a \code{$note} on the analysis.
#' @export
#'
#' @references
#' Jones, B., Nachtsheim, C.J. (2009), 'Split-plot designs: what, why, and how', \emph{Journal of Quality Technology} \strong{41} (4), pp. 340-361.
#'
#' @examples
#' bbd <- doe_bbd(factors = 3, fnames = c("P", "T", "F"),
#'                flims = list(c(100, 300), c(35, 65), c(2, 4)))
#' ord <- doe_htc_order(bbd, htc = "T", seed = 42)
#' ord$doe[[1]][, c("Run_Order", "Whole_Plot", "B_T")]
#'
#' @seealso \code{\link{doe_analyze}}
doe_htc_order <- function(design, htc = "A", max_wp_size = NULL, seed = NA) {
  cl <- match.call()
  if(.doe_has_seed(seed)) {
    old_seed <- .doe_save_seed()
    on.exit(.doe_restore_seed(old_seed), add = TRUE)
    set.seed(seed)
  }
  parts <- .doe_design_parts(design)
  df <- parts[["df"]]
  if(length(htc) < 1) stop("At least one hard-to-change factor must be given in 'htc'!")
  hcols <- vapply(htc, function(h) {
    if(h %in% parts[["letters"]]) return(h)
    if(h %in% colnames(df)) return(h)
    hit <- parts[["letters"]][!is.na(parts[["real"]]) & sub("^[A-Z]_", "", parts[["real"]]) == h]
    if(length(hit) == 1) return(hit)
    stop("Hard-to-change factor '", h, "' was not found in the design!")
  }, character(1), USE.NAMES = FALSE)
  key <- apply(df[, hcols, drop = FALSE], 1, function(r) paste0(format(r, digits = 10), collapse = "|"))
  groups <- split(seq_len(nrow(df)), factor(key, levels = unique(key)))
  wps <- list()
  for(g in groups) {
    g <- if(length(g) > 1) sample(g) else g
    if(!is.null(max_wp_size) && is.finite(max_wp_size) && max_wp_size >= 1 && length(g) > max_wp_size) {
      nsplit <- ceiling(length(g) / max_wp_size)
      wps <- c(wps, split(g, rep(seq_len(nsplit), length.out = length(g))))
    } else wps <- c(wps, list(g))
  }
  wps <- wps[sample(seq_along(wps))]
  ord <- unlist(wps)
  out <- df[ord, , drop = FALSE]
  out[["Whole_Plot"]] <- rep(seq_along(wps), lengths(wps))
  out[["Run_Order"]] <- seq_len(nrow(out))
  rownames(out) <- NULL
  hlab <- vapply(hcols, function(h) if(h %in% names(parts[["real"]]) && !is.na(parts[["real"]][[h]])) sub("^[A-Z]_", "", parts[["real"]][[h]]) else h, character(1))
  note <- paste0("Runs are grouped into ", length(wps), " whole plots of the hard-to-change factor(s) ", paste0(hlab, collapse = ", "),
                 ". The randomisation is restricted, so the experiment is a split-plot design: effects of the hard-to-change ",
                 "factor(s) should be tested against whole-plot error. No REML split-plot analysis is provided; a standard ",
                 "(completely randomised) analysis understates their standard errors.")
  doe <- list(out)
  names(doe) <- paste0(parts[["name"]], "_HTC")
  if(is.data.frame(parts[["confounding"]])) doe[["CONFOUNDING PATTERN"]] <- parts[["confounding"]]
  doe[["call"]] <- cl
  base_desc <- if(nzchar(parts[["description"]])) parts[["description"]] else paste0("A DESIGN WITH ", nrow(df), " RUNS")
  desc <- paste0(base_desc, "; RUNS ORDERED INTO ", length(wps), " WHOLE PLOTS FOR HARD-TO-CHANGE FACTOR(S) ", toupper(paste0(hlab, collapse = ", ")))
  return(list(doe = doe, description = desc, whole_plots = length(wps), htc = hcols, note = note))
}
