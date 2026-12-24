#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Turn factors of a generated design into categorical (qualitative) factors
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Mark factors of a design as categorical
#'
#' @description Converts one or more factors of a generated design (e.g. \code{\link{doe_ffd}}) into categorical
#' (qualitative) factors such as co-solvent type or raw-material origin: the uncoded column receives the level names and
#' the design records the factor as categorical. Designs marked this way are analysed by \code{\link{doe_analyze}} with
#' sum-to-zero (effect) contrasts (its default \code{cat_facs = "auto"} detects the text levels).
#'
#' @param design The output of a \code{doe_*} design generator or a design \code{data.frame} with coded factor columns
#' \code{A, B, C, ...}.
#' @param levels A \strong{named} \code{list} with one \code{character} vector of level names per categorical factor.
#' Names may be coded letters (\code{"C"}), uncoded column names (\code{"C_Solvent"}) or factor names (\code{"Solvent"}).
#'
#' @details The distinct coded values of a factor (in increasing order) are mapped to the given level names in order,
#' so their number must match: e.g. 2 names for a two-level factorial, 3 names for a three-level factorial. In a
#' two-level design with centre points (coded 0), the centre runs are split alternately between the two levels (a
#' categorical factor has no centre), so the centre points of the numeric factors are replicated at both levels.
#' D-optimal designs (\code{\link{doe_doptimal}}) accept two-level categorical factors directly (give a \code{character}
#' vector of two level names in \code{factors}).
#'
#' @return The design in the same form as \code{design}, with the level names in the uncoded columns (created as
#' \code{<letter>_<factor>} when absent) and, for generator outputs, a \code{$categorical} list (levels per factor)
#' and an amended \code{$description}.
#' @export
#'
#' @examples
#' ffd <- doe_ffd(levels = 2, factors = 3, fnames = c("P", "T", "Solvent"),
#'                flims = list(c(100, 300), c(35, 65), c(0, 1)), randomize = FALSE)
#' ffd <- doe_set_categorical(ffd, list(Solvent = c("Ethanol", "Water")))
#' ffd$doe[[1]]
#'
#' @seealso \code{\link{doe_analyze}}, \code{\link{doe_ffd}}, \code{\link{doe_doptimal}}
doe_set_categorical <- function(design, levels) {
  is_df <- is.data.frame(design)
  df <- if(is_df) design else if(is.list(design) && is.list(design[["doe"]]) && is.data.frame(design[["doe"]][[1]])) design[["doe"]][[1]] else
    stop("The 'design' must be a design data.frame or the output of one of the doe_* design generators!")
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  if(!is.list(levels) || is.null(names(levels)) || any(!nzchar(names(levels)))) stop("Argument 'levels' must be a named list of level-name vectors!")
  lets <- LETTERS[LETTERS %in% colnames(df)]
  realcol <- function(L) { m <- grep(paste0("^", L, "_"), colnames(df), value = TRUE); if(length(m) > 0) m[1] else NA_character_ }
  cat_out <- list()
  segs <- character(0)
  for(nm in names(levels)) {
    L <- if(nm %in% lets) nm else {
      hit <- lets[vapply(lets, function(l) { rc <- realcol(l); !is.na(rc) && (rc == nm || sub("^[A-Z]_", "", rc) == nm) }, logical(1))]
      if(length(hit) != 1) stop("Factor '", nm, "' was not found in the design!")
      hit
    }
    lv <- trimws(as.character(unlist(levels[[nm]])))
    lv <- lv[nzchar(lv)]
    if(length(lv) < 2 || anyDuplicated(lv)) stop("Categorical factor '", nm, "' needs at least 2 different level names!")
    cv <- suppressWarnings(as.numeric(df[[L]]))
    if(anyNA(cv)) stop("The coded column '", L, "' must be numeric!")
    u <- sort(unique(round(cv, 8)))
    if(length(lv) == 2 && length(u) == 3 && isTRUE(all.equal(u, c(-1, 0, 1)))) {
      #Two-level design with centre points: split the centre runs between the two levels
      z <- which(abs(cv) < 1e-8)
      ord <- if("Standard_Order" %in% colnames(df)) z[order(df[["Standard_Order"]][z])] else z
      cv[ord] <- rep(c(-1, 1), length.out = length(ord))
      df[[L]] <- cv
      u <- c(-1, 1)
    }
    if(length(u) != length(lv)) stop("Factor '", nm, "' has ", length(u), " distinct coded levels in the design, but ", length(lv),
                                     " level names were given!")
    rc <- realcol(L)
    if(is.na(rc)) rc <- paste0(L, "_", sub("^[A-Z]_", "", nm))
    df[[rc]] <- lv[match(round(cv, 8), u)]
    cat_out[[L]] <- list(column = rc, levels = lv)
    segs <- c(segs, paste0("CATEGORICAL FACTOR ", L, " (", sub("^[A-Z]_", "", rc), ") WITH LEVELS: ", paste0(lv, collapse = ", ")))
  }
  if(is_df) {
    attr(df, "categorical") <- cat_out
    return(df)
  }
  nm1 <- names(design[["doe"]])[1]
  design[["doe"]][[1]] <- df
  names(design[["doe"]])[1] <- nm1
  design[["categorical"]] <- c(design[["categorical"]], cat_out)
  if(!is.null(design[["description"]])) design[["description"]] <- paste(c(design[["description"]], segs), collapse = "; ")
  design
}
