#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Response-surface tools for doe_analyze() results: contour/surface grids,
#multi-response overlay ("sweet spot") plots and overall-desirability surfaces
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Internal: check that an object is a doe_analyze() result
.doe_is_result <- function(input) {
  is.list(input) && all(c("models", "results") %in% names(input)) &&
    is.list(input[["models"]]) && all(c("initial", "final") %in% names(input[["models"]]))
}

#Internal: factor information (coded/uncoded names, ranges, model scale) for one model of a doe_analyze() result
.doe_facinfo <- function(input, model = "final") {
  if(!.doe_is_result(input)) stop("The 'input' must originate from function 'doe_analyze'!")
  if(length(model) != 1 || !model %in% c("initial", "final")) stop("Argument 'model' must be one of 'initial' or 'final'!")
  mod <- input[["models"]][[model]]
  orig <- input[["results"]][["initial"]][["Orig_Data"]]
  if(is.null(orig)) orig <- mod[["orig_df"]]
  if(!is.data.frame(orig)) stop("The original design data (Orig_Data) could not be found in 'input'!")
  c_all <- LETTERS[LETTERS %in% colnames(orig)]
  #Categorical factors are not surface axes: they are held at a chosen level (default: their first level)
  cat_info <- mod[["cat_info"]]
  if(is.null(cat_info)) cat_info <- input[["models"]][["initial"]][["cat_info"]]
  if(!is.null(cat_info)) {
    c_all <- setdiff(c_all, names(cat_info))
    if(length(c_all) < 2) stop("At least 2 numeric (non-categorical) factors are required for a response surface!")
  }
  if(length(c_all) < 2) stop("At least 2 coded factors (capital letters) are required in the design data!")

  #Coded -> uncoded factor-name map (from both models; realnames are aligned to the main effects of each model)
  rmap <- setNames(rep(NA_character_, length(c_all)), c_all)
  for(m in c("initial", "final")) {
    md <- input[["models"]][[m]]
    if(is.null(md[["realnames"]]) || is.null(md[["codenames"]])) next
    cm <- md[["codenames"]][nchar(md[["codenames"]][, "data"]) == 1, "data"]
    if(length(cm) == length(md[["realnames"]])) rmap[cm] <- md[["realnames"]]
  }
  real <- unname(rmap[c_all])
  real[is.na(real) | !real %in% colnames(orig)] <- NA_character_

  rng <- function(v) { v <- suppressWarnings(as.numeric(v)); c(min(v, na.rm = TRUE), max(v, na.rm = TRUE)) }
  info <- data.frame(code = c_all, real = real, c_min = NA_real_, c_max = NA_real_, r_min = NA_real_, r_max = NA_real_,
                     in_model = c_all %in% colnames(mod[["model"]]), stringsAsFactors = FALSE)
  for(i in seq_along(c_all)) {
    cr <- rng(orig[, c_all[i]])
    info[i, c("c_min", "c_max")] <- cr
    info[i, c("r_min", "r_max")] <- if(!is.na(real[i])) rng(orig[, real[i]]) else cr
  }
  if(any(info[, "c_max"] <= info[, "c_min"])) stop("Every coded factor must vary in the design data!")

  #Model scale: models built with which_facs = "uncoded" store REAL values under the coded names
  scale <- "coded"
  mf <- c_all[info[, "in_model"]]
  if(length(mf) > 0) {
    mr <- t(sapply(mf, function(f) rng(mod[["model"]][, f])))
    cr <- as.matrix(info[info[, "in_model"], c("c_min", "c_max")])
    if(!isTRUE(all.equal(unname(mr), unname(cr), check.attributes = FALSE))) scale <- "uncoded"
  }
  if(scale == "uncoded" && any(is.na(info[info[, "in_model"], "real"]))) stop("The model was built on uncoded factors, but their names could not be resolved!")
  out <- list(info = info, scale = scale, model = mod, orig = orig)
  if(!is.null(cat_info)) {
    out[["cat"]] <- cat_info
    out[["cat_sel"]] <- lapply(cat_info, function(ci) 1L)
    out[["cat_vals"]] <- .doe_cat_cvals(cat_info, out[["cat_sel"]])
  }
  return(out)
}

#Internal: take the categorical-factor levels out of 'hold' (by letter or uncoded name; level name or coded value)
#and store them in the factor information. Returns list(fi, hold = remaining numeric holds).
.doe_cat_hold <- function(fi, hold) {
  if(is.null(fi[["cat"]])) return(list(fi = fi, hold = hold))
  sp <- .doe_cat_split(hold, fi[["cat"]])
  fi[["cat_sel"]] <- sp[["sel"]]
  fi[["cat_vals"]] <- .doe_cat_cvals(fi[["cat"]], sp[["sel"]])
  rest <- sp[["rest"]]
  list(fi = fi, hold = if(length(rest) == 0) NULL else unlist(rest))
}

#Internal: convert coded <-> real values for one factor (row of info)
.doe_c2r <- function(v, row) row[["r_min"]] + (v - row[["c_min"]]) * (row[["r_max"]] - row[["r_min"]]) / (row[["c_max"]] - row[["c_min"]])
.doe_r2c <- function(v, row) row[["c_min"]] + (v - row[["r_min"]]) * (row[["c_max"]] - row[["c_min"]]) / (row[["r_max"]] - row[["r_min"]])

#Internal: resolve a factor given as a coded letter, real name or index into its coded letter
.doe_resolve_fac <- function(f, info, argname = "factor") {
  if(length(f) != 1 || is.na(f)) stop("Argument '", argname, "' must be a single factor name or index!")
  if(is.numeric(f)) {
    if(f < 1 || f > nrow(info)) stop("Factor index '", f, "' is out of range!")
    return(info[f, "code"])
  }
  if(f %in% info[, "code"]) return(f)
  if(f %in% info[, "real"]) return(info[which(info[, "real"] == f)[1], "code"])
  stop("Factor '", f, "' was not found among the coded (", paste0(info[, "code"], collapse = ", "),
       ") or uncoded (", paste0(stats::na.omit(info[, "real"]), collapse = ", "), ") factor names!")
}

#Internal: resolve held factor values into a named CODED vector over all factors (defaults: design centre)
.doe_resolve_hold <- function(hold, info) {
  out <- setNames((info[, "c_min"] + info[, "c_max"]) / 2, info[, "code"])
  if(is.null(hold) || length(hold) == 0) return(out)
  if(is.list(hold)) hold <- unlist(hold)
  if(!is.numeric(hold) || is.null(names(hold)) || any(!nzchar(names(hold)))) stop("Argument 'hold' must be a NAMED numeric vector or list!")
  for(nm in names(hold)) {
    val <- unname(hold[[nm]])
    if(is.na(val)) next
    if(nm %in% info[, "code"]) {
      out[nm] <- val
    } else if(nm %in% info[, "real"]) {
      row <- info[which(info[, "real"] == nm)[1], ]
      out[row[["code"]]] <- .doe_r2c(val, row)
    } else stop("Held factor '", nm, "' was not found among the design factors!")
  }
  return(out)
}

#Internal: model newdata (model scale) from a data.frame of CODED factor values
.doe_newdata <- function(cdf, fi) {
  info <- fi[["info"]]
  mf <- info[info[, "in_model"], "code"]
  nd <- cdf[, mf, drop = FALSE]
  if(fi[["scale"]] == "uncoded") for(f in mf) nd[, f] <- .doe_c2r(cdf[, f], info[info[, "code"] == f, ])
  if(!is.null(fi[["cat_vals"]])) for(cc in names(fi[["cat_vals"]])) nd[, cc] <- fi[["cat_vals"]][[cc]]
  return(nd)
}

#Internal: grid of coded + uncoded factor values over two factors with the rest held
.doe_grid <- function(fi, xc, yc, hold_c, resolution = 50) {
  info <- fi[["info"]]
  resolution <- as.integer(resolution)
  if(length(resolution) != 1 || is.na(resolution) || resolution < 5) stop("Argument 'resolution' must be a single integer >= 5!")
  rx <- info[info[, "code"] == xc, ]
  ry <- info[info[, "code"] == yc, ]
  xv <- seq(rx[["c_min"]], rx[["c_max"]], length.out = resolution)
  yv <- seq(ry[["c_min"]], ry[["c_max"]], length.out = resolution)
  g <- expand.grid(x = xv, y = yv, KEEP.OUT.ATTRS = FALSE)
  cdf <- as.data.frame(matrix(rep(hold_c, each = nrow(g)), nrow = nrow(g), dimnames = list(NULL, names(hold_c))))
  cdf[, xc] <- g[, "x"]
  cdf[, yc] <- g[, "y"]
  for(i in seq(nrow(info))) {
    rn <- info[i, "real"]
    if(!is.na(rn) && rn != info[i, "code"]) cdf[, rn] <- .doe_c2r(cdf[, info[i, "code"]], info[i, ])
  }
  return(cdf)
}

#Internal: plotted axis column/label for a factor (real units when available)
.doe_axis <- function(fi, code) {
  row <- fi[["info"]][fi[["info"]][, "code"] == code, ]
  if(!is.na(row[["real"]])) list(col = row[["real"]], lab = row[["real"]]) else list(col = code, lab = paste0(code, " (coded)"))
}

#Internal: design points projected onto the x/y plane (flagged when they lie on the held slice)
.doe_design_pts <- function(fi, xc, yc, hold_c, tol = 1e-6) {
  info <- fi[["info"]]
  orig <- fi[["orig"]]
  ax <- .doe_axis(fi, xc)
  ay <- .doe_axis(fi, yc)
  others <- setdiff(info[, "code"], c(xc, yc))
  on <- rep(TRUE, nrow(orig))
  for(f in others) on <- on & abs(suppressWarnings(as.numeric(orig[, f])) - hold_c[[f]]) <= tol * max(1, abs(hold_c[[f]]))
  data.frame(x = suppressWarnings(as.numeric(orig[, ax[["col"]]])), y = suppressWarnings(as.numeric(orig[, ay[["col"]]])),
             on_slice = on & !is.na(on))
}

#Internal: label positions for contour lines (one label at the middle of each contour path)
.doe_contour_labels <- function(xv, yv, zm, breaks, digits = 3) {
  cl <- tryCatch(grDevices::contourLines(xv, yv, zm, levels = breaks), error = function(e) list())
  if(length(cl) == 0) return(data.frame(x = numeric(0), y = numeric(0), label = character(0)))
  do.call(rbind, lapply(cl, function(l) {
    k <- max(1, ceiling(length(l[["x"]]) / 2))
    data.frame(x = l[["x"]][k], y = l[["y"]][k], label = format(signif(l[["level"]], digits)), stringsAsFactors = FALSE)
  }))
}

#Internal: filled + labelled contour ggplot from a grid with real-unit axis columns
.doe_contour_plot <- function(grid, xcol, ycol, zcol, xlab, ylab, zlab, bins = 10, breaks = NULL, title = NULL, subtitle = NULL) {
  xv <- sort(unique(grid[, xcol]))
  yv <- sort(unique(grid[, ycol]))
  zm <- matrix(grid[, zcol], nrow = length(xv))
  zr <- range(grid[, zcol], na.rm = TRUE)
  if(is.null(breaks)) breaks <- pretty(zr, n = bins)
  if(diff(zr) == 0) breaks <- c(zr[1] - 0.5, zr[1], zr[1] + 0.5)
  labs_df <- .doe_contour_labels(xv, yv, zm, breaks)
  pdf <- data.frame(x = grid[, xcol], y = grid[, ycol], z = grid[, zcol])
  p <- ggplot(pdf, aes(x = .data[["x"]], y = .data[["y"]])) +
    geom_contour_filled(aes(z = .data[["z"]]), breaks = breaks, alpha = 0.9) +
    geom_contour(aes(z = .data[["z"]]), breaks = breaks, colour = "grey15", linewidth = 0.35) +
    scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0)) +
    labs(x = xlab, y = ylab, fill = zlab, title = title, subtitle = subtitle) +
    coord_cartesian(clip = "off") +
    theme_bw() + theme(panel.grid = element_blank(), plot.title = element_text(colour = "black"),
                       plot.caption = element_text(size = 8, colour = "grey30", hjust = 0),
                       plot.margin = margin(8, 12, 6, 6),
                       axis.text = element_text(size = 10, colour = "black"), axis.title = element_text(size = 11, colour = "black"))
  if(nrow(labs_df) > 0) {
    #Borderless labels: 'label.size' was superseded by 'linewidth' in ggplot2 4.0
    largs <- list(data = labs_df, mapping = aes(x = .data[["x"]], y = .data[["y"]], label = .data[["label"]]),
                  inherit.aes = FALSE, size = 2.8, fill = "white", alpha = 0.75, label.padding = unit(0.1, "lines"))
    if(utils::packageVersion("ggplot2") >= "4.0.0") largs[["linewidth"]] <- 0 else largs[["label.size"]] <- 0
    p <- p + do.call(geom_label, largs)
  }
  return(p)
}

#Internal: add design points (+ optional marker) to a contour plot
.doe_add_points <- function(p, pts) {
  if(is.null(pts) || nrow(pts) == 0) return(p)
  pts[, "fillcol"] <- ifelse(pts[, "on_slice"], "black", "white")
  p + geom_point(data = pts, aes(x = .data[["x"]], y = .data[["y"]]), inherit.aes = FALSE,
                 shape = 21, size = 2.6, colour = "black", fill = pts[, "fillcol"], stroke = 0.8)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Response-surface contour grid and plot from a doe_analyze model
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Response-surface contour of a DoE model over two factors
#'
#' @description Evaluates a model built by \code{\link{doe_analyze}} over a regular grid spanning the design range of two
#' chosen factors while the remaining factors are held at fixed levels (the design centre by default). Returns the grid
#' (coded and uncoded factor values, fitted response and optional confidence/prediction limits) together with a filled,
#' labelled contour plot drawn in real (uncoded) units with the design points and the stationary point overlaid.
#'
#' @param input The output of \code{\link{doe_analyze}}.
#' @param x,y The two factors spanning the surface: a coded factor letter (e.g. \code{"A"}), an uncoded factor name
#' (e.g. \code{"P_bar"}), or a factor index. When \code{NULL} (default), the first two factors of the chosen model are used.
#' @param hold An optional \strong{named} \code{numeric} vector (or list) of levels at which the other factors are held.
#' Names given as coded letters are read as \strong{coded} levels; names given as uncoded factor names are read in
#' \strong{real units}. Factors not listed are held at the design centre (coded 0 for a symmetric design).
#' \strong{Categorical factors} (see \code{cat_facs} in \code{\link{doe_analyze}}) are held at a fixed level given by
#' its name (e.g. \code{hold = list(Solvent = "Ethanol", T_degC = 50)}) or coded value; unlisted categorical factors
#' are held at their first level. Categorical factors cannot be surface axes.
#' @param model Which model to use: \code{"final"} (default) or \code{"initial"}.
#' @param resolution Number of grid points along each axis. Defaults to \code{50}.
#' @param interval Type of interval to compute for every grid point via \code{\link[stats]{predict.lm}}: one of
#' \code{"none"} (default; \code{lwr}/\code{upr} are \code{NA}), \code{"confidence"} or \code{"prediction"}.
#' @param level Confidence level of the interval. Defaults to \code{0.95}.
#' @param bins Approximate number of contour levels. Defaults to \code{10}.
#'
#' @return A named \code{list} containing:
#' \enumerate{
#' \item \strong{$grid}: A \code{data.frame} with coded and uncoded factor columns plus \code{fit}, \code{lwr} and \code{upr}.
#' \item \strong{$plot}: A \code{ggplot} filled contour with labelled contour lines; axes are in real units where
#' uncoded factor names are known. Filled points are design runs lying on the plotted slice (all other factors at the held
#' levels), open points are runs projected from elsewhere; a red diamond marks the stationary point when it lies
#' within the plotted range.
#' \item \strong{$stationary}: A \code{list} with the coded (\code{$coded}) and uncoded (\code{$uncoded}) stationary point,
#' the predicted response there (\code{$predicted}), its nature (\code{$nature}) and whether it lies within the plotted
#' x/y range (\code{$in_range}); \code{NULL} when no canonical analysis is available.
#' \item \strong{$hold}: A \code{data.frame} of the held factor levels (coded and uncoded).
#' \item \strong{$x}, \strong{$y}: Lists describing the plotted factors (coded letter, uncoded name).
#' \item \strong{$response}, \strong{$model}: The response name and the model used.
#' }
#' @export
#'
#' @examples
#' res <- doe_analyze(doe = doex[["ccd3"]][["data"]], uc_facs = c("P_bar", "T_degC", "EtOH_gmin"),
#'                    resp_var = "ExtYield", time_var = "Actual_Order", mod_order = 2,
#'                    trim_method = "both", verbose = FALSE)
#' srf <- doe_surface(res, x = "P_bar", y = "T_degC", hold = c(EtOH_gmin = 6), interval = "confidence")
#' head(srf$grid)
#' srf$plot
#'
#' @seealso \code{\link{doe_analyze}}, \code{\link{doe_overlay}}, \code{\link{predict_doe}}
#'
#' @importFrom stats predict setNames
#' @import ggplot2
#'
doe_surface <- function(input, x = NULL, y = NULL, hold = NULL, model = "final", resolution = 50,
                        interval = "none", level = 0.95, bins = 10) {
  interval <- match.arg(interval, c("none", "confidence", "prediction"))
  fi <- .doe_facinfo(input, model)
  ch <- .doe_cat_hold(fi, hold)
  fi <- ch[["fi"]]
  hold <- ch[["hold"]]
  info <- fi[["info"]]
  mod <- fi[["model"]]

  #Default factors: the first two in the model (else the first two in the design)
  mfacs <- info[info[, "in_model"], "code"]
  dflt <- if(length(mfacs) >= 2) mfacs else info[, "code"]
  xc <- if(is.null(x)) dflt[1] else .doe_resolve_fac(x, info, "x")
  yc <- if(is.null(y)) setdiff(dflt, xc)[1] else .doe_resolve_fac(y, info, "y")
  if(identical(xc, yc)) stop("Factors 'x' and 'y' must differ!")
  hold_c <- .doe_resolve_hold(hold, info)

  #Evaluate the model over the grid
  grid <- .doe_grid(fi, xc, yc, hold_c, resolution)
  nd <- .doe_newdata(grid, fi)
  if(interval == "none") {
    grid[, "fit"] <- .doe_bt_model(mod, unname(predict(mod, newdata = nd)))
    grid[, "lwr"] <- grid[, "upr"] <- NA_real_
  } else {
    pr <- suppressWarnings(predict(mod, newdata = nd, interval = interval, level = level))
    grid[, "fit"] <- .doe_bt_model(mod, unname(pr[, "fit"]))
    grid[, "lwr"] <- .doe_bt_model(mod, unname(pr[, "lwr"]))
    grid[, "upr"] <- .doe_bt_model(mod, unname(pr[, "upr"]))
  }

  resp <- input[["results"]][[model]][["Misc"]][["Response"]]
  if(is.null(resp)) resp <- "Response"
  ax <- .doe_axis(fi, xc)
  ay <- .doe_axis(fi, yc)

  #Stationary point (canonical analysis), converted to coded and real units
  stat <- NULL
  ca <- input[["results"]][[model]][["Model_Metrics"]][["Canonical_Analysis"]]
  cat_lv <- NULL
  if(!is.null(fi[["cat"]])) {
    cat_lv <- vapply(names(fi[["cat"]]), function(L) fi[["cat"]][[L]][["levels"]][fi[["cat_sel"]][[L]]], character(1))
    bl <- input[["results"]][[model]][["Model_Metrics"]][["Categorical"]][["by_level"]]
    hit <- Filter(function(e) all(e[["levels"]] == cat_lv[names(e[["levels"]])]), bl)
    ca <- if(length(hit) > 0) hit[[1]][["canonical"]] else NULL
  }
  if(!is.null(ca) && !is.null(ca[["xs"]]) && length(ca[["xs"]]) > 0) {
    xs <- ca[["xs"]]
    xs_c <- xs_r <- setNames(rep(NA_real_, length(xs)), names(xs))
    for(f in names(xs)) {
      row <- info[info[, "code"] == f, ]
      if(nrow(row) == 0) next
      xs_c[f] <- if(fi[["scale"]] == "coded") xs[[f]] else .doe_r2c(xs[[f]], row)
      xs_r[f] <- .doe_c2r(xs_c[[f]], row)
    }
    names(xs_r) <- ifelse(is.na(info[match(names(xs_r), info[, "code"]), "real"]), names(xs_r), info[match(names(xs_r), info[, "code"]), "real"])
    ev <- ca[["eigen"]][["values"]]
    nature <- if(is.null(ev)) NA_character_ else if(all(ev < 0)) "Maximum" else if(all(ev > 0)) "Minimum" else "Saddle point"
    inr <- function(f) {
      if(!f %in% names(xs_c) || is.na(xs_c[[f]])) return(FALSE)
      row <- info[info[, "code"] == f, ]
      xs_c[[f]] >= row[["c_min"]] - 1e-9 && xs_c[[f]] <= row[["c_max"]] + 1e-9
    }
    stat <- list(coded = xs_c, uncoded = xs_r, predicted = if(!is.null(ca[["predicted"]])) unname(ca[["predicted"]])[1] else NA_real_,
                 nature = nature, in_range = inr(xc) && inr(yc))
  }

  #Held levels summary
  others <- setdiff(info[, "code"], c(xc, yc))
  hold_df <- data.frame(code = others, name = info[match(others, info[, "code"]), "real"],
                        coded = unname(hold_c[others]),
                        uncoded = vapply(others, function(f) .doe_c2r(hold_c[[f]], info[info[, "code"] == f, ]), numeric(1)),
                        in_model = others %in% info[info[, "in_model"], "code"], row.names = NULL, stringsAsFactors = FALSE)

  #Contour plot (real units)
  sub <- if(nrow(hold_df) > 0) paste0("Held: ", paste0(ifelse(is.na(hold_df[, "name"]), hold_df[, "code"], hold_df[, "name"]), " = ",
                                                    signif(hold_df[, "uncoded"], 4), collapse = ", ")) else NULL
  if(!is.null(cat_lv)) {
    csub <- paste0(vapply(names(cat_lv), function(L) fi[["cat"]][[L]][["name"]], character(1)), " = ", cat_lv, collapse = ", ")
    sub <- if(is.null(sub)) paste0("Held: ", csub) else paste0(sub, ", ", csub)
  }
  p <- .doe_contour_plot(grid, ax[["col"]], ay[["col"]], "fit", ax[["lab"]], ay[["lab"]], resp, bins = bins,
                         title = paste0("Response surface of ", resp, " (", model, " model)"), subtitle = sub)
  dpts <- .doe_design_pts(fi, xc, yc, hold_c)
  if(!is.null(fi[["cat"]])) for(L in names(fi[["cat"]])) dpts[, "on_slice"] <- dpts[, "on_slice"] & fi[["cat"]][[L]][["index"]] == fi[["cat_sel"]][[L]]
  p <- .doe_add_points(p, dpts)
  if(!is.null(stat) && isTRUE(stat[["in_range"]])) {
    sp <- data.frame(x = .doe_c2r(stat[["coded"]][[xc]], info[info[, "code"] == xc, ]),
                     y = .doe_c2r(stat[["coded"]][[yc]], info[info[, "code"] == yc, ]))
    p <- p + geom_point(data = sp, aes(x = .data[["x"]], y = .data[["y"]]), inherit.aes = FALSE,
                        shape = 23, size = 4, colour = "black", fill = "red", stroke = 0.9)
  }
  p <- p + labs(caption = "Filled points: design runs at the held levels; open points: other runs (projected).\nRed diamond: stationary point.")

  return(list(grid = grid, plot = p, stationary = stat, hold = hold_df,
              x = list(code = xc, name = info[info[, "code"] == xc, "real"]),
              y = list(code = yc, name = info[info[, "code"] == yc, "real"]),
              response = resp, model = model, interval = interval, level = level, levels = cat_lv))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Multi-response overlay ("sweet spot") plot from doe_analyze models
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Overlay ("sweet spot") plot of several DoE responses
#'
#' @description Evaluates several models built by \code{\link{doe_analyze}} on the \strong{same design} (one per response)
#' over a grid of two factors (other factors held fixed) and flags the region where every response lies within its
#' acceptable limits. The plot shades this feasible region and draws each response's limit contours.
#'
#' @param inputs A \code{list} of two or more outputs of \code{\link{doe_analyze}}, built on the same design.
#' @param limits A \code{list} of \code{numeric} vectors \code{c(min, max)} of acceptable response values, named after the
#' responses (or given in the order of \code{inputs}). Use \code{NA} for a one-sided limit (e.g. \code{c(5, NA)}).
#' @param x,y,hold,model See \code{\link{doe_surface}}. Factors are resolved against the first element of \code{inputs}.
#' @param resolution Number of grid points along each axis. Defaults to \code{100}.
#'
#' @return A named \code{list} containing:
#' \enumerate{
#' \item \strong{$grid}: A \code{data.frame} with coded and uncoded factor columns, one fitted column per response,
#' one logical \code{ok_<response>} column per response and the logical \code{feasible} column (all responses within limits).
#' \item \strong{$plot}: A \code{ggplot} with the feasible region shaded and the limit contour of each response
#' (solid: minimum, dashed: maximum), design points overlaid.
#' \item \strong{$limits}: A \code{data.frame} of the applied limits.
#' \item \strong{$feasible_fraction}: Fraction of the plotted area that is feasible.
#' }
#' @export
#'
#' @examples
#' d <- doex[["ccd3"]][["data"]]
#' d$Cost <- 2 + 0.01 * d$P_bar + 0.2 * d$EtOH_gmin
#' r1 <- doe_analyze(d, uc_facs = c("P_bar", "T_degC", "EtOH_gmin"), resp_var = "ExtYield",
#'                   time_var = "Actual_Order", mod_order = 2, verbose = FALSE)
#' r2 <- doe_analyze(d, uc_facs = c("P_bar", "T_degC", "EtOH_gmin"), resp_var = "Cost",
#'                   time_var = "Actual_Order", mod_order = 1, trim_method = "none", verbose = FALSE)
#' ov <- doe_overlay(list(r1, r2), limits = list(ExtYield = c(6, NA), Cost = c(NA, 5)),
#'                   x = "P_bar", y = "EtOH_gmin")
#' ov$plot
#'
#' @seealso \code{\link{doe_surface}}, \code{\link{doe_desir}}
#'
#' @importFrom stats predict setNames
#' @import ggplot2
#'
doe_overlay <- function(inputs, limits, x = NULL, y = NULL, hold = NULL, model = "final", resolution = 100) {
  if(.doe_is_result(inputs)) inputs <- list(inputs)
  if(!is.list(inputs) || length(inputs) < 1 || !all(vapply(inputs, .doe_is_result, logical(1))))
    stop("The 'inputs' must be a list of outputs from function 'doe_analyze'!")
  resps <- vapply(inputs, function(r) {
    v <- r[["results"]][[model]][["Misc"]][["Response"]]
    if(is.null(v)) NA_character_ else as.character(v)
  }, character(1))
  if(any(is.na(resps))) stop("Could not determine the response name of every element of 'inputs'!")
  if(anyDuplicated(resps)) stop("Each element of 'inputs' must model a different response!")

  #Limits
  if(!is.list(limits)) limits <- as.list(limits)
  if(is.null(names(limits))) {
    if(length(limits) != length(inputs)) stop("Unnamed 'limits' must have one element per element of 'inputs'!")
    names(limits) <- resps
  }
  if(!all(names(limits) %in% resps)) stop("Unrecognised response names in 'limits': ", paste0(setdiff(names(limits), resps), collapse = ", "), "!")
  lim_df <- data.frame(response = resps, min = NA_real_, max = NA_real_, stringsAsFactors = FALSE)
  for(nm in names(limits)) {
    lv <- suppressWarnings(as.numeric(limits[[nm]]))
    if(length(lv) != 2) stop("Each element of 'limits' must be a numeric vector c(min, max) (NA for one-sided limits)!")
    if(!any(is.na(lv)) && lv[1] > lv[2]) stop("The minimum limit of '", nm, "' exceeds its maximum!")
    lim_df[lim_df[, "response"] == nm, c("min", "max")] <- lv
  }

  #Common factors and grid (resolved against the first model)
  hold_in <- hold
  ch1 <- .doe_cat_hold(.doe_facinfo(inputs[[1]], model), hold_in)
  fi1 <- ch1[["fi"]]
  hold <- ch1[["hold"]]
  info1 <- fi1[["info"]]
  mfacs <- info1[info1[, "in_model"], "code"]
  dflt <- if(length(mfacs) >= 2) mfacs else info1[, "code"]
  xc <- if(is.null(x)) dflt[1] else .doe_resolve_fac(x, info1, "x")
  yc <- if(is.null(y)) setdiff(dflt, xc)[1] else .doe_resolve_fac(y, info1, "y")
  if(identical(xc, yc)) stop("Factors 'x' and 'y' must differ!")
  hold_c <- .doe_resolve_hold(hold, info1)
  grid <- .doe_grid(fi1, xc, yc, hold_c, resolution)

  for(i in seq_along(inputs)) {
    fi <- if(i == 1) fi1 else .doe_cat_hold(.doe_facinfo(inputs[[i]], model), hold_in)[["fi"]]
    if(!all(fi[["info"]][, "code"] %in% names(hold_c))) stop("All elements of 'inputs' must share the same design factors!")
    nd <- .doe_newdata(grid, fi)
    grid[, resps[i]] <- .doe_bt_model(fi[["model"]], unname(predict(fi[["model"]], newdata = nd)))
    lo <- lim_df[i, "min"]
    hi <- lim_df[i, "max"]
    ok <- !is.na(grid[, resps[i]])
    if(!is.na(lo)) ok <- ok & grid[, resps[i]] >= lo
    if(!is.na(hi)) ok <- ok & grid[, resps[i]] <= hi
    grid[, paste0("ok_", resps[i])] <- ok
  }
  grid[, "feasible"] <- Reduce(`&`, lapply(resps, function(r) grid[, paste0("ok_", r)]))

  #Overlay plot
  ax <- .doe_axis(fi1, xc)
  ay <- .doe_axis(fi1, yc)
  pdf <- data.frame(x = grid[, ax[["col"]]], y = grid[, ay[["col"]]],
                    region = factor(ifelse(grid[, "feasible"], "Feasible", "Outside limits"), levels = c("Feasible", "Outside limits")))
  p <- ggplot(pdf, aes(x = .data[["x"]], y = .data[["y"]])) +
    geom_raster(aes(fill = .data[["region"]]), interpolate = FALSE) +
    scale_fill_manual(values = c("Feasible" = "#fff59d", "Outside limits" = "grey88"), drop = FALSE, name = NULL)
  ldat <- list()
  for(i in seq_along(resps)) {
    z <- grid[, resps[i]]
    zr <- range(z, na.rm = TRUE)
    for(side in c("min", "max")) {
      lv <- lim_df[i, side]
      if(is.na(lv) || lv <= zr[1] || lv >= zr[2]) next
      ldat[[length(ldat) + 1]] <- list(data = data.frame(x = pdf[, "x"], y = pdf[, "y"], z = z, response = resps[i],
                                                         limit = if(side == "min") "Minimum" else "Maximum", stringsAsFactors = FALSE),
                                       lv = lv)
    }
  }
  for(l in ldat) {
    p <- p + geom_contour(data = l[["data"]], aes(x = .data[["x"]], y = .data[["y"]], z = .data[["z"]],
                                                   colour = .data[["response"]], linetype = .data[["limit"]]),
                          breaks = l[["lv"]], linewidth = 0.9, inherit.aes = FALSE)
  }
  if(length(ldat) > 0) p <- p + scale_linetype_manual(values = c("Minimum" = "solid", "Maximum" = "dashed"), breaks = c("Minimum", "Maximum"),
                                                       name = "Limit", guide = guide_legend(override.aes = list(colour = "grey25"))) +
    labs(colour = "Response")
  p <- .doe_add_points(p, .doe_design_pts(fi1, xc, yc, hold_c))
  others <- setdiff(info1[, "code"], c(xc, yc))
  sub <- if(length(others) > 0) paste0("Held: ", paste0(vapply(others, function(f) {
    row <- info1[info1[, "code"] == f, ]
    paste0(if(is.na(row[["real"]])) f else row[["real"]], " = ", signif(.doe_c2r(hold_c[[f]], row), 4))
  }, character(1)), collapse = ", ")) else NULL
  p <- p + scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0)) +
    labs(x = ax[["lab"]], y = ay[["lab"]], title = "Overlay plot (sweet spot)", subtitle = sub) +
    coord_cartesian(clip = "off") +
    theme_bw() + theme(panel.grid = element_blank(), plot.title = element_text(colour = "black"), plot.margin = margin(8, 12, 6, 6),
                       axis.text = element_text(size = 10, colour = "black"), axis.title = element_text(size = 11, colour = "black"))

  return(list(grid = grid, plot = p, limits = lim_df, feasible_fraction = mean(grid[, "feasible"]),
              x = list(code = xc, name = info1[info1[, "code"] == xc, "real"]),
              y = list(code = yc, name = info1[info1[, "code"] == yc, "real"]), responses = resps, model = model))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Overall-desirability surface over two factors from a doe_desir run
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Overall-desirability contour over two factors
#'
#' @description Evaluates the overall (importance-weighted geometric-mean) Derringer desirability of a \code{\link{doe_desir}} run over a grid
#' of two factors while the remaining factors are held at the best optimum found (default) or at given levels.
#' Response goals, limits, weights and importances are taken from the \code{$response_lims} element of \code{desir}.
#'
#' @param mods The \code{list} of \code{\link{doe_analyze}} outputs that was passed to \code{\link{doe_desir}}.
#' @param desir The output of \code{\link{doe_desir}}.
#' @param x,y,resolution See \code{\link{doe_surface}}.
#' @param hold Either \code{"optimum"} (default; other factors held at the highest-desirability solution in
#' \code{desir$unique_solutions}) or a named \code{numeric} vector as in \code{\link{doe_surface}}.
#' When \code{desir} was run with categorical factors, \code{hold} may also give their levels (e.g.
#' \code{list(C_Solvent = "Water")}) to choose the level combination (default: that of the best solution); the
#' numeric factors are then held at that combination's optimum unless numeric levels are given as well. The chosen
#' levels are returned as \code{$levels}.
#' @param model Which model of each element of \code{mods} to use: \code{"final"} (default) or \code{"initial"}.
#' This should match the \code{modbase} used in \code{\link{doe_desir}}.
#'
#' @return A named \code{list} containing the \code{$grid} (coded and uncoded factors, fitted responses, individual
#' desirabilities \code{di_<response>} and overall desirability \code{DO}), a \code{ggplot} contour \code{$plot} with the
#' optimum marked, the \code{$optimum} (coded and uncoded factor levels and its overall desirability) and the
#' \code{$hold} levels. When \code{desir} was run with a cost objective (\code{doe_desir(cost = ...)}), the grid also
#' holds the specific cost (column named as the cost, e.g. \code{SC_per_kg}) and its desirability, \code{DO} includes
#' the cost term and \code{$cost_plot} is a contour of the specific cost.
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{doe_desir}}, \code{\link{doe_overlay}}, \code{\link{doe_surface}}
#'
#' @importFrom stats predict setNames
#' @import ggplot2
#'
doe_desir_surface <- function(mods, desir, x = NULL, y = NULL, hold = "optimum", model = "final", resolution = 50) {
  #Categorical doe_desir() run: evaluate one level combination (categorical entries of 'hold' choose it; default: best)
  if(is.list(desir) && is.list(desir[["by_combination"]]) && is.data.frame(desir[["categorical"]])) {
    sel <- .desir_cat_select(desir, hold)
    out <- doe_desir_surface(.desir_cat_condition_mods(mods, sel[["levels"]]), desir[["by_combination"]][[sel[["key"]]]],
                             x = x, y = y, hold = sel[["hold"]], model = model, resolution = resolution)
    out[["levels"]] <- sel[["levels"]]
    return(out)
  }
  if(.doe_is_result(mods)) stop("The 'mods' must be a LIST of outputs from function 'doe_analyze'!")
  if(!is.list(mods) || !all(vapply(mods, .doe_is_result, logical(1)))) stop("The 'mods' must be a list of outputs from function 'doe_analyze'!")
  if(!is.list(desir) || is.null(desir[["response_lims"]])) stop("The 'desir' must be the output of function 'doe_desir'!")
  rl <- as.data.frame(desir[["response_lims"]], stringsAsFactors = FALSE)
  resps <- vapply(mods, function(r) as.character(r[["results"]][[model]][["Misc"]][["Response"]])[1], character(1))
  if(!all(resps %in% rl[, "name"])) stop("Every response in 'mods' must have limits in 'desir$response_lims'!")

  fi1 <- .doe_facinfo(mods[[1]], model)
  info1 <- fi1[["info"]]
  mfacs <- info1[info1[, "in_model"], "code"]
  dflt <- if(length(mfacs) >= 2) mfacs else info1[, "code"]
  xc <- if(is.null(x)) dflt[1] else .doe_resolve_fac(x, info1, "x")
  yc <- if(is.null(y)) setdiff(dflt, xc)[1] else .doe_resolve_fac(y, info1, "y")
  if(identical(xc, yc)) stop("Factors 'x' and 'y' must differ!")

  #Best optimum (coded) from the desirability run
  opt_c <- NULL
  us <- desir[["unique_solutions"]]
  if(is.data.frame(us) && nrow(us) > 0 && "DO" %in% colnames(us)) {
    us <- us[order(us[, "DO"], decreasing = TRUE), , drop = FALSE]
    cf <- intersect(info1[, "code"], colnames(us))
    if(length(cf) > 0) opt_c <- setNames(as.numeric(us[1, cf]), cf)
  }
  hold_c <- if(identical(hold, "optimum")) .doe_resolve_hold(opt_c, info1) else .doe_resolve_hold(hold, info1)
  grid <- .doe_grid(fi1, xc, yc, hold_c, resolution)

  dcols <- c()
  for(i in seq_along(mods)) {
    fi <- if(i == 1) fi1 else .doe_facinfo(mods[[i]], model)
    grid[, resps[i]] <- .doe_bt_model(fi[["model"]], unname(predict(fi[["model"]], newdata = .doe_newdata(grid, fi))))
    r <- rl[rl[, "name"] == resps[i], , drop = FALSE][1, ]
    goal <- as.character(r[["goal"]])
    lo <- as.numeric(r[["lower_lim"]])
    hi <- as.numeric(r[["upper_lim"]])
    tg <- if("target" %in% names(r)) suppressWarnings(as.numeric(r[["target"]])) else NA_real_
    w1 <- if("lower_wt" %in% names(r) && !is.na(r[["lower_wt"]])) as.numeric(r[["lower_wt"]]) else 1
    w2 <- if("upper_wt" %in% names(r) && !is.na(r[["upper_wt"]])) as.numeric(r[["upper_wt"]]) else w1
    lim <- if(goal == "trg") c(lo, tg, hi) else c(lo, hi)
    wt <- if(goal == "trg") c(w1, w2) else w1
    dc <- paste0("di_", resps[i])
    grid[, dc] <- desir_calc(grid[, resps[i]], goal = goal, lim = lim, wt = wt)
    dcols <- c(dcols, dc)
  }
  imp <- if("importance" %in% colnames(rl)) as.numeric(rl[match(resps, rl[, "name"]), "importance"]) else rep(1, length(resps))
  imp[is.na(imp)] <- 1

  #Cost-of-manufacturing term of the desirability run (doe_desir(cost = ...)): specific cost over the grid
  cst <- desir[["cost"]]
  cost_plot <- NULL
  if(is.list(cst) && is.function(cst[["fun"]])) {
    cnm <- cst[["name"]]
    xdf <- grid[, intersect(unique(c(stats::na.omit(info1[, "real"]))), colnames(grid)), drop = FALSE]
    held <- cst[["held"]]
    if(length(held)) for(f in names(held)) if(!f %in% colnames(xdf)) xdf[, f] <- held[[f]]
    yr <- cst[["yield_response"]]
    yv <- if(!is.null(yr) && !is.na(yr) && yr %in% resps) grid[, yr] else NULL
    cspec <- list(fun = cst[["fun"]], goal = cst[["goal"]], limits = cst[["limits"]], wt = cst[["weights"]])
    ce <- .desir_cost_eval(cspec, xdf, yield = yv)
    grid[, cnm] <- ce[["cost"]]
    grid[, paste0("di_", cnm)] <- ce[["d"]]
    dcols <- c(dcols, paste0("di_", cnm))
    imp <- c(imp, if(is.null(cst[["importance"]])) 1 else as.numeric(cst[["importance"]]))
  }
  grid[, "DO"] <- apply(grid[, dcols, drop = FALSE], 1, function(v) prod(v^imp)^(1 / sum(imp)))

  ax <- .doe_axis(fi1, xc)
  ay <- .doe_axis(fi1, yc)
  others <- setdiff(info1[, "code"], c(xc, yc))
  sub <- if(length(others) > 0) paste0("Held: ", paste0(vapply(others, function(f) {
    row <- info1[info1[, "code"] == f, ]
    paste0(if(is.na(row[["real"]])) f else row[["real"]], " = ", signif(.doe_c2r(hold_c[[f]], row), 4))
  }, character(1)), collapse = ", ")) else NULL
  p <- .doe_contour_plot(grid, ax[["col"]], ay[["col"]], "DO", ax[["lab"]], ay[["lab"]], "Overall\ndesirability",
                         breaks = seq(0, 1, by = 0.1), title = "Overall desirability", subtitle = sub)
  p <- .doe_add_points(p, .doe_design_pts(fi1, xc, yc, hold_c))
  optimum <- NULL
  if(!is.null(opt_c)) {
    oc <- .doe_resolve_hold(opt_c, info1)
    orr <- vapply(info1[, "code"], function(f) .doe_c2r(oc[[f]], info1[info1[, "code"] == f, ]), numeric(1))
    names(orr) <- ifelse(is.na(info1[, "real"]), info1[, "code"], info1[, "real"])
    optimum <- list(coded = oc, uncoded = orr, DO = as.numeric(us[1, "DO"]))
    sp <- data.frame(x = .doe_c2r(oc[[xc]], info1[info1[, "code"] == xc, ]), y = .doe_c2r(oc[[yc]], info1[info1[, "code"] == yc, ]))
    p <- p + geom_point(data = sp, aes(x = .data[["x"]], y = .data[["y"]]), inherit.aes = FALSE,
                        shape = 23, size = 4, colour = "black", fill = "red", stroke = 0.9)
  }
  p <- p + labs(caption = "Red diamond: optimum found. Filled points: design runs at the held levels.")
  if(is.list(cst) && is.function(cst[["fun"]]) && any(is.finite(grid[, cst[["name"]]]))) {
    cost_plot <- .doe_contour_plot(grid, ax[["col"]], ay[["col"]], cst[["name"]], ax[["lab"]], ay[["lab"]], "Specific\ncost",
                                   title = "Specific cost of manufacturing (per kg extract)", subtitle = sub)
    cost_plot <- .doe_add_points(cost_plot, .doe_design_pts(fi1, xc, yc, hold_c))
    if(!is.null(optimum)) cost_plot <- cost_plot + geom_point(data = sp, aes(x = .data[["x"]], y = .data[["y"]]), inherit.aes = FALSE,
                                                              shape = 23, size = 4, colour = "black", fill = "red", stroke = 0.9)
  }
  hold_df <- data.frame(code = others, name = info1[match(others, info1[, "code"]), "real"], coded = unname(hold_c[others]),
                        uncoded = vapply(others, function(f) .doe_c2r(hold_c[[f]], info1[info1[, "code"] == f, ]), numeric(1)),
                        row.names = NULL, stringsAsFactors = FALSE)
  out <- list(grid = grid, plot = p, optimum = optimum, hold = hold_df,
              x = list(code = xc, name = info1[info1[, "code"] == xc, "real"]),
              y = list(code = yc, name = info1[info1[, "code"] == yc, "real"]), responses = resps, model = model)
  if(!is.null(cost_plot)) out[["cost_plot"]] <- cost_plot
  return(out)
}
