#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Taguchi signal-to-noise (S/N) ratio analysis of replicated runs
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Taguchi signal-to-noise (S/N) analysis
#'
#' @description Computes the Taguchi signal-to-noise ratio of every run from its replicate responses, the main-effects
#' (response) table of mean S/N per factor level, the delta and rank of each factor, the best level of each factor
#' (highest mean S/N) and a main-effects plot.
#'
#' @param data A \code{data.frame} (e.g. a \code{\link{doe_tm}} design with response columns added) or the output of a
#' \code{doe_*} generator whose design \code{data.frame} contains the responses.
#' @param factors A \code{character} vector of factor columns (coded letters, uncoded \code{"A_<name>"} columns or real
#' factor names).
#' @param responses A \code{character} vector of the replicate response columns of each run (one or more; the
#' nominal-the-best ratio needs at least two).
#' @param type The S/N criterion: \code{"larger"} (larger-the-better, default), \code{"smaller"} (smaller-the-better)
#' or \code{"nominal"} (nominal-the-best).
#'
#' @details
#' For the \eqn{n} replicates \eqn{y_1, ..., y_n} of a run (Taguchi, 1987; Phadke, 1989):
#' \itemize{
#' \item Larger-the-better: \eqn{S/N = -10\log_{10}\left(\frac{1}{n}\sum 1/y_i^2\right)}
#' \item Smaller-the-better: \eqn{S/N = -10\log_{10}\left(\frac{1}{n}\sum y_i^2\right)}
#' \item Nominal-the-best: \eqn{S/N = 10\log_{10}(\bar{y}^2/s^2)}, with \eqn{s^2} the replicate variance.
#' }
#' In every case a larger S/N is better. The delta of a factor is the range of its level means; factors are ranked by
#' delta (1 = strongest effect on the S/N ratio).
#'
#' The S/N (and the mean response) at the best level combination is predicted with the additive model
#' \eqn{\hat{\eta} = ar{\eta} + \sum_f (ar{\eta}_{f,best} - ar{\eta})}, where \eqn{ar{\eta}} is the overall mean
#' S/N and \eqn{ar{\eta}_{f,best}} the mean S/N at the best level of factor \eqn{f} (Phadke, 1989). The S/N ANOVA gives the
#' sum of squares of each factor, \eqn{SS_f = \sum_l n_l(ar{\eta}_{f,l} - ar{\eta})^2}, its degrees of freedom and
#' percentage contribution to the total S/N sum of squares (the remainder is the error/interactions term).
#'
#' @return A named \code{list}: \code{$sn} (per-run factor levels, mean, standard deviation and S/N), \code{$main_effects}
#' (mean S/N and mean response per factor level), \code{$response_table} (delta, rank and best level per factor),
#' \code{$best_levels} (named vector), \code{$prediction} (\code{data.frame} with the best level of every factor, the
#' predicted S/N and the predicted mean response of the additive model), \code{$anova} (S/N ANOVA with percentage
#' contribution), \code{$plot} (\code{ggplot} main-effects plot of the S/N ratios), \code{$plot_means} (main-effects plot
#' of the mean response) and \code{$type}.
#' @export
#'
#' @references
#' Phadke, M.S. (1989), \emph{Quality Engineering Using Robust Design}, Prentice Hall, Englewood Cliffs.
#'
#' Taguchi, G. (1987), \emph{System of Experimental Design}, UNIPUB/Kraus, New York.
#'
#' @examples
#' tm <- doe_tm(levels = 3, factors = 3, fnames = c("P", "T", "F"),
#'              flims = list(c(100, 300), c(35, 65), c(2, 4)), randomize = FALSE)
#' d <- tm$doe[[1]]
#' set.seed(1)
#' d$Y1 <- 5 + d$A + rnorm(nrow(d), sd = 0.2)
#' d$Y2 <- 5 + d$A + rnorm(nrow(d), sd = 0.2)
#' sn <- doe_taguchi_sn(d, factors = c("A_P", "B_T", "C_F"), responses = c("Y1", "Y2"), type = "larger")
#' sn$response_table
#'
#' @seealso \code{\link{doe_tm}}
#'
#' @import ggplot2
doe_taguchi_sn <- function(data, factors, responses, type = c("larger", "smaller", "nominal")) {
  type <- match.arg(type)
  if(is.list(data) && !is.data.frame(data) && is.list(data[["doe"]])) data <- data[["doe"]][[1]]
  if(!is.data.frame(data)) stop("The 'data' must be a data.frame or a doe_* design output!")
  fcols <- .doe_match_cols(factors, data, "factors")
  rcols <- .doe_match_cols(responses, data, "responses")
  Y <- as.matrix(data[, rcols, drop = FALSE])
  storage.mode(Y) <- "double"
  nrep <- rowSums(!is.na(Y))
  if(any(nrep == 0)) stop("Every run needs at least one response value!")
  if(type == "nominal" && any(nrep < 2)) stop("The nominal-the-best S/N ratio needs at least 2 replicates per run!")
  if(type == "larger" && any(Y <= 0, na.rm = TRUE)) stop("The larger-the-better S/N ratio requires positive responses!")
  m <- rowMeans(Y, na.rm = TRUE)
  s <- if(ncol(Y) > 1) apply(Y, 1, stats::sd, na.rm = TRUE) else rep(NA_real_, nrow(Y))
  sn <- switch(type,
               larger = -10 * log10(rowMeans(1 / Y^2, na.rm = TRUE)),
               smaller = -10 * log10(rowMeans(Y^2, na.rm = TRUE)),
               nominal = 10 * log10(m^2 / s^2))
  if(type == "nominal" && any(!is.finite(sn))) warning("Runs with zero replicate variance give an infinite nominal-the-best S/N ratio.", call. = FALSE)
  run_df <- cbind.data.frame(data[, fcols, drop = FALSE], Mean = m, SD = s, SN = sn)
  if("Standard_Order" %in% colnames(data)) run_df <- cbind.data.frame(Standard_Order = data[["Standard_Order"]], run_df)
  rownames(run_df) <- NULL

  flab <- sub("^[A-Z]_", "", fcols)
  me <- do.call(rbind, lapply(seq_along(fcols), function(i) {
    lv <- data[[fcols[i]]]
    ul <- sort(unique(lv))
    data.frame(Factor = flab[i], Level = as.character(ul),
               Mean_SN = vapply(ul, function(l) mean(sn[lv == l & is.finite(sn)]), numeric(1)),
               Mean_Response = vapply(ul, function(l) mean(m[lv == l]), numeric(1)),
               N = vapply(ul, function(l) sum(lv == l), numeric(1)), stringsAsFactors = FALSE)
  }))
  rt <- do.call(rbind, lapply(flab, function(f) {
    sub <- me[me[["Factor"]] == f, , drop = FALSE]
    data.frame(Factor = f, Delta = diff(range(sub[["Mean_SN"]], na.rm = TRUE)), Best_Level = sub[which.max(sub[["Mean_SN"]]), "Level"],
               Best_Mean_SN = max(sub[["Mean_SN"]], na.rm = TRUE), stringsAsFactors = FALSE)
  }))
  rt[["Rank"]] <- rank(-rt[["Delta"]], ties.method = "min")
  rt <- rt[, c("Factor", "Delta", "Rank", "Best_Level", "Best_Mean_SN")]
  best <- stats::setNames(rt[["Best_Level"]], rt[["Factor"]])

  pdf <- me
  pdf[["Factor"]] <- factor(pdf[["Factor"]], levels = flab)
  pdf[["Level"]] <- factor(pdf[["Level"]], levels = unique(pdf[["Level"]]))
  gmean <- mean(sn[is.finite(sn)])
  lab <- switch(type, larger = "larger-the-better", smaller = "smaller-the-better", nominal = "nominal-the-best")
  plt <- ggplot(pdf, aes(x = .data[["Level"]], y = .data[["Mean_SN"]], group = 1)) +
    geom_hline(yintercept = gmean, linetype = "dashed", colour = "grey45") +
    geom_line(colour = "#1565c0", linewidth = 0.9) + geom_point(colour = "#1565c0", size = 2.6) +
    facet_wrap(~Factor, nrow = 1, scales = "free_x") +
    labs(x = "Factor level", y = "Mean S/N ratio (dB)", title = "Main effects plot for S/N ratios",
         subtitle = paste0("Signal-to-noise: ", lab, "; dashed line = overall mean S/N")) +
    theme_bw() + theme(plot.title = element_text(colour = "black"), axis.text = element_text(colour = "black"),
                       strip.text = element_text(face = "bold"))
  #Additive-model prediction at the best level combination
  gm_resp <- mean(m)
  pr_sn <- gmean + sum(vapply(flab, function(f) rt[rt[["Factor"]] == f, "Best_Mean_SN"] - gmean, numeric(1)))
  pr_m <- gm_resp + sum(vapply(flab, function(f) me[me[["Factor"]] == f & me[["Level"]] == best[[f]], "Mean_Response"] - gm_resp, numeric(1)))
  pred <- as.data.frame(as.list(best), check.names = FALSE, stringsAsFactors = FALSE)
  pred[["Predicted_SN"]] <- pr_sn
  pred[["Predicted_Mean"]] <- pr_m
  pred[["Overall_Mean_SN"]] <- gmean

  #S/N ANOVA (factor sums of squares and percentage contribution)
  fin <- is.finite(sn)
  sst <- sum((sn[fin] - gmean)^2)
  av <- do.call(rbind, lapply(seq_along(fcols), function(i) {
    sub <- me[me[["Factor"]] == flab[i], , drop = FALSE]
    ss <- sum(sub[["N"]] * (sub[["Mean_SN"]] - gmean)^2, na.rm = TRUE)
    data.frame(Source = flab[i], Df = nrow(sub) - 1, Sum_Sq = ss, stringsAsFactors = FALSE)
  }))
  av <- rbind(av, data.frame(Source = "Error / interactions", Df = sum(fin) - 1 - sum(av[["Df"]]), Sum_Sq = max(0, sst - sum(av[["Sum_Sq"]]))),
              data.frame(Source = "Total", Df = sum(fin) - 1, Sum_Sq = sst))
  av[["Mean_Sq"]] <- ifelse(av[["Df"]] > 0, av[["Sum_Sq"]] / av[["Df"]], NA_real_)
  av[["Contribution_pct"]] <- if(sst > 0) 100 * av[["Sum_Sq"]] / sst else NA_real_

  gmr <- mean(m)
  plt_m <- ggplot(pdf, aes(x = .data[["Level"]], y = .data[["Mean_Response"]], group = 1)) +
    geom_hline(yintercept = gmr, linetype = "dashed", colour = "grey45") +
    geom_line(colour = "#2e7d32", linewidth = 0.9) + geom_point(colour = "#2e7d32", size = 2.6) +
    facet_wrap(~Factor, nrow = 1, scales = "free_x") +
    labs(x = "Factor level", y = "Mean response", title = "Main effects plot for means",
         subtitle = "Dashed line = overall mean response") +
    theme_bw() + theme(plot.title = element_text(colour = "black"), axis.text = element_text(colour = "black"),
                       strip.text = element_text(face = "bold"))
  return(list(sn = run_df, main_effects = me, response_table = rt, best_levels = best, prediction = pred, anova = av,
              plot = plt, plot_means = plt_m, type = type))
}
