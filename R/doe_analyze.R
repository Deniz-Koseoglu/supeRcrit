#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Combine functions into a singular workflow for model building
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Build, prune, analyze, and summarize RSM models from DoE
#'
#' @description A complete workflow for modeling and analysing DoE design responses that includes the following elements:
#' \enumerate{
#' \item Building of the \strong{initial} linear or quadratic (RSM) model.
#' \item Carry out Lack-of-Fit (LoF) testing.
#' \item Removing insignificant effects via Stepwise Regression and/or p-value cutoff.
#' \item Building the \strong{final} simplified model.
#' \item Minimizing and/or maximizing the response using \code{\link[stats]{optim}} and Canonical Analysis.
#' \item Compiling summaries, descriptive statements, and plots for all of the above.
#' For further information, see \strong{Details} and \strong{References}.
#' }
#'
#' @param doe A \code{data.frame} containing DoE factors (\strong{coded and uncoded}), response (\code{resp_var}),
#' and temporal variable (e.g. run order, \code{time_var}). \strong{Coded factor names are assumed to be capital letters ordered alphabetically}.
#' @param uc_facs A \code{character} vector of \strong{uncoded} factor names, in order of appearance in \code{doe}.
#' If not provided (\code{NA}, default), uncoded factors are not included in the analysis.
#' @param cent_id A unique \code{character} identifier for center points to be highlighted in Exploratory Data Analysis (EDA) plots.
#' Defaults to \code{NA} (i.e. no center points are highlighted).
#' @param resp_var,time_var Single \code{character} strings specifying the response and run order (temporal) variables as they appear in \code{doe}.
#' @param mod_order The order of model to build. One of: \code{1} (first-order, linear), \code{1.5} (first order with interaction terms),
#' or \code{2} (quadratic polynomial, suitable for RSM).
#' @param canon_thres A threshold specific to Canonical Analysis (CA), given as a fraction (0-1] of the largest absolute
#' eigenvalue: eigenvalues smaller than this are treated as zero. When set to \code{"auto"} (default), 0.1 (10%) is used.
#' @param p_cutoff The p-value cutoff to use when pruning the initial model. Only used when \code{trim_method} includes \code{"p_cutoff"}.
#' @param trim_method A \code{character} string specifying which method(s) to use for removing \strong{in}significant terms
#' from the initial model. One of \code{"stepwise"} (Stepwise Regression, default), \code{"p_cutoff"} (p-value cutoff),
#' \code{"both"}, or \code{"none"} (the full model is kept).
#' @param which_facs A \code{character} string specifying which factors to use for model building. One of \code{"coded"} (default)
#' or \code{"uncoded"}.
#' @param export An \strong{existing} export folder path where plots and results are exported as .PDF (or .PNG) and .CSV files
#' via function \code{\link{doeopt_export}}.
#' @param asprat Aspect ratio of generated plots. When set to \code{"default"}, a ratio of \code{1} is applied.
#' @param verbose Should detailed updates be provided during processing? Defaults to \code{TRUE}.
#' @param ss_type Type of the ANOVA sums of squares reported in \code{$Model_Results} (\code{Sum_Sq_ANOVA},
#' \code{Mean_Sq_ANOVA}, \code{F_value_ANOVA}): \code{"I"} (default; sequential, as \code{\link[stats]{anova}}) or
#' \code{"II"} (hierarchical/adjusted: each term is adjusted for all terms that do not contain it, e.g. \code{A} is
#' adjusted for \code{B} and \code{B^2} but not for \code{A*B} or \code{A^2}). See \strong{Details}.
#' @param boxcox Box-Cox transformation of the response: \code{FALSE} (default, none), \code{TRUE} or \code{"auto"}
#' (lambda chosen by maximum profile likelihood for the initial model; see \strong{Details}) or a single numeric
#' lambda (e.g. \code{0} for a natural log). The response must be strictly positive.
#' @param block Blocking: \code{"auto"} (default) includes a column named \code{Block} (2+ levels) as a fixed effect,
#' \code{"none"} ignores blocks, or give the name of the block column.
#' @param cat_facs Categorical (qualitative) factors, e.g. co-solvent type or raw-material origin: \code{"auto"}
#' (default) treats every factor whose coded or uncoded column is non-numeric (level names) as categorical;
#' \code{"none"} (or \code{NULL}) treats all factors as numeric; or give the coded letters / uncoded names of the
#' categorical factors (e.g. \code{c("D")}), which are then categorical even when coded numerically (e.g. -1/+1).
#' Designs without categorical factors give exactly the same results as before. See \strong{Details}.
#'
#' @return A complex \code{list} including the following elements:
#' \enumerate{
#' \item \strong{$models}: The results of \strong{initial and final} models of class \code{"lm"}.
#' \item \strong{$results}: Summarized key results of \strong{initial and final} models, including a \code{data.frame} of
#' model coefficients, aliasing, standard errors, t- and p-values, significance level, ANOVA sum of squares and F-values (\code{$Model_Results}).
#' Other elements include a \code{data.frame} of main, interaction, and/or quadratic effects and residuals for each observation (\code{$Model_Data}),
#' the original input \code{data.frame} (\code{$Orig_Data}), a \code{list} of performance metrics such as R2, F-statistic, LoF test results,
#' and Canonical Analysis (\code{$Model_Metrics}). Finally, a summary of key input data such as the number of observations and both
#' \strong{coded and uncoded} model equations are also included.
#' \item \strong{$plots}: A list of \code{ggplot}-class plots describing the results and including Box, EDA, Pareto, Cook's Distance, and other
#' plots.
#' \item \strong{$statements}: A vector of descriptive statements about the results.
#' \item \strong{$call}: The function call.
#' }
#' @export
#'
#' @details
#' The key goal of SFE experimental design is process optimization, commonly achieved via Response Surface Methodology (RSM) which
#' calculates both the interaction and quadratic terms and approximates the shape of the local response surface  (Sharif et al., 2014; Yolmeh et al., 2017).
#' Because a natural product SFE rate almost always decreases along a single smooth curvature seen in a typical OEC,
#' RSM is especially suitable as it predicts a local response surface by a single 2nd-order (i.e. quadratic) polynomial function,
#' thus failing to describe piecewise smooth or jagged response trajectories in a single experiment. An example model containing linear,
#' two-way, and quadratic interaction terms for 3 factors is shown below.
#' \deqn{y = \beta_0 + \beta_2x_2 + \beta_3x_3 + \beta_{12}x_1x_2 + \beta_{13}x_1x_3 + \beta_{23}x_2x_3 + \beta_{11}x_1^2 + \beta_{22}x_2^2 + \beta_{33}x_3^2 + \epsilon}
#' At least a 3-level design is required to estimate quadratic interactions. This requirement is not met by 2-level designs with
#' center points, which are positioned within the experimental space such that all quadratic effects are aliased (NIST/Sematech, 2013).
#' Three-level FFDs are useful but are not rotatable and become prohibitive due to the large number of runs required for more than 3 factors.
#' Instead, rotatable Box-Wilson Central Composite (CCD) or Box-Behnken (BBD) designs are used, where response is dependent only on the
#' distance of factor levels from the center of the experimental space (and not on direction); thus, points at an identical distance from
#' the center of the experimental space exhibit the same prediction error/variance  (Sharif et al., 2014).
#' Cubic terms are seldom included when interpreting RSM. An ANOVA table should then be examined for goodness of fit
#' (consistently high R2 and adjusted R2) and insignificant terms of low-magnitude exhibiting a high p value (e.g. >0.05),
#' Probability plots can be used as a complementary technique. Insignificant effects may then be separated systematically
#' using stepwise regression and/or Pareto charts (Kiratu, 2015), and the simplified ANOVA model re-examined iteratively.
#' Once the simplest model that explains most of the response variability is attained, the residual distribution should be examined to
#' validate the normality and uniformity of variance assumptions (Yolmeh et al., 2017). Transformation of response data (e.g. via a
#' natural logarithm or a Box-Cox approach) is useful for mitigating violations of these assumptions. The residuals can also be checked
#' for curvature via if a 2nd-order model was not built. Once the residual distribution is satisfactory, the
#' optimal factor settings can be determined by plotting the model coefficients/terms against factor levels. In case of RSM designs,
#' a contour plot(s) for each response is used to both optimize each response separately and/or locate a compromise between multiple responses.
#' The current workflow incorporates linear and quadratic model building, lack-of-fit testing, systematic removal of insignificant effects,
#' visualisation of important factors and optimization of factor values to maximize or minimize the response via Canonical Analysis (CA).
#'
#' \strong{Sums of squares.} Type I (sequential) sums of squares depend on the order of the terms unless the design is
#' orthogonal. Type II sums of squares test each term after all terms that do not contain it (marginality principle,
#' Langsrud, 2003), so they do not depend on term order; for orthogonal, balanced designs (e.g. two-level factorials)
#' both types coincide. Type I remains the default for backward compatibility; the coefficient t-tests and p-values used
#' for model trimming are unaffected by this choice. The type used is stored in \code{$Model_Metrics$SS_Type}.
#'
#' \strong{Box-Cox.} With \code{boxcox = TRUE}, the profile log-likelihood
#' \eqn{L(\lambda) = -\frac{n}{2}\log(SS_E(\lambda)/n)} of the normalised transform
#' \eqn{(y^\lambda - 1)/(\lambda \dot{y}^{\lambda-1})} (\eqn{\dot{y} \ln y} for \eqn{\lambda = 0}; \eqn{\dot{y}} the
#' geometric mean) is maximised over \eqn{\lambda \in [-3, 3]} for the full initial model (Box and Cox, 1964). If the 95%
#' confidence interval contains 1 no transformation is applied; otherwise the closest convenient value
#' (-2, -1, -0.5, 0, 0.5, 1, 2) inside the interval is used. The models are fitted to \eqn{(y^\lambda - 1)/\lambda} (\eqn{\ln y}
#' for \eqn{\lambda = 0}), which preserves the ordering of responses, so maxima and minima keep their meaning.
#' Optimum responses (canonical analysis, \code{Trad_Opt}, steepest ascent) and \code{\link{predict_doe}} predictions are
#' back-transformed to the original units; \code{$Model_Metrics$BoxCox} holds the chosen and optimal lambda, its
#' confidence interval and the profile, and \code{$Misc$Equation["coded_bt"]} the back-transformed coded equation
#' (used by \code{\link{doe_desir}}).
#'
#' \strong{Blocks.} Block effects (sum-to-zero contrasts) are estimated together with the model terms and removed from the
#' response; the RSM model is then fitted to the block-adjusted response, which reproduces the coefficients and residuals
#' of the full blocked model exactly, and its residual degrees of freedom are reduced by (number of blocks - 1). Standard
#' errors are exact when blocks are orthogonal to the model terms (e.g. orthogonally blocked CCDs, fold-over blocks) and
#' approximate otherwise. Predictions refer to the average block. Block sums of squares and effects are stored in
#' \code{$Model_Metrics$Blocks}.
#'
#' \strong{Categorical factors.} A categorical factor with \eqn{k} levels is fitted with \eqn{k-1} sum-to-zero
#' (effect) contrasts: the first level is coded \eqn{-1} on every contrast and level \eqn{j+1} is \eqn{+1} on contrast
#' \eqn{j} (two levels: first = -1, second = +1). Each coefficient \code{D[level]} is the deviation of that level from
#' the average over levels; the first level's effect is minus their sum. The model contains the categorical main
#' effects, their two-way interactions with the numeric linear terms (and with other categorical factors) for
#' \code{mod_order} 1.5 or 2, but no quadratic terms of categorical factors. The first contrast column keeps the
#' factor's letter, further contrasts of the same factor use unused lower-case letters (e.g. \code{"d"}); all contrasts
#' of a categorical term are kept or removed together during trimming, and the hierarchy principle is applied to
#' whole factors. Canonical analysis, the stationary point and the path of steepest ascent are computed for every level
#' combination of the categorical factors (\code{$Model_Metrics$Categorical$by_level} and
#' \code{$stationary_by_level}); the conventional optimum (\code{$Model_Metrics$Trad_Opt}) is the best over all level
#' combinations (coded categorical columns hold the coded value of the chosen level, \code{$decoded} the level name,
#' \code{$by_level} the optimum per level). \code{$Model_Metrics$Categorical} also holds the coding table, the level
#' effects and adjusted level means (numeric factors at the centre of their range) and joint F-tests of every model
#' term over all its contrasts (\code{$term_tests}). The usual \code{$Model_Metrics$Canonical_Analysis} is not
#' reported for such models. Use \code{\link{predict_doe}} and \code{\link{doe_surface}} with a level for each
#' categorical factor, and \code{\link{doe_cat_condition}} to obtain an equivalent numeric-only model at fixed levels.
#'
#' @references
#' NIST/SEMATECH (2013), 'Engineering Statistics Handbook', available at: \url{https://www.itl.nist.gov/div898/handbook/index.htm} (accessed 29.09.2024).
#'
#' Kiratu, J., Raynie, D.E. (2015), 'Aiding the Development of Extraction Procedures with Response Surface Methodology', \emph{LCGC North America} \strong{33} (7), pp. 104-111.
#'
#' Sharif, K.M., Rahman, M.M., Azmir, J., Mohamed, A., Jahurul, M.H.A., Sahena, F., Zaidul, I.S.M. (2014), 'Experimental design of supercritical fluid extraction – A review', \emph{Journal of Food Engineering} \strong{124}, pp. 105-116, DOI: \url{https://doi.org/10.1016/j.jfoodeng.2013.10.003}.
#'
#' Box, G.E.P., Cox, D.R. (1964), 'An analysis of transformations', \emph{Journal of the Royal Statistical Society B} \strong{26} (2), pp. 211-252.
#'
#' Langsrud, O. (2003), 'ANOVA for unbalanced data: Use Type II instead of Type III sums of squares', \emph{Statistics and Computing} \strong{13}, pp. 163-167.
#'
#' Yolmeh, M., Jafari, S.M. (2017), 'Applications of Response Surface Methodology in the Food Industry Processes', \emph{Food Bioprocess. Technol.} \strong{10}, pp. 413-433, DOI: \url{https://www.doi.org/10.1007/s11947-016-1855-2}.
#'
#' @examples
#' #Maximizing extraction yield of spearmint (SFE)
#' doe_optres <- doe_analyze(doe = doex[["ccd3"]][["data"]],
#' uc_facs = c("P_bar", "T_degC", "EtOH_gmin"),
#' cent_id = NA,
#' resp_var = "ExtYield",
#' time_var = "Actual_Order",
#' mod_order = 2,
#' canon_thres = "auto",
#' p_cutoff = 0.10,
#' trim_method = "both",
#' which_facs = "coded",
#' export = "none",
#' verbose = TRUE)
#'
#' @seealso \code{\link{doeopt_export}}
#'
#' @importFrom stats anova predict setNames
#'
doe_analyze <- function(doe, uc_facs = NA, cent_id = NA, resp_var, time_var, mod_order = 1.5,
                        canon_thres = "auto", p_cutoff = 0.10, trim_method = "stepwise",
                        which_facs = "coded", export = "none",
                        asprat = "default", verbose = TRUE, ss_type = "I", boxcox = FALSE, block = "auto", cat_facs = "auto") {

  #Generate function call
  cl_rec <- match.call()

  #Preliminary checks
  if(!any(c("stepwise", "p_cutoff", "both", "none") %in% trim_method)) stop("Argument 'trim_method' must be one of: 'stepwise', 'p_cutoff', 'both', 'none'!")
  if(!dir.exists(export) & !any(export %in% "none")) stop("The provided 'export' directory does not exist!")
  ss_type <- toupper(as.character(ss_type))[1]
  if(ss_type %in% c("1", "2")) ss_type <- c("1" = "I", "2" = "II")[[ss_type]]
  if(!ss_type %in% c("I", "II")) stop("Argument 'ss_type' must be one of 'I' or 'II'!")
  bc_lambda_arg <- if(is.null(boxcox) || isFALSE(boxcox) || identical(boxcox, "none") || identical(boxcox, "off")) NA else
    if(isTRUE(boxcox) || identical(boxcox, "auto")) NULL else suppressWarnings(as.numeric(boxcox))
  if(!is.null(bc_lambda_arg) && length(bc_lambda_arg) != 1) stop("Argument 'boxcox' must be FALSE, TRUE/'auto' or a single numeric lambda!")
  if(is.character(boxcox) && !boxcox[1] %in% c("auto", "none", "off") && is.na(bc_lambda_arg)) stop("Argument 'boxcox' must be FALSE, TRUE/'auto' or a single numeric lambda!")
  use_bc <- is.null(bc_lambda_arg) || !is.na(bc_lambda_arg)
  if(!is.null(bc_lambda_arg) && !is.na(bc_lambda_arg) && !is.finite(bc_lambda_arg)) stop("Argument 'boxcox' must be FALSE, TRUE/'auto' or a single numeric lambda!")

  #Canonical-analysis threshold: "auto" = 10% of the largest |eigenvalue|; otherwise a fraction in (0, 1]
  canon_coeff <- if(identical(canon_thres, "auto")) 0.1 else suppressWarnings(as.numeric(canon_thres))
  if(length(canon_coeff) != 1 || is.na(canon_coeff) || canon_coeff <= 0 || canon_coeff > 1)
    stop("Argument 'canon_thres' must be \"auto\" or a single number in (0, 1] (fraction of the largest eigenvalue)!")

  #Define Aspect Ratio parameters
  defasp <- setNames(rep(1,6), c("box","eda","resid","pred","cooks","pareto"))
  asprat <- supp_pars(pars = asprat, defpars = defasp, parlb = "asprat")

  #Create lists to assign various results from the initial and final models
  mods <- mod_sums <- mod_anovas <- mod_lofs <- mod_dfs <- mod_res <- mod_plots <- setNames(vector("list",2), c("initial","final"))

  #Order data according to actual run order
  doe <- doe[order(doe[,time_var], decreasing = FALSE),]

  #Prepare data for model building
  cat("\nPreparing data for model building...")
  #Categorical factors (NULL when none: the numeric-only workflow below is then unchanged)
  cat_info <- .doe_cat_detect(doe, uc_facs, cat_facs)
  prepres <- if(is.null(cat_info)) doe_prep(doe, time_var, resp_var, uc_facs, which_facs, mod_order) else
    .doe_cat_prep(doe, time_var, resp_var, uc_facs, which_facs, mod_order, cat_info)
  init_input <- mod_dfs[["initial"]] <- prepres[["minput_df"]]
  all_facs <- prepres[["all_facs"]]
  all_effs <- prepres[["all_effs"]]

  #Check if a useful model can even be built (it cannot if the number of effects is equal to or larger than the number of observations)
  if(nrow(prepres[["orig_df"]])<=nrow(all_effs)) stop("No useful model is possible since the number of observations is equal to or lower than the number of effects! Try a lower-order model?")

  #Blocks (fixed effects, not part of the RSM terms)
  blk <- .doe_block_vec(doe, block)
  n_blk_df <- if(is.null(blk)) 0L else nlevels(blk) - 1L
  if(!is.null(blk) && nrow(init_input) - nrow(all_effs) - 1 - n_blk_df < 1) stop("Not enough runs to estimate the model terms and the block effects! Try a lower-order model or block = 'none'.")

  #Optional Box-Cox transformation of the response (profile likelihood on the full initial model incl. blocks)
  bc_res <- NULL
  y_work <- init_input[, resp_var]
  if(use_bc) {
    cat("\nEstimating the Box-Cox transformation of the response...")
    Xbc <- cbind(1, as.matrix(init_input[, all_effs[, "data"], drop = FALSE]))
    if(!is.null(blk)) Xbc <- cbind(Xbc, stats::model.matrix(~ blk, contrasts.arg = list(blk = "contr.sum"))[, -1, drop = FALSE])
    bc_res <- .doe_boxcox(y_work, Xbc, lambda = bc_lambda_arg)
    if(bc_res[["transformed"]]) y_work <- .doe_bc_fwd(y_work, bc_res[["lambda"]])
    init_input[, resp_var] <- y_work
  }
  bc_lam <- if(!is.null(bc_res) && bc_res[["transformed"]]) bc_res[["lambda"]] else NULL

  #Remove block effects from the (transformed) response for the given model terms
  blk_info <- list()
  adj_blocks <- function(input, effs_data, lab) {
    if(is.null(blk)) return(input)
    ba <- .doe_block_adjust(input, effs_data, blk, y_work)
    input[, resp_var] <- ba[["y_adj"]]
    blk_info[[lab]] <<- list(column = attr(blk, "column"), levels = levels(blk), SS = ba[["SS"]], df = ba[["df"]], effects = ba[["effects"]])
    input
  }
  fix_df <- function(model) {
    if(n_blk_df > 0) {
      model[["df.residual"]] <- model[["df.residual"]] - n_blk_df
      if(model[["df.residual"]] < 1) stop("No residual degrees of freedom remain after accounting for the block effects!")
      model[["block_df"]] <- n_blk_df
    }
    if(!is.null(bc_lam)) model[["boxcox_lambda"]] <- bc_lam
    if(!is.null(cat_info)) {
      #Uncoded names aligned with every main-effect column (contrast columns map to their factor) + coding info
      mcols <- model[["codenames"]][nchar(model[["codenames"]][, "data"]) == 1, "data"]
      model[["realnames"]] <- if(is.character(uc_facs) && !any(is.na(uc_facs))) unname(uc_facs[match(prepres[["owner"]][mcols], all_facs[["coded"]])]) else NULL
      model[["cat_info"]] <- cat_info
      model[["cat_prep"]] <- c(prepres[c("num", "main_cols", "owner")], list(which_facs = which_facs))
    }
    model
  }
  init_input <- mod_dfs[["initial"]] <- adj_blocks(init_input, all_effs[, "data"], "initial")

  #Build initial model and determine if any factors were not estimated due to singularities etc.
  cat("\nBuilding initial model...")
  init_modres <- doe_build(input = init_input, resp_var = resp_var, effs = all_effs, orig_data = doe,
                           uc_facs = if(is.character(uc_facs)) uc_facs[which(all_facs[["coded"]] %in% colnames(init_input))] else uc_facs)
  rev_input <- init_modres[["input_df"]]
  init_model <- mods[["initial"]] <- init_modres[["model"]] <- fix_df(init_modres[["model"]])
  est_effs <- init_modres[["est_effs"]]

  #Carry out a Lack-of-Fit test
  cat("\nCarrying out Lack-of-Fit testing of the initial model...")
  init_lof <- mod_lofs[["initial"]] <- doe_lof(rev_input, resp_var, init_model, est_effs)

  #Run stepwise regression and p-value cutoff to determine insignificant factors (using scope of main effects only through to full model with all effects)
  cat("\nTrimming insignificant factors from the initial model using methods: ", paste0("'", trim_method, "'", collapse = ", "),"...", sep = "")
  signif_res <- doe_insig(init_model, if(is.null(cat_info)) all_facs[["coded"]] else intersect(prepres[["main_cols"]], est_effs[, "data"]), resp_var, trim_method, p_cutoff)
  signif_effs <- signif_res[["signif"]]

  #Check if model is too poor to trim
  if(nrow(signif_effs)<2) {
    cat("\nModel trimming resulted in only ", nrow(signif_effs), " remaining! Cancelling trimming.", sep = "")
    signif_effs <- est_effs
  } else if(stats::df.residual(init_model) < 1) {
    #A saturated model has no residual degrees of freedom, so no p-values/AIC comparison is possible
    cat("\nThe initial model has no residual degrees of freedom! Model factors were not trimmed!")
    signif_effs <- est_effs
  } else if(all(is.nan(init_lof[,"Pr(>F)"]))) {
    #No pure error (no replicated runs): the Lack-of-Fit test is unavailable, but trimming
    #by stepwise AIC / p-value cutoff only needs residual degrees of freedom, so it still proceeds
    cat("\nThe initial model has no pure-error degrees of freedom (no replicated runs), so no Lack-of-Fit test is possible.")
  }

  #Apply the Hierarchy Principle (if any main effects are deemed insignificant but ARE included in significant two-way or quadratic interactions, add them back into the model!)
  cat("\nApplying the Hierarchy Principle to the initial model...")
  hrp_res <- if(is.null(cat_info)) doe_hrp(signif_effs) else .doe_cat_hrp(signif_effs, est_effs)
  fin_effs <- hrp_res[["new_effs"]]
  fin_input <- rev_input[,c(time_var,resp_var,fin_effs[,"data"])]
  fin_input <- adj_blocks(fin_input, fin_effs[, "data"], "final")

  #Build final model
  cat("\nBuilding final model...")
  fin_modres <- doe_build(fin_input, resp_var, fin_effs, orig_data = doe,
                          uc_facs = if(is.character(uc_facs)) uc_facs[which(all_facs[["coded"]] %in% colnames(fin_input))] else uc_facs)
  fin_input <- mod_dfs[["final"]] <- fin_modres[["input_df"]]
  fin_model <- mods[["final"]] <- fin_modres[["model"]] <- fix_df(fin_modres[["model"]])
  fin_est_effs <- fin_modres[["est_effs"]]

  #Carry out a Lack-of-Fit test
  cat("\nCarrying out Lack-of-Fit testing of the final model...")
  fin_lof <- mod_lofs[["final"]] <- doe_lof(fin_input, resp_var, fin_model, fin_est_effs)

  #Compile summaries and ANOVA tables for the initial and final models
  #Also carry out additional calculations and summarize the results
  #These include: Canonical Analysis, Optimization etc.
  cat("\nCompiling summaries and plots for the initial and final models...")
  replicate(2, cat("\n"))
  for(i in seq_along(mods)) {
    mod_anovas[[i]] <- .doe_anova(mods[[i]], ss_type)
    if(!is.null(cat_info)) {
      #Categorical factors: canonical analysis / steepest ascent / optimisation per level combination
      mod_sums[[i]] <- .doe_cat_sum(mods[[i]], cat_info, prepres, doe, uc_facs, which_facs, resp_var, thres_coeff = canon_coeff, bc_lam = bc_lam)
    } else {
    mod_sums[[i]] <- aug_sum(mods[[i]], thres_coeff = canon_coeff)
    if(which_facs == "coded" & !any(is.na(uc_facs)) & mod_sums[[i]][["order"]]>1) {
      if(any(names(mod_sums[[i]]) %in% "canonical")) {

        dcres <- doe_decode(mod_sums[[i]][["canonical"]][["xs"]], doe, all_facs[["coded"]], uc_facs)

        mod_sums[[i]][["canonical"]][["xs_decoded"]] <- dcres[["newvals"]]
        mod_sums[[i]][["canonical"]][["outside_range"]] <- dcres[["newvals"]] < dcres[["mins"]] | dcres[["newvals"]] > dcres[["maxes"]]
        mod_sums[[i]][["canonical"]][["rng"]] <- setNames(cbind.data.frame(names(dcres[["olmins"]]),
                                                                           dcres[["olmins"]], dcres[["olmaxes"]],
                                                                           dcres[["mins"]], dcres[["maxes"]]), c("facs", "old_min", "old_max",
                                                                                                                 "new_min", "new_max"))
      }
      steeptry <- try(steepath(mods[[i]], uc_facs, all_facs[["coded"]], respname = resp_var), silent = TRUE)
      errchk <- inherits(steeptry, "try-error")
      mod_sums[[i]][["steepest_ascent"]] <-  if(!errchk) {
        steepath(mods[[i]], uc_facs, all_facs[["coded"]], respname = resp_var)
      } else "Path of steepest ascent could not be estimated."
    }
    if(any(names(mod_sums[[i]]) %in% "canonical")) mod_sums[[i]][["canonical"]][["predicted"]] <- predict(mods[[i]], newdata = as.data.frame(t(mod_sums[[i]][["canonical"]][["xs"]])))

    mod_sums[[i]][["tradopt"]] <- doe_optim(mods[[i]], doe, resp_var, all_effs, all_facs[["coded"]], uc_facs)[["tradopt"]]
    }

    #Box-Cox: report optimum responses in the original units
    if(!is.null(bc_lam)) {
      if(!is.null(mod_sums[[i]][["canonical"]][["predicted"]])) mod_sums[[i]][["canonical"]][["predicted"]] <- .doe_bc_inv(mod_sums[[i]][["canonical"]][["predicted"]], bc_lam)
      tc <- mod_sums[[i]][["tradopt"]][["coded"]]
      if(is.data.frame(tc) && resp_var %in% colnames(tc)) mod_sums[[i]][["tradopt"]][["coded"]][, resp_var] <- .doe_bc_inv(tc[, resp_var], bc_lam)
      sa <- mod_sums[[i]][["steepest_ascent"]]
      if(is.data.frame(sa) && resp_var %in% colnames(sa)) mod_sums[[i]][["steepest_ascent"]][, resp_var] <- .doe_bc_inv(sa[, resp_var], bc_lam)
    }

    #Summarize all model results
    mod_res[[i]] <- doe_summary(mods[[i]], mod_sums[[i]], mod_anovas[[i]], mod_lofs[[i]], mod_dfs[[i]])
    mod_res[[i]][["Model_Metrics"]][["SS_Type"]] <- ss_type
    if(!is.null(bc_res)) {
      mod_res[[i]][["Model_Metrics"]][["BoxCox"]] <- list(lambda = if(bc_res[["transformed"]]) bc_res[["lambda"]] else 1,
                                                          lambda_hat = bc_res[["lambda_hat"]], ci = bc_res[["ci"]], mode = bc_res[["mode"]],
                                                          transformed = bc_res[["transformed"]], profile = bc_res[["profile"]])
      if(!is.null(bc_lam)) {
        eqs <- mod_res[[i]][["Misc"]][["Equation"]]
        eqs["coded_bt"] <- .doe_bc_inv_expr(eqs[["coded"]], bc_lam)
        mod_res[[i]][["Misc"]][["Equation"]] <- eqs
        mod_res[[i]][["Misc"]][["Transform"]] <- if(abs(bc_lam) < 1e-10) "ln(y)" else paste0("(y^", bc_lam, " - 1)/", bc_lam)
      }
    }
    if(length(blk_info) > 0 && !is.null(blk_info[[names(mods)[i]]])) mod_res[[i]][["Model_Metrics"]][["Blocks"]] <- blk_info[[names(mods)[i]]]
    if(!is.null(cat_info)) {
      mod_res[[i]][["Model_Metrics"]][["Categorical"]] <- .doe_cat_report(mods[[i]], mod_sums[[i]], cat_info, prepres, resp_var, bc_lam = bc_lam)
      mod_res[[i]][["Model_Results"]][["Term"]] <- .doe_cat_term_labels(mod_res[[i]][["Model_Results"]][["Term"]], mods[[i]])
      eqs <- .doe_cat_equations(mods[[i]], cat_info)
      if(!is.null(bc_lam)) eqs["coded_bt"] <- .doe_bc_inv_expr(eqs[["coded"]], bc_lam)
      mod_res[[i]][["Misc"]][["Equation"]] <- eqs
      mod_res[[i]][["Misc"]][["Categorical_Factors"]] <- vapply(cat_info, function(ci) ci[["name"]], character(1))
    }

    #Create model visualisations
    #Exploratory graphs of response distribution
    #Box Plots of response/residual versus coded/uncoded factor levels
    box_res <- doe_box(doe, resids = mod_res[[i]][["Model_Data"]][,"Residual"], resp_var, all_facs, asprat = asprat["box"], modlab = names(mod_res)[i])

    #EDA Plots including Normal Q-Q, Frequency Histogram, Box, Run Order plots
    eda_res <- doe_eda(doe, mod_res[[i]], time_var, resp_var, cent_id = cent_id, asprat = asprat["eda"], modlab = names(mod_res)[i]) #use grid.arrange() to print

    #Residuals versus predicted values
    resid_res <- doe_resid(mods[[i]], resp_var, mod_res[[i]][["Model_Data"]][,"Residual"], asprat = asprat["resid"], modlab = names(mod_res)[i])

    #Predicted versus Actual response values
    pred_res <- doe_pred(mods[[i]], resp_var, asprat = asprat["pred"], modlab = names(mod_res)[i])

    cooks_res <- doe_cooks(mods[[i]], plt_title = paste0("Cook's Distance Plot - ", scap(names(mod_res)[i]), " Model"),
                           asprat = asprat["cooks"], modlab = names(mod_res)[i])

    pareto_res <- doe_pareto(mods[[i]], plt_title = paste0("Pareto Plot - ", scap(names(mod_res)[i]), " Model"),
                             asprat = asprat["pareto"], modlab = names(mod_res)[i])

    #Compile a complete plot_list
    mod_plots[[i]] <- c(box_res, eda_res, resid_res, pred_res, cooks_res, pareto_res)
  }

  #Retrieve and (optionally) print statements about the models
  statements <- doe_state(init_modres, fin_modres, signif_res, hrp_res, mod_sums, mod_lofs, mod_res, print_res = verbose)
  if(ss_type == "II") statements["SS_Type"] <- "ANOVA sums of squares are of Type II (each term adjusted for all terms that do not contain it)."
  if(!is.null(bc_res)) {
    statements["BoxCox"] <- if(bc_res[["transformed"]]) {
      paste0("A Box-Cox transformation with lambda = ", signif(bc_res[["lambda"]], 3), " (optimum ", signif(bc_res[["lambda_hat"]], 3),
             ", 95% CI ", signif(bc_res[["ci"]][1], 3), " to ", signif(bc_res[["ci"]][2], 3), ") was applied to the response; optimum responses are back-transformed to the original units.")
    } else paste0("Box-Cox analysis: lambda = 1 lies within the 95% CI (", signif(bc_res[["ci"]][1], 3), " to ", signif(bc_res[["ci"]][2], 3),
                  "; optimum ", signif(bc_res[["lambda_hat"]], 3), "), so the response was not transformed.")
    if(verbose) cat("\n", statements[["BoxCox"]], sep = "")
  }
  if(!is.null(cat_info)) {
    statements["Categorical"] <- paste0("Categorical factor(s) ", paste0(vapply(cat_info, function(ci) paste0(ci[["letter"]], " (", ci[["name"]], ": ", paste0(ci[["levels"]], collapse = ", "), ")"), character(1)), collapse = "; "),
                                        " were fitted with sum-to-zero (effect) contrasts; canonical analysis and optimisation were carried out for each level combination.")
    sbl <- mod_res[["final"]][["Model_Metrics"]][["Categorical"]][["stationary_by_level"]]
    if(is.data.frame(sbl) && any(!is.na(sbl[["Nature"]]))) {
      sb <- sbl[!is.na(sbl[["Nature"]]), , drop = FALSE]
      statements["Categorical_Stationary"] <- paste0("Final model stationary points by level: ", paste0(sb[["Levels"]], ": ", tolower(sb[["Nature"]]), " (predicted ", signif(sb[["Predicted"]], 4), ")", collapse = "; "), ".")
    }
    if(verbose) cat("\n", statements[grep("^Categorical", names(statements))], sep = "")
  }
  if(!is.null(blk)) {
    statements["Blocks"] <- paste0("Block effects (", nlevels(blk), " blocks from column '", attr(blk, "column"), "') were included as fixed effects and removed from the response before fitting the RSM terms.")
    if(verbose) cat("\n", statements[["Blocks"]], sep = "")
  }

  #Compile TOTAL RESULTS
  totres <- list(models = mods, results = mod_res, plots = mod_plots, statements = statements, call = cl_rec)

  #Finally, export data and visualisations
  if(export!="none" & dir.exists(export)) {
    cat("\nExporting DOE analysis results...")
    doeopt_export(totres, expath = export, silent = !verbose)
  }
  return(totres)
}
