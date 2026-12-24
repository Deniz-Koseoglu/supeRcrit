# Phase 6 DoE extensions: mixture designs, D-optimal designs, augmentation, design evaluation,
# Type II / Box-Cox / blocking in doe_analyze, weighted desirability, Taguchi S/N, HTC ordering

quiet <- function(expr) {
  out <- NULL
  utils::capture.output(out <- suppressMessages(expr))
  out
}

# ---------------------------------------------------------------------------------------------
# Mixture designs
# ---------------------------------------------------------------------------------------------
test_that("simplex-lattice {3,2} has 6 runs whose proportions sum to 1", {
  mix <- quiet(doe_mixture(c("EtOH", "Water", "Acetone"), type = "simplex_lattice", degree = 2, randomize = FALSE))
  d <- mix$doe[[1]]
  expect_equal(nrow(d), 6)
  expect_true(all(c("Standard_Order", "A", "B", "C", "A_EtOH", "B_Water", "C_Acetone") %in% colnames(d)))
  expect_equal(unname(rowSums(d[, c("A_EtOH", "B_Water", "C_Acetone")])), rep(1, 6))
  # Lattice points are multiples of 1/2: 3 vertices + 3 binary 50:50 blends
  expect_setequal(round(unlist(d[, c("A", "B", "C")]), 10), c(0, 0.5, 1))
  expect_equal(sum(d$Point_Type == "Vertex"), 3)
  # {3,3} lattice: choose(5, 3) = 10 runs; simplex centroid: 2^3 - 1 = 7 runs
  expect_equal(nrow(quiet(doe_mixture(3, degree = 3, randomize = FALSE))$doe[[1]]), 10)
  expect_equal(nrow(quiet(doe_mixture(3, type = "simplex_centroid", randomize = FALSE))$doe[[1]]), 7)
  # Axial check points and centroid augmentation
  ma <- quiet(doe_mixture(3, degree = 2, augment = c("axial", "centroid"), randomize = FALSE))$doe[[1]]
  expect_equal(nrow(ma), 6 + 3 + 1)
  expect_equal(sum(ma$Point_Type == "Axial check"), 3)
})

test_that("lower bounds give L-pseudocomponents and upper bounds an extreme-vertices design", {
  m <- quiet(doe_mixture(c("EtOH", "Water", "Acetone"), degree = 2, lower = c(0.2, 0.1, 0), randomize = FALSE))
  d <- m$doe[[1]]
  expect_equal(m$method, "L-pseudocomponents")
  x <- as.matrix(d[, c("A_EtOH", "B_Water", "C_Acetone")])
  z <- as.matrix(d[, c("A", "B", "C")])
  expect_equal(unname(rowSums(x)), rep(1, nrow(d)))
  expect_true(all(x[, 1] >= 0.2 - 1e-12) && all(x[, 2] >= 0.1 - 1e-12))
  # x = L + (1 - sum L) z
  expect_equal(unname(x), unname(sweep(z * 0.7, 2, c(0.2, 0.1, 0), "+")))
  xv <- quiet(doe_mixture(3, degree = 2, lower = c(0.1, 0.1, 0), upper = c(0.6, 0.7, 0.5), randomize = FALSE))
  expect_equal(xv$method, "extreme vertices")
  xd <- as.matrix(xv$doe[[1]][, grep("^[A-C]_", colnames(xv$doe[[1]]))])
  expect_equal(unname(rowSums(xd)), rep(1, nrow(xd)))
  expect_true(all(xd[, 1] <= 0.6 + 1e-9) && all(xd[, 3] <= 0.5 + 1e-9) && all(xd[, 2] >= 0.1 - 1e-9))
  expect_error(doe_mixture(3, lower = c(0.5, 0.4, 0.2)), "no feasible")
})

test_that("Scheffe quadratic model recovers coefficients from noise-free data", {
  mix <- quiet(doe_mixture(c("EtOH", "Water", "Acetone"), degree = 3, augment = "centroid", randomize = FALSE))
  d <- mix$doe[[1]]
  b <- c(10, 6, 4, 8, -5, 3)
  d$Yield <- b[1] * d$A_EtOH + b[2] * d$B_Water + b[3] * d$C_Acetone +
    b[4] * d$A_EtOH * d$B_Water + b[5] * d$A_EtOH * d$C_Acetone + b[6] * d$B_Water * d$C_Acetone
  fit <- doe_mixture_fit(d, c("EtOH", "Water", "Acetone"), "Yield", model = "quadratic")
  expect_s3_class(fit, "doe_mixture_fit")
  expect_equal(fit$coefficients$Term, c("EtOH", "Water", "Acetone", "EtOH:Water", "EtOH:Acetone", "Water:Acetone"))
  expect_equal(fit$coefficients$Estimate, b, tolerance = 1e-8)
  expect_equal(fit$metrics$R2, 1, tolerance = 1e-10)
  expect_true(all(c("Model", "Linear mixture", "Quadratic blending", "Residual", "Total (corrected)") %in% fit$anova$Source))
  # Corrected-total decomposition: Model + Residual = Total
  a <- fit$anova
  expect_equal(a$Sum_Sq[a$Source == "Model"] + a$Sum_Sq[a$Source == "Residual"], a$Sum_Sq[a$Source == "Total (corrected)"])
  # Special cubic on the same data: the cubic coefficient is ~0
  fsc <- doe_mixture_fit(d, c("EtOH", "Water", "Acetone"), "Yield", model = "special_cubic")
  expect_equal(fsc$coefficients$Estimate[7], 0, tolerance = 1e-8)
  # Percentages are re-normalised to proportions
  d2 <- d
  d2[, c("A_EtOH", "B_Water", "C_Acetone")] <- d2[, c("A_EtOH", "B_Water", "C_Acetone")] * 100
  f2 <- suppressMessages(doe_mixture_fit(d2, c("EtOH", "Water", "Acetone"), "Yield", model = "quadratic"))
  expect_equal(f2$coefficients$Estimate, b, tolerance = 1e-8)
  # Noisy data: PRESS / predicted R2 are computed
  set.seed(11)
  d$Yn <- d$Yield + rnorm(nrow(d), sd = 0.2)
  fn <- doe_mixture_fit(d, c("EtOH", "Water", "Acetone"), "Yn", model = "quadratic")
  expect_true(is.finite(fn$metrics$PRESS) && fn$metrics$Pred_R2 < fn$metrics$R2)
})

test_that("doe_mixture_plot draws a ternary contour", {
  mix <- quiet(doe_mixture(c("EtOH", "Water", "Acetone"), degree = 2, augment = "centroid", randomize = FALSE))
  d <- mix$doe[[1]]
  d$Yield <- 10 * d$A_EtOH + 6 * d$B_Water + 4 * d$C_Acetone + 8 * d$A_EtOH * d$B_Water
  fit <- doe_mixture_fit(d, c("EtOH", "Water", "Acetone"), "Yield", model = "quadratic")
  p <- doe_mixture_plot(fit, resolution = 40)
  expect_s3_class(p, "ggplot")
  expect_no_error(suppressWarnings(ggplot2::ggplot_build(p)))
})

# ---------------------------------------------------------------------------------------------
# D-optimal designs
# ---------------------------------------------------------------------------------------------
test_that("D-optimal quadratic design in 2 factors with 9 runs matches the 3^2 factorial and respects constraints", {
  dop <- quiet(doe_doptimal(list(Pressure = c(100, 300), Temperature = c(35, 65)), model = "quadratic",
                            n_runs = 9, seed = 1, randomize = FALSE))
  d <- dop$doe[[1]]
  expect_equal(nrow(d), 9)
  expect_true(all(c("Standard_Order", "A", "B", "A_Pressure", "B_Temperature") %in% colnames(d)))
  # D-efficiency of the 3^2 factorial for the same model (coded -1/0/1)
  ff <- expand.grid(A = c(-1, 0, 1), B = c(-1, 0, 1))
  X <- supeRcrit:::.doe_model_matrix(ff, supeRcrit:::.doe_model_terms(c("A", "B"), "quadratic"))
  d_ff <- 100 * det(crossprod(X))^(1 / 6) / 9
  expect_gte(dop$efficiency$D_efficiency, 0.99 * d_ff)
  # Coded <-> real coding is consistent
  expect_equal(d$A_Pressure, 200 + 100 * d$A)
  # Constrained version (no runs in the high-pressure/high-temperature corner)
  con <- function(x) x$Pressure + 4 * x$Temperature <= 500
  dc <- quiet(doe_doptimal(list(Pressure = c(100, 300), Temperature = c(35, 65)), model = "quadratic",
                           n_runs = 9, constraints = con, seed = 1))
  dd <- dc$doe[[1]]
  expect_true(all(dd$A_Pressure + 4 * dd$B_Temperature <= 500))
  expect_true(dc$efficiency$D_efficiency > 0)
  expect_error(doe_doptimal(list(P = c(0, 1), T = c(0, 1)), model = "quadratic", n_runs = 4), "at least the number of model parameters")
  expect_error(doe_doptimal(list(P = c(0, 1), T = c(0, 1)), constraints = function(x) x$P > 5), "No candidate point")
})

# ---------------------------------------------------------------------------------------------
# Augmentation
# ---------------------------------------------------------------------------------------------
test_that("fold-over of a 2^(3-1) design gives the full 2^3 factorial", {
  fr <- quiet(doe_frfd(factors = 3, p = 1, fnames = c("P", "T", "F"),
                       flims = list(c(100, 300), c(35, 65), c(2, 4)), randomize = FALSE))
  fo <- quiet(doe_augment(fr, type = "foldover", randomize = FALSE))
  d <- fo$doe[[1]]
  expect_equal(nrow(d), 8)
  expect_equal(nrow(unique(d[, c("A", "B", "C")])), 8)
  full <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1))
  key <- function(m) sort(apply(m, 1, paste, collapse = ","))
  expect_equal(key(d[, c("A", "B", "C")]), key(full))
  expect_equal(sort(unique(d$Block)), c(1L, 2L))
  expect_equal(d$A_P, 200 + 100 * d$A)
  # No defining words left: the confounding pattern is dropped
  expect_null(fo$doe[["CONFOUNDING PATTERN"]])
  # 2^(5-2): full fold-over keeps only the even word BCDE; single-factor fold-over on A also keeps BCDE
  fr5 <- quiet(doe_frfd(factors = 5, p = 2, fnames = paste0("F", 1:5), flims = rep(list(c(0, 1)), 5), randomize = FALSE))
  expect_equal(colnames(quiet(doe_augment(fr5, "foldover", randomize = FALSE))$doe[["CONFOUNDING PATTERN"]])[-1], "I=BCDE")
  expect_equal(colnames(quiet(doe_augment(fr5, "foldover", factor = "A", randomize = FALSE))$doe[["CONFOUNDING PATTERN"]])[-1], "I=BCDE")
})

test_that("axial augmentation of a 2^3 factorial reproduces doe_ccd (CCC) and its analysis", {
  fl <- list(c(100, 300), c(35, 65), c(2, 4))
  ff <- quiet(doe_ffd(levels = 2, factors = 3, fnames = c("P", "T", "F"), flims = fl, randomize = FALSE))
  ax <- quiet(doe_augment(ff, type = "axial", alpha = "rotatable", cpts = 6, randomize = FALSE))
  ccd <- quiet(doe_ccd(design = "CCC", levels = 5, factors = 3, cpts = 6, fnames = c("P", "T", "F"), flims = fl, randomize = FALSE))
  da <- ax$doe[[1]]
  dc <- ccd$doe[[1]]
  expect_equal(ax$alpha, 8^0.25)
  expect_true(all(colnames(dc) %in% colnames(da)))
  expect_equal(setdiff(colnames(da), colnames(dc)), "Block")
  expect_equal(as.matrix(da[, colnames(dc)]), as.matrix(dc), ignore_attr = TRUE, tolerance = 1e-10)
  # Same responses -> same analysis structure and coefficients (blocks ignored for the comparison)
  resp <- function(d) 20 + 3 * d$A - 2 * d$B + d$C + 1.5 * d$A * d$B - 2 * d$A^2 - d$B^2 + 0.3 * sin(seq_len(nrow(d)))
  da$Actual_Order <- dc$Actual_Order <- seq_len(nrow(dc))
  da$Yield <- resp(da)
  dc$Yield <- resp(dc)
  ra <- quiet(doe_analyze(da, uc_facs = c("A_P", "B_T", "C_F"), resp_var = "Yield", time_var = "Actual_Order",
                          mod_order = 2, trim_method = "none", verbose = FALSE, block = "none"))
  rc <- quiet(doe_analyze(dc, uc_facs = c("A_P", "B_T", "C_F"), resp_var = "Yield", time_var = "Actual_Order",
                          mod_order = 2, trim_method = "none", verbose = FALSE))
  expect_named(ra, names(rc))
  expect_equal(names(ra$results$final), names(rc$results$final))
  expect_equal(ra$results$final$Model_Results$Term, rc$results$final$Model_Results$Term)
  expect_equal(coef(ra$models$final), coef(rc$models$final), tolerance = 1e-10)
  # With the Block fixed effect the analysis still works and reports the blocks
  rb <- quiet(doe_analyze(da, uc_facs = c("A_P", "B_T", "C_F"), resp_var = "Yield", time_var = "Actual_Order",
                          mod_order = 2, trim_method = "none", verbose = FALSE))
  expect_equal(rb$results$final$Model_Metrics$Blocks$df, 1L)
  expect_equal(rb$models$final$df.residual, rc$models$final$df.residual - 1)
})

test_that("blocking removes a block shift and recovers the RSM coefficients", {
  fl <- list(c(100, 300), c(35, 65), c(2, 4))
  ff <- quiet(doe_ffd(levels = 2, factors = 3, fnames = c("P", "T", "F"), flims = fl, randomize = FALSE))
  d <- quiet(doe_augment(ff, type = "axial", cpts = 6, randomize = FALSE))$doe[[1]]
  d$Actual_Order <- seq_len(nrow(d))
  set.seed(3)
  d$Yield <- 10 + 2 * d$A - d$B + 0.5 * d$C + 1.5 * d$A * d$B - 2 * d$A^2 - d$B^2 + ifelse(d$Block == 2, 3, 0) + rnorm(nrow(d), sd = 0.05)
  rb <- quiet(doe_analyze(d, uc_facs = c("A_P", "B_T", "C_F"), resp_var = "Yield", time_var = "Actual_Order",
                          mod_order = 2, trim_method = "none", verbose = FALSE))
  cf <- coef(rb$models$final)
  expect_equal(unname(cf[c("A", "B", "C", "I(A * B)", "I(A^2)", "I(B^2)")]), c(2, -1, 0.5, 1.5, -2, -1), tolerance = 0.05)
  eff <- rb$results$final$Model_Metrics$Blocks$effects
  expect_equal(diff(eff$Effect), 3, tolerance = 0.1)
  expect_true("Blocks" %in% names(rb$statements))
  # predictions refer to the average block
  pr <- quiet(predict_doe(rb, c(A = 0, B = 0, C = 0), coded = TRUE))
  expect_equal(unname(pr$predictions$final), 11.5, tolerance = 0.1)
})

test_that("centre-point augmentation and HTC ordering", {
  ff <- quiet(doe_ffd(levels = 2, factors = 2, fnames = c("P", "T"), flims = list(c(100, 300), c(35, 65)), randomize = FALSE))
  ce <- quiet(doe_augment(ff, type = "center", cpts = 3, seed = 1))
  d <- ce$doe[[1]]
  expect_equal(nrow(d), 7)
  expect_equal(sum(d$A == 0 & d$B == 0), 3)
  expect_true(all(d$A_P[d$A == 0] == 200))
  bbd <- quiet(doe_bbd(factors = 3, fnames = c("P", "T", "F"), flims = list(c(100, 300), c(35, 65), c(2, 4)), randomize = FALSE))
  ho <- doe_htc_order(bbd, htc = "T", seed = 42)
  o <- ho$doe[[1]]
  expect_equal(nrow(o), nrow(bbd$doe[[1]]))
  expect_equal(o$Run_Order, seq_len(nrow(o)))
  # every whole plot has one temperature level and runs of a whole plot are consecutive
  expect_true(all(tapply(o$B_T, o$Whole_Plot, function(v) length(unique(v))) == 1))
  expect_equal(ho$whole_plots, 3)
  expect_equal(rle(o$Whole_Plot)$lengths, as.vector(table(o$Whole_Plot)[unique(o$Whole_Plot)]))
  expect_setequal(o$Standard_Order, bbd$doe[[1]]$Standard_Order)
  expect_match(ho$note, "split-plot")
  # maximum whole-plot size splits the levels
  ho2 <- doe_htc_order(bbd, htc = "B", max_wp_size = 3, seed = 1)
  expect_true(all(table(ho2$doe[[1]]$Whole_Plot) <= 3))
})

# ---------------------------------------------------------------------------------------------
# Design evaluation
# ---------------------------------------------------------------------------------------------
test_that("VIFs are 1 for an orthogonal 2^3 design and aliasing is reported", {
  ff <- quiet(doe_ffd(levels = 2, factors = 3, fnames = c("P", "T", "F"),
                      flims = list(c(100, 300), c(35, 65), c(2, 4)), randomize = FALSE))
  ev <- doe_evaluate(ff, model = "interaction")
  expect_equal(ev$vif$VIF, rep(1, 6))
  expect_equal(ev$leverage$Leverage, rep(7 / 8, 8))
  expect_equal(ev$efficiency$Value[ev$efficiency$Metric == "D-efficiency (%)"], 100)
  expect_equal(ev$efficiency$Value[ev$efficiency$Metric == "Condition number"], 1, tolerance = 1e-8)
  expect_s3_class(ev$plot, "ggplot")
  expect_true(all(diff(ev$fds$SPV) >= 0))
  # Quadratic terms are aliased with the intercept in a two-level design
  expect_warning(evq <- doe_evaluate(ff, model = "quadratic"), "Aliased")
  expect_length(evq$aliasing, 3)
  expect_match(evq$aliasing[1], "AA = Intercept")
  # A CCD supports the full quadratic model
  ccd <- quiet(doe_ccd(design = "CCC", levels = 5, factors = 3, cpts = 6, fnames = c("P", "T", "F"),
                       flims = list(c(100, 300), c(35, 65), c(2, 4)), randomize = FALSE))
  evc <- doe_evaluate(ccd, model = "quadratic", region = "sphere")
  expect_length(evc$aliasing, 0)
  expect_equal(evc$n_params, 10)
})

# ---------------------------------------------------------------------------------------------
# Type II sums of squares
# ---------------------------------------------------------------------------------------------
test_that("Type II SS equal Type I for an orthogonal balanced design and differ for an unbalanced one", {
  ff <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1))
  d <- rbind(ff, ff)
  d$Actual_Order <- seq_len(nrow(d))
  set.seed(5)
  d$Yield <- 10 + 2 * d$A - d$B + 0.7 * d$C + 0.8 * d$A * d$B + rnorm(nrow(d), sd = 0.3)
  r1 <- quiet(doe_analyze(d, resp_var = "Yield", time_var = "Actual_Order", mod_order = 1.5, trim_method = "none", verbose = FALSE, ss_type = "I"))
  r2 <- quiet(doe_analyze(d, resp_var = "Yield", time_var = "Actual_Order", mod_order = 1.5, trim_method = "none", verbose = FALSE, ss_type = "II"))
  expect_equal(r1$results$initial$Model_Results$Sum_Sq_ANOVA, r2$results$initial$Model_Results$Sum_Sq_ANOVA, tolerance = 1e-10)
  expect_equal(r2$results$initial$Model_Metrics$SS_Type, "II")
  expect_equal(r1$results$initial$Model_Metrics$SS_Type, "I")

  # Unbalanced 2^2 with interaction
  u <- data.frame(A = c(-1, -1, -1, 1, -1, -1, 1, 1, 1, 1), B = c(-1, -1, -1, -1, 1, 1, 1, 1, 1, 1))
  u$Actual_Order <- seq_len(nrow(u))
  set.seed(9)
  u$Yield <- 5 + 2 * u$A + u$B + 0.5 * u$A * u$B + rnorm(nrow(u), sd = 0.3)
  u1 <- quiet(doe_analyze(u, resp_var = "Yield", time_var = "Actual_Order", mod_order = 1.5, trim_method = "none", verbose = FALSE, ss_type = "I"))
  u2 <- quiet(doe_analyze(u, resp_var = "Yield", time_var = "Actual_Order", mod_order = 1.5, trim_method = "none", verbose = FALSE, ss_type = "II"))
  s1 <- setNames(u1$results$initial$Model_Results$Sum_Sq_ANOVA, u1$results$initial$Model_Results$Term)
  s2 <- setNames(u2$results$initial$Model_Results$Sum_Sq_ANOVA, u2$results$initial$Model_Results$Term)
  # Manual Type II: A adjusted for B (not for AB), B adjusted for A, AB adjusted for both
  rss <- function(f) sum(resid(lm(f, data = u))^2)
  expect_equal(unname(s2["A"]), rss(Yield ~ B) - rss(Yield ~ A + B), tolerance = 1e-8)
  expect_equal(unname(s2["B"]), rss(Yield ~ A) - rss(Yield ~ A + B), tolerance = 1e-8)
  expect_equal(unname(s2["AB"]), rss(Yield ~ A + B) - rss(Yield ~ A * B), tolerance = 1e-8)
  # Expected direction: the first term differs (Type I = unadjusted SS(A)), the last term (AB) is identical
  expect_false(isTRUE(all.equal(unname(s1["A"]), unname(s2["A"]))))
  expect_equal(unname(s1["AB"]), unname(s2["AB"]), tolerance = 1e-8)
  expect_equal(unname(s1["A"]), rss(Yield ~ 1) - rss(Yield ~ A), tolerance = 1e-8)
  if (requireNamespace("car", quietly = TRUE)) {
    car_anova <- getExportedValue("car", "Anova")
    ca <- car_anova(lm(Yield ~ A * B, data = u), type = 2)
    expect_equal(unname(s2[c("A", "B", "AB")]), ca[c("A", "B", "A:B"), "Sum Sq"], tolerance = 1e-8)
  }
})

# ---------------------------------------------------------------------------------------------
# Box-Cox
# ---------------------------------------------------------------------------------------------
test_that("Box-Cox recovers lambda ~ 0 for log-normal data and back-transforms predictions", {
  g <- expand.grid(A = c(-1, 0, 1), B = c(-1, 0, 1))
  d <- do.call(rbind, rep(list(g), 3))
  d$Actual_Order <- seq_len(nrow(d))
  set.seed(21)
  d$Yield <- exp(2 + 1.0 * d$A + 0.8 * d$B + rnorm(nrow(d), sd = 0.15))
  r <- quiet(doe_analyze(d, resp_var = "Yield", time_var = "Actual_Order", mod_order = 1, trim_method = "none",
                         verbose = FALSE, boxcox = TRUE))
  bc <- r$results$final$Model_Metrics$BoxCox
  expect_lt(abs(bc$lambda_hat), 0.25)
  expect_true(bc$ci[1] <= 0 && bc$ci[2] >= 0)
  expect_equal(bc$lambda, 0)
  expect_true(bc$transformed)
  expect_equal(unname(coef(r$models$final)[c("A", "B")]), c(1, 0.8), tolerance = 0.1)
  expect_match(r$results$final$Misc$Equation[["coded_bt"]], "^exp\\(")
  pr <- quiet(predict_doe(r, c(A = 0.5, B = -0.5), coded = TRUE, interval = "both"))
  pf <- pr$summary$final
  expect_equal(pf$Yield, exp(pf$Yield_transformed))
  expect_true(pf$CI_lower < pf$Yield && pf$Yield < pf$CI_upper)
  # Untransformed (normal) data: lambda = 1 is kept
  set.seed(22)
  d$Y2 <- 50 + 3 * d$A + 2 * d$B + rnorm(nrow(d), sd = 0.5)
  r2 <- quiet(doe_analyze(d, resp_var = "Y2", time_var = "Actual_Order", mod_order = 1, trim_method = "none",
                          verbose = FALSE, boxcox = "auto"))
  expect_false(r2$results$final$Model_Metrics$BoxCox$transformed)
  expect_null(r2$models$final$boxcox_lambda)
  # A fixed lambda, and the default leaves the results untouched
  r3 <- quiet(doe_analyze(d, resp_var = "Yield", time_var = "Actual_Order", mod_order = 1, trim_method = "none",
                          verbose = FALSE, boxcox = 0.5))
  expect_equal(r3$results$final$Model_Metrics$BoxCox$lambda, 0.5)
  r0 <- quiet(doe_analyze(d, resp_var = "Yield", time_var = "Actual_Order", mod_order = 1, trim_method = "none", verbose = FALSE))
  expect_null(r0$results$final$Model_Metrics$BoxCox)
  expect_named(r0, c("models", "results", "plots", "statements", "call"))
  expect_error(quiet(doe_analyze(transform(d, Yield = Yield - 100), resp_var = "Yield", time_var = "Actual_Order",
                                 mod_order = 1, verbose = FALSE, boxcox = TRUE)), "strictly positive")
})

# ---------------------------------------------------------------------------------------------
# Weighted desirability
# ---------------------------------------------------------------------------------------------
test_that("importance-weighted desirability: equal weights give the current (unweighted) result", {
  doe_lst1 <- load_internal("doe_lst1")
  args <- list(mods = doe_lst1,
               dsrng = list(CarnosicAcid_mgg = c(0, 150), Carnosol_mgg = c(0, 65), ExtYield = c(1, 7)),
               frng = list(B = c(40, 60), A = c(10, 30), C = c(1, 3)), obj = c("max", "max", "max"),
               dtype = "uncoded", wts = rep(1, 3), spts = c(6, 2), modbase = "final", optmet = "optim",
               kmed = NA, export = "none", silent = TRUE, seed = 7)
  r_def <- quiet(do.call(doe_desir, args))
  r_eq <- quiet(do.call(doe_desir, c(args, list(importance = c(1, 1, 1)))))
  expect_identical(r_def$orig_data, r_eq$orig_data)
  expect_identical(r_def$output_data, r_eq$output_data)
  # Unweighted geometric mean on the design points
  od <- r_def$orig_data
  dcols <- intersect(paste0("di_", r_def$response_lims$name), colnames(od))
  expect_equal(od$DO, unname(apply(od[, dcols], 1, function(v) prod(v)^(1 / length(v)))))
  expect_equal(r_def$response_lims$importance, c(1, 1, 1))
  # Unequal importances: D = prod(d_i^w_i)^(1/sum w)
  imp <- c(3, 1, 1)
  r_w <- quiet(do.call(doe_desir, c(args, list(importance = imp))))
  w <- imp[match(r_w$response_lims$name, names(args$dsrng))]
  expect_equal(r_w$orig_data$DO, unname(apply(r_w$orig_data[, dcols], 1, function(v) prod(v^w)^(1 / sum(w)))))
  expect_false(isTRUE(all.equal(r_w$orig_data$DO, od$DO)))
  expect_equal(supeRcrit:::desir_opt(c(0, 0.5), c("x[1]", "x[2]"), list(a = c(-1, 1), b = c(-1, 1)),
                                     list(1, 1), c("max", "max"), opt = "none", imp = c(2, 1))$do,
               (0.5^2 * 0.75)^(1 / 3))
  expect_error(quiet(do.call(doe_desir, c(args, list(importance = c(1, -1, 1))))), "positive")
})

# ---------------------------------------------------------------------------------------------
# Taguchi S/N
# ---------------------------------------------------------------------------------------------
test_that("Taguchi S/N ratios match hand-computed values", {
  d <- data.frame(A = c(1, 1, 2, 2), B = c(1, 2, 1, 2), Y1 = c(2, 3, 5, 4), Y2 = c(4, 3, 7, 6))
  sl <- doe_taguchi_sn(d, factors = c("A", "B"), responses = c("Y1", "Y2"), type = "larger")
  ss <- doe_taguchi_sn(d, factors = c("A", "B"), responses = c("Y1", "Y2"), type = "smaller")
  sn <- suppressWarnings(doe_taguchi_sn(d, factors = c("A", "B"), responses = c("Y1", "Y2"), type = "nominal"))
  # Run 1: y = (2, 4)
  expect_equal(sl$sn$SN[1], -10 * log10((1 / 4 + 1 / 16) / 2))
  expect_equal(sl$sn$SN[1], 8.0618, tolerance = 1e-4)
  expect_equal(ss$sn$SN[1], -10 * log10((4 + 16) / 2))
  expect_equal(ss$sn$SN[1], -10)
  expect_equal(sn$sn$SN[1], 10 * log10(3^2 / 2))
  expect_equal(sn$sn$SN[1], 6.5321, tolerance = 1e-4)
  expect_true(is.infinite(sn$sn$SN[2]))   # zero replicate variance
  # Main effects: mean S/N per level, best level, delta and rank
  me <- sl$main_effects
  expect_equal(me$Mean_SN[me$Factor == "A" & me$Level == "1"], mean(sl$sn$SN[1:2]))
  expect_equal(unname(sl$best_levels["A"]), "2")
  rt <- sl$response_table
  expect_equal(rt$Delta[rt$Factor == "A"], abs(mean(sl$sn$SN[3:4]) - mean(sl$sn$SN[1:2])))
  expect_equal(rt$Rank[rt$Factor == "A"], 1)
  expect_s3_class(sl$plot, "ggplot")
  expect_error(doe_taguchi_sn(d, c("A", "B"), "Y1", type = "nominal"), "at least 2 replicates")
})
