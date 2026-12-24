#Response-surface tools: PRESS / predicted R2 / Adequate Precision, prediction intervals, doe_surface, doe_overlay

.surf_fit <- function(d = doex[["ccd3"]][["data"]], resp = "ExtYield", mod_order = 2, trim = "both") {
  out <- NULL
  utils::capture.output(out <- suppressWarnings(doe_analyze(doe = d, uc_facs = c("P_bar", "T_degC", "EtOH_gmin"),
                                                            resp_var = resp, time_var = "Actual_Order", mod_order = mod_order,
                                                            trim_method = trim, verbose = FALSE)))
  out
}

test_that("PRESS, predicted R2 and Adequate Precision match a manual hat-matrix computation", {
  res <- .surf_fit()
  for(m in c("initial", "final")) {
    mod <- res$models[[m]]
    mm <- res$results[[m]]$Model_Metrics
    X <- stats::model.matrix(mod)
    y <- stats::model.response(stats::model.frame(mod))
    H <- X %*% solve(crossprod(X)) %*% t(X)
    h <- diag(H)
    e <- as.vector(y - H %*% y)
    press <- sum((e / (1 - h))^2)
    expect_equal(mm$PRESS, press, tolerance = 1e-8)
    expect_equal(mm$Pred_R2, 1 - press / sum((y - mean(y))^2), tolerance = 1e-8)
    n <- nrow(X); p <- ncol(X)
    mse <- sum(e^2) / (n - p)
    yhat <- as.vector(H %*% y)
    expect_equal(mm$Adeq_Precision, (max(yhat) - min(yhat)) / sqrt(p * mse / n), tolerance = 1e-8)
    expect_lt(mm$Pred_R2, mm$R2)
    #Existing fields remain in place
    expect_true(all(c("Order", "R2", "Adj_R2", "Residual_Stnd_Error", "F_Statistic", "F_DOF_1", "F_DOF_2",
                      "LoF_Pvalue", "Trad_Opt") %in% names(mm)))
  }
  #Saturated / perfect-leverage models give NA rather than an error
  expect_true(is.na(doe_press(stats::lm(y ~ x, data = data.frame(x = 1:2, y = c(1, 3))))$PRESS))
})

test_that("predict_doe interval columns equal stats::predict.lm and the default output is unchanged", {
  res <- .surf_fit()
  nd <- data.frame(A = c(-0.5, 0, 1), B = c(0, 0.3, -1), C = c(0.2, 0, 1))
  utils::capture.output(p0 <- predict_doe(res, newdata = nd, coded = TRUE))
  expect_named(p0, c("summary", "predictions"))
  expect_equal(ncol(p0$summary$final), 3 + 3 + 1)
  utils::capture.output(pb <- predict_doe(res, newdata = nd, coded = TRUE, interval = "both", level = 0.9))
  expect_named(pb, c("summary", "predictions", "intervals"))
  for(m in c("initial", "final")) {
    ci <- stats::predict(res$models[[m]], newdata = nd, interval = "confidence", level = 0.9)
    pi <- stats::predict(res$models[[m]], newdata = nd, interval = "prediction", level = 0.9)
    s <- pb$summary[[m]]
    expect_equal(s$ExtYield, unname(ci[, "fit"]))
    expect_equal(s$CI_lower, unname(ci[, "lwr"]))
    expect_equal(s$CI_upper, unname(ci[, "upr"]))
    expect_equal(s$PI_lower, unname(pi[, "lwr"]))
    expect_equal(s$PI_upper, unname(pi[, "upr"]))
    expect_equal(unname(pb$predictions[[m]]), unname(p0$predictions[[m]]))
  }
  utils::capture.output(pc <- predict_doe(res, newdata = nd, coded = TRUE, interval = "confidence"))
  expect_true(all(c("CI_lower", "CI_upper") %in% names(pc$summary$final)))
  expect_false(any(c("PI_lower", "PI_upper") %in% names(pc$summary$final)))
})

test_that("doe_surface grid matches predict() and handles held values in coded or real units", {
  res <- .surf_fit()
  mod <- res$models$final
  srf <- doe_surface(res, x = "A", y = "B", resolution = 11, interval = "confidence")
  expect_s3_class(srf$plot, "ggplot")
  g <- srf$grid
  expect_equal(nrow(g), 121)
  expect_true(all(c("A", "B", "C", "P_bar", "T_degC", "EtOH_gmin", "fit", "lwr", "upr") %in% names(g)))
  expect_true(all(g$C == 0))
  expect_true(all(g$EtOH_gmin == 6))
  #The centre point of the grid is the design centre
  ctr <- g[abs(g$A) < 1e-12 & abs(g$B) < 1e-12, ]
  expect_equal(nrow(ctr), 1)
  expect_equal(ctr$fit, unname(stats::predict(mod, newdata = data.frame(A = 0, B = 0, C = 0))))
  expect_equal(ctr$P_bar, 200)
  expect_equal(ctr$T_degC, 50)
  #Every grid point equals predict() (including the confidence limits)
  pr <- stats::predict(mod, newdata = g[, c("A", "B", "C")], interval = "confidence")
  expect_equal(g$fit, unname(pr[, "fit"]))
  expect_equal(g$lwr, unname(pr[, "lwr"]))
  expect_equal(g$upr, unname(pr[, "upr"]))
  #Held value given in real units (EtOH_gmin = 9 -> C = 1) is equivalent to the coded one
  s_real <- doe_surface(res, x = "P_bar", y = "T_degC", hold = c(EtOH_gmin = 9), resolution = 7)
  s_cod <- doe_surface(res, x = "A", y = "B", hold = c(C = 1), resolution = 7)
  expect_equal(s_real$grid$fit, s_cod$grid$fit)
  expect_true(all(abs(s_real$grid$C - 1) < 1e-12))
  expect_true(all(is.na(s_real$grid$lwr)))
  #Stationary point and held-level summary
  expect_true(is.list(srf$stationary))
  expect_equal(srf$hold$code, "C")
  expect_error(doe_surface(res, x = "A", y = "A"), "differ")
  expect_error(doe_surface(res, x = "Z"), "not found")
  #Plot renders without error
  expect_silent(invisible(ggplot2::ggplot_build(srf$plot)))
})

test_that("doe_overlay flags the feasible region correctly", {
  d <- doex[["ccd3"]][["data"]]
  d$Cost <- 2 + 0.01 * d$P_bar + 0.2 * d$EtOH_gmin   #exactly linear in the factors
  r1 <- .surf_fit(d)
  r2 <- .surf_fit(d, resp = "Cost", mod_order = 1, trim = "none")
  ov <- doe_overlay(list(r1, r2), limits = list(ExtYield = c(6, NA), Cost = c(NA, 5)),
                    x = "P_bar", y = "EtOH_gmin", resolution = 15)
  g <- ov$grid
  expect_true(all(c("ExtYield", "Cost", "ok_ExtYield", "ok_Cost", "feasible") %in% names(g)))
  #Cost is exactly linear: check the fitted values and the flags directly
  expect_equal(g$Cost, 2 + 0.01 * g$P_bar + 0.2 * g$EtOH_gmin, tolerance = 1e-8)
  expect_identical(g$ok_Cost, g$Cost <= 5)
  expect_identical(g$ok_ExtYield, g$ExtYield >= 6)
  expect_identical(g$feasible, g$ok_ExtYield & g$ok_Cost)
  expect_true(any(g$feasible) && !all(g$feasible))
  expect_equal(ov$feasible_fraction, mean(g$feasible))
  expect_s3_class(ov$plot, "ggplot")
  expect_silent(invisible(ggplot2::ggplot_build(ov$plot)))
  #Unnamed limits are taken in input order; bad names are rejected
  ov2 <- doe_overlay(list(r1, r2), limits = list(c(6, NA), c(NA, 5)), x = "P_bar", y = "EtOH_gmin", resolution = 15)
  expect_identical(ov2$grid$feasible, g$feasible)
  expect_error(doe_overlay(list(r1, r2), limits = list(Foo = c(1, 2))), "Unrecognised")
})

test_that("doe_desir_surface evaluates overall desirability around the optimum", {
  doe_lst1 <- load_internal("doe_lst1")
  utils::capture.output(des <- suppressWarnings(doe_desir(doe_lst1, dsrng = list(CarnosicAcid_mgg = c(0, 150), Carnosol_mgg = c(0, 65), ExtYield = c(1, 7)),
                                                          obj = c("max", "max", "max"), spts = c(20, 5), optmet = "optim", silent = TRUE, seed = 1)))
  ds <- doe_desir_surface(doe_lst1, des, resolution = 9)
  g <- ds$grid
  expect_true(all(g$DO >= 0 & g$DO <= 1))
  #DO is the geometric mean of the individual desirabilities
  dcols <- grep("^di_", names(g), value = TRUE)
  expect_equal(g$DO, apply(g[, dcols], 1, function(v) prod(v)^(1 / length(v))))
  expect_s3_class(ds$plot, "ggplot")
  expect_true(is.list(ds$optimum))
})

test_that("surfaces and predictions agree between coded- and uncoded-scale models, and work without uncoded names", {
  d <- doex[["ccd3"]][["data"]]
  fit <- function(...) { out <- NULL; utils::capture.output(out <- suppressWarnings(doe_analyze(doe = d, resp_var = "ExtYield",
                                                                                               time_var = "Actual_Order", verbose = FALSE, ...))); out }
  rc <- fit(uc_facs = c("P_bar", "T_degC", "EtOH_gmin"), mod_order = 2, trim_method = "none")
  ru <- fit(uc_facs = c("P_bar", "T_degC", "EtOH_gmin"), mod_order = 2, trim_method = "none", which_facs = "uncoded")
  expect_equal(doe_surface(ru, "P_bar", "T_degC", resolution = 9)$grid$fit,
               doe_surface(rc, "P_bar", "T_degC", resolution = 9)$grid$fit)
  nd <- c(P_bar = 250, T_degC = 45, EtOH_gmin = 7)
  utils::capture.output(pu <- predict_doe(ru, nd, interval = "confidence"))
  utils::capture.output(pc <- predict_doe(rc, nd, interval = "confidence"))
  expect_equal(pu$summary$final$ExtYield, pc$summary$final$ExtYield)
  expect_equal(pu$summary$final$CI_lower, pc$summary$final$CI_lower)
  #No uncoded factor names: coded axes
  rn <- fit(mod_order = 1.5)
  sn <- doe_surface(rn, resolution = 7)
  expect_equal(sn$plot$labels$x, "A (coded)")
  expect_equal(sn$grid$fit, unname(stats::predict(rn$models$final, newdata = sn$grid)))
})
