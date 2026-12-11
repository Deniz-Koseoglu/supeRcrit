#Regression tests for DOE design generation, analysis, and desirability fixes

#Runs an expression with console output suppressed
quiet <- function(expr) {
  sink(nullfile())
  on.exit(sink())
  force(expr)
}

#A 2^(3-1) fractional factorial (C = AB) with 3 center points and uncoded equivalents of A and B
#(uncoded columns must not be single capital letters, which denote coded factors)
frfd_data <- function() {
  df <- data.frame(Order = 1:7,
                   A = c(-1, 1, -1, 1, 0, 0, 0),
                   B = c(-1, -1, 1, 1, 0, 0, 0))
  df[,"C"] <- df[,"A"] * df[,"B"]
  df[,"P_bar"] <- 200 + 100 * df[,"A"]
  df[,"T_degC"] <- 50 + 15 * df[,"B"]
  noise <- c(0.01, -0.02, 0.015, -0.005, 0, 0.01, -0.01)
  df[,"y"] <- 1 + 0.01 * df[,"P_bar"] + 0.1 * df[,"T_degC"] + noise
  df
}

test_that("2-level designs without center points span the full factor range", {
  #Corner runs such as (+1,-1) sum to zero but are not center points
  res <- quiet(doe_ffd(levels = 2, factors = 2, cpts = 0, fnames = c("P", "T"),
                       flims = list(c(100, 300), c(35, 65)), randomize = FALSE))
  df <- res[["doe"]][[1]]
  expect_equal(sort(unique(df[,"A_P"])), c(100, 300))
  expect_equal(sort(unique(df[,"B_T"])), c(35, 65))
  expect_equal(unname(df[,"A_P"]), 200 + 100 * df[,"A"])

  res4 <- quiet(doe_ffd(levels = 2, factors = 4, cpts = 0, fnames = c("P", "T", "F", "S"),
                        flims = list(c(100, 300), c(35, 65), c(2, 4), c(0, 10)), randomize = FALSE))
  expect_equal(sort(unique(res4[["doe"]][[1]][,"D_S"])), c(0, 10))

  frfd <- quiet(doe_frfd(factors = 4, p = 1, cpts = 0, fnames = c("P", "T", "F", "S"),
                         flims = list(c(100, 300), c(35, 65), c(2, 4), c(0, 10)), randomize = FALSE))
  expect_equal(sort(unique(frfd[["doe"]][[1]][,"A_P"])), c(100, 300))

  #Center points still add the midpoint level
  resc <- quiet(doe_ffd(levels = 2, factors = 2, cpts = 2, fnames = c("P", "T"),
                        flims = list(c(100, 300), c(35, 65)), randomize = FALSE))
  expect_equal(sort(unique(resc[["doe"]][[1]][,"A_P"])), c(100, 200, 300))
})

test_that("CCF designs use the 2-level corner points as their factorial portion", {
  for(k in 2:4) {
    res <- quiet(doe_ccd(design = "CCF", levels = 3, factors = k, cpts = 0,
                         fnames = paste0("F", seq_len(k)), flims = rep(list(c(10, 30)), k), randomize = FALSE))
    df <- res[["doe"]][[1]]
    coded <- as.matrix(df[,LETTERS[seq_len(k)], drop = FALSE])
    expect_equal(nrow(df), 2^k + 2*k)
    corners <- coded[rowSums(abs(coded) == 1) == k, , drop = FALSE]
    expect_equal(nrow(unique(corners)), 2^k)
    #Every remaining run is a face-centered star point (one factor at +/-1, the rest at 0)
    stars <- coded[rowSums(abs(coded) == 1) != k, , drop = FALSE]
    expect_equal(nrow(stars), 2*k)
    expect_true(all(rowSums(abs(stars)) == 1))
    expect_equal(sort(unique(df[,paste0("A_F1")])), c(10, 20, 30))
  }
})

test_that("Design generators export to an existing directory", {
  expath <- tempfile("doe_export_")
  dir.create(expath)
  on.exit(unlink(expath, recursive = TRUE))
  expect_no_error(res <- quiet(doe_ffd(levels = 2, factors = 3, cpts = 0, fnames = c("P", "T", "F"),
                                       flims = list(c(100, 300), c(35, 65), c(2, 4)), export = expath)))
  expect_named(res, c("doe", "description"))
  fls <- list.files(expath, pattern = "\\.tab$")
  expect_length(fls, 1)
  #The file is named after the design and starts with the design description
  expect_true(startsWith(fls, "FFD_2sup3_ResV"))
  expect_equal(readLines(file.path(expath, fls), n = 1), res[["description"]])
})

test_that("doe_frfd accepts a custom aliasing vector of length 2 and rejects 2 factors", {
  fnames <- c("P", "T", "F", "S", "D")
  flims <- list(c(100, 300), c(35, 65), c(2, 4), c(90, 240), c(0.2, 1))
  expect_no_error(cust <- quiet(doe_frfd(factors = 5, p = 2, aliasing = c("AB", "AC"), fnames = fnames,
                                         flims = flims, randomize = FALSE)))
  def <- quiet(doe_frfd(factors = 5, p = 2, aliasing = "default", fnames = fnames, flims = flims, randomize = FALSE))
  expect_equal(cust[["doe"]][[1]], def[["doe"]][[1]])
  expect_error(quiet(doe_frfd(factors = 2, p = 1, fnames = c("P", "T"), flims = list(c(100, 300), c(35, 65)))),
               "3 to 5 factors")
})

test_that("doe_build removes aliased interaction terms instead of looping forever", {
  df <- frfd_data()
  prepres <- doe_prep(df, "Order", "y", mod_order = 1.5)
  #The time limit turns a non-terminating loop into an error
  setTimeLimit(elapsed = 30, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf, transient = FALSE))
  expect_no_error(res <- supeRcrit:::doe_build(prepres[["minput_df"]], "y", prepres[["all_effs"]]))
  setTimeLimit(elapsed = Inf, transient = FALSE)
  expect_false(anyNA(res[["model"]][["coefficients"]]))
  expect_setequal(res[["est_effs"]][,"data"], c("A", "B", "C"))
  expect_setequal(res[["inest_effs"]][,"data"], c("AB", "AC", "BC"))
})

test_that("doe_hrp adds every missing parent main effect", {
  effs <- twoway(c("A", "B", "C"), 2)

  #Surviving main effects outnumber the letters of higher-order terms
  res <- supeRcrit:::doe_hrp(effs[effs[,"data"] %in% c("A", "C", "BB"),])
  expect_equal(res[["added_effs"]][,"data"], "B")
  expect_equal(res[["new_effs"]][,"data"], c("A", "B", "C", "BB"))

  #Tie between both sets
  res <- supeRcrit:::doe_hrp(effs[effs[,"data"] %in% c("A", "C", "AB"),])
  expect_equal(res[["new_effs"]][,"data"], c("A", "B", "C", "AB"))

  #No main effects survive at all
  res <- supeRcrit:::doe_hrp(effs[effs[,"data"] %in% c("AB", "BB"),])
  expect_setequal(res[["added_effs"]][,"data"], c("A", "B"))
  expect_equal(res[["new_effs"]][seq_len(2),"data"], c("A", "B"))
  expect_setequal(res[["new_effs"]][,"data"], c("A", "B", "AB", "BB"))

  #A model which already obeys the hierarchy is left unchanged
  res <- supeRcrit:::doe_hrp(effs[effs[,"data"] %in% c("A", "B", "AB"),])
  expect_equal(nrow(res[["added_effs"]]), 0)
  expect_equal(res[["new_effs"]][,"data"], c("A", "B", "AB"))
})

test_that("doe_insig keeps the full model when trim_method is 'none'", {
  df <- frfd_data()
  prepres <- doe_prep(df, "Order", "y", mod_order = 1)
  mod <- supeRcrit:::doe_build(prepres[["minput_df"]], "y", prepres[["all_effs"]])[["model"]]
  expect_no_error(res <- supeRcrit:::doe_insig(mod, c("A", "B", "C"), "y", trim_method = "none"))
  expect_equal(res[["signif"]][,"data"], c("A", "B", "C"))
  expect_equal(nrow(res[["removed_step"]]), 0)
  expect_equal(nrow(res[["removed_p"]]), 0)
  expect_error(supeRcrit:::doe_insig(mod, c("A", "B", "C"), "y", trim_method = "other"), "trim_method")
})

test_that("doe_optim searches the factor ranges the model was fitted on", {
  df <- frfd_data()[,c("Order", "A", "B", "P_bar", "T_degC", "y")]

  #Model fitted on UNCODED factors: the response increases with both, so the extremes sit at the real-unit bounds
  prepres <- doe_prep(df, "Order", "y", uc_facs = c("P_bar", "T_degC"), which_facs = "uncoded", mod_order = 1)
  mod <- supeRcrit:::doe_build(prepres[["minput_df"]], "y", prepres[["all_effs"]], uc_facs = c("P_bar", "T_degC"))[["model"]]
  opt <- supeRcrit:::doe_optim(mod, df, "y", prepres[["all_effs"]], c("A", "B"), c("P_bar", "T_degC"))[["tradopt"]]
  expect_equal(unname(unlist(opt[["coded"]][1, c("A", "B")])), c(100, 35), tolerance = 1e-3)
  expect_equal(unname(unlist(opt[["coded"]][2, c("A", "B")])), c(300, 65), tolerance = 1e-3)
  expect_equal(opt[["coded"]][2, "y"], 1 + 0.01 * 300 + 0.1 * 65, tolerance = 0.02)
  #Values in model units are not decoded a second time
  expect_null(opt[["decoded"]])

  #Model fitted on CODED factors: unchanged behaviour, including decoding
  prepres <- doe_prep(df, "Order", "y", uc_facs = c("P_bar", "T_degC"), which_facs = "coded", mod_order = 1)
  mod <- supeRcrit:::doe_build(prepres[["minput_df"]], "y", prepres[["all_effs"]], uc_facs = c("P_bar", "T_degC"))[["model"]]
  opt <- supeRcrit:::doe_optim(mod, df, "y", prepres[["all_effs"]], c("A", "B"), c("P_bar", "T_degC"))[["tradopt"]]
  expect_equal(unname(unlist(opt[["coded"]][2, c("A", "B")])), c(1, 1), tolerance = 1e-3)
  expect_equal(unname(unlist(opt[["decoded"]][2, c("P_bar", "T_degC")])), c(300, 65), tolerance = 1e-3)
})

test_that("Pareto plot colours and legend labels follow the effect sign", {
  skip_if_not_installed("ggplot2", "3.5.0")
  df <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1), D = c(-1, 1))
  noise <- rep(c(0.01, -0.02, 0.015, -0.005), 4)
  codenames <- data.frame(data = LETTERS[1:4], formula = LETTERS[1:4], label = LETTERS[1:4])
  bar_fills <- function(plt) toupper(ggplot2::layer_data(plt, 1)[["fill"]])

  #Mixed signs: A and C positive, B and D negative
  df[,"y"] <- 10 + 3*df[,"A"] - 2*df[,"B"] + 1*df[,"C"] - 0.5*df[,"D"] + noise
  mod <- lm(y ~ A + B + C + D, data = df)
  mod[["codenames"]] <- codenames
  plt <- supeRcrit:::doe_pareto(mod)[[1]]
  guide <- ggplot2::get_guide_data(plt, "fill")
  expect_equal(guide[[".label"]][toupper(guide[["fill"]]) == "#00BFC4"], "Positive")
  expect_equal(guide[[".label"]][toupper(guide[["fill"]]) == "#F8766D"], "Negative")
  expect_equal(sort(bar_fills(plt)), c("#00BFC4", "#00BFC4", "#F8766D", "#F8766D"))

  #All effects negative: every bar takes the 'negative' colour
  df[,"y"] <- 10 - 3*df[,"A"] - 2*df[,"B"] - 1*df[,"C"] - 0.5*df[,"D"] + noise
  mod <- lm(y ~ A + B + C + D, data = df)
  mod[["codenames"]] <- codenames
  plt <- supeRcrit:::doe_pareto(mod)[[1]]
  expect_true(all(bar_fills(plt) == "#F8766D"))
})

test_that("doe_analyze runs with trim_method = 'none' and predict_doe matches factors by name", {
  skip_on_cran()
  res <- quiet(doe_analyze(doe = doex[["ccd3"]][["data"]],
                           uc_facs = c("P_bar", "T_degC", "EtOH_gmin"),
                           resp_var = "ExtYield",
                           time_var = "Actual_Order",
                           mod_order = 2,
                           trim_method = "none",
                           which_facs = "coded",
                           verbose = FALSE))
  expect_named(res, c("models", "results", "plots", "statements", "call"))
  #Nothing is trimmed, so the final model keeps all terms of the initial one
  expect_equal(names(coef(res[["models"]][["final"]])), names(coef(res[["models"]][["initial"]])))

  ordered <- quiet(predict_doe(res, newdata = c(A = -0.67, B = 0, C = 0.67), coded = TRUE))
  shuffled <- quiet(predict_doe(res, newdata = c(C = 0.67, A = -0.67, B = 0), coded = TRUE))
  expect_equal(unname(unlist(shuffled[["predictions"]])), unname(unlist(ordered[["predictions"]])))
  expect_equal(shuffled[["summary"]], ordered[["summary"]])

  #The prediction is that of the underlying model at the named point
  direct <- predict(res[["models"]][["final"]], newdata = data.frame(A = -0.67, B = 0, C = 0.67))
  expect_equal(unname(shuffled[["predictions"]][["final"]]), unname(direct))

  #Uncoded data in a different column order
  uc_ordered <- quiet(predict_doe(res, newdata = c(P_bar = 200, T_degC = 50, EtOH_gmin = 4), coded = FALSE))
  uc_shuffled <- quiet(predict_doe(res, newdata = c(EtOH_gmin = 4, P_bar = 200, T_degC = 50), coded = FALSE))
  expect_equal(uc_shuffled[["summary"]], uc_ordered[["summary"]])

  #A subset of the model factors is rejected with a clear message
  expect_error(quiet(predict_doe(res, newdata = c(B = 0.5), coded = TRUE)), "all model factors")
})

test_that("doe_desir fills missing factor ranges and optimizes the models chosen in 'modbase'", {
  skip_on_cran()
  doe_lst1 <- load_internal("doe_lst1")

  #Only factor A is given a range; B and C fall back to their full ranges
  expect_no_error(
    res <- quiet(doe_desir(mods = doe_lst1,
                           dsrng = list(CarnosicAcid_mgg = c(0, 150), Carnosol_mgg = c(0, 65), ExtYield = c(1, 7)),
                           frng = list(A = c(10, 30)),
                           obj = c("max", "max", "max"),
                           dtype = "uncoded",
                           wts = rep(1, 3),
                           spts = c(4, 2),
                           modbase = "initial",
                           optmet = "optim",
                           kmed = NA,
                           export = "none",
                           silent = TRUE))
  )

  #Reported responses are those of the INITIAL model equations at the optimized coded factor values
  out <- res[["output_data"]]
  cdt <- doe_lst1[[1]][["models"]][["initial"]][["codenames"]][,"data"]
  cfacs <- sort(cdt[nchar(cdt) == 1])
  for(i in seq_along(doe_lst1)) {
    resp <- doe_lst1[[i]][["results"]][["initial"]][["Misc"]][["Response"]]
    ok <- stats::complete.cases(out[,c(cfacs, resp)])
    expect_true(any(ok))
    eq <- unname(get_meq(doe_lst1[[i]], mtype = "initial", eqtype = "coded"))
    pred <- apply(as.matrix(out[ok, cfacs, drop = FALSE]), 1, function(x) eval(parse(text = eq)))
    expect_equal(unname(out[ok, resp]), unname(pred), tolerance = 1e-6)
  }
})
