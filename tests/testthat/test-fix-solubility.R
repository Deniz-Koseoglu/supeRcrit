# Regression tests for the solubility-engine fixes (solub_optim / solubcomp / ocrsphi / csp).
# The engines are replaced by cheap stand-ins where only the bookkeeping around them is under test.

has_mock <- function() exists("local_mocked_bindings", envir = asNamespace("testthat"), inherits = FALSE)

# Stand-in for csp_solubility(): a constant y2, higher with a co-solvent.
fake_csp <- function(compound, T, P, cosolvent = NULL, x = 0, ...)
  rep(if (is.null(cosolvent) || !length(cosolvent)) 1e-3 else 2e-3, max(length(T), length(P)))

test_that("solubcomp carries a per-solute molar mass for the name-keyed EoS engines", {
  skip_if_not(has_mock(), "testthat::local_mocked_bindings not available")
  testthat::local_mocked_bindings(csp_solubility = fake_csp, .package = "supeRcrit")

  # a supplied `mw` column is used as given
  sols <- data.frame(name = "NAPHTHALENE", smiles = "c1ccc2ccccc2c1", mw = 128.17, stringsAsFactors = FALSE)
  cmp <- solubcomp(sols, cosolvent = c(ETHANOL = "CCO"), temp_C = 45, pres_bar = c(150, 200), x = 0.05,
                   draw = FALSE, silent = TRUE, engine = "csp")
  expect_equal(nrow(cmp$data), 2L)
  expect_equal(cmp$data$mw, rep(128.17, 2))
  expect_equal(cmp$data$Enhancement, rep(2, 2))

  # without it the mass comes from the SMILES (naphthalene C10H8 = 128.17 g/mol), not from the name
  skip_if_not_installed("rcdk")
  cmp2 <- solubcomp(sols[, c("name", "smiles")], cosolvent = c(ETHANOL = "CCO"), temp_C = 45,
                    pres_bar = 200, x = 0.05, draw = FALSE, silent = TRUE, engine = "csp")
  expect_true(all(is.finite(cmp2$data$mw)))
  expect_equal(cmp2$data$mw, rep(128.17, nrow(cmp2$data)), tolerance = 0.01)
})

test_that("the openCOSMO-RS-Phi resolver matches SMILES case-sensitively", {
  d <- list(profiles = list(Benzene = 1, Cyclohexane = 2),
            meta = data.frame(compound = c("Benzene", "Cyclohexane"),
                              smiles = c("c1ccccc1", "C1CCCCC1"), stringsAsFactors = FALSE))
  expect_identical(supeRcrit:::.ocrsphi_resolve("C1CCCCC1", d), "Cyclohexane")
  expect_identical(supeRcrit:::.ocrsphi_resolve("c1ccccc1", d), "Benzene")
  # names stay case-insensitive
  expect_identical(supeRcrit:::.ocrsphi_resolve("cyclohexane", d), "Cyclohexane")
  # an unknown SMILES does not fall onto a different-case neighbour
  expect_true(is.na(supeRcrit:::.ocrsphi_resolve("C1ccccc1", d)))
})

test_that("solub_optim (ocrsphi) resolves blend components by SMILES like single co-solvents", {
  skip_if_not(has_mock(), "testthat::local_mocked_bindings not available")
  known <- c("CCO", "CC(C)O")                       # the only identifiers the stand-in bundle knows
  seen <- new.env()
  testthat::local_mocked_bindings(
    .ocrsphi_resolve = function(cmp, d = NULL) if (!is.na(cmp) && cmp %in% known) cmp else NA_character_,
    ocrsphi_solubility = function(compound, T, P, cosolvent = NULL, x = 0, ...) {
      if (length(cosolvent) && !all(cosolvent %in% known))
        stop("Co-solvent is not in the openCOSMO-RS-Phi bundle.", call. = FALSE)
      if (length(cosolvent) > 1) seen$blend <- cosolvent
      rep(1e-3 * (1 + length(cosolvent)), max(length(T), length(P)))
    },
    blend_miscibility = function(components, ...) list(usable = TRUE),
    .package = "supeRcrit")

  # display keys that are NOT bundle names
  cs <- c(KeyA = "CCO", KeyB = "CC(C)O")
  res <- solub_optim("solute", cosolvents = cs, temp_C = 45, pres_bar = c(150, 200), x = 0.05,
                     engine = "ocrsphi", blend_top_n = 2, silent = TRUE,
                     blends = list(Manual = list(names = c("KeyA", "KeyB"), x = c(0.02, 0.03)),
                                   BySmiles = list(smiles = known, x = c(0.02, 0.03))))
  expect_true("KeyA + KeyB" %in% res$blend_names)
  expect_true(all(c("Manual", "BySmiles") %in% res$blend_names))
  expect_setequal(seen$blend, known)
  # 3-component blend value over the pure value in the stand-in: 3e-3 / 1e-3
  expect_equal(as.numeric(res$enhancement[["KeyA + KeyB"]]), rep(3, 2))

  # a component whose SMILES is not in the bundle falls back to its name
  known <- c("CCO", "Acetone")                      # the stand-ins read `known` from this frame
  r2 <- solub_optim("solute", cosolvents = c(Acetone = "CC(=O)C"), temp_C = 45, pres_bar = 200,
                    engine = "ocrsphi", silent = TRUE)
  expect_identical(names(r2$solubility), "Acetone")
})

test_that("an EoS blend without usable component identifiers is skipped with a warning", {
  skip_if_not(has_mock(), "testthat::local_mocked_bindings not available")
  testthat::local_mocked_bindings(csp_solubility = fake_csp, .package = "supeRcrit")
  bl <- list(Mix = list(smiles = c("CCO", "CC(C)=O"), x = c(0.03, 0.02)))
  expect_warning(
    res <- solub_optim("NAPHTHALENE", temp_C = 45, pres_bar = c(100, 200), engine = "csp",
                       blends = bl, silent = TRUE),
    "skipped")
  expect_false("Mix" %in% names(res$solubility))
  expect_length(res$blend_names, 0)

  # the name-keyed form still evaluates
  res2 <- solub_optim("NAPHTHALENE", temp_C = 45, pres_bar = 200, engine = "csp", silent = TRUE,
                      blends = list(Mix = list(names = c("ETHANOL", "ACETONE"), x = c(0.03, 0.02))))
  expect_identical(res2$blend_names, "Mix")
})

test_that("auto-blend screening is skipped when fewer than two co-solvents can be ranked", {
  skip_if_not(has_mock(), "testthat::local_mocked_bindings not available")
  # pure-CO2 baseline fails everywhere, co-solvent runs succeed: no in-domain point, nothing to rank
  testthat::local_mocked_bindings(
    csp_solubility = function(compound, T, P, cosolvent = NULL, x = 0, ...)
      rep(if (is.null(cosolvent) || !length(cosolvent)) NA_real_ else 2e-3, max(length(T), length(P))),
    .package = "supeRcrit")
  res <- NULL
  expect_no_error(
    res <- solub_optim("NAPHTHALENE", cosolvents = c(ETHANOL = "CCO", ACETONE = "CC(C)=O"),
                       temp_C = 45, pres_bar = c(100, 200), engine = "csp", blend_top_n = 6, silent = TRUE))
  expect_setequal(names(res$solubility), c("ETHANOL", "ACETONE"))
  expect_length(res$blend_names, 0)
})

test_that("a user-added CSP compound's stored SMILES is found for the fusion fallback", {
  skip_if_not_installed("withr")
  tmp <- withr::local_tempdir()
  withr::local_envvar(R_USER_DATA_DIR = tmp)
  f <- supeRcrit:::.csp_user_file()
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(MYCOMPOUND = list(smiles = "CC1=CC(=O)C(=CC1=O)C(C)C")), f)

  # the merged fusion table has the compound's row but no SMILES for it
  d <- list(fusion = data.frame(jcosmo = "MYCOMPOUND", Tm = NA_real_, stringsAsFactors = FALSE))
  expect_identical(supeRcrit:::.csp_smiles_of("MYCOMPOUND", d), "CC1=CC(=O)C(=CC1=O)C(C)C")
  expect_null(supeRcrit:::.csp_smiles_of("NOT-ADDED", d))
})

test_that("csp_sle_solvent works from supplied Tm/dHfus when the solute has no fusion row", {
  skip_on_cran()
  skip_if_not(has_mock(), "testthat::local_mocked_bindings not available")
  d <- csp_dataset()
  ks <- supeRcrit:::.csp_match("NAPHTHALENE", d)
  fr <- d$fusion[d$fusion$jcosmo == ks, ]
  skip_if(nrow(fr) != 1 || is.na(fr$Tm) || is.na(fr$dHfus), "bundled naphthalene fusion data not available")
  ref <- csp_sle_solvent("NAPHTHALENE", "BENZENE", 298.15, fusCp = NA)$x2

  d0 <- d; d0$fusion <- d$fusion[d$fusion$jcosmo != ks, , drop = FALSE]
  testthat::local_mocked_bindings(csp_dataset = function(...) d0, .package = "supeRcrit")
  # same Tm/dHfus and the simple fusion term (no dCp) as the reference call
  got <- csp_sle_solvent("NAPHTHALENE", "BENZENE", 298.15, Tm = fr$Tm, dHfus = fr$dHfus)$x2
  expect_equal(got, ref, tolerance = 1e-8)
  expect_error(csp_sle_solvent("NAPHTHALENE", "BENZENE", 298.15, Tm = fr$Tm), "lacks fusion data")
  expect_error(csp_sle_solvent("NAPHTHALENE", "BENZENE", 298.15), "lacks fusion data")
})

test_that("csp_sle_solvent applies no fusion term at or above the solute melting point", {
  skip_on_cran()
  d <- csp_dataset()
  ks <- supeRcrit:::.csp_match("NAPHTHALENE", d)
  fr <- d$fusion[d$fusion$jcosmo == ks, ]
  skip_if(nrow(fr) != 1 || is.na(fr$Tm) || is.na(fr$dHfus), "bundled naphthalene fusion data not available")
  # molten solute: no solid phase, the saturation limit is the pure liquid (x2 = 1), with or without dCp
  res <- csp_sle_solvent("NAPHTHALENE", "BENZENE", fr$Tm + c(0, 25))
  expect_equal(res$x2, c(1, 1))
  expect_equal(csp_sle_solvent("NAPHTHALENE", "BENZENE", fr$Tm + 25, fusCp = NA)$x2, 1)
  # a user-supplied Tm moves the limit; below it the solid still limits the solubility
  expect_equal(csp_sle_solvent("NAPHTHALENE", "BENZENE", 298.15, Tm = 290)$x2, 1)
  below <- csp_sle_solvent("NAPHTHALENE", "BENZENE", 298.15, fusCp = NA)$x2
  expect_true(is.finite(below) && below > 0 && below < 1)
})
