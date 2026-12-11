# Regression tests for the HSP / GCM defect fixes (hsp_optim, iscrit_gen, hsp_export, gcm_fusion,
# mol_find, gcm_fragment, est_gcm).

# Shared solute (limonene-like) and a small pressure/temperature window
fx_cp  <- 628.4626
fx_hsp <- c(dD = 14.00539, dP = 2.0448, dHB = 1.2838)
fx_pres <- c(100, 300)
fx_temps <- c(40, 50)

test_that("hsp_optim pairs blend fractions with solvents in the caller's order", {
  a <- hsp_optim(fx_cp, fx_hsp, modif = list(c("Ethanol", "Water")), modfracs = list(c(30, 70)),
                 pres = fx_pres, temps = fx_temps, silent = TRUE)
  b <- hsp_optim(fx_cp, fx_hsp, modif = list(c("Water", "Ethanol")), modfracs = list(c(70, 30)),
                 pres = fx_pres, temps = fx_temps, silent = TRUE)
  sw <- hsp_optim(fx_cp, fx_hsp, modif = list(c("Ethanol", "Water")), modfracs = list(c(70, 30)),
                  pres = fx_pres, temps = fx_temps, silent = TRUE)

  expect_identical(a[["Modifiers"]], "Ethanol:Water (30:70)")
  expect_identical(b[["Modifiers"]], "Water:Ethanol (70:30)")

  # The same physical blend entered in either order gives the same result...
  ma <- unname(as.matrix(a[["Miscib_Enhancement"]][[1]]))
  mb <- unname(as.matrix(b[["Miscib_Enhancement"]][[1]]))
  expect_equal(ma, mb, tolerance = 1e-8)
  # ...and differs from the blend with the fractions swapped.
  msw <- unname(as.matrix(sw[["Miscib_Enhancement"]][[1]]))
  expect_gt(max(abs(ma - msw)), 1e-6)

  # The blend HSPs at the reference state are the volume-fraction average in the caller's order:
  # dD is scaled by (Vref/V)^1.25 only, so the blend/pure ratios are checked through the CO2-free part.
  sdb <- supeRcrit:::solv_db
  et <- sdb[match("Ethanol", sdb[, "Solvent"]), ]
  wa <- sdb[match("Water", sdb[, "Solvent"]), ]
  # mole fractions of a 30:70 (v/v) ethanol:water blend
  n <- c(0.3 * et[["RHO"]] / et[["MW"]], 0.7 * wa[["RHO"]] / wa[["MW"]])
  x <- n / sum(n)
  mv <- supeRcrit:::solv_mv
  v_blend <- x[1] * mv[["Ethanol"]]["100", "40"] + x[2] * mv[["Water"]]["100", "40"]
  v_ref <- x[1] * et[["MV"]] + x[2] * wa[["MV"]]
  dD_blend <- (0.3 * et[["dD"]] + 0.7 * wa[["dD"]]) * (v_ref / v_blend)^1.25
  co2_dD <- as.matrix(a[["SolventBlend_HSPs"]][["CO2"]][["dD"]])["100", "40"]
  got <- as.matrix(a[["SolventBlend_HSPs"]][[2]][["dD"]])["100", "40"]
  expect_equal(unname(got), unname(0.9 * co2_dD + 0.1 * as.numeric(dD_blend)), tolerance = 1e-6)
})

test_that("hsp_optim accepts solvent abbreviations", {
  full <- hsp_optim(fx_cp, fx_hsp, modif = "Ethanol", pres = fx_pres, temps = fx_temps, silent = TRUE)
  abb <- NULL
  expect_no_error(abb <- hsp_optim(fx_cp, fx_hsp, modif = "EtOH", pres = fx_pres, temps = fx_temps, silent = TRUE))
  expect_equal(unname(as.matrix(abb[["Miscib_Enhancement"]][[1]])),
               unname(as.matrix(full[["Miscib_Enhancement"]][[1]])), tolerance = 1e-10)
})

test_that("solute HSP temperature correction carries the 0.34 exponent", {
  res <- hsp_optim(600, c(dD = 16, dP = 4, dHB = 6), modif = "Ethanol", pres = fx_pres, temps = fx_temps, silent = TRUE)
  ratio <- (1 - (50 + 273.15) / 600) / (1 - 298.15 / 600)
  for (k in c("dD", "dP", "dHB")) {
    got <- as.matrix(res[["SoluteHSP_vs_Temp"]][[k]])["100", "50"]
    expect_equal(unname(got), unname(c(dD = 16, dP = 4, dHB = 6)[k] * ratio^0.34), tolerance = 1e-8)
  }
  # Above the solute critical temperature the parameters are zero, not NaN
  hot <- suppressWarnings(hsp_optim(310, c(dD = 16, dP = 4, dHB = 6), modif = "Ethanol", pres = fx_pres,
                                    temps = fx_temps, silent = TRUE))
  expect_equal(unname(as.matrix(hot[["SoluteHSP_vs_Temp"]][["dD"]])["100", "50"]), 0)
})

test_that("solvent dHB falls as the fluid expands, following (Vref/V)^0.5", {
  res <- hsp_optim(fx_cp, fx_hsp, modif = "Ethanol", pres = fx_pres, temps = fx_temps, silent = TRUE)
  dhb <- as.matrix(res[["SolventBlend_HSPs"]][["CO2"]][["dHB"]])
  v <- supeRcrit:::solv_mv[["CarbonDioxide"]]
  v100 <- v["100", "40"]; v300 <- v["300", "40"]
  # CO2 is less dense (larger molar volume) at 100 bar than at 300 bar
  expect_gt(v100, v300)
  expect_lt(dhb["100", "40"], dhb["300", "40"])
  # At a fixed temperature the exponential temperature factor cancels in the ratio
  expect_equal(unname(dhb["100", "40"] / dhb["300", "40"]), unname((v300 / v100)^0.5), tolerance = 1e-8)
})

test_that("hsp_optim stops clearly on NA Tc / HSP", {
  expect_error(hsp_optim(NA_real_, fx_hsp, modif = "Ethanol", pres = fx_pres, temps = fx_temps, silent = TRUE),
               "critical temperature")
  expect_error(hsp_optim(fx_cp, c(dD = NA_real_, dP = 2, dHB = 3), modif = c("Ethanol", "Methanol"),
                         pres = fx_pres, temps = fx_temps, silent = TRUE),
               "HSP component")
})

test_that("iscrit_gen aligns Tc and Pc by name when the method sets differ", {
  res <- iscrit_gen(solv = c("CO2", "Hexane", "Methanol"), fracs = c(0.216, 0.196, 0.588),
                    pres = 400, temp = 45, units = "mol", tc = "KAY", pc = c("KAY", "LI"), silent = TRUE)
  gm <- res[["global_means"]][["Mean"]]
  expect_equal(unname(gm["Tc"]), unname(res[["results"]][["KAY"]][["Tc"]]), tolerance = 1e-10)
  expect_equal(unname(gm["Pc"]),
               mean(c(res[["results"]][["KAY"]][["Pc"]], res[["results"]][["LI"]][["Pc"]])), tolerance = 1e-10)
  expect_equal(unname(res[["global_means"]][["SD"]]["Pc"]),
               stats::sd(c(res[["results"]][["KAY"]][["Pc"]], res[["results"]][["LI"]][["Pc"]])), tolerance = 1e-10)

  # tc and pc from two different single methods: both means are still defined
  res2 <- iscrit_gen(solv = c("CO2", "Hexane", "Methanol"), fracs = c(0.216, 0.196, 0.588),
                     pres = 400, temp = 45, units = "mol", tc = "KAY", pc = "LI", silent = TRUE)
  gm2 <- res2[["global_means"]][["Mean"]]
  expect_equal(unname(gm2["Tc"]), unname(res2[["results"]][["KAY"]][["Tc"]]), tolerance = 1e-10)
  expect_equal(unname(gm2["Pc"]), unname(res2[["results"]][["LI"]][["Pc"]]), tolerance = 1e-10)
  expect_match(res2[["statement"]], "supercritical")

  # A property set to "none" gives an explicit statement instead of an NA verdict
  res3 <- iscrit_gen(solv = c("CO2", "Hexane", "Methanol"), fracs = c(0.216, 0.196, 0.588),
                     pres = 400, temp = 45, units = "mol", tc = "KAY", pc = "none", silent = TRUE)
  expect_match(res3[["statement"]], "not determined")
  expect_false(grepl("state is NA", res3[["statement"]], fixed = TRUE))
})

# Minimal sfe_mod-shaped input with the nested per-order 'gcm_vis' that est_gcm produces
fx_export_input <- function(temps, modif) {
  img <- array(0.5, dim = c(8, 8, 3))
  list(solute_ids = c(Name = "Testsolute", CAS = "0-00-0", MF = "C10H16", MW = "136.23"),
       parameters = list(Critical = c(Tb = 450, Tc = fx_cp), HSP = fx_hsp,
                         Methods = c(Critical = "JR", HSP = "SP12")),
       sfe = hsp_optim(fx_cp, fx_hsp, modif = modif, pres = fx_pres, temps = temps, silent = TRUE),
       gcm_vis = list(HSP = list("1" = img, "2" = img)),
       call = "test")
}

test_that("hsp_export writes one structure plot per group order from nested gcm_vis", {
  out <- file.path(tempdir(), paste0("hspexp_", as.integer(stats::runif(1, 1, 1e8))))
  dir.create(out)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  ndev <- length(grDevices::dev.list())

  expect_no_error(hsp_export(fx_export_input(fx_temps, c("Ethanol", "Methanol")),
                             plot_format = "pdf", expath = out, silent = TRUE))
  expect_identical(length(grDevices::dev.list()), ndev)

  plots <- list.files(out, pattern = "_GCM\\.pdf$", recursive = TRUE)
  expect_length(plots, 2)
  # The method label is looked up by parameter name ("HSP" -> "SP12"), not by position
  expect_true(all(grepl("HSP_SP12_order[12]_", basename(plots))))
  expect_length(list.files(out, pattern = "\\.tab$", recursive = TRUE), 1)
})

test_that("hsp_export handles a single-temperature optimisation", {
  out <- file.path(tempdir(), paste0("hspexp1_", as.integer(stats::runif(1, 1, 1e8))))
  dir.create(out)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  expect_no_error(hsp_export(fx_export_input(40, "Ethanol"), plot_format = "pdf", expath = out, silent = TRUE))
  expect_length(list.files(out, pattern = "\\.tab$", recursive = TRUE), 1)
})

test_that("gcm_fusion applies the Chickos non-aromatic ring term", {
  skip_on_cran()
  skip_if_not_installed("rcdk")
  # Cyclohexane: the ring term alone, 33.4*1 + 3.7*(6 - 3*1) = 44.5 J/mol/K (ring CH2 add nothing more)
  chx <- gcm_fusion("C1CCCCC1", Tm = 279.6)
  expect_equal(chx[["dS_tpce"]], 44.5, tolerance = 1e-6)
  expect_equal(chx[["dHfus_Tm"]], 279.6 * 44.5 / 1000, tolerance = 1e-6)

  # Methylcyclohexane: ring term + cyclic tertiary CH correction (-14.7) + CH3 (17.6) = 47.4
  mch <- gcm_fusion("CC1CCCCC1", Tm = 146.6)
  expect_equal(mch[["dS_tpce"]], 44.5 - 14.7 + 17.6, tolerance = 1e-6)

  # Without the ring term the ring carbons are summed as plain groups: 6 x CH2 (7.1) = 42.6
  expect_equal(gcm_fusion("C1CCCCC1", Tm = 279.6, ring_eq = FALSE)[["dS_tpce"]], 6 * 7.1, tolerance = 1e-6)

  # Aromatic rings and open chains carry no ring term: benzene 6 x 7.4, hexane 2 x 17.6 + 4 x 7.1
  expect_equal(gcm_fusion("c1ccccc1", Tm = 278.7)[["dS_tpce"]], 6 * 7.4, tolerance = 1e-6)
  expect_equal(gcm_fusion("CCCCCC", Tm = 177.8)[["dS_tpce"]], 2 * 17.6 + 4 * 7.1, tolerance = 1e-6)
})

test_that(".fus_ring_term counts non-aromatic rings and their atoms", {
  skip_on_cran()
  skip_if_not_installed("rcdk")
  rt <- function(smi) supeRcrit:::.fus_ring_term(mol_find(smi)[["Molfile"]])
  chx <- rt("C1CCCCC1")
  expect_identical(c(chx$R, chx$N, chx$n_ch2), c(1L, 6L, 6L))
  # Decalin: two fused rings sharing two atoms -> R = 2, N = 10, 8 ring methylenes
  dec <- rt("C1CCC2CCCCC2C1")
  expect_identical(c(dec$R, dec$N, dec$n_ch2), c(2L, 10L, 8L))
  expect_equal(dec$dS_ring, 33.4 * 2 + 3.7 * (10 - 6), tolerance = 1e-10)
  # Benzene has no non-aromatic ring; hexane has no ring at all
  expect_identical(rt("c1ccccc1")$R, 0L)
  expect_equal(rt("c1ccccc1")$dS_ring, 0)
  expect_equal(rt("CCCCCC")$dS_ring, 0)
})

test_that("mol_find works from a supplied SMILES when PubChem is unreachable", {
  skip_on_cran()
  skip_if_not_installed("rcdk")
  skip_if_not_installed("webchem")
  skip_if_not(exists("local_mocked_bindings", envir = asNamespace("testthat")))

  # No network: every PubChem call fails
  testthat::local_mocked_bindings(
    get_cid = function(...) stop("no network"),
    pc_prop = function(...) stop("no network"),
    pc_synonyms = function(...) stop("no network"),
    .package = "webchem")
  res <- NULL
  expect_no_error(res <- mol_find(c(SMILES = "C1CCCCC1", CAS = "110-82-7", Name = "Cyclohexane")))
  expect_identical(unname(res[["IDs"]]["SMILES"]), "C1CCCCC1")
  expect_identical(unname(res[["IDs"]]["Name"]), "Cyclohexane")
  expect_identical(unname(res[["IDs"]]["MF"]), "C6H12")
  expect_length(res[["Synonyms"]], 0)
  # Without a SMILES the structure cannot be built: a clear message instead of an rcdk error
  expect_error(mol_find(c(CAS = "110-82-7", Name = "Cyclohexane")), "Supply a SMILES")
})

test_that("mol_find keeps a supplied SMILES over the PubChem structure", {
  skip_on_cran()
  skip_if_not_installed("rcdk")
  skip_if_not_installed("webchem")
  skip_if_not(exists("local_mocked_bindings", envir = asNamespace("testthat")))

  # PubChem answers with a different structure: the caller's SMILES still defines the molecule
  testthat::local_mocked_bindings(
    get_cid = function(...) data.frame(query = "110-82-7", cid = "8078", stringsAsFactors = FALSE),
    pc_prop = function(...) data.frame(CID = 8078, CanonicalSMILES = "CCO", InChI = "InChI=1S/test",
                                       InChIKey = "TESTKEY", stringsAsFactors = FALSE),
    pc_synonyms = function(...) list("8078" = c("cyclohexane", "110-82-7")),
    .package = "webchem")
  res <- mol_find(c(SMILES = "C1CCCCC1", CAS = "110-82-7", Name = "Cyclohexane"))
  expect_identical(unname(res[["IDs"]]["SMILES"]), "C1CCCCC1")
  expect_identical(unname(res[["IDs"]]["InChIKey"]), "TESTKEY")
  expect_identical(unname(res[["IDs"]]["MF"]), "C6H12")
  expect_identical(res[["Synonyms"]], "cyclohexane")
  # With no SMILES from the caller, the PubChem structure is used
  res2 <- mol_find(c(CAS = "110-82-7", Name = "Cyclohexane"))
  expect_identical(unname(res2[["IDs"]]["SMILES"]), "CCO")
})

test_that("gcm_fragment coverage counts heavy atoms only", {
  skip_on_cran()
  skip_if_not_installed("rcdk")
  # A group pattern that also maps one explicit hydrogen per carbon
  sc <- data.frame(id = "g", name = "g", smarts = "[CX4H3][#1]", pr = NA_integer_, stringsAsFactors = FALSE)
  fr <- supeRcrit:::gcm_fragment(mol_find("CC"), sc)
  expect_identical(as.integer(fr$n_heavy), 2L)
  expect_identical(as.integer(fr$covered), 2L)
  expect_length(fr$assignment, 2)
  expect_true(all(fr$assignment == "g"))
})

test_that("est_gcm accepts numeric Hansen parameters", {
  skip_on_cran()
  skip_if_not_installed("rcdk")
  res <- NULL
  expect_no_error(res <- est_gcm("CCO", tb = "JR", crit = "JR", hsp = c(15.8, 8.8, 19.4), silent = TRUE))
  expect_equal(res[["pares"]][["HSP"]], c(dD = 15.8, dP = 8.8, dHB = 19.4))
  expect_identical(unname(res[["pares"]][["Methods"]]["HSP"]), "experimental")
})

test_that("est_gcm returns the boiling point when no critical method is requested", {
  skip_on_cran()
  skip_if_not_installed("rcdk")
  both <- est_gcm("CCO", tb = "JR", crit = "JR", silent = TRUE)[["pares"]]
  only <- est_gcm("CCO", tb = "JR", silent = TRUE)[["pares"]]
  # 'Critical' holds Tb alone, equal to the Tb reported alongside the critical parameters
  expect_identical(names(only[["Critical"]]), "Tb")
  expect_equal(only[["Critical"]][["Tb"]], both[["Critical"]][["Tb"]], tolerance = 1e-10)
  expect_true(all(c("Tb", "Tc") %in% names(both[["Critical"]])))

  # A numeric (experimental) boiling point is returned the same way
  num <- est_gcm("CCO", tb = 351.4, hsp = "SP12", silent = TRUE)[["pares"]]
  expect_equal(num[["Critical"]], c(Tb = 351.4))
  # Without any boiling point there is still no 'Critical' element
  expect_null(est_gcm("CCO", hsp = "SP12", silent = TRUE)[["pares"]][["Critical"]])
})

test_that("miscomp uses a lone experimental Tc or HSP and estimates only the other part", {
  skip_on_cran()
  skip_if_not_installed("rcdk")
  skip_if_not_installed("webchem")
  skip_if_not(exists("local_mocked_bindings", envir = asNamespace("testthat")))
  testthat::local_mocked_bindings(
    get_cid = function(...) stop("no network"),
    pc_prop = function(...) stop("no network"),
    pc_synonyms = function(...) stop("no network"),
    .package = "webchem")

  sol <- list(c(SMILES = "CCCCCCCCCC", CAS = "124-18-5", Name = "Decane"))
  gp <- est_gcm(sol[[1]], tb = "JR", crit = "JR", hsp = "SP12", silent = TRUE)[["pares"]]
  tc_gcm <- gp[["Critical"]][["Tc"]]
  hsp_gcm <- as.numeric(gp[["HSP"]][c("dD", "dP", "dHB")])
  run <- function(...) {
    res <- NULL
    utils::capture.output(res <- miscomp(sols = sol, tb = "JR", crit = "JR", hsp = "SP12", pres = c(100, 300),
                                         vfrac = c(0.1, 0.2), temp = 40, draw = FALSE, silent = TRUE, ...))
    res[["data"]]
  }
  tc_exp <- tc_gcm + 80
  hsp_exp <- hsp_gcm + c(1, 2, 3)

  # Only Tc supplied: it is used (not replaced by the GCM Tc) together with the GCM HSP
  expect_equal(run(crit_values = list(tc_exp)), run(crit_values = list(tc_exp), hsp_values = list(hsp_gcm)),
               tolerance = 1e-8)
  # Only HSP supplied: used together with the GCM Tc
  expect_equal(run(hsp_values = list(hsp_exp)), run(crit_values = list(tc_gcm), hsp_values = list(hsp_exp)),
               tolerance = 1e-8)
  # ...and the supplied values do change the result relative to the all-GCM run
  base <- run()
  expect_gt(max(abs(run(crit_values = list(tc_exp))[["miscib"]] - base[["miscib"]])), 1e-6)
  expect_gt(max(abs(run(hsp_values = list(hsp_exp))[["miscib"]] - base[["miscib"]])), 1e-6)
})

test_that("gcm_fusion gives no estimate when the group sum is unphysical", {
  skip_if_not_installed("rcdk")
  # perfluoro(cis-decahydronaphthalene): the ring corrections outweigh everything else
  r <- gcm_fusion("FC1(F)C(F)(F)C(F)(F)C2(F)C(F)(F)C(F)(F)C(F)(F)C(F)(F)C2(F)C1(F)F", Tm = 263)
  expect_true(is.na(r$dS_tpce))
  expect_true(is.na(r$dHfus_Tm))
})
