# The Naphtali-Sandholm column must include the GCA-EOS association term (it was silently dropped before 2026-12).
# A single equilibrium stage with no reflux is a flash of the combined feed, so with an associating component
# (lauric acid) it has to reproduce gceos_flash(), which has always included association.

core_ok <- function() tryCatch({
  gceos_ar_rt(300, 1e7, 1, 3.3, 1.261, matrix(1,1,1), matrix(5e5,1,1),
              matrix(0,1,1), matrix(0,1,1), 82.06); TRUE
}, error = function(e) FALSE)

test_that("a one-stage GCA-EOS column equals a GCA-EOS flash (association included)", {
  skip_if_not(core_ok(), "core not available")
  ct <- gceos_params("gcaeos")$components; r <- ct[ct$name == "lauric_acid", ]
  comps <- list(lauric = list(groups = gceos_decompose("CCCCCCCCCCCC(=O)O", "gcaeos"), dc = r$dc, Tc = r$Tc),
                CO2 = list(groups = c(CO2 = 1), dc = 3.1289, Tc = 304.2))
  T <- 333.15; P <- 15e6 / 101325
  fl <- gceos_flash(T, P, c(0.15, 0.85), comps, "gcaeos", Kinit = c(1e-3, 5))
  col <- supeRcrit:::gceos_column_ns_solve(N = 1, T = T, P = P, comps = comps, FL = 0.15, zL = c(1, 0),
                                           FV = 0.85, zV = c(0, 1), feedL = 1, feedV = 1, model = "gcaeos")
  expect_identical(col$status, "converged")
  expect_equal(unname(col$x[1, ]), unname(fl$x), tolerance = 1e-4)
  expect_equal(unname(col$y[1, ]), unname(fl$y), tolerance = 1e-4)
})
