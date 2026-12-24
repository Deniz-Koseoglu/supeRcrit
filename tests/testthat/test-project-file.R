# Project files (.scproj): write / read round trip and module hooks (inst/shiny-app/utils/project_file.R)

test_that("a project file round-trips settings, stores and module data", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("zip")
  env <- new.env()
  source(file.path(shiny_app_dir, "utils/project_file.R"), local = env)

  settings <- list(com_analysis = list(pres = 300, temp = 40, comode = "sfe"),
                   lle = list(engine = "csac", solvents = list("Ethyl acetate", "Anisole")))
  stores <- list(sfe_saved_calculations = list(list(display_name = "Caffeine", smiles = "Cn1cnc2c1c(=O)n(C)c(=O)n2C")),
                 doe_saved_designs = list())
  mods <- list(kinetic_tws = list(oec = data.frame(t = c(0, 10, 20), y = c(0, 1.2, 2.1))))
  f <- tempfile(fileext = ".scproj")
  env$write_project_file(f, settings, stores, mods)
  expect_true(file.exists(f))

  pr <- env$read_project_file(f)
  expect_identical(pr$manifest$app, "supeRcrit")
  expect_equal(pr$settings$com_analysis$pres, 300)
  expect_equal(unlist(pr$settings$lle$solvents), c("Ethyl acetate", "Anisole"))
  expect_equal(pr$stores$sfe_saved_calculations[[1]]$display_name, "Caffeine")
  expect_equal(pr$modules$kinetic_tws$oec, mods$kinetic_tws$oec)

  # not a project -> clear error
  bad <- tempfile(fileext = ".scproj"); writeLines("hello", bad)
  expect_error(env$read_project_file(bad), "not a supeRcrit project")
})

test_that("project hooks collect and restore module data, isolating failures", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  env <- new.env()
  source(file.path(shiny_app_dir, "utils/project_file.R"), local = env)
  sess <- list(userData = new.env()); sess$userData$project_hooks <- new.env(parent = emptyenv())
  store <- new.env(); store$val <- NULL
  env$register_project_hook(sess, "good", get = function() list(a = 1), set = function(x) store$val <- x)
  env$register_project_hook(sess, "bad", get = function() stop("boom"), set = function(x) stop("boom"))
  col <- env$project_collect_hooks(sess$userData$project_hooks)
  expect_equal(col$data, list(good = list(a = 1)))
  expect_equal(col$failed, "bad")
  failed <- env$project_restore_hooks(sess$userData$project_hooks, list(good = list(a = 2), bad = 1))
  expect_equal(store$val, list(a = 2))
  expect_equal(failed, "bad")
})
