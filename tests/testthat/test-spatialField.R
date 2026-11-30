## The two-stage spatial field of the ignitions (`spatialField = "twoStage"`): stage 1 is the xgboost fit, stage 2
## a Poisson thin-plate smooth of the pixel centres on the pixels' observed ignitions with the stage-1 expected
## ignitions as offset (fireSenseUtils::fitSpatialField()), stored in the fit as `modelList$spatialField`.

fitHotspot <- function(par = list()) {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  paths <- testPaths
  paths$cachePath <- file.path(root, "cache")
  paths$outputPath <- file.path(root, "outputs")
  sim <- NULL
  utils::capture.output(suppressWarnings(suppressMessages({
    sim <- SpaDES.core::simInit(times = list(start = 1, end = 1), modules = moduleName, paths = paths,
                                objects = list(fireSense_ignitionCovariates = makeHotspotCovariates(),
                                               fireSense_escapeCovariates = makeHotspotCovariates(TRUE),
                                               ignitionFitRTM = makeIgnitionFitRTM()),
                                params = stats::setNames(list(testParams(c(list(.plots = NA), par))), moduleName))
    sim <- SpaDES.core::spades(sim)
  })))
  sim
}

twoStage <- list(spatialField = "twoStage", spatialFieldK = 30)

test_that("with a field, the fit stores one that is higher at the hotspot, and predictions there rise", {
  with <- fitHotspot(twoStage)
  fit <- with$fireSense_IgnitionFitted
  field <- fit$modelList$spatialField
  expect_false(is.null(field))
  expect_identical(c(field$k, field$kRequested), c(30, 30))
  expect_gt(mean(field$f[field$pixelID %in% hotPixels]), mean(field$f[!field$pixelID %in% hotPixels]) + 0.5)
  fac <- fireSenseUtils::spatialFieldFactor(field, makeIgnitionFitRTM())
  expect_lt(median(fac[-hotPixels]), 1)
  expect_gt(median(fac[hotPixels]), 1.5)
  ## the stage 1 boosters are the fit's own: the same with and without, and the prediction at the hotspot is higher
  p0 <- fireSenseUtils::foldMeanPrediction(fit, fitCovariates("ignition", with, "xgboost", TRUE)$covariates)
  p1 <- p0 * fac[with$fireSense_ignitionCovariates$pixelID]
  hot <- with$fireSense_ignitionCovariates$pixelID %in% hotPixels
  expect_gt(mean(p1[hot]), 1.5 * mean(p0[hot]))
  ## calibrated in the ELF: the field keeps the total of what is expected
  expect_equal(sum(p1), sum(makeHotspotCovariates()$ignitions), tolerance = 0.1)
})

test_that("the default, `none`, is the fit as before: no field, the same names, the same boosters", {
  expect_identical(fitHotspot()$fireSense_IgnitionFitted$modelList$spatialField, NULL)
  expect_identical(fitHotspot(list(spatialField = "none"))$fireSense_IgnitionFitted$modelList$spatialField, NULL)
  expect_identical(names(fitHotspot(list(ignitionYearClimate = NA_character_))$fireSense_IgnitionFitted$modelList),
                   c("model", "rescales", "fittingRes", "lambdaRescaleFactor", "yearSD", "concentration", "yearEffects"))
  a <- fitHotspot(); b <- fitHotspot(twoStage)
  expect_equal(a$fireSense_IgnitionFitted$modelList$model$yearTotals, b$fireSense_IgnitionFitted$modelList$model$yearTotals)
  expect_null(b$fireSense_EscapeFitted$modelList$spatialField)       # escapes have none
  expect_error(fitHotspot(list(spatialField = "gp")), "spatialField")
})

test_that("the fitted year effects are relative to the field", {
  a <- fitHotspot()$fireSense_IgnitionFitted$modelList$yearEffects
  b <- fitHotspot(twoStage)$fireSense_IgnitionFitted$modelList$yearEffects
  expect_identical(a$year, b$year)
  expect_false(isTRUE(all.equal(a$expected, b$expected)))
})

test_that("storedSpatialFieldProblem compares the field and its k", {
  none <- list(modelList = list())
  has <- function(k) list(modelList = list(spatialField = list(k = 30, kRequested = k)))
  par <- list(spatialField = "twoStage", spatialFieldK = 400)
  expect_null(storedSpatialFieldProblem(has(400), "ignition", par))
  expect_null(storedSpatialFieldProblem(none, "ignition", list(spatialField = "none", spatialFieldK = 400)))
  expect_null(storedSpatialFieldProblem(none, "ignition", list()))                  # a parameter that does not exist: none
  expect_match(storedSpatialFieldProblem(none, "ignition", par), "no spatial field")
  expect_match(storedSpatialFieldProblem(has(400), "ignition", list(spatialField = "none")), "spatialField. is \"none\"")
  expect_match(storedSpatialFieldProblem(has(100), "ignition", par), "k = 100")
  expect_null(storedSpatialFieldProblem(none, "escape", par))                       # the escapes have none
})
