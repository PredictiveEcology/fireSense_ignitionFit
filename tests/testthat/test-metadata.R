## The module's metadata is its public contract: a project using this module binds
## to these object names and classes. Renaming or retyping one breaks every caller,
## which is exactly the class of change the raster -> terra migration makes, so it is
## worth asserting here rather than discovering downstream.
##
## When a change is deliberate, update this file in the same commit and bump the
## module version to match: removed, renamed or retyped is a MAJOR bump.

test_that("module metadata parses", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  expect_type(md, "list")
  expect_identical(md$name, moduleName)
})

test_that("inputs are the expected names and classes", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  inputs <- stats::setNames(md$inputObjects$objectClass, md$inputObjects$objectName)
  expect_identical(
    inputs[order(names(inputs))],
    c(.ELFind                      = "character",
      fireSense_ignitionCovariates = "data.frame",
      ignitionFitRTM               = "SpatRaster",
      studyArea                    = "SpatVector")
  )
})

test_that("outputs are the expected names and classes", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  outputs <- stats::setNames(md$outputObjects$objectClass, md$outputObjects$objectName)
  expect_identical(
    outputs[order(names(outputs))],
    c(fireSense_EscapeFitted   = "fireSense_EscapeFit",
      fireSense_IgnitionFitted = "fireSense_IgnitionFit",
      ignitionFitPreRun        = "data.frame")
  )
})

test_that("parameters are the expected names", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  expect_identical(
    sort(md$parameters$paramName),
    sort(c(".neverCache", ".plots", ".runInitialTime", ".runInterval", ".seed", ".studyAreaName", ".useCache",
           "crossValType", "modelAlgorithm", "rescaleVars", "whichProcessesToFit",
           "ignitionFitGoogleDriveFolder", "ignitionFitFilename", "refitExisting", "doFit", "escapeSizeHa", "fireCauses",
           "xgbMaxDepth", "xgbLearningRate", "xgbNrounds", "xgbRegLambda", "xgbEarlyStopping", "ignitionYearClimate",
           "escapeYearClimate", "yearClimateShape", "yearClimateWeights", "spatialField", "spatialFieldK"))
  )
})

test_that("parameters have the expected classes and defaults", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  p <- md$parameters
  classes <- stats::setNames(unlist(p$paramClass), p$paramName)
  expect_identical(
    classes[order(names(classes))],
    c(.neverCache = "character", .plots = "character", .runInitialTime = "numeric", .runInterval = "numeric",
      .seed = "list", .studyAreaName = "character", .useCache = "logical", crossValType = "character",
      doFit = "logical", escapeSizeHa = "numeric", escapeYearClimate = "character", fireCauses = "character", ignitionFitFilename = "character", ignitionFitGoogleDriveFolder = "character", ignitionYearClimate = "character",
      modelAlgorithm = "character", refitExisting = "logical", rescaleVars = "logical", spatialField = "character", spatialFieldK = "numeric",
      whichProcessesToFit = "character", xgbEarlyStopping = "numeric", xgbLearningRate = "numeric",
      xgbMaxDepth = "numeric", xgbNrounds = "numeric", xgbRegLambda = "numeric", yearClimateShape = "character", yearClimateWeights = "character")
  )

  default <- function(name) p$default[[match(name, p$paramName)]]
  expect_identical(default("crossValType"), c("time-ordered", "crossValidation"))
  expect_identical(default("whichProcessesToFit"), c("ignition", "escape"))
  expect_identical(default("modelAlgorithm"), "xgboost")
  expect_identical(default("rescaleVars"), TRUE)
  expect_identical(default(".plots"), "screen")
  expect_identical(default(".useCache"), FALSE)
  expect_null(default(".seed"))
  expect_true(is.na(default(".runInterval")))
  expect_identical(default("ignitionFitFilename"), "latest")
  expect_identical(default("doFit"), FALSE)              # never fit: use the ledger's fit, stop if there is none
  expect_identical(default("refitExisting"), NA)         # deprecated alias: unset
  expect_identical(c(default("xgbMaxDepth"), default("xgbLearningRate"), default("xgbNrounds"), default("xgbRegLambda")),
                   c(2, 0.15, 100, 0.5))                  # the values the fits were hard-coded with
  expect_true(is.na(default("xgbEarlyStopping")))        # off
  expect_identical(default("ignitionYearClimate"), "CMDsm")
  expect_true(is.na(default("escapeYearClimate")))   # no escape term: the escapes as before
  expect_identical(default("yearClimateShape"), "loglinear")
  expect_identical(default("yearClimateWeights"), "equal")
  expect_identical(default("spatialField"), "none")     # no field: the ignitions as fitted
  expect_identical(default("spatialFieldK"), 400)
  expect_identical(default("ignitionFitGoogleDriveFolder"),
                   fireSenseUtils::ignitionFitLedgerFolder())
  ## no parameter has bounds any more
  expect_true(all(vapply(p$min, function(x) is.na(x) || is.null(x), logical(1))))
})

test_that("every package the tests rely on is in reqdPkgs, so CI cannot skip them", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  pkgs <- sub("\\s*\\(.*$", "", sub("@.*$", "", sub("^.*/", "", unlist(md$reqdPkgs))))
  expect_true(all(c("xgboost", "SHAPforxgboost", "caret", "pROC", "data.table", "terra",
                    "ggplot2", "ggpubr", "fireSenseUtils", "reproducible", "SpaDES.core") %in% pkgs))
})
