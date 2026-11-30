## Synthetic inputs for the tests. No random numbers: every value is arithmetic on the row
## index, so the data are identical on every machine and R version.

## 100 pixels x 4 years = 400 rows. `ignitions` is a function of `CMDsm` and `youngAge` only, so a
## model that sees those two columns can separate the outcomes perfectly (AUC = 1). `escapes` is a
## function of `lightning` among the rows with an ignition, for the same reason.
makeIgnitionCovariates <- function(escapes = FALSE) {
  i <- 1:400
  CMDsm <- ((i * 37) %% 101) / 10                  # 0 .. 10
  dt <- data.table::data.table(
    pixelID   = rep(1:100, times = 4),
    year      = rep(2001:2004, each = 100),
    CMDsm     = CMDsm,
    youngAge  = as.numeric(i %% 2),
    Pice_mar  = as.numeric((i * 53) %% 97),
    lightning = as.numeric((i * 17) %% 13),
    ignitions = as.integer(CMDsm > 8 & i %% 2 == 0) + as.integer(CMDsm > 8.9)
  )
  if (escapes)
    data.table::set(dt, NULL, "escapes", as.integer(dt$ignitions > 0 & dt$lightning >= 6))
  dt
}

## The covariates as `fireSenseUtils::rescaleCovariates()` standardises them for xgboost: every
## column except the responses is centred and scaled.
scaleCovariates <- function(dt) {
  out <- data.table::copy(dt)
  for (col in setdiff(names(out), c("ignitions", "escapes")))
    data.table::set(out, NULL, col, (out[[col]] - mean(out[[col]])) / stats::sd(out[[col]]))
  out
}

## 10 x 10 template raster, 250 m cells. `nonNAs` is set to 1000, not 100, so that
## `lambdaRescaleFactor` (= rows of covariates / nonNAs) is not 1.
makeIgnitionFitRTM <- function(nonNAs = 1000) {
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 2500, ymin = 0, ymax = 2500,
                   crs = "EPSG:3005", vals = 1)
  attr(r, "nonNAs") <- nonNAs
  r
}

## 2000 pixels x 10 years = 20000 rows with 33 ignitions, all where `x1` is high (0.17% of rows).
## Sparse enough that a log-link Tweedie objective loses predicted mass every boosting round.
makeSparseCovariates <- function(nPix = 2000, nYr = 10) {
  i <- seq_len(nPix * nYr)
  x1 <- ((i * 37) %% 1009) / 100.9
  dt <- data.table::data.table(
    pixelID = rep(seq_len(nPix), times = nYr),
    year    = rep(2001:(2000 + nYr), each = nPix),
    x1      = x1,
    x2      = as.numeric((i * 53) %% 97),
    x3      = as.numeric((i * 17) %% 13),
    ignitions = as.integer(x1 > 9.5 & i %% 25 == 0)
  )
  dt
}

## The tests' module parameters: `doFit = NA` (fit when the ledger has no row; the module default before
## 2026-11-02, now FALSE) unless a test sets it, because most tests fit. A test of the module's default
## sets `doFit = NULL`, which removes it. Other NULL parameters stay (`ignitionFitGoogleDriveFolder = NULL`
## keeps the ledger local).
testParams <- function(params) {
  if (!"doFit" %in% names(params)) return(c(params, list(doFit = NA)))
  if (is.null(params$doFit)) params <- params[names(params) != "doFit"]
  params
}

## The cache and a quiet call for the tests that fit with runXGBOOST()
## (`testPaths` is made by setup.R, which a helper does not see: it is read from the calling test)
fitCache <- function() {
  withr::local_options(list(reproducible.cachePath = file.path(get("testPaths", envir = parent.frame())$cachePath,
                                                               "runXGBOOST")),
                       .local_envir = parent.frame())
}

fitQuietly <- function(...) {
  res <- NULL
  utils::capture.output(suppressWarnings(suppressMessages(res <- runXGBOOST(...))))
  res
}

## A module run with fresh paths, keeping the messages (`msgs$text`)
## (`moduleName` and `modulePath` are made by setup.R, which a helper does not see: read from the calling test)
localModulePaths <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  paths <- list(cachePath = file.path(root, "cache"), inputPath = file.path(root, "inputs"),
                modulePath = get("modulePath", envir = parent.frame()), outputPath = file.path(root, "outputs"))
  for (p in paths[c("cachePath", "inputPath", "outputPath")]) dir.create(p, recursive = TRUE, showWarnings = FALSE)
  paths
}

runModuleMsgs <- function(paths, msgs, params = list(), drop = character()) {
  moduleName <- get("moduleName", envir = parent.frame())
  objects <- list(fireSense_ignitionCovariates = makeIgnitionCovariates(),
                  fireSense_escapeCovariates = makeIgnitionCovariates(escapes = TRUE),
                  ignitionFitRTM = makeIgnitionFitRTM())
  objects <- objects[setdiff(names(objects), drop)]
  msgs$text <- character()
  sim <- NULL
  utils::capture.output(suppressWarnings(withCallingHandlers({
    sim <- SpaDES.core::simInit(times = list(start = 1, end = 1), modules = moduleName, paths = paths, objects = objects,
                                params = stats::setNames(list(testParams(c(list(.plots = NA), params))), moduleName))
    sim <- SpaDES.core::spades(sim)
  }, message = function(m) { msgs$text <- c(msgs$text, conditionMessage(m)); invokeRestart("muffleMessage") })))
  sim
}

## 10 x 10 pixels (the template of makeIgnitionFitRTM()); the covariates do not know where a pixel is. The 3 x 3 block
## at rows 2-4, columns 2-4 has 2 ignitions a year, every seventh other pixel 1.
hotPixels <- as.vector(outer(2:4, 2:4, function(r, c) (r - 1) * 10 + c))
makeHotspotCovariates <- function(escapes = FALSE) {
  dt <- makeIgnitionCovariates()
  data.table::set(dt, NULL, "ignitions", as.integer(ifelse(dt$pixelID %in% hotPixels, 2L, as.integer(dt$pixelID %% 7 == 0))))
  if (escapes) data.table::set(dt, NULL, "escapes", as.integer(dt$ignitions > 0 & dt$lightning >= 6))
  dt
}
