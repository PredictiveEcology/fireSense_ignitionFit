#' The spatial field setting of a run
#'
#' @param par The module's parameters (`P(sim)`): `spatialField`; absent is `"none"`.
#' @return `"none"` or `"twoStage"`; stops for any other value.
spatialFieldSetting <- function(par) {
  setting <- if (is.null(par$spatialField)) "none" else par$spatialField
  if (!length(setting) == 1L || !setting %in% c("none", "twoStage"))
    stop("fireSense_ignitionFit: `spatialField` must be \"none\" or \"twoStage\", not ",
         paste(format(setting), collapse = ", "), call. = FALSE)
  setting
}

#' The stage-2 spatial field of the ignitions
#'
#' `fireSenseUtils::fitSpatialField()` of each pixel's observed ignitions summed over the fit years, with the offset
#' the stage-1 expected ignitions over the same years: the fold-mean prediction
#' (`fireSenseUtils::foldMeanPrediction()`, as `addFittedYearEffects()` and `fireSense_ignitionPredict` predict) times the
#' year climate term of each year (`yearClimateRowMultiplier()`) and the share of the pixel in the core
#' (`exposureOf()`), which is the expected count in the core that the observed ignitions are counted in.
#'
#' @param fit `list(modelList = list(model = ..., yearClimate = ...))` of the ignition fit, without the field.
#' @param covariates The ignition covariates as fitted (`fitCovariates()$covariates`).
#' @param raw `sim$fireSense_ignitionCovariates`, the same rows, unprepared.
#' @param template `sim$ignitionFitRTM`, whose cells `pixelID` numbers.
#' @param k `spatialFieldK`.
#' @return `fireSenseUtils::fitSpatialField()`'s list.
ignitionSpatialField <- function(fit, covariates, raw, template, k) {
  expected <- fireSenseUtils::foldMeanPrediction(fit, covariates) *
    yearClimateRowMultiplier(fit$modelList$yearClimate, raw) * exposureOf(raw, "ignition")
  perPixel <- data.table::data.table(pixelID = raw$pixelID, observed = raw[[fireSenseUtils::ignitionsTxt]],
                                     expected = expected)[, lapply(.SD, sum), by = pixelID]
  fireSenseUtils::fitSpatialField(perPixel$pixelID, perPixel$observed, perPixel$expected, template, k = k)
}

#' Does a stored ignition fit's spatial field differ from this run's settings?
#'
#' A fit stored in the ledger has `modelList$spatialField` (with `kRequested`, the `spatialFieldK` it was fitted with)
#' exactly when it was fitted with `spatialField = "twoStage"`. A fit made before the parameter existed has none,
#' which is `"none"`. Only the ignitions have a field.
#'
#' @param fitted A stored `list(modelList = ...)`, or `NULL`.
#' @param igOrEsc `"ignition"` or `"escape"`.
#' @param par The module's parameters (`P(sim)`): `spatialField`, `spatialFieldK`.
#' @return `NULL` if they agree, else a sentence saying how they differ.
storedSpatialFieldProblem <- function(fitted, igOrEsc, par) {
  if (!identical(igOrEsc, "ignition")) return(NULL)
  field <- fitted$modelList$spatialField
  want <- identical(spatialFieldSetting(par), "twoStage")
  if (want != !is.null(field))
    return(paste0("it has ", if (is.null(field)) "no" else "a", " spatial field, but `spatialField` is \"",
                  spatialFieldSetting(par), "\""))
  if (want && !isTRUE(all.equal(field$kRequested, par$spatialFieldK)))
    return(paste0("its spatial field was fitted with k = ", field$kRequested, ", but `spatialFieldK` is ", par$spatialFieldK))
  NULL
}
