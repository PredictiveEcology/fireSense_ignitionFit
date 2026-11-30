#' Does the shared ledger already hold a fit for the polygon this run fits?
#'
#' `sim$ignitionFitPreRun` is whatever ledger rows intersect `sim$studyArea`: neighbours' fits,
#' this polygon's fit, or nothing at all. Its class therefore says nothing about *this* polygon.
#' Parallel to fireSense_SpreadFit's `hasPreRunFitForThisPolygon()`.
#'
#' @param sim A `simList`. Uses `sim$.ELFind` as the polygon identity (the ledger key). Over several
#'   ELFs (a `studyAreaLarge`, see `fireSense_ELFs`) it names them all, and each must have a row.
#' @return Logical, length one. Always `FALSE` when `sim$studyArea` was not supplied (no
#'   `sim$ignitionFitPreRun` was read).
hasPreRunIgnitionFitForThisPolygon <- function(sim) {
  sa <- sim$ignitionFitPreRun
  if (!(is(sa, "sf") || is(sa, "data.frame")) || NROW(sa) == 0L) return(FALSE)
  if (!"polygonID" %in% names(sa)) return(FALSE)
  id <- as.character(sim$.ELFind)
  if (!length(id) || anyNA(id)) return(FALSE)
  all(id %in% as.character(sa$polygonID))
}

#' Take this polygon's ignition and escape fits from the ledger instead of fitting
#'
#' @param sim A `simList`; `sim$ignitionFitPreRun` must already have a row for `sim$.ELFind`
#'   (see [hasPreRunIgnitionFitForThisPolygon()]).
#' @return `sim`, with `sim$fireSense_IgnitionFitted` and `sim$fireSense_EscapeFitted` set from
#'   the matching ledger row.
useExistingIgnitionFit <- function(sim) {
  row <- ledgerRowForThisPolygon(sim)
  message("fireSense_ignitionFit: ledger already holds ignition/escape fits for polygon ",
          paste(sim$.ELFind, collapse = ", "), "; using those instead of fitting.")
  sim$fireSense_IgnitionFitted <- row[[fireSenseUtils::ignitionFitAdditionalColNamesTxt[1]]][[1]]
  sim$fireSense_EscapeFitted <- row[[fireSenseUtils::ignitionFitAdditionalColNamesTxt[2]]][[1]]
  invisible(sim)
}

#' The ledger row for the polygon this run fits
#'
#' @param sim A `simList` for which [hasPreRunIgnitionFitForThisPolygon()] is `TRUE`.
#' @return The one row of `sim$ignitionFitPreRun` whose `polygonID` is `sim$.ELFind`.
ledgerRowForThisPolygon <- function(sim) {
  ## over several ELFs, the first one's: fireSense_ignitionPredict then uses each ELF's own fit, from
  ## fireSense_ELFs' fireSense_IgnitionFittedList
  sim$ignitionFitPreRun[which(as.character(sim$ignitionFitPreRun$polygonID) ==
                                as.character(sim$.ELFind)[1])[1], ]
}

#' Can a stored fit predict with the covariates this run would fit with?
#'
#' A fit stored in the ledger by an earlier run records the features it was trained on (its
#' xgboost boosters' `variable.names()`). If the covariates have since changed (e.g. non-forest
#' land-cover groups merged into one), `predict()` fails on the missing columns. The stored fit is
#' compatible when all its features are among the current covariate columns and every fold's booster
#' was fitted with `fireSenseUtils::ignitionObjectiveTxt` (`fireSenseUtils::storedFitProblem()`, which
#' fireSense_ignitionPredict uses too), and, with the module's parameters, its year climate term is the run's
#' (`storedYearClimateProblem()`) and its spatial field are the run's (`storedSpatialFieldProblem()`; `useExistingFitIsCompatible()`). Only xgboost fits exist (`buildModel()` stops for any other
#' algorithm). The message gives its reason.
#'
#' @param fitted A stored `list(modelList = list(model = ...), ...)`, or `NULL`.
#' @param covariates The data.table `buildModelsFitModels()` would fit with.
#' @param polygonID,type Used in the message only.
#' @return Logical, length one; `FALSE` if `fitted` is `NULL` or has no boosters.
storedFitIsCompatible <- function(fitted, covariates, polygonID = "", type = "ignition") {
  problem <- fireSenseUtils::storedFitProblem(fitted, covariates)
  if (is.null(problem)) return(TRUE)
  message("fireSense_ignitionFit: the stored ", type, " model for polygon ", polygonID, ": ", problem,
          ". Fitting again.")
  FALSE
}

#' Is every stored fit this run needs compatible with the current covariates?
#'
#' @param sim A `simList` for which [hasPreRunIgnitionFitForThisPolygon()] is `TRUE`.
#' @return Logical, length one: `storedFitIsCompatible()` for each of `P(sim)$whichProcessesToFit`. A process
#'   whose covariates are `NULL` (the fit data were not prepared, as `fireSense_dataPrepFit` does when `doFit`
#'   is `FALSE`) is not compared: `fireSense_ignitionPredict` checks the stored fit against its covariates.
useExistingFitIsCompatible <- function(sim) {
  ## Over several ELFs (a studyAreaLarge) this run's covariates pool them, while each stored model predicts
  ## on its own ELF's covariates (fireSense_dataPrepPredict): there is nothing to compare, and no fit of
  ## several ELFs to fall back on. The first ELF's model was compared, and a predict-only run stopped.
  if (length(sim$.ELFind) > 1L) return(TRUE)
  row <- ledgerRowForThisPolygon(sim)
  procs <- P(sim)$whichProcessesToFit
  ok <- vapply(procs, function(igOrEsc) {
    col <- fireSenseUtils::ignitionFitAdditionalColNamesTxt[match(igOrEsc, c("ignition", "escape"))]
    problem <- storedYearClimateProblem(row[[col]][[1]], igOrEsc, P(sim))
    if (is.null(problem)) problem <- storedSpatialFieldProblem(row[[col]][[1]], igOrEsc, P(sim))
    if (!is.null(problem)) {
      message("fireSense_ignitionFit: the stored ", igOrEsc, " model for polygon ", paste(sim$.ELFind, collapse = ", "),
              ": ", problem, ". Fitting again.")
      return(FALSE)
    }
    covs <- sim[[igOrEscNames(igOrEsc, post = "Covariates")]]
    if (is.null(covs)) {
      message("fireSense_ignitionFit: no ", igOrEsc, " fit data, so the stored model is not compared with them; ",
              "fireSense_ignitionPredict checks it against its covariates.")
      return(TRUE)
    }
    storedFitIsCompatible(row[[col]][[1]], covs,
                          polygonID = paste(sim$.ELFind, collapse = ", "), type = igOrEsc)
  }, logical(1))
  all(ok)
}

#' The functions whose bodies decide what `buildModel()` returns
#'
#' `Cache()` digests the function it is given by its own text only, so a change inside `runXGBOOST()`
#' (the objective moved from `reg:tweedie` to `count:poisson`) left the key of
#' `buildModel()` unchanged and a refit returned the old boosters. These go in its `.cacheExtra`.
#'
#' @return Named list of the functions and `fireSenseUtils::ignitionObjectiveTxt`.
buildModelCallees <- function() {
  list(runXGBOOST = runXGBOOST, cvFolds = cvFolds, stopIfFoldsLackPositives = stopIfFoldsLackPositives,
       xgbFeatureNames = fireSenseUtils::xgbFeatureNames, rocPerFold = rocPerFold, aucPerFold = aucPerFold,
       outOfFoldYearTotals = outOfFoldYearTotals, outOfFoldPrediction = outOfFoldPrediction,
       yearBlockedFolds = yearBlockedFolds, xgbSettings = xgbSettings, earlyStoppedRounds = earlyStoppedRounds,
       concentrationOf = concentrationOf, giniIndex = giniIndex,
       foldsLackPositives = foldsLackPositives, fitFoldXgboost = fitFoldXgboost, exposureOf = exposureOf,
       ignitionObjectiveTxt = fireSenseUtils::ignitionObjectiveTxt)
}
