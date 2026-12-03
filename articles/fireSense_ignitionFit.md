---
title: "fireSense_ignitionFit Manual"
subtitle: "v.1.2.0.9018"
date: "Last updated: 2026-12-03"
output:
  bookdown::html_document2:
    toc: true
    toc_float: true
    theme: sandstone
    number_sections: false
    df_print: paged
    keep_md: yes
editor_options:
  chunk_output_type: console
bibliography: citations/references_fireSense_ignitionFit.bib
link-citations: true
always_allow_html: true
pkgdown:
  as_is: true
---

# fireSense_ignitionFit Module

<!-- the following are text references used in captions for LaTeX compatibility -->
(ref:fireSense-ignitionFit) *fireSense_ignitionFit*



#### Authors:

Eliot McIntire <eliot.mcintire@nrcan-rncan.gc.ca> [aut, cre], Ian Eddy <ian.eddy@nrcan-rncan.gc.ca> [aut], Jean Marchal <jean.d.marchal@gmail.com> [aut], Alex M Chubaty <achubaty@for-cast.ca> [ctb]
<!-- ideally separate authors with new lines, '\n' not working -->

## Module Overview

Fits models of fire ignition and, optionally, fire escape from climate and fuel covariates.
The fitted models are used by *fireSense_ignitionPredict* and *fireSense_dataPrepPredict*.
The module does not prepare data; *fireSense_dataPrepFit* supplies its inputs.
Earlier versions fitted the piecewise regression models of @Marchal:2017a, @Marchal:2017b and @Marchal:2019.

### What it does

For each process in `whichProcessesToFit` (`"ignition"`, `"escape"`):

1. Covariates are centred and scaled (`fireSenseUtils::prepareCovariatesOuter()`), if `rescaleVars = TRUE`.
   Ignition uses `fireSense_ignitionCovariates`; escape uses `fireSense_escapeCovariates` and only its rows with at least one ignition.
2. Rows are split into 5 cross-validation folds, stratified on whether the response is positive.
   The fit stops if any fold would train without a positive observation.
3. One `xgboost` model (Poisson objective) is fitted per fold, with the fold as the evaluation set.
   The AUC of each fold is calculated on its held-out rows and the mean is printed.
4. The per-fold models are returned together with the values needed to predict from them (see outputs).

Only `modelAlgorithm = "xgboost"` works: the non-xgboost modelling path was removed, and `buildModel()` now stops for any other algorithm.
`crossValType` does not change the fit; it is only used in the plot filename.
Fits are cached with `reproducible::Cache()`.

### Events

- `init`: schedules `checkData` and `run` at `.runInitialTime`.
- `checkData`: stops if `ignitionFitRTM` lacks the `nonNAs` attribute, or if `whichProcessesToFit` names neither process.
- `run`: fits and, if `.plots` is set, plots. Repeats every `.runInterval` if that is not `NA`.

### Module inputs and parameters

Table \@ref(tab:moduleInputs-fireSense-ignitionFit) lists the declared inputs.
Fitting escape also needs `fireSense_escapeCovariates` (from *fireSense_dataPrepFit*), which is not declared in the metadata.

<table class="table" style="margin-left: auto; margin-right: auto;">
<caption>(\#tab:moduleInputs-fireSense-ignitionFit)(\#tab:moduleInputs-fireSense-ignitionFit)List of (ref:fireSense-ignitionFit) input objects and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> objectName </th>
   <th style="text-align:left;"> objectClass </th>
   <th style="text-align:left;"> desc </th>
   <th style="text-align:left;"> sourceURL </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> .ELFind </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> Identifier of the polygon being fit, e.g. '6.1.1'. This becomes the `polygonID` of the row this module writes to the shared cloud fit ledger (`ignitionFitFilename` in `ignitionFitGoogleDriveFolder`). Only used, and only required, when `studyArea` is supplied. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> studyArea </td>
   <td style="text-align:left;"> SpatVector </td>
   <td style="text-align:left;"> Polygon being fit; its geometry and crs go in the ledger row. Optional: without it, this module fits every time and never reads or writes the shared ledger, as before this parameter existed. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> fireSense_ignitionCovariates </td>
   <td style="text-align:left;"> data.frame </td>
   <td style="text-align:left;"> Table of aggregated ignition covariates with annual `ignitions` counts, one row per `pixelID` and `year`. An optional column `coreFraction` (from fireSense_dataPrepFit) is the share of the pixel in the ELF's core, where the ignitions are counted: the ignition fit weights the pixel by it and is not given it as a covariate. Without it every pixel counts fully. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ignitionFitRTM </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Template raster at the resolution and extent of `fireSense_ignitionCovariates`. Its resolution and its number of non-NA cells, which must be in the attribute `nonNAs` (`attributes(ignitionFitRTM)$nonNAs`), are stored in the fitted objects. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
</tbody>
</table>

Parameters are in Table \@ref(tab:moduleParams-fireSense-ignitionFit).

<table class="table" style="margin-left: auto; margin-right: auto;">
<caption>(\#tab:moduleParams-fireSense-ignitionFit)(\#tab:moduleParams-fireSense-ignitionFit)List of (ref:fireSense-ignitionFit) parameters and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> paramName </th>
   <th style="text-align:left;"> paramClass </th>
   <th style="text-align:left;"> default </th>
   <th style="text-align:left;"> min </th>
   <th style="text-align:left;"> max </th>
   <th style="text-align:left;"> paramDesc </th>
   <th style="text-align:left;"> cacheKey </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> crossValType </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> time-ord.... </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Has no effect on the fit: `runXGBOOST()` always uses k-fold cross validation. The first element is only used in the plot filename. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> rescaleVars </td>
   <td style="text-align:left;"> logical </td>
   <td style="text-align:left;"> TRUE </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> If `TRUE`, covariates are centred and scaled with `scale()` before fitting. The centring and scaling values are returned in the `scaleData` element of the outputs. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> whichProcessesToFit </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> ignition.... </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> which processes to fit: ignition, escape, or both (the default) </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> modelAlgorithm </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> xgboost </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Model type. Only `xgboost` (any value containing 'xgb') works. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .plots </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> screen </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> See `?Plots`. If set, plots the predicted response against each covariate, for climate and fuel covariates separately, and saves it as png in `figurePath(sim)`. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .runInitialTime </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 0 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> when to start this module? By default, the start time of the simulation. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .runInterval </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> optional. Interval between two runs of this module, expressed in units of simulation time. By default, NA, which means that this module only runs once per simulation. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .seed </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Named list of seeds to use for each event (names). E.g., `list('init' = 123)` will `set.seed(123)` at the start of the init event and unset it at the end. Defaults to `NULL`, meaning that no seeds will be set. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .studyAreaName </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Human-readable name for the study area used. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .useCache </td>
   <td style="text-align:left;"> logical </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Should this entire module be run with caching activated? This is generally intended for data-type modules, where stochasticity and time are not relevant. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .neverCache </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> checkData </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Events that are never cached, whatever `.useCache` says (read by SpaDES.core, 3.2.1.9037 or later): `checkData` reads the ignition-fit ledger on Google Drive, which is not in the event's cache key, so a cached `checkData` would replay a stale answer to whether this polygon already has a fit. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ignitionFitGoogleDriveFolder </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> https://.... </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Google Drive folder url holding the shared ignition/escape fit ledger (`ignitionFitFilename`). `NULL` keeps the ledger purely local, in `inputPath(sim)`, with no Google Drive access at all (e.g. for tests). </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> escapeSizeHa </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 50 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Size (ha) of the whole fire polygon at and above which a fire escaped: the escape definition (`fireSenseUtils::escapeDefinition()`) the escape model is fitted under, as in `fireSense_dataPrepFit` (every module that has it must agree: an error otherwise). Recorded in the ledger row, so `fireSenseUtils::latestIgnitionFits()` uses only fits made under the run's definition. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> fireCauses </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> natural,.... </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> The fire cause groups of the escape definition, as in `fireSense_dataPrepFit` (which must agree: an error otherwise). Recorded in the ledger row with `escapeSizeHa`. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ignitionFitFilename </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> latest </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> File name of the shared fit ledger: an `sf` object with one row per polygon, holding its fitted `fireSense_IgnitionFitted` and `fireSense_EscapeFitted`. A name (e.g. an experiment's, starting `fireSenseIgnitionParams_`) is read and written as it is. `"latest"` (the default) reads and writes the file named for this fit's fire years, `fireSenseUtils::ignitionFitFilenameFor()`, e.g. `fireSenseIgnitionParams_1986-2024_xgboostPoisson_20261013.rds`; with no fit data, this ELF's newest usable fit in any ledger file (`fireSenseUtils::latestIgnitionFits()`). A run with `doFit = FALSE` whose named file is missing or empty reads the newest production fit instead (`fireSenseUtils::readFitLedger()`). </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> xgbMaxDepth </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 2 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> xgboost `max_depth`, the depth of each tree, of the ignition and the escape fits. Few, shallow trees (the default 2) and shrinkage pull the predictions toward the mean; deeper trees concentrate them. The defaults of the five `xgb ` parameters are the values the fits were hard-coded with, so a fit with them is the one made before they existed (`xgbSettings()`). </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> xgbLearningRate </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 0.15 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> xgboost `learning_rate`, the shrinkage of each boosting round. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> xgbNrounds </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 100 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> xgboost `nrounds`, the number of boosting rounds; with `xgbEarlyStopping`, the most a fold may use. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> xgbRegLambda </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 0.5 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> xgboost `reg_lambda`, the L2 penalty on the leaf weights. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> xgbEarlyStopping </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> `NA` (default): off, every fold boosts `xgbNrounds` rounds. A number of rounds: each fold's boosting stops once the Poisson loss of its held-out rows (`cvFolds()`, or the whole years of `yearBlockedFolds()` for the year-blocked models) has not improved for this many rounds, and the fold's model keeps the best round (at most `xgbNrounds`). The fold is chosen with its own held-out rows, so its predictions on them are slightly optimistic. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ignitionYearClimate </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> CMDsm </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> The climate covariate whose yearly ELF mean scales each year's expected ignitions, `exp(beta z)` with `beta &gt;= 0` fitted to the out-of-year totals and `z` the standardised yearly mean (`fitYearClimate()`); fixed for every ELF; revisit when all ELFs are fitted. With or without underscore (`CMD_sm` is `CMDsm`); stops if it is not a column of `fireSense_ignitionCovariates`. `NA`: no term. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> escapeYearClimate </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> As `ignitionYearClimate`, for the year's expected escapes: `exp(beta_e z)`, `beta_e &gt;= 0` fitted to the escapes' out-of-year totals, with the same `z` (the yearly mean of the ignition covariates). `NA` (default): no term, the escapes as before. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> yearClimateShape </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> loglinear </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> The shape of both year climate terms. `"loglinear"` (default): `exp(beta z)`, `beta &gt;= 0`. `"logistic"`: an S-curve through its midpoint at `z = 0` (the ELF's average year), `1 + (ratio - 1) plogis(k z)` renormalised to mean 1 over the fit years, `k &gt;= 0` and `ratio &gt;= 1` fitted to the yearly totals; it saturates beyond the fit range and its upper level over the average is bounded at 3 times the largest observed year total over the mean (`fitYearClimate()`). </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> yearClimateWeights </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> equal </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> How the fit years count in the fit of the year climate terms: `"equal"`, or `"climate"`: weight `&amp;#124;z&amp;#124;` (at least 0.25), rescaled to mean 1, so the extreme years decide the slope (`fireSenseUtils::annualYearWeights()`). </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> spatialField </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> none </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> `"none"` (default): the ignitions are predicted as fitted. `"twoStage"`: a time-constant spatial field is added to the ignition fit. Stage 1 is the xgboost fit; stage 2 is a Poisson `mgcv::bam()` of each pixel's observed ignitions summed over the fit years, with the offset `log` of its stage-1 expected ignitions and the smooth `s(x, y, k = spatialFieldK)` of the pixel centres (`fireSenseUtils::fitSpatialField()`). It is stored as `modelList$spatialField` of the ignition fit and `fireSense_ignitionPredict` multiplies each pixel's expected ignitions by `exp(f)`. A stored fit is reused only by a run with the same setting and `spatialFieldK`. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> spatialFieldK </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 400 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> The basis dimension of the spatial field's smooth `s(x, y, k)`, with `spatialField = "twoStage"`; capped at one less than the number of pixels fitted. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> doFit </td>
   <td style="text-align:left;"> logical </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Whether to fit this polygon. FALSE (default): never fit -- use the ledger's fits, and stop with an error if it holds none for this polygon (`ignitionFitFilename` picks the ledger), so a run that only predicts can never start a fit by accident. NA: do whatever is needed -- use the ledger's ignition and escape fits if it holds them for this polygon (and they fit the current covariates), otherwise fit. TRUE: always fit, replacing the ledger row (FOR DEVELOPERS ONLY: set it when the fit's INPUTS have changed, so the stored row is stale). </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> refitExisting </td>
   <td style="text-align:left;"> logical </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> DEPRECATED, use `doFit`. TRUE is `doFit = TRUE`; NA (unset) and FALSE do nothing. Overrides `doFit = FALSE` (the default), not `doFit = NA` or TRUE. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
</tbody>
</table>

### Plotting

If `.plots` is set, one figure per process: the predicted response against each covariate, with all other covariates at their mean, for climate and fuel covariates in separate panels.
It is saved as png in `figurePath(sim)`.

### Saving

Nothing is saved apart from the figure.

### Module outputs

Outputs are in Table \@ref(tab:moduleOutputs-fireSense-ignitionFit).
`fireSense_IgnitionFitted$modelList$model` is the list of per-fold models (`Fold1`, ...) plus `rocs`, the ROC curve of each fold.
`lambdaRescaleFactor` is the number of rows in the covariates divided by the number of non-NA cells in `ignitionFitRTM`.

<table class="table" style="margin-left: auto; margin-right: auto;">
<caption>(\#tab:moduleOutputs-fireSense-ignitionFit)(\#tab:moduleOutputs-fireSense-ignitionFit)List of (ref:fireSense-ignitionFit) outputs and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> objectName </th>
   <th style="text-align:left;"> objectClass </th>
   <th style="text-align:left;"> desc </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> fireSense_EscapeFitted </td>
   <td style="text-align:left;"> fireSense_EscapeFit </td>
   <td style="text-align:left;"> List of `modelList` and `scaleData`, as `fireSense_IgnitionFitted`, with `modelList` of class `fireSense_EscapeFit` (its `yearEffects` multiply the expected escapes of an ignited pixel). Either freshly fitted, or, when `studyArea` matches a row of the shared ledger, read from it. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> fireSense_IgnitionFitted </td>
   <td style="text-align:left;"> fireSense_IgnitionFit </td>
   <td style="text-align:left;"> List of `modelList` (class `fireSense_IgnitionFit`: `model`, the per-fold xgboost models and their ROC curves and out-of-fold `yearTotals`, `fittingRes`, `lambdaRescaleFactor`, `rescales`, `yearSD`: the sd of the year effect that `fireSense_burn` draws; absent in fits stored before it existed, which means 0; and, when both processes are fitted, `yearEffects`: the fitted multiplier of each fit year (`fittedYearEffects()`), which a hindcast of that year may use instead of a draw, `fireSense_burn`'s `yearEffects = "fitted"`; absent in older fits) and `scaleData` (centre and scale used to standardise the covariates). Either freshly fitted, or, when `studyArea` matches a row of the shared ledger, read from it. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ignitionFitPreRun </td>
   <td style="text-align:left;"> data.frame </td>
   <td style="text-align:left;"> Only when `studyArea` is supplied: ledger rows that overlap it, from `CacheGeo` (`NULL` if there is no previous fit): a `geometry` column, `polygonID`, and `fireSense_IgnitionFitted`/`fireSense_EscapeFitted` list-columns. </td>
  </tr>
</tbody>
</table>

### Usage


``` r
## in the same `simInit()` call as fireSense_dataPrepFit, which creates the inputs
modules <- c("fireSense_dataPrepFit", "fireSense_ignitionFit")
params <- list(
  fireSense_ignitionFit = list(whichProcessesToFit = c("ignition", "escape"), .plots = "png")
)

## after `spades()`
sim$fireSense_IgnitionFitted$modelList$model$Fold1
```

### Links to other modules

- [fireSense_dataPrepFit](https://github.com/PredictiveEcology/fireSense_dataPrepFit) creates the inputs.
- [fireSense_dataPrepPredict](https://github.com/PredictiveEcology/fireSense_dataPrepPredict) and [fireSense_ignitionPredict](https://github.com/PredictiveEcology/fireSense_ignitionPredict) use the outputs.

### Getting help

- <https://github.com/PredictiveEcology/fireSense_ignitionFit/issues>

## References

<!-- autogenerated from bibligraphy -->

