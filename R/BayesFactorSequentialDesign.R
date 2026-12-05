BayesFactorSequentialDesignInternal <- function(jaspResults, dataset, options) {
  settings    <- .bfsdPrepareSettings(options)
  tables      <- .bfsdInitializeOutputTables(jaspResults, options, settings)
  if (.bfdPriorPlotRequested(options))
    .bfsdPriorPlot(jaspResults, settings)

  computation <- .bfsdCachedComputation(jaspResults, settings)
  settings    <- computation[["settings"]]
  result      <- computation[["result"]]

  .bfsdPopulateInitializedOutputTables(tables, settings, result)

  if (.bfdObservedAnalysisReady(dataset, options, settings)) {
    .bfdObservedAnalysisTable(
      jaspResults  = jaspResults,
      dataset      = dataset,
      options      = options,
      settings     = settings,
      key          = "sequentialEvidenceObservedAnalysis",
      position     = 16,
      sequential   = TRUE,
      dependencies = .bfsdComputationDependencies
    )
  }

  if (options[["generateReport"]])
    .bfsdReport(jaspResults, settings, result)

  if (options[["generateRCode"]])
    .bfsdRCode(jaspResults, settings, result)

  if (options[["cumulativeEvidenceProbabilitiesPlot"]])
    .bfsdStoppingProbabilitiesPlot(jaspResults, settings, result)

  if (options[["stoppingBoundariesPlot"]])
    .bfsdStoppingBoundariesPlot(jaspResults, settings, result)

  return()
}

.bfsdComputationDependencies <- c(
  "statisticalTest", "calculationTarget", "conclusiveEvidenceThresholdH1", "conclusiveEvidenceThresholdH0",
  "probabilityOfConclusiveEvidenceUnderH1", "probabilityOfConclusiveEvidenceUnderH0", "analysisPriorDirection", "lookScheduleType",
  "numberOfLooks", "initialSampleSize", "sampleSizeIncreasePerLook", "maximumSampleSize", "sampleSizeSchedule",
  "sampleSizeScheduleGroup2", "sampleSizeAllocationRatio", "firstInformationFraction",
  "informationFractionSchedule", "lowerSearchBoundForMaximumSampleSize", "upperSearchBoundForMaximumSampleSize",
  "sampleSizeSearchStrategy",
  "zTestScale", "knownStandardDeviation",
  "unitInformationSd",
  "nullPriorDistribution", "nullValue", "analysisPriorDistribution",
  "analysisPriorLocation", "analysisPriorMean", "analysisPriorScale",
  "analysisPriorSpread", "analysisPriorMode", "tPriorLocation", "tPriorScale",
  "tPriorDegreesOfFreedom", "designNullPriorDistribution", "designNullPriorMean", "designNullPriorStandardDeviation",
  "designPriorDistribution", "designPriorMean", "designPriorStandardDeviation",
  "exactIntegrationOverAllRegions", "integrationMethod", "integrationGridPoints", "integrationAbsoluteTolerance",
  "integrationRelativeTolerance", "integrationMaximumPoints", "tSearchRangeMode", "tSearchRangeLower",
  "tSearchRangeUpper"
)

# sampleSizeBasis only selects which computed design is displayed, so it does not invalidate the search
.bfsdOutputDependencies <- c(.bfsdComputationDependencies, "sampleSizeBasis")

.bfsdReportDependencies <- c(.bfsdOutputDependencies, "generateReport", "generateReportLatexFormattedOutput")
.bfsdRCodeDependencies  <- c(.bfsdComputationDependencies, "generateRCode")
.bfsdSummaryDesignDependencies                 <- c(.bfsdOutputDependencies, "designSummary", "explanatoryText")
.bfsdSummarySampleSizeDependencies             <- c(.bfsdOutputDependencies, "sampleSizeSummary", "explanatoryText")
.bfsdSummaryEvidenceDependencies               <- c(.bfsdOutputDependencies, "evidenceProbabilities", "explanatoryText")
.bfsdSummarySpecificationDependencies          <- c(.bfsdComputationDependencies, "designSpecification", "explanatoryText")
.bfsdStagewiseEvidenceDependencies             <- c(.bfsdOutputDependencies, "cumulativeEvidenceProbabilities", "explanatoryText")
.bfsdStagewiseIncrementalEvidenceDependencies  <- c(.bfsdOutputDependencies, "incrementalStoppingProbabilities", "explanatoryText")
.bfsdStagewiseStoppingBoundariesDependencies   <- c(.bfsdOutputDependencies, "stoppingBoundariesTable", "explanatoryText")

.bfsdStoppingProbabilitiesPlotDependencies <- c(
  .bfsdOutputDependencies, "cumulativeEvidenceProbabilitiesPlot",
  "combineH1H0Figures", "legendPosition", "colorPalette", "explanatoryText"
)
.bfsdStoppingBoundariesPlotDependencies <- c(
  .bfsdOutputDependencies, "stoppingBoundariesPlot", "legendPosition", "colorPalette", "explanatoryText"
)
.bfsdPriorPlotDependencies <- c(
  .bfsdComputationDependencies, "designPriorDistributionFigure", "analysisPriorDistributionFigure", "combineDesignAnalysisPriorFigures",
  "curvePoints", "legendPosition", "colorPalette", "explanatoryText"
)

.bfsdDisplaySettingNames <- c(
  "curvePoints", "combineH1H0Figures",
  "designPriorDistributionFigure", "analysisPriorDistributionFigure", "combineDesignAnalysisPriorFigures",
  "generateReportLatexFormattedOutput", "legendPosition", "colorPalette", "explanatoryText",
  "sampleSizeBasis"
)

.bfsdInitializeOutputTables <- function(jaspResults, options, settings) {
  tables <- list(
    results = if (options[["designSummary"]] && is.null(jaspResults[["sequentialEvidenceResults"]])) {
      table <- createJaspTable(title = gettext("Bayes Factor Sequential Design"))
      table$dependOn(.bfsdSummaryDesignDependencies)
      table$position <- 1
      jaspResults[["sequentialEvidenceResults"]] <- table
      table
    },
    sampleSizeSummary = if (options[["sampleSizeSummary"]] && is.null(jaspResults[["sequentialEvidenceSampleSizeSummary"]])) {
      table <- createJaspTable(title = gettext("Sample Size Operating Characteristics"))
      table$dependOn(.bfsdSummarySampleSizeDependencies)
      table$position <- 2
      jaspResults[["sequentialEvidenceSampleSizeSummary"]] <- table
      table
    },
    designOutcome = if (options[["evidenceProbabilities"]] && is.null(jaspResults[["sequentialEvidenceDesignOutcome"]])) {
      table <- createJaspTable(title = gettext("Bayes Factor Evidence Probabilities"))
      table$dependOn(.bfsdSummaryEvidenceDependencies)
      table$position <- 3
      jaspResults[["sequentialEvidenceDesignOutcome"]] <- table
      table
    },
    priors = if (options[["designSpecification"]] && is.null(jaspResults[["sequentialEvidencePriors"]])) {
      table <- createJaspTable(title = gettext("Design Specification"))
      table$dependOn(.bfsdSummarySpecificationDependencies)
      table$position <- 4
      jaspResults[["sequentialEvidencePriors"]] <- table
      table
    },
    stagewiseTotal = if (options[["cumulativeEvidenceProbabilities"]] && is.null(jaspResults[["sequentialEvidenceStagewiseTotal"]])) {
      table <- createJaspTable(title = gettext("Cumulative Evidence Probabilities by Look"))
      table$dependOn(.bfsdStagewiseEvidenceDependencies)
      table$position <- 5
      jaspResults[["sequentialEvidenceStagewiseTotal"]] <- table
      table
    },
    stagewiseIncremental = if (options[["incrementalStoppingProbabilities"]] && is.null(jaspResults[["sequentialEvidenceStagewiseIncremental"]])) {
      table <- createJaspTable(title = gettext("Incremental Stopping Probabilities by Look"))
      table$dependOn(.bfsdStagewiseIncrementalEvidenceDependencies)
      table$position <- 6
      jaspResults[["sequentialEvidenceStagewiseIncremental"]] <- table
      table
    },
    boundaries = if (options[["stoppingBoundariesTable"]] && is.null(jaspResults[["sequentialEvidenceBoundaries"]])) {
      table <- createJaspTable(title = gettext("Stopping Boundaries"))
      table$dependOn(.bfsdStagewiseStoppingBoundariesDependencies)
      table$position <- 7
      jaspResults[["sequentialEvidenceBoundaries"]] <- table
      table
    }
  )

  if (!is.null(tables[["results"]]))
    .bfsdInitializeResultsTable(tables[["results"]], settings)

  if (!is.null(tables[["sampleSizeSummary"]]))
    .bfsdInitializeSampleSizeSummaryTable(tables[["sampleSizeSummary"]], settings)

  if (!is.null(tables[["designOutcome"]]))
    .bfsdInitializeDesignOutcomeTable(tables[["designOutcome"]])

  if (!is.null(tables[["priors"]]))
    .bfsdPopulatePriorsTable(tables[["priors"]], settings)

  if (!is.null(tables[["stagewiseTotal"]]))
    .bfsdInitializeStagewiseTotalTable(tables[["stagewiseTotal"]], settings)

  if (!is.null(tables[["stagewiseIncremental"]]))
    .bfsdInitializeStagewiseIncrementalTable(tables[["stagewiseIncremental"]], settings)

  if (!is.null(tables[["boundaries"]]))
    .bfsdInitializeBoundariesTable(tables[["boundaries"]], settings)

  return(tables)
}

.bfsdInitializeResultsTable <- function(table, settings) {
  .bfsdAddResultsColumns(table, settings)
  table$setData(.bfsdEmptyResultsRow(settings))
  .bfsdAddResultsTableInitializationFootnotes(table, settings)

  return(invisible(TRUE))
}

.bfsdInitializeSampleSizeSummaryTable <- function(table, settings) {
  .bfsdAddSampleSizeSummaryColumns(table, settings)
  table$setData(.bfsdEmptySampleSizeSummaryRow(settings))

  return(invisible(TRUE))
}

.bfsdInitializeDesignOutcomeTable <- function(table) {
  .bfdAddDesignOutcomeColumns(table)
  table$setData(.bfdEmptyDesignOutcomeRow())

  return(invisible(TRUE))
}

.bfsdInitializeStagewiseTotalTable <- function(table, settings) {
  .bfsdAddStagewiseTotalColumns(table, settings)
  table$setData(.bfsdEmptyStagewiseRow(settings, "total"))

  return(invisible(TRUE))
}

.bfsdInitializeStagewiseIncrementalTable <- function(table, settings) {
  .bfsdAddStagewiseIncrementalColumns(table, settings)
  table$setData(.bfsdEmptyStagewiseRow(settings, "incremental"))

  return(invisible(TRUE))
}

.bfsdInitializeBoundariesTable <- function(table, settings) {
  .bfsdAddBoundariesColumns(table, settings)
  table$setData(.bfsdEmptyBoundariesRow(settings))

  return(invisible(TRUE))
}

.bfsdAddResultsTableInitializationFootnotes <- function(table, settings) {
  twoSidedWarningShown <- .bfsdAddTwoSidedSequentialWarning(table, settings)

  if (.bfsdUsesAdaptiveSampleSizeSearch(settings)) {
    table$addFootnote(gettext(
      "Fast adaptive maximum sample-size search is enabled. It is not guaranteed to find the smallest maximum sample size when discrete interim looks make the power curve non-monotone. Use \"Sample-size search: Exhaustive\" in the Advanced section to obtain the smallest maximum sample size."
    ))
  }

  if (.bfsdUsesTwoSidedTest(settings) && !isTRUE(twoSidedWarningShown))
    table$addFootnote(.bfsdExactIntegrationFootnote(settings))

  return(invisible(TRUE))
}

# Designs with two critical values per look, where "exact integration over all regions" matters (one-sided,
# directional and point priors have one critical value per look)
.bfsdUsesTwoSidedTest <- function(settings) {
  return(is.null(.bfsdH1BoundaryDirection(settings)) && !isTRUE(settings[["isDirectionalZTest"]]))
}

.bfsdExactIntegrationFootnote <- function(settings) {
  if (settings[["exactIntegrationOverAllRegions"]]) {
    return(gettext(
      "Exact integration over all regions is enabled. It can be slow for designs with many looks."
    ))
  } else {
    return(gettext(
      "Exact integration over all regions is disabled. Use \"Exact integration over all regions\" in the Advanced section to obtain exact sequential-design calculations."
    ))
  }
}

.bfsdAddTwoSidedSequentialWarning <- function(table, settings) {
  if (!.bfsdShowsTwoSidedSequentialWarning(settings))
    return(invisible(FALSE))

  table$addFootnote(
    gettext(
      "Two-sided sequential sample-size and power calculations can take a long time. To speed up exploratory calculations set \"Exact integration over all regions\" to FALSE."
    ),
    symbol = gettext("Warning:")
  )

  return(invisible(TRUE))
}

.bfsdShowsTwoSidedSequentialWarning <- function(settings) {
  return(
    .bfsdUsesTwoSidedTest(settings) &&
      isTRUE(settings[["exactIntegrationOverAllRegions"]]) &&
      settings[["calculationTarget"]] %in% c("sampleSize", "evidenceProbability")
  )
}

.bfsdPopulateInitializedOutputTables <- function(tables, settings, result) {
  if (!is.null(tables[["results"]]))
    .bfsdPopulateResultsTable(tables[["results"]], settings, result, columnsReady = TRUE)

  if (!is.null(tables[["sampleSizeSummary"]]))
    .bfsdPopulateSampleSizeSummaryTable(
      tables[["sampleSizeSummary"]],
      settings,
      result,
      columnsReady                 = TRUE,
      includeTargetStatusFootnotes = is.null(tables[["results"]])
    )

  if (!is.null(tables[["designOutcome"]]))
    .bfsdPopulateDesignOutcomeTable(tables[["designOutcome"]], settings, result, columnsReady = TRUE)

  if (!is.null(tables[["stagewiseTotal"]]))
    .bfsdPopulateStagewiseTotalTable(tables[["stagewiseTotal"]], settings, result, columnsReady = TRUE)

  if (!is.null(tables[["stagewiseIncremental"]]))
    .bfsdPopulateStagewiseIncrementalTable(tables[["stagewiseIncremental"]], settings, result, columnsReady = TRUE)

  if (!is.null(tables[["boundaries"]]))
    .bfsdPopulateBoundariesTable(tables[["boundaries"]], settings, result, columnsReady = TRUE)
}

.bfsdCachedComputation <- function(jaspResults, settings) {
  state <- jaspResults[["sequentialEvidenceComputation"]]
  if (!is.null(state) && !is.null(state$object))
    return(.bfdApplyCurrentSettings(state$object, settings, .bfsdDisplaySettingNames))

  state <- createJaspState()
  state$dependOn(.bfsdComputationDependencies)
  jaspResults[["sequentialEvidenceComputation"]] <- state

  result           <- try(.bfsdComputeResult(settings), silent = TRUE)
  computedSettings <- settings
  if (!jaspBase::isTryError(result) && !is.null(result[["settings"]]))
    computedSettings <- result[["settings"]]

  state$object <- list(
    settings = computedSettings,
    result   = result
  )

  return(.bfdApplyCurrentSettings(state$object, settings, .bfsdDisplaySettingNames))
}

.bfsdPrepareSettings <- function(options) {
  settings <- as.list(options)
  derivedSettings <- list(
    testType             = .bfdTestType(settings[["statisticalTest"]]),
    isIndependentSamples = grepl("independentSamples", settings[["statisticalTest"]], fixed = TRUE),
    isTTest              = grepl("TTest", settings[["statisticalTest"]], fixed = TRUE),
    isGeneralZ           = identical(settings[["statisticalTest"]], "generalZApproximation"),
    isZTest              = grepl("ZTest", settings[["statisticalTest"]], fixed = TRUE) ||
      identical(settings[["statisticalTest"]], "generalZApproximation"),
    isBinomial           = FALSE
  )
  settings[names(derivedSettings)] <- derivedSettings
  settings <- .bfdApplyZTestScale(settings)

  settings[["alternative"]] <- .bfdAnalysisPriorAlternative(settings)
  settings[["isDirectionalZTest"]] <- .bfdDirectionalZAnalysis(settings)

  return(settings)
}

.bfsdUsesSampleSizeSearch <- function(settings) {
  return(identical(settings[["calculationTarget"]], "sampleSize"))
}

.bfsdUsesSampleSizeSearchStrategy <- function(settings) {
  return(
    .bfsdUsesSampleSizeSearch(settings) &&
      !identical(settings[["lookScheduleType"]], "increase")
  )
}

.bfsdSearchLowerBound <- function(settings) {
  minimumN <- ceiling(settings[["lowerSearchBoundForMaximumSampleSize"]])

  if (identical(settings[["lookScheduleType"]], "increase"))
    minimumN <- max(minimumN, ceiling(settings[["initialSampleSize"]]))

  return(minimumN)
}

.bfsdCompleteSettings <- function(settings) {
  if (!.bfsdUsesSampleSizeSearch(settings))
    return(.bfsdApplyFixedSchedule(settings))

  return(settings)
}

.bfsdApplyFixedSchedule <- function(settings) {
  settings[["n1Seq"]] <- .bfsdSampleSizeSchedule(settings)
  settings[["n2Seq"]] <- .bfsdSampleSizeSecondGroup(settings, settings[["n1Seq"]])
  settings[["n1"]]    <- max(settings[["n1Seq"]])
  settings[["n2"]]    <- max(settings[["n2Seq"]])

  return(settings)
}

.bfsdSampleSizeSchedule <- function(settings) {
  if (settings[["lookScheduleType"]] == "custom") {
    n <- .bfsdParseNumericSchedule(settings[["sampleSizeSchedule"]], gettext("sample size schedule"), integer = TRUE)

    if (length(n) < 1)
      stop(gettext("The custom sample size schedule must contain at least one look."))

    if (any(n < 2))
      stop(gettext("All sample sizes in the custom schedule must be at least 2."))

    if (any(diff(n) <= 0))
      stop(gettext("The custom sample size schedule must be strictly increasing."))

    return(n)
  }

  if (settings[["lookScheduleType"]] == "increase")
    return(.bfsdSampleSizeIncreaseSchedule(settings))

  firstLook <- ceiling(settings[["initialSampleSize"]])
  lastLook  <- ceiling(settings[["maximumSampleSize"]])
  looks     <- settings[["numberOfLooks"]]

  if (firstLook > lastLook)
    stop(gettext("The sample size at the first look must be smaller than or equal to the maximum sample size."))

  if (looks == 1)
    return(lastLook)

  if (firstLook == lastLook)
    stop(gettext("More than one look requires a maximum sample size larger than the first-look sample size."))

  n <- unique(as.integer(round(seq(firstLook, lastLook, length.out = looks))))

  if (length(n) != looks)
    stop(gettext("The number of looks is too large for the selected first-look and maximum sample sizes."))

  return(n)
}

.bfsdSampleSizeIncreaseSchedule <- function(settings, maximumN = settings[["maximumSampleSize"]]) {
  firstLook <- ceiling(settings[["initialSampleSize"]])
  lastLook  <- ceiling(maximumN)
  increase  <- ceiling(settings[["sampleSizeIncreasePerLook"]])

  if (firstLook > lastLook)
    stop(gettext("The sample size at the first look must be smaller than or equal to the maximum sample size."))

  if (increase < 1)
    stop(gettext("The sample size increase must be at least 1."))

  n <- seq(firstLook, lastLook, by = increase)
  n <- unique(as.integer(c(n[n < lastLook], lastLook)))

  if (any(n < 2))
    stop(gettext("The generated sample-size schedule contains sample sizes smaller than 2."))

  if (any(diff(n) <= 0))
    stop(gettext("The generated sample-size schedule is not strictly increasing. Increase the maximum sample size or adjust the sample size increase."))

  return(n)
}

.bfsdSampleSizeSecondGroup <- function(settings, n1) {
  if (!settings[["isIndependentSamples"]])
    return(n1)

  if (settings[["lookScheduleType"]] == "custom") {
    n2 <- .bfsdParseNumericSchedule(settings[["sampleSizeScheduleGroup2"]], gettext("group 2 sample size schedule"), integer = TRUE)

    if (length(n2) != length(n1))
      stop(gettext("The group 1 and group 2 custom sample size schedules must have the same number of looks."))

    if (any(n2 < 2))
      stop(gettext("All group 2 sample sizes in the custom schedule must be at least 2."))

    if (any(diff(n2) <= 0))
      stop(gettext("The custom group 2 sample size schedule must be strictly increasing."))

    return(n2)
  }

  n2 <- ceiling(n1 * settings[["sampleSizeAllocationRatio"]])
  .bfsdValidateSecondGroupSampleSize(settings, n2)

  return(n2)
}

# t-tests need at least two observations per group; z-tests use the known SD and the exact ratio
.bfsdValidateSecondGroupSampleSize <- function(settings, n2) {
  if (settings[["isTTest"]] && any(n2 < 2))
    stop(gettext("The sample-size ratio leads to a second-group sample size smaller than 2."))

  return(invisible(TRUE))
}

.bfsdParseNumericSchedule <- function(text, label, integer = FALSE) {
  values <- as.character(text)
  values <- unlist(strsplit(values, "[,;[:space:]]+"))
  values <- values[nzchar(values)]
  parsed <- suppressWarnings(as.numeric(values))

  if (length(parsed) == 0 || any(!is.finite(parsed)))
    stop(gettextf("The %1$s must contain only finite numeric values.", label))

  if (any(parsed <= 0))
    stop(gettextf("The %1$s must contain only positive values.", label))

  if (integer)
    parsed <- as.integer(ceiling(parsed))

  return(parsed)
}

.bfsdComputeResult <- function(settings) {
  .bfdValidateAnalysisPrior(settings)
  settings <- .bfsdCompleteSettings(settings)

  if (.bfsdUsesSampleSizeSearch(settings))
    return(.bfsdFindMaximumSampleSize(settings))

  result <- .bfsdComputeDesignResult(settings)
  result[["settings"]] <- settings

  return(result)
}

.bfsdComputeDesignResult <- function(settings) {
  return(list(
    design = .bfsdRunDesign(settings, under = "h1"),
    null   = .bfsdRunDesign(settings, under = "h0")
  ))
}

.bfsdFindMaximumSampleSize <- function(settings) {
  minimumN <- .bfsdSearchLowerBound(settings)
  maximumN <- ceiling(settings[["upperSearchBoundForMaximumSampleSize"]])

  nrange   <- c(minimumN, maximumN)
  targets  <- c("h1", "h0")
  progress <- .bfsdMaximumSampleSizeSearchProgress(nrange)
  progressCallback <- if (is.null(progress)) NULL else progress[["callback"]]
  targetComputations <- lapply(targets, function(target) {
    .bfsdFindMaximumSampleSizeForTarget(settings, target, nrange, progressCallback)
  })
  if (!is.null(progress))
    progress[["finish"]]()
  names(targetComputations) <- targets

  targetResults <- do.call(rbind, lapply(targetComputations, `[[`, "targetResult"))

  # the displayed (common) schedule follows the reached targets; an unreached target only has the upper search bound
  reachedMaxima   <- targetResults[["maximumN"]][targetResults[["reached"]]]
  displayMaximumN <- if (length(reachedMaxima) > 0) {
    max(reachedMaxima)
  } else {
    max(vapply(targetComputations, function(x) x[["maximumN"]], numeric(1)), na.rm = TRUE)
  }
  displaySettings <- .bfsdSettingsForMaximumN(settings, displayMaximumN)
  result          <- .bfsdReuseDesignResult(targetComputations, displaySettings)
  if (is.null(result))
    result <- .bfsdComputeDesignResult(displaySettings)

  result[["settings"]] <- displaySettings
  result[["solver"]] <- list(
    maximumN           = displayMaximumN,
    targetResults      = targetResults,
    targetComputations = targetComputations
  )

  return(result)
}

# The display schedule usually equals the schedule of one target's search; reuse that target's designs then
.bfsdReuseDesignResult <- function(targetComputations, displaySettings) {
  for (computation in targetComputations) {
    if (identical(as.integer(computation[["settings"]][["n1Seq"]]), as.integer(displaySettings[["n1Seq"]])) &&
        identical(as.integer(computation[["settings"]][["n2Seq"]]), as.integer(displaySettings[["n2Seq"]])))
      return(computation[["designResult"]])
  }

  return(NULL)
}

.bfsdMaximumSampleSizeSearchProgress <- function(nrange) {
  if (!jaspBase::jaspResultsCalledFromJasp())
    return(NULL)

  expectedTicks <- .bfsdMaximumSampleSizeSearchProgressTicks(nrange)
  if (!is.finite(expectedTicks) || expectedTicks < 1)
    return(NULL)

  startProgressbar(expectedTicks, gettext("Searching maximum sample size"))

  targets        <- c("h1", "h0")
  ticks          <- 0L
  targetTicks    <- stats::setNames(integer(length(targets)), targets)
  ticksPerTarget <- .bfsdMaximumSampleSizeSearchProgressTicksForTarget(nrange)

  tickTo <- function(totalTicks) {
    totalTicks <- min(expectedTicks, max(0L, as.integer(ceiling(totalTicks))))
    tickCount  <- totalTicks - ticks
    if (tickCount <= 0L)
      return(invisible(FALSE))

    for (i in seq_len(tickCount))
      progressbarTick()

    ticks <<- ticks + tickCount
    invisible(TRUE)
  }

  callback <- function(info) {
    target <- tolower(info[["target"]])
    targetIndex <- match(target, targets)
    if (is.na(targetIndex))
      targetIndex <- 1L

    previousTargetTicks <- targetTicks[[targetIndex]]
    currentTargetTicks  <- .bfsdProgressTicksFromSearchInfo(
      info               = info,
      nrange             = nrange,
      previousTargetTicks = previousTargetTicks,
      maximumTargetTicks = ticksPerTarget
    )

    targetTicks[[targetIndex]] <<- currentTargetTicks
    tickTo((targetIndex - 1L) * ticksPerTarget + currentTargetTicks)
  }

  list(
    callback = callback,
    finish   = function() tickTo(expectedTicks)
  )
}

.bfsdMaximumSampleSizeSearchProgressTicks <- function(nrange) {
  maximumEvaluationsPerTarget <- .bfsdMaximumSampleSizeSearchProgressTicksForTarget(nrange)

  return(2L * maximumEvaluationsPerTarget)
}

.bfsdMaximumSampleSizeSearchProgressTicksForTarget <- function(nrange) {
  return(ceiling(nrange[2]) - ceiling(nrange[1]) + 1L)
}

.bfsdProgressTicksFromSearchInfo <- function(info, nrange, previousTargetTicks, maximumTargetTicks) {
  ticks <- previousTargetTicks + 1L

  n <- info[["n"]]
  if (length(n) == 1 && is.finite(n)) {
    infoRange <- info[["nrange"]]
    if (is.null(infoRange) || length(infoRange) != 2 || !all(is.finite(infoRange)))
      infoRange <- nrange

    lower <- ceiling(infoRange[1])
    ticks <- max(ticks, ceiling(n) - lower + 1L)
  }

  return(min(maximumTargetTicks, max(1L, ticks)))
}

.bfsdFindMaximumSampleSizeForTarget <- function(settings, target, nrange, progress = NULL) {
  search         <- .bfsdRunMaximumSampleSizeSearch(settings, target, nrange, progress)
  maximumN       <- .bfsdSearchMaximumN(search)
  targetSettings <- .bfsdSettingsForSequentialSearch(settings, search, maximumN)
  # the search already evaluated the design under this target's own design prior; only the other one is computed
  otherUnder     <- if (target == "h1") "h0" else "h1"
  designResult   <- list(
    design = if (target == "h1") search[["result"]] else .bfsdRunDesign(targetSettings, under = otherUnder),
    null   = if (target == "h0") search[["result"]] else .bfsdRunDesign(targetSettings, under = otherUnder)
  )
  targetResult   <- .bfsdTargetResults(settings, designResult, target)
  reached        <- isTRUE(search[["reached"]]) && isTRUE(targetResult[["reached"]][1])

  targetResult[["reached"]] <- reached
  if (!reached)
    targetResult[["actualProbability"]] <- NA_real_

  targetResult[["maximumN"]] <- if (reached) max(targetSettings[["n1Seq"]], na.rm = TRUE) else NA_integer_

  return(list(
    maximumN     = max(targetSettings[["n1Seq"]], na.rm = TRUE),
    targetResult = targetResult,
    settings     = targetSettings,
    designResult = designResult
  ))
}

.bfsdRunMaximumSampleSizeSearch <- function(settings, target, nrange, progress = NULL) {
  searchFunction <- if (settings[["isZTest"]]) bfpwr::nbf01seq else bfpwr::ntbf01seq

  args <- c(
    .bfsdMaximumSampleSizeSearchArguments(settings, target, nrange),
    .bfsdIntegrationArguments(settings)
  )

  if (!is.null(progress))
    args[["progress"]] <- progress

  do.call(
    what = searchFunction,
    args = args
  )
}

.bfsdMaximumSampleSizeSearchArguments <- function(settings, target, nrange) {
  args <- if (settings[["isZTest"]]) {
    .bfsdZMaximumSampleSizeSearchArguments(settings, target)
  } else {
    .bfsdTMaximumSampleSizeSearchArguments(settings, target)
  }
  searchArgs <- list(
    target  = .bfsdSearchTarget(target),
    nrange  = nrange,
    strict  = settings[["exactIntegrationOverAllRegions"]],
    integer = TRUE,
    details = TRUE
  )

  if (.bfsdUsesSampleSizeSearchStrategy(settings))
    searchArgs[["search"]] <- settings[["sampleSizeSearchStrategy"]]

  return(c(
    args,
    searchArgs,
    .bfsdSearchScheduleArguments(settings)
  ))
}

.bfsdZMaximumSampleSizeSearchArguments <- function(settings, target) {
  return(c(
    list(
      k1    = 1 / settings[["conclusiveEvidenceThresholdH1"]],
      k0    = settings[["conclusiveEvidenceThresholdH0"]],
      power = .bfdTargetPower(settings, target),
      usd   = .bfdZUnitStandardDeviation(settings)
    ),
    .bfsdZPriorArguments(settings, under = target)
  ))
}

.bfsdTMaximumSampleSizeSearchArguments <- function(settings, target) {
  return(c(
    list(
      k1    = 1 / settings[["conclusiveEvidenceThresholdH1"]],
      k0    = settings[["conclusiveEvidenceThresholdH0"]],
      power = .bfdTargetPower(settings, target)
    ),
    .bfsdTPriorArguments(settings, under = target),
    list(
      ratio  = if (settings[["isIndependentSamples"]]) settings[["sampleSizeAllocationRatio"]] else 1,
      trange = .bfdTSearchRangeArgument(settings)
    )
  ))
}

# bfpwr names the sequential search targets "H1" and "H0"
.bfsdSearchTarget <- function(target) {
  return(switch(target, h1 = "H1", h0 = "H0", stop(gettextf("Invalid target '%1$s'.", target))))
}

# Analysis and design prior arguments of pbf01seq() and nbf01seq(), on the original parameter scale. The
# composite directional test is computed as theta <= null vs. theta > null; for "less" all locations are
# reflected around the null value.
.bfsdZPriorArguments <- function(settings, under) {
  analysisPrior <- .bfsdZAnalysisPrior(settings)
  designPrior   <- .bfdContinuousDesignPrior(settings, under)

  args <- list(
    null        = settings[["nullValue"]],
    pm          = analysisPrior[["pm"]],
    psd         = analysisPrior[["psd"]],
    dpm         = .bfsdDirectionalMean(settings, designPrior[["mean"]]),
    dpsd        = designPrior[["sd"]],
    type        = analysisPrior[["type"]],
    alternative = .bfdZAlternative(settings)
  )

  # the moment prior is centered at the null value and has no mean argument
  if (is.null(analysisPrior[["pm"]]))
    args[["pm"]] <- NULL

  return(args)
}

# Analysis and design prior arguments of ptbf01seq() and ntbf01seq(). These functions test against zero, so
# the prior locations are centered at the null value.
.bfsdTPriorArguments <- function(settings, under) {
  designPrior <- .bfdContinuousDesignPrior(settings, under)

  return(list(
    plocation   = .bfdTPriorLocationRelative(settings),
    pscale      = settings[["tPriorScale"]],
    pdf         = .bfdTPriorDf(settings),
    dpm         = designPrior[["mean"]] - settings[["nullValue"]],
    dpsd        = designPrior[["sd"]],
    type        = settings[["testType"]],
    alternative = settings[["alternative"]]
  ))
}

.bfsdSearchScheduleArguments <- function(settings) {
  if (settings[["lookScheduleType"]] == "increase") {
    return(list(
      minN = ceiling(settings[["initialSampleSize"]]),
      by   = ceiling(settings[["sampleSizeIncreasePerLook"]])
    ))
  }

  return(list(timing = .bfsdInformationFractions(settings)))
}

.bfsdSearchMaximumN <- function(search) {
  maximumN <- search[["maximumN"]]

  if (length(maximumN) != 1 || !is.finite(maximumN) || is.null(search[["result"]]))
    stop(.bfsdSearchErrorMessage(search))

  return(as.integer(ceiling(maximumN)))
}

# bfpwr reports why a search candidate failed (e.g. a too narrow t search range); show it instead of a generic message
.bfsdSearchErrorMessage <- function(search) {
  error <- search[["error"]]
  if (is.character(error) && length(error) > 0 && nzchar(error[1]))
    return(gettextf("The maximum sample-size search failed: %1$s", error[1]))

  return(gettext("The bfpwr sample-size search did not return a sequential design."))
}

.bfsdSettingsForSequentialSearch <- function(settings, search, maximumN) {
  candidate <- .bfsdSettingsForMaximumN(settings, maximumN)
  n1Seq     <- .bfsdSearchResultN1(search)

  candidate[["n1Seq"]] <- as.integer(ceiling(n1Seq))

  n2Seq <- .bfsdSearchResultN2(search)
  candidate[["n2Seq"]] <- if (!is.null(n2Seq)) {
    as.integer(ceiling(n2Seq))
  } else if (candidate[["isIndependentSamples"]]) {
    as.integer(ceiling(candidate[["n1Seq"]] * candidate[["sampleSizeAllocationRatio"]]))
  } else {
    candidate[["n1Seq"]]
  }

  if (candidate[["isIndependentSamples"]])
    .bfsdValidateSecondGroupSampleSize(candidate, candidate[["n2Seq"]])

  candidate[["n1"]] <- max(candidate[["n1Seq"]])
  candidate[["n2"]] <- max(candidate[["n2Seq"]])

  return(candidate)
}

.bfsdSearchResultN1 <- function(search) {
  design <- search[["result"]]
  if (is.null(design))
    stop(gettext("The bfpwr sample-size search did not return a sequential design."))

  if (!is.null(design[["n1"]]))
    return(design[["n1"]])

  if (!is.null(design[["n"]]))
    return(design[["n"]])

  stop(gettext("The bfpwr sample-size search result did not contain a sample-size schedule."))
}

.bfsdSearchResultN2 <- function(search) {
  design <- search[["result"]]
  if (is.null(design))
    stop(gettext("The bfpwr sample-size search did not return a sequential design."))

  if (is.null(design[["n2"]]))
    return(NULL)

  return(design[["n2"]])
}

.bfsdDesignContext <- function(settings, designResult) {
  return(list(
    settings     = settings,
    designResult = designResult,
    n1Seq        = settings[["n1Seq"]],
    n2Seq        = settings[["n2Seq"]]
  ))
}

.bfsdTargetContext <- function(settings, result, target) {
  targetComputations <- result[["solver"]][["targetComputations"]]
  computation <- if (is.null(targetComputations)) NULL else targetComputations[[target]]
  targetSettings <- settings
  targetResult   <- result

  if (!is.null(computation)) {
    if (!is.null(computation[["settings"]]))
      targetSettings <- computation[["settings"]]

    if (!is.null(computation[["designResult"]]))
      targetResult <- computation[["designResult"]]
  }

  return(.bfsdDesignContext(targetSettings, targetResult))
}

.bfsdSampleSizeBasisTarget <- function(settings, under) {
  if (!.bfsdUsesSampleSizeSearch(settings))
    return(NULL)

  return(.bfdSampleSizeBasisTarget(settings[["sampleSizeBasis"]], under))
}

.bfsdBasisContext <- function(settings, result, under) {
  target <- .bfsdSampleSizeBasisTarget(settings, under)
  if (is.null(target))
    return(.bfsdDesignContext(settings, result))

  return(.bfsdTargetContext(settings, result, target))
}

.bfsdCommonBasisContext <- function(settings, result) {
  target <- if (.bfsdUsesSampleSizeSearch(settings)) .bfdCommonSampleSizeBasisTarget(settings[["sampleSizeBasis"]]) else NULL
  if (is.null(target))
    return(.bfsdDesignContext(settings, result))

  return(.bfsdTargetContext(settings, result, target))
}

.bfsdBasisTargetReached <- function(settings, result, under) {
  if (!.bfsdUsesSampleSizeSearch(settings))
    return(TRUE)

  target <- .bfsdSampleSizeBasisTarget(settings, under)
  if (is.null(target))
    target <- under

  targetRows <- result[["solver"]][["targetResults"]]
  if (is.null(targetRows) || is.null(targetRows[["target"]]) || is.null(targetRows[["reached"]]))
    return(TRUE)

  index <- which(targetRows[["target"]] == target)
  if (length(index) == 0)
    return(FALSE)

  return(isTRUE(targetRows[["reached"]][index[1]]))
}

.bfsdTargetResults <- function(settings, result, targets = c("h1", "h0")) {
  rows <- lapply(targets, function(target) {
    design <- if (target == "h0") result[["null"]] else result[["design"]]
    targetPower <- .bfdTargetPower(settings, target)
    actualPower <- .bfsdFinalTargetProbability(design, target)
    data.frame(
      target            = target,
      targetProbability = targetPower,
      actualProbability = actualPower,
      reached           = is.finite(actualPower) && actualPower >= targetPower,
      stringsAsFactors  = FALSE
    )
  })

  return(do.call(rbind, rows))
}

.bfsdDisplayMaximumFootnote <- function(settings, result) {
  # only the common design of the "both design hypotheses" basis uses the largest maximum sample size
  if (!identical(settings[["sampleSizeBasis"]], "bothHypotheses"))
    return(NULL)

  targetRows <- result[["solver"]][["targetResults"]]
  if (is.null(targetRows) || is.null(targetRows[["maximumN"]]))
    return(NULL)

  reached <- !is.na(targetRows[["maximumN"]])
  if (sum(reached) < 2 || length(unique(targetRows[["maximumN"]][reached])) < 2)
    return(NULL)

  return(gettext("Stagewise evidence tables and figures are evaluated through the largest computed maximum sample size."))
}

.bfsdFinalTargetProbability <- function(design, target) {
  if (target == "h1")
    return(.bfdClampProbability(utils::tail(design[["cumpH1"]], 1)))

  return(.bfdClampProbability(utils::tail(design[["cumpH0"]], 1)))
}

.bfsdSettingsForMaximumN <- function(settings, maximumN) {
  maximumN <- as.integer(ceiling(maximumN))
  if (settings[["lookScheduleType"]] == "increase") {
    n1Seq <- .bfsdSampleSizeIncreaseSchedule(settings, maximumN)
  } else {
    fractions <- .bfsdInformationFractions(settings)
    n1Seq <- as.integer(ceiling(maximumN * fractions - sqrt(.Machine$double.eps)))
    n1Seq[length(n1Seq)] <- maximumN
  }

  if (any(n1Seq < 2))
    stop(gettext("The generated sample-size schedule contains sample sizes smaller than 2."))

  if (any(diff(n1Seq) <= 0))
    stop(gettext("The generated sample-size schedule is not strictly increasing. Increase the maximum sample size or adjust the information fractions."))

  candidate <- settings
  candidate[["n1Seq"]] <- n1Seq
  candidate[["n2Seq"]] <- if (candidate[["isIndependentSamples"]]) as.integer(ceiling(n1Seq * candidate[["sampleSizeAllocationRatio"]])) else n1Seq
  if (candidate[["isIndependentSamples"]])
    .bfsdValidateSecondGroupSampleSize(candidate, candidate[["n2Seq"]])
  candidate[["n1"]]    <- max(candidate[["n1Seq"]])
  candidate[["n2"]]    <- max(candidate[["n2Seq"]])

  return(candidate)
}

.bfsdInformationFractions <- function(settings) {
  if (settings[["lookScheduleType"]] != "custom") {
    if (settings[["numberOfLooks"]] == 1)
      return(1)

    return(seq(settings[["firstInformationFraction"]], 1, length.out = settings[["numberOfLooks"]]))
  }

  fractions <- .bfsdParseNumericSchedule(settings[["informationFractionSchedule"]], gettext("information fraction schedule"))

  if (length(fractions) < 1)
    stop(gettext("The information fraction schedule must contain at least one look."))

  if (any(fractions > 1))
    stop(gettext("Information fractions must be less than or equal to 1."))

  if (any(diff(fractions) <= 0))
    stop(gettext("The information fraction schedule must be strictly increasing."))

  if (!isTRUE(all.equal(utils::tail(fractions, 1), 1, tolerance = sqrt(.Machine$double.eps))))
    stop(gettext("The information fraction schedule must end at 1."))

  return(fractions)
}

.bfsdRunDesign <- function(settings, under) {
  if (settings[["isZTest"]])
    return(do.call(bfpwr::pbf01seq, .bfsdZDesignArguments(settings, under)))

  return(do.call(bfpwr::ptbf01seq, .bfsdTDesignArguments(settings, under)))
}

.bfsdZDesignArguments <- function(settings, under) {
  return(c(
    list(
      k1 = 1 / settings[["conclusiveEvidenceThresholdH1"]],
      k0 = settings[["conclusiveEvidenceThresholdH0"]],
      se = .bfsdStandardErrors(settings),
      n  = settings[["n1Seq"]]
    ),
    .bfsdZPriorArguments(settings, under),
    list(strict = settings[["exactIntegrationOverAllRegions"]]),
    .bfsdIntegrationArguments(settings)
  ))
}

.bfsdTDesignArguments <- function(settings, under) {
  return(c(
    list(
      k1 = 1 / settings[["conclusiveEvidenceThresholdH1"]],
      k0 = settings[["conclusiveEvidenceThresholdH0"]]
    ),
    .bfdTTestSampleSizeArguments(settings, settings[["n1Seq"]], settings[["n2Seq"]]),
    .bfsdTPriorArguments(settings, under),
    list(
      strict = settings[["exactIntegrationOverAllRegions"]],
      trange = .bfdTSearchRangeArgument(settings)
    ),
    .bfsdIntegrationArguments(settings)
  ))
}

# Custom group 2 schedules give the group sizes directly; otherwise the exact allocation ratio is used, as in the
# bfpwr maximum sample-size search
.bfsdStandardErrors <- function(settings) {
  if (settings[["isIndependentSamples"]] && identical(settings[["lookScheduleType"]], "custom"))
    return(settings[["knownStandardDeviation"]] * sqrt(1 / settings[["n1Seq"]] + 1 / settings[["n2Seq"]]))

  return(.bfdZUnitStandardDeviation(settings) / sqrt(settings[["n1Seq"]]))
}

.bfsdZAnalysisPrior <- function(settings) {
  if (.bfdUsesDirectionalZTest(settings)) {
    return(list(
      type = "directional",
      pm   = .bfsdDirectionalMean(settings, .bfdZAnalysisPriorMean(settings)),
      psd  = .bfdZAnalysisPriorSd(settings)
    ))
  }

  if (settings[["analysisPriorDistribution"]] %in% c("point", "normal")) {
    return(list(
      type = "normal",
      pm   = .bfdZAnalysisPriorMean(settings),
      psd  = .bfdZAnalysisPriorSd(settings)
    ))
  }

  return(list(
    type = "moment",
    pm   = NULL,
    psd  = .bfdMomentPriorSpread(settings)
  ))
}

# bfpwr's directional test is theta <= null vs. theta > null; reflect locations around the null for "less"
.bfsdDirectionalMean <- function(settings, mean) {
  if (!.bfdUsesDirectionalZTest(settings) || settings[["alternative"]] != "less")
    return(mean)

  return(2 * settings[["nullValue"]] - mean)
}

.bfsdIntegrationArguments <- function(settings) {
  args <- list(method = settings[["integrationMethod"]])

  if (settings[["integrationMethod"]] == "lpmvnorm")
    args[["ngrid"]] <- settings[["integrationGridPoints"]]

  if (settings[["integrationMethod"]] == "pmvnorm") {
    args[["abseps"]] <- settings[["integrationAbsoluteTolerance"]]
    args[["releps"]] <- settings[["integrationRelativeTolerance"]]
    args[["maxpts"]] <- settings[["integrationMaximumPoints"]]
  }

  return(args)
}

.bfsdPopulateResultsTable <- function(table, settings, result, columnsReady = FALSE) {
  if (!isTRUE(columnsReady))
    .bfsdAddResultsColumns(table, settings)

  if (jaspBase::isTryError(result)) {
    table$setError(gettextf("Unable to compute Bayes factor sequential design: %1$s", .bfdCleanError(result)))
    return()
  }

  table$setData(.bfsdResultsRow(settings, result))

  combinedSampleSizeFootnote <- .bfsdCombinedMaximumSampleSizeFootnote(settings, result)
  if (!is.null(combinedSampleSizeFootnote))
    table$addFootnote(combinedSampleSizeFootnote)

  displayMaximumFootnote <- .bfsdDisplayMaximumFootnote(settings, result)
  if (!is.null(displayMaximumFootnote))
    table$addFootnote(displayMaximumFootnote)

  unreachedTargetsFootnote <- .bfsdUnreachedTargetsFootnote(result)
  if (!is.null(unreachedTargetsFootnote))
    table$addFootnote(unreachedTargetsFootnote)

  if (.bfsdShowsIntegerSampleSizeScheduleFootnote(settings))
    table$addFootnote(gettext("Due to integer sample-size schedules, Pr(Conclusive Evidence) can exceed the target probability."))

  if (settings[["isIndependentSamples"]])
    table$addFootnote(gettext("For independent samples, N\u2081 is the sample size in group 1 and N\u2082 is rounded up from the requested N\u2082/N\u2081 sample-size ratio, unless a custom group 2 schedule is supplied."))

  .bfdAddExplanationFootnotes(table, settings, .bfsdResultsTableExplanation(settings))
}

.bfsdAddResultsColumns <- function(table, settings) {
  computed    <- gettext("Computed")
  userDefined <- gettext("User Defined")

  table$addColumnInfo(name = "designPrior", title = gettext("Design Prior"), type = "string")
  table$addColumnInfo(name = "evidenceThreshold", title = gettext("Evidence Threshold"), type = "string", overtitle = userDefined)

  if (.bfsdUsesSampleSizeSearch(settings)) {
    table$addColumnInfo(name = "targetProbability", title = gettext("Target Probability"), type = "number", overtitle = userDefined)
  }

  table$addColumnInfo(name = "actualProbability", title = gettext("Achieved Probability"), type = "number", overtitle = computed)

  if (settings[["isIndependentSamples"]]) {
    table$addColumnInfo(name = "maximumN1", title = gettext("Maximum N\u2081"), type = "integer", overtitle = computed)
    table$addColumnInfo(name = "maximumN2", title = gettext("Maximum N\u2082"), type = "integer", overtitle = computed)
  } else {
    table$addColumnInfo(name = "maximumN", title = gettext("Maximum N"), type = "integer", overtitle = computed)
  }

}

.bfsdEmptyResultsRow <- function(settings) {
  columns <- c(
    "designPrior",
    "evidenceThreshold",
    if (.bfsdUsesSampleSizeSearch(settings)) "targetProbability",
    "actualProbability",
    if (settings[["isIndependentSamples"]]) c("maximumN1", "maximumN2"),
    if (!settings[["isIndependentSamples"]]) "maximumN"
  )

  return(.bfdEmptyTableRow(
    columns        = columns,
    stringColumns  = c("designPrior", "evidenceThreshold"),
    integerColumns = if (settings[["isIndependentSamples"]]) c("maximumN1", "maximumN2") else "maximumN"
  ))
}

.bfsdResultsRow <- function(settings, result) {
  targetRows <- .bfsdMainTargetRows(settings, result)
  row <- data.frame(
    designPrior       = vapply(targetRows[["target"]], .bfdUnderLabel, character(1)),
    evidenceThreshold = vapply(targetRows[["target"]], function(target) .bfdEvidenceThresholdLabel(settings, target), character(1)),
    actualProbability = targetRows[["actualProbability"]],
    stringsAsFactors = FALSE
  )

  if (.bfsdUsesSampleSizeSearch(settings))
    row[["targetProbability"]] <- targetRows[["targetProbability"]]

  for (i in seq_len(nrow(targetRows))) {
    maximum <- .bfsdMaximumSampleSizes(settings, result, targetRows[["target"]][i])
    if (settings[["isIndependentSamples"]]) {
      row[["maximumN1"]][i] <- maximum[["n1"]]
      row[["maximumN2"]][i] <- maximum[["n2"]]
    } else {
      row[["maximumN"]][i] <- maximum[["n1"]]
    }
  }

  if (.bfsdUsesSampleSizeSearch(settings))
    row <- .bfsdBlankUnreachedRows(row, targetRows)

  columnOrder <- c(
    "designPrior", "evidenceThreshold",
    if (.bfsdUsesSampleSizeSearch(settings)) "targetProbability",
    "actualProbability",
    if (settings[["isIndependentSamples"]]) c("maximumN1", "maximumN2"),
    if (!settings[["isIndependentSamples"]]) "maximumN"
  )
  row <- row[, columnOrder, drop = FALSE]
  row.names(row) <- NULL

  return(row)
}

.bfsdResultsTableExplanation <- function(settings) {
  if (.bfsdUsesSampleSizeSearch(settings)) {
    return(gettext(
      "This table reports the maximum sample size schedule needed to reach the target probability of conclusive evidence at the planned looks."
    ))
  }

  gettext(
    "This table evaluates the selected sequential design through the final look. Achieved probabilities are cumulative stopping probabilities for conclusive evidence under the corresponding design prior."
  )
}

.bfsdUsesAdaptiveSampleSizeSearch <- function(settings) {
  return(
    .bfsdUsesSampleSizeSearchStrategy(settings) &&
      identical(settings[["sampleSizeSearchStrategy"]], "adaptive")
  )
}

.bfsdShowsIntegerSampleSizeScheduleFootnote <- function(settings) {
  return(
    .bfsdUsesSampleSizeSearch(settings) &&
      !.bfsdUsesAdaptiveSampleSizeSearch(settings)
  )
}

.bfsdSampleSizeSummaryExplanation <- function() {
  gettext(
    "Mean sample size and SD describe how much data the sequential design is expected to use under each design prior. They are averages over hypothetical repetitions of the planned study."
  )
}

.bfsdDesignOutcomeTableExplanation <- function() {
  gettext(
    "Rows condition on the design prior used to generate hypothetical sequential studies. Diagonal cells are conclusive evidence for the true hypothesis, off-diagonal cells are misleading evidence, and the middle column is the probability of reaching the final look without a conclusion."
  )
}

.bfsdStagewiseTotalExplanation <- function() {
  gettext(
    "Cumulative probabilities show the probability that the study has stopped by each look. The inconclusive column is the probability that no stopping rule has been crossed yet."
  )
}

.bfsdStagewiseIncrementalExplanation <- function() {
  gettext(
    "Each row gives the probability of first reaching an evidence threshold at that look. Summing these probabilities over looks gives the cumulative probability of stopping at that threshold."
  )
}

.bfsdBoundariesTableExplanation <- function() {
  gettext(
    "Stopping boundaries are the test-statistic values that correspond to the selected Bayes factor thresholds at each look. Crossing a boundary triggers stopping for H\u2081 or H\u2080."
  )
}

.bfsdPopulateSampleSizeSummaryTable <- function(table, settings, result, columnsReady = FALSE, includeTargetStatusFootnotes = FALSE) {
  if (!isTRUE(columnsReady))
    .bfsdAddSampleSizeSummaryColumns(table, settings)

  if (jaspBase::isTryError(result)) {
    table$setError(gettextf("Unable to compute sample size summary: %1$s", .bfdCleanError(result)))
    return()
  }

  table$setData(.bfsdSampleSizeSummaryRows(settings, result))

  if (isTRUE(includeTargetStatusFootnotes)) {
    unreachedTargetsFootnote <- .bfsdUnreachedTargetsFootnote(result)
    if (!is.null(unreachedTargetsFootnote))
      table$addFootnote(unreachedTargetsFootnote)
  }

  .bfdAddExplanationFootnotes(table, settings, .bfsdSampleSizeSummaryExplanation())
}

.bfsdAddSampleSizeSummaryColumns <- function(table, settings) {
  table$addColumnInfo(name = "designPrior", title = gettext("Design Prior"), type = "string")
  if (.bfsdUsesSampleSizeSearch(settings))
    table$addColumnInfo(name = "evidenceThreshold", title = gettext("Evidence Threshold"), type = "string", overtitle = gettext("User Defined"))
  table$addColumnInfo(name = "looks", title = gettext("Looks"), type = "integer")

  if (settings[["isIndependentSamples"]]) {
    table$addColumnInfo(name = "firstN1", title = "N\u2081", type = "integer", overtitle = gettext("First Look"))
    table$addColumnInfo(name = "firstN2", title = "N\u2082", type = "integer", overtitle = gettext("First Look"))
    table$addColumnInfo(name = "maximumN1", title = "N\u2081", type = "integer", overtitle = gettext("Maximum Sample Size"))
    table$addColumnInfo(name = "maximumN2", title = "N\u2082", type = "integer", overtitle = gettext("Maximum Sample Size"))
    table$addColumnInfo(name = "meanN1", title = "N\u2081", type = "number", overtitle = gettext("Mean Sample Size"))
    table$addColumnInfo(name = "meanN2", title = "N\u2082", type = "number", overtitle = gettext("Mean Sample Size"))
    table$addColumnInfo(name = "sdN1", title = "N\u2081", type = "number", overtitle = gettext("Standard Deviation"))
    table$addColumnInfo(name = "sdN2", title = "N\u2082", type = "number", overtitle = gettext("Standard Deviation"))
  } else {
    table$addColumnInfo(name = "firstN", title = "N", type = "integer", overtitle = gettext("First Look"))
    table$addColumnInfo(name = "maximumN", title = "N", type = "integer", overtitle = gettext("Maximum Sample Size"))
    table$addColumnInfo(name = "meanN", title = "N", type = "number", overtitle = gettext("Mean Sample Size"))
    table$addColumnInfo(name = "sdN", title = "N", type = "number", overtitle = gettext("Standard Deviation"))
  }
}

.bfsdEmptySampleSizeSummaryRow <- function(settings) {
  columns <- c(
    "designPrior",
    if (.bfsdUsesSampleSizeSearch(settings)) "evidenceThreshold",
    "looks",
    if (settings[["isIndependentSamples"]]) {
      c("firstN1", "firstN2", "maximumN1", "maximumN2", "meanN1", "meanN2", "sdN1", "sdN2")
    } else {
      c("firstN", "maximumN", "meanN", "sdN")
    }
  )
  integerColumns <- c(
    "looks",
    if (settings[["isIndependentSamples"]]) c("firstN1", "firstN2", "maximumN1", "maximumN2") else c("firstN", "maximumN")
  )

  return(.bfdEmptyTableRow(
    columns        = columns,
    stringColumns  = c("designPrior", "evidenceThreshold"),
    integerColumns = integerColumns
  ))
}

.bfsdSampleSizeSummaryRows <- function(settings, result) {
  targetRows <- .bfsdMainTargetRows(settings, result)
  if (.bfsdUsesSampleSizeSearch(settings)) {
    rows <- data.frame(
      designPrior       = vapply(targetRows[["target"]], .bfdUnderLabel, character(1)),
      evidenceThreshold = vapply(targetRows[["target"]], function(target) .bfdEvidenceThresholdLabel(settings, target), character(1)),
      looks             = NA_integer_,
      stringsAsFactors = FALSE
    )
  } else {
    rows <- data.frame(
      designPrior = vapply(targetRows[["target"]], .bfdUnderLabel, character(1)),
      looks       = NA_integer_,
      stringsAsFactors = FALSE
    )
  }

  for (i in seq_len(nrow(targetRows))) {
    target   <- targetRows[["target"]][i]
    expected <- .bfsdExpectedSampleSizes(settings, result, target)
    context  <- .bfsdBasisContext(settings, result, target)
    rows[["looks"]][i] <- length(context[["n1Seq"]])
    if (settings[["isIndependentSamples"]]) {
      rows[["firstN1"]][i]   <- context[["n1Seq"]][1]
      rows[["firstN2"]][i]   <- context[["n2Seq"]][1]
      rows[["maximumN1"]][i] <- max(context[["n1Seq"]])
      rows[["maximumN2"]][i] <- max(context[["n2Seq"]])
      rows[["meanN1"]][i]    <- expected[["n1"]][["mean"]]
      rows[["meanN2"]][i]    <- expected[["n2"]][["mean"]]
      rows[["sdN1"]][i]      <- expected[["n1"]][["sd"]]
      rows[["sdN2"]][i]      <- expected[["n2"]][["sd"]]
    } else {
      rows[["firstN"]][i]   <- context[["n1Seq"]][1]
      rows[["maximumN"]][i] <- max(context[["n1Seq"]])
      rows[["meanN"]][i]    <- expected[["n1"]][["mean"]]
      rows[["sdN"]][i]      <- expected[["n1"]][["sd"]]
    }
  }

  if (.bfsdUsesSampleSizeSearch(settings))
    rows <- .bfsdBlankUnreachedRows(rows, targetRows)

  row.names(rows) <- NULL

  return(rows)
}

.bfsdMainTargetRows <- function(settings, result) {
  targets <- c("h1", "h0")
  rows <- data.frame(
    target            = targets,
    actualProbability = vapply(targets, function(target) {
      if (!.bfsdBasisRowAvailable(settings, result, target))
        return(NA_real_)

      context <- .bfsdBasisContext(settings, result, target)
      design  <- context[["designResult"]][[if (target == "h0") "null" else "design"]]
      .bfsdFinalTargetProbability(design, target)
    }, numeric(1)),
    stringsAsFactors = FALSE
  )

  if (.bfsdUsesSampleSizeSearch(settings)) {
    rows[["targetProbability"]] <- vapply(targets, function(target) .bfdTargetPower(settings, target), numeric(1))
    rows[["reached"]]           <- vapply(targets, function(target) .bfsdBasisRowAvailable(settings, result, target), logical(1))
  }

  return(rows)
}

.bfsdBasisRowAvailable <- function(settings, result, under) {
  if (!.bfsdUsesSampleSizeSearch(settings))
    return(TRUE)

  # the common design of the "both design hypotheses" basis exists only when both targets are reached
  if (identical(settings[["sampleSizeBasis"]], "bothHypotheses"))
    return(.bfsdBasisTargetReached(settings, result, "h1") && .bfsdBasisTargetReached(settings, result, "h0"))

  basisTarget <- .bfsdSampleSizeBasisTarget(settings, under)
  if (!is.null(basisTarget) && basisTarget != under)
    return(.bfsdBasisTargetReached(settings, result, basisTarget))

  return(.bfsdBasisTargetReached(settings, result, under))
}

.bfsdExpectedSampleSizes <- function(settings, result, target) {
  context <- .bfsdBasisContext(settings, result, target)
  design  <- context[["designResult"]][[if (target == "h0") "null" else "design"]]

  return(list(
    n1 = .bfsdExpectedSampleSize(design, context[["n1Seq"]]),
    n2 = .bfsdExpectedSampleSize(design, context[["n2Seq"]])
  ))
}

.bfsdMaximumSampleSizes <- function(settings, result, target) {
  context <- .bfsdBasisContext(settings, result, target)

  return(list(
    n1 = max(context[["n1Seq"]], na.rm = TRUE),
    n2 = max(context[["n2Seq"]], na.rm = TRUE)
  ))
}

.bfsdUnreachedTargetLabels <- function(result, targets = c("h1", "h0")) {
  targetRows <- result[["solver"]][["targetResults"]]
  if (is.null(targetRows) || is.null(targetRows[["reached"]]))
    return(character(0))

  unreached <- targetRows[["target"]][!targetRows[["reached"]]]
  return(vapply(intersect(unreached, targets), .bfdTargetLabel, character(1)))
}

.bfsdUnreachedTargetsFootnote <- function(result) {
  unreachedTargets <- .bfsdUnreachedTargetLabels(result)
  if (length(unreachedTargets) == 0)
    return(NULL)

  return(gettextf(
    "The requested BF target could not be reached within the selected maximum sample size for %1$s; entries that depend on reaching the target are left empty.",
    paste(unreachedTargets, collapse = ", ")
  ))
}

.bfsdAddUnreachedLooksFootnote <- function(table, result) {
  unreachedTargets <- .bfsdUnreachedTargetLabels(result)
  if (length(unreachedTargets) == 0)
    return(invisible(FALSE))

  table$addFootnote(gettextf(
    "The requested BF target could not be reached within the selected maximum sample size for %1$s; its look-by-look results are evaluated up to the upper search bound.",
    paste(unreachedTargets, collapse = ", ")
  ))

  return(invisible(TRUE))
}

.bfsdBlankUnreachedRows <- function(row, targetRows) {
  reached <- targetRows[["reached"]]
  if (is.null(reached))
    return(row)

  reached <- !is.na(reached) & reached
  if (all(reached))
    return(row)

  blankColumns <- intersect(
    c(
      "actualProbability", "maximumN", "maximumN1", "maximumN2",
      "expectedN", "meanN", "sdN", "expectedN1", "expectedN2", "meanN1", "meanN2", "sdN1", "sdN2",
      "expectedNNull", "sdNNull", "expectedN1Null", "expectedN2Null", "sdN1Null", "sdN2Null",
      "firstN", "firstN1", "firstN2"
    ),
    names(row)
  )

  row[!reached, blankColumns] <- NA
  return(row)
}

.bfsdExpectedSampleSize <- function(design, n) {
  stageStop <- diff(c(0, design[["cumpH1"]] + design[["cumpH0"]]))
  expected  <- sum(stageStop * n) + (1 - sum(stageStop)) * max(n)
  expected2 <- sum(stageStop * n^2) + (1 - sum(stageStop)) * max(n)^2
  variance  <- max(0, expected2 - expected^2)

  return(c(mean = expected, sd = sqrt(variance)))
}

.bfsdCombinedMaximumSampleSizeFootnote <- function(settings, result) {
  if (!.bfsdUsesSampleSizeSearch(settings) || jaspBase::isTryError(result))
    return(NULL)

  targetRows <- result[["solver"]][["targetResults"]]
  if (is.null(targetRows) || is.null(targetRows[["reached"]]) || !all(targetRows[["reached"]]))
    return(NULL)

  n1 <- max(settings[["n1Seq"]], na.rm = TRUE)
  if (length(n1) != 1 || !is.finite(n1))
    return(NULL)

  if (settings[["isIndependentSamples"]]) {
    n2 <- max(settings[["n2Seq"]], na.rm = TRUE)
    if (length(n2) != 1 || !is.finite(n2))
      return(NULL)

    return(gettextf(
      "To satisfy both design priors in a single sequential design, use a final look of N\u2081 = %1$s and N\u2082 = %2$s (total N = %3$s).",
      n1,
      n2,
      n1 + n2
    ))
  }

  return(gettextf("To satisfy both design priors in a single sequential design, use a final look of N = %1$s.", n1))
}

.bfsdPopulateDesignOutcomeTable <- function(table, settings, result, columnsReady = FALSE) {
  if (!isTRUE(columnsReady))
    .bfdAddDesignOutcomeColumns(table)

  if (jaspBase::isTryError(result)) {
    table$setError(gettextf("Unable to compute Bayes factor evidence probabilities: %1$s", .bfdCleanError(result)))
    return()
  }

  rows <- try(.bfsdDesignOutcomeRows(settings, result), silent = TRUE)
  if (jaspBase::isTryError(rows)) {
    table$setError(gettextf("Unable to compute Bayes factor evidence probabilities: %1$s", .bfdCleanError(rows)))
    return()
  }

  table$setData(rows)
  table$addFootnote(.bfsdDesignOutcomeSampleSizeFootnote(settings, result))

  unreachedTargetsFootnote <- .bfsdUnreachedTargetsFootnote(result)
  if (!is.null(unreachedTargetsFootnote))
    table$addFootnote(unreachedTargetsFootnote)

  .bfdAddExplanationFootnotes(table, settings, .bfsdDesignOutcomeTableExplanation())
}

.bfsdDesignOutcomeRows <- function(settings, result) {
  h1Context <- .bfsdBasisContext(settings, result, "h1")
  h0Context <- .bfsdBasisContext(settings, result, "h0")
  h1Outcome <- .bfsdFinalOutcome(h1Context[["designResult"]][["design"]])
  h0Outcome <- .bfsdFinalOutcome(h0Context[["designResult"]][["null"]])

  # outcomes that depend on an unreached planning target are left empty
  if (!.bfsdBasisRowAvailable(settings, result, "h1"))
    h1Outcome[] <- NA_real_
  if (!.bfsdBasisRowAvailable(settings, result, "h0"))
    h0Outcome[] <- NA_real_

  return(.bfdDesignOutcomeRowsFromOutcomes(
    h1Outcome,
    h0Outcome,
    underLabels = c(.bfdUnderLabel("h1"), .bfdUnderLabel("h0"))
  ))
}

.bfsdFinalOutcome <- function(design) {
  return(c(
    null        = .bfdClampProbability(utils::tail(design[["cumpH0"]], 1)),
    undecided   = .bfdClampProbability(utils::tail(design[["cumpInc"]], 1)),
    alternative = .bfdClampProbability(utils::tail(design[["cumpH1"]], 1))
  ))
}

.bfsdDesignOutcomeSampleSizeFootnote <- function(settings, result) {
  if (.bfsdUsesSampleSizeSearch(settings) && identical(settings[["sampleSizeBasis"]], "eachHypothesis")) {
    h1Context <- .bfsdBasisContext(settings, result, "h1")
    h0Context <- .bfsdBasisContext(settings, result, "h0")
    h1N1      <- max(h1Context[["n1Seq"]], na.rm = TRUE)
    h0N1      <- max(h0Context[["n1Seq"]], na.rm = TRUE)

    if (settings[["isIndependentSamples"]]) {
      h1N2 <- max(h1Context[["n2Seq"]], na.rm = TRUE)
      h0N2 <- max(h0Context[["n2Seq"]], na.rm = TRUE)
      return(gettextf(
        "Probabilities are cumulative through the final look required for each design prior: under H\u2081, N\u2081 = %1$s and N\u2082 = %2$s; under H\u2080, N\u2081 = %3$s and N\u2082 = %4$s.",
        h1N1,
        h1N2,
        h0N1,
        h0N2
      ))
    }

    return(gettextf(
      "Probabilities are cumulative through the final look required for each design prior: under H\u2081, N = %1$s; under H\u2080, N = %2$s.",
      h1N1,
      h0N1
    ))
  }

  context <- .bfsdBasisContext(settings, result, "h1")
  n1 <- max(context[["n1Seq"]], na.rm = TRUE)
  if (length(n1) != 1 || !is.finite(n1))
    return(gettext("Probabilities are cumulative through the selected final look. Rows use the corresponding design prior under H\u2081 or H\u2080."))

  if (settings[["isIndependentSamples"]]) {
    n2 <- max(context[["n2Seq"]], na.rm = TRUE)
    if (length(n2) != 1 || !is.finite(n2))
      return(gettext("Probabilities are cumulative through the selected final look. Rows use the corresponding design prior under H\u2081 or H\u2080."))

    return(gettextf(
      "Probabilities are cumulative through the selected final look: N\u2081 = %1$s and N\u2082 = %2$s (total N = %3$s). Rows use the corresponding design prior under H\u2081 or H\u2080.",
      n1,
      n2,
      n1 + n2
    ))
  }

  return(gettextf(
    "Probabilities are cumulative through the selected final look: N = %1$s. Rows use the corresponding design prior under H\u2081 or H\u2080.",
    n1
  ))
}

.bfsdPopulateStagewiseTotalTable <- function(table, settings, result, columnsReady = FALSE) {
  if (jaspBase::isTryError(result)) {
    if (!isTRUE(columnsReady))
      .bfsdAddStagewiseTotalColumns(table, settings)
    table$setError(gettextf("Unable to compute cumulative evidence probabilities: %1$s", .bfdCleanError(result)))
    return()
  }

  if (!isTRUE(columnsReady))
    .bfsdAddStagewiseTotalColumns(table, settings, result)

  table$setData(.bfsdStagewiseTotalRows(
    settings     = settings,
    result       = result,
    layoutResult = if (isTRUE(columnsReady)) NULL else result
  ))
  .bfsdAddUnreachedLooksFootnote(table, result)
  .bfdAddExplanationFootnotes(table, settings, .bfsdStagewiseTotalExplanation())
}

.bfsdPopulateStagewiseIncrementalTable <- function(table, settings, result, columnsReady = FALSE) {
  if (jaspBase::isTryError(result)) {
    if (!isTRUE(columnsReady))
      .bfsdAddStagewiseIncrementalColumns(table, settings)
    table$setError(gettextf("Unable to compute incremental stagewise stops: %1$s", .bfdCleanError(result)))
    return()
  }

  if (!isTRUE(columnsReady))
    .bfsdAddStagewiseIncrementalColumns(table, settings, result)

  table$setData(.bfsdStagewiseIncrementalRows(
    settings     = settings,
    result       = result,
    layoutResult = if (isTRUE(columnsReady)) NULL else result
  ))
  .bfsdAddUnreachedLooksFootnote(table, result)
  .bfdAddExplanationFootnotes(table, settings, .bfsdStagewiseIncrementalExplanation())
}

.bfsdDesignPriorOvertitle <- function(under) {
  gettextf("Design Prior: %1$s", .bfdUnderLabel(under))
}

.bfsdAddLookColumns <- function(table, settings, separate = TRUE) {
  table$addColumnInfo(name = "look", title = gettext("Look"), type = "integer")

  if (isTRUE(separate) && .bfsdUsesSeparateLookSchedules(settings)) {
    h1Overtitle <- .bfsdDesignPriorOvertitle("h1")
    h0Overtitle <- .bfsdDesignPriorOvertitle("h0")
    if (settings[["isIndependentSamples"]]) {
      table$addColumnInfo(name = "h1N1", title = "N\u2081", type = "integer", overtitle = h1Overtitle)
      table$addColumnInfo(name = "h1N2", title = "N\u2082", type = "integer", overtitle = h1Overtitle)
      table$addColumnInfo(name = "h0N1", title = "N\u2081", type = "integer", overtitle = h0Overtitle)
      table$addColumnInfo(name = "h0N2", title = "N\u2082", type = "integer", overtitle = h0Overtitle)
    } else {
      table$addColumnInfo(name = "h1N", title = "N", type = "integer", overtitle = h1Overtitle)
      table$addColumnInfo(name = "h0N", title = "N", type = "integer", overtitle = h0Overtitle)
    }
  } else if (settings[["isIndependentSamples"]]) {
    table$addColumnInfo(name = "n1", title = "N\u2081", type = "integer")
    table$addColumnInfo(name = "n2", title = "N\u2082", type = "integer")
  } else {
    table$addColumnInfo(name = "n", title = "N", type = "integer")
  }
}

.bfsdAddStagewiseTotalColumns <- function(table, settings, result = NULL) {
  separateSchedules <- .bfsdUsesSeparateLookSchedules(settings, result)

  table$addColumnInfo(name = "look", title = gettext("Look"), type = "integer")
  if (separateSchedules) {
    .bfsdAddStagewiseSampleSizeColumns(table, settings, "h1")
    .bfsdAddStagewiseTotalEvidenceColumns(table, "h1")
    .bfsdAddStagewiseSampleSizeColumns(table, settings, "h0")
    .bfsdAddStagewiseTotalEvidenceColumns(table, "h0")
  } else {
    .bfsdAddStagewiseSampleSizeColumns(table, settings)
    .bfsdAddStagewiseTotalEvidenceColumns(table, "h1")
    .bfsdAddStagewiseTotalEvidenceColumns(table, "h0")
  }
}

.bfsdAddStagewiseIncrementalColumns <- function(table, settings, result = NULL) {
  separateSchedules <- .bfsdUsesSeparateLookSchedules(settings, result)

  table$addColumnInfo(name = "look", title = gettext("Look"), type = "integer")
  if (separateSchedules) {
    .bfsdAddStagewiseSampleSizeColumns(table, settings, "h1")
    .bfsdAddStagewiseIncrementalEvidenceColumns(table, "h1")
    .bfsdAddStagewiseSampleSizeColumns(table, settings, "h0")
    .bfsdAddStagewiseIncrementalEvidenceColumns(table, "h0")
  } else {
    .bfsdAddStagewiseSampleSizeColumns(table, settings)
    .bfsdAddStagewiseIncrementalEvidenceColumns(table, "h1")
    .bfsdAddStagewiseIncrementalEvidenceColumns(table, "h0")
  }
}

.bfsdAddStagewiseSampleSizeColumns <- function(table, settings, under = NULL) {
  overtitle <- if (is.null(under)) NULL else .bfsdDesignPriorOvertitle(under)
  prefix    <- if (is.null(under)) "n" else under

  if (settings[["isIndependentSamples"]]) {
    .bfsdAddColumnInfo(table, name = paste0(prefix, if (is.null(under)) "1" else "N1"), title = "N\u2081", type = "integer", overtitle = overtitle)
    .bfsdAddColumnInfo(table, name = paste0(prefix, if (is.null(under)) "2" else "N2"), title = "N\u2082", type = "integer", overtitle = overtitle)
  } else {
    .bfsdAddColumnInfo(table, name = if (is.null(under)) "n" else paste0(prefix, "N"), title = "N", type = "integer", overtitle = overtitle)
  }
}

.bfsdAddColumnInfo <- function(table, name, title, type, overtitle = NULL) {
  if (is.null(overtitle)) {
    table$addColumnInfo(name = name, title = title, type = type)
  } else {
    table$addColumnInfo(name = name, title = title, type = type, overtitle = overtitle)
  }
}

.bfsdAddStagewiseTotalEvidenceColumns <- function(table, under) {
  overtitle <- .bfsdDesignPriorOvertitle(under)
  prefix    <- under

  table$addColumnInfo(name = paste0(prefix, "Alternative"), title = gettext("Evidence for H\u2081"), type = "number", overtitle = overtitle)
  table$addColumnInfo(name = paste0(prefix, "Undecided"),   title = gettext("Inconclusive"),     type = "number", overtitle = overtitle)
  table$addColumnInfo(name = paste0(prefix, "Null"),        title = gettext("Evidence for H\u2080"), type = "number", overtitle = overtitle)
}

.bfsdAddStagewiseIncrementalEvidenceColumns <- function(table, under) {
  overtitle <- .bfsdDesignPriorOvertitle(under)
  prefix    <- under

  table$addColumnInfo(name = paste0(prefix, "AlternativeStop"), title = gettext("Stop for H\u2081"), type = "number", overtitle = overtitle)
  table$addColumnInfo(name = paste0(prefix, "NullStop"),        title = gettext("Stop for H\u2080"), type = "number", overtitle = overtitle)
  table$addColumnInfo(name = paste0(prefix, "AnyStop"),         title = gettext("Any Stop"),      type = "number", overtitle = overtitle)
}

.bfsdUsesSeparateLookSchedules <- function(settings, result = NULL) {
  if (!.bfsdUsesSampleSizeSearch(settings) || !identical(settings[["sampleSizeBasis"]], "eachHypothesis"))
    return(FALSE)

  if (is.null(result) || jaspBase::isTryError(result))
    return(TRUE)

  return(!.bfsdLookSchedulesEqual(settings, result))
}

.bfsdLookSchedulesEqual <- function(settings, result) {
  h1Context <- .bfsdBasisContext(settings, result, "h1")
  h0Context <- .bfsdBasisContext(settings, result, "h0")

  identical(as.integer(h1Context[["n1Seq"]]), as.integer(h0Context[["n1Seq"]])) &&
    identical(as.integer(h1Context[["n2Seq"]]), as.integer(h0Context[["n2Seq"]]))
}

.bfsdStagewiseTotalRows <- function(settings, result, layoutResult = result) {
  h1Context <- .bfsdBasisContext(settings, result, "h1")
  h0Context <- .bfsdBasisContext(settings, result, "h0")
  h1Design  <- h1Context[["designResult"]][["design"]]
  h0Design  <- h0Context[["designResult"]][["null"]]

  if (.bfsdUsesSeparateLookSchedules(settings, layoutResult)) {
    rows <- .bfsdSeparateLookRows(settings, result)
    rows[["h1Alternative"]] <- .bfsdPadByLooks(h1Design[["cumpH1"]], nrow(rows))
    rows[["h1Undecided"]]   <- .bfsdPadByLooks(h1Design[["cumpInc"]], nrow(rows))
    rows[["h1Null"]]        <- .bfsdPadByLooks(h1Design[["cumpH0"]], nrow(rows))
    rows[["h0Alternative"]] <- .bfsdPadByLooks(h0Design[["cumpH1"]], nrow(rows))
    rows[["h0Undecided"]]   <- .bfsdPadByLooks(h0Design[["cumpInc"]], nrow(rows))
    rows[["h0Null"]]        <- .bfsdPadByLooks(h0Design[["cumpH0"]], nrow(rows))

    return(.bfsdOrderStagewiseRows(rows, settings, layoutResult, "total"))
  }

  rows <- .bfsdLookRows(h1Context[["settings"]])
  rows[["h1Alternative"]] <- h1Design[["cumpH1"]]
  rows[["h1Undecided"]]   <- h1Design[["cumpInc"]]
  rows[["h1Null"]]        <- h1Design[["cumpH0"]]
  rows[["h0Alternative"]] <- h0Design[["cumpH1"]]
  rows[["h0Undecided"]]   <- h0Design[["cumpInc"]]
  rows[["h0Null"]]        <- h0Design[["cumpH0"]]

  return(.bfsdOrderStagewiseRows(rows, settings, layoutResult, "total"))
}

.bfsdStagewiseIncrementalRows <- function(settings, result, layoutResult = result) {
  h1Context <- .bfsdBasisContext(settings, result, "h1")
  h0Context <- .bfsdBasisContext(settings, result, "h0")
  h1Design  <- h1Context[["designResult"]][["design"]]
  h0Design  <- h0Context[["designResult"]][["null"]]

  h1AlternativeStop <- diff(c(0, h1Design[["cumpH1"]]))
  h1NullStop        <- diff(c(0, h1Design[["cumpH0"]]))
  h0AlternativeStop <- diff(c(0, h0Design[["cumpH1"]]))
  h0NullStop        <- diff(c(0, h0Design[["cumpH0"]]))

  rows <- if (.bfsdUsesSeparateLookSchedules(settings, layoutResult)) .bfsdSeparateLookRows(settings, result) else .bfsdLookRows(h1Context[["settings"]])
  rows[["h1AlternativeStop"]] <- .bfsdPadByLooks(h1AlternativeStop, nrow(rows))
  rows[["h1NullStop"]]        <- .bfsdPadByLooks(h1NullStop, nrow(rows))
  rows[["h1AnyStop"]]         <- .bfsdPadByLooks(h1AlternativeStop + h1NullStop, nrow(rows))
  rows[["h0AlternativeStop"]] <- .bfsdPadByLooks(h0AlternativeStop, nrow(rows))
  rows[["h0NullStop"]]        <- .bfsdPadByLooks(h0NullStop, nrow(rows))
  rows[["h0AnyStop"]]         <- .bfsdPadByLooks(h0AlternativeStop + h0NullStop, nrow(rows))

  return(.bfsdOrderStagewiseRows(rows, settings, layoutResult, "incremental"))
}

.bfsdOrderStagewiseRows <- function(rows, settings, result, type) {
  if (.bfsdUsesSeparateLookSchedules(settings, result)) {
    columnNames <- c(
      "look",
      .bfsdStagewiseSampleSizeColumnNames(settings, "h1"),
      .bfsdStagewiseEvidenceColumnNames("h1", type),
      .bfsdStagewiseSampleSizeColumnNames(settings, "h0"),
      .bfsdStagewiseEvidenceColumnNames("h0", type)
    )
  } else {
    columnNames <- c(
      "look",
      .bfsdStagewiseSampleSizeColumnNames(settings),
      .bfsdStagewiseEvidenceColumnNames("h1", type),
      .bfsdStagewiseEvidenceColumnNames("h0", type)
    )
  }

  return(rows[intersect(columnNames, names(rows))])
}

.bfsdStagewiseSampleSizeColumnNames <- function(settings, under = NULL) {
  if (settings[["isIndependentSamples"]]) {
    if (is.null(under))
      return(c("n1", "n2"))

    return(paste0(under, c("N1", "N2")))
  }

  if (is.null(under))
    return("n")

  return(paste0(under, "N"))
}

.bfsdStagewiseEvidenceColumnNames <- function(under, type) {
  if (type == "incremental")
    return(paste0(under, c("AlternativeStop", "NullStop", "AnyStop")))

  return(paste0(under, c("Alternative", "Undecided", "Null")))
}

.bfsdEmptyStagewiseRow <- function(settings, type) {
  separateSchedules <- .bfsdUsesSeparateLookSchedules(settings, result = NULL)
  columns <- if (separateSchedules) {
    c(
      "look",
      .bfsdStagewiseSampleSizeColumnNames(settings, "h1"),
      .bfsdStagewiseEvidenceColumnNames("h1", type),
      .bfsdStagewiseSampleSizeColumnNames(settings, "h0"),
      .bfsdStagewiseEvidenceColumnNames("h0", type)
    )
  } else {
    c(
      "look",
      .bfsdStagewiseSampleSizeColumnNames(settings),
      .bfsdStagewiseEvidenceColumnNames("h1", type),
      .bfsdStagewiseEvidenceColumnNames("h0", type)
    )
  }

  sampleSizeColumns <- if (separateSchedules) {
    c(.bfsdStagewiseSampleSizeColumnNames(settings, "h1"), .bfsdStagewiseSampleSizeColumnNames(settings, "h0"))
  } else {
    .bfsdStagewiseSampleSizeColumnNames(settings)
  }
  integerColumns <- c("look", sampleSizeColumns)

  return(.bfdEmptyTableRow(
    columns        = columns,
    integerColumns = integerColumns
  ))
}

.bfsdSeparateLookRows <- function(settings, result) {
  h1Settings <- .bfsdBasisContext(settings, result, "h1")[["settings"]]
  h0Settings <- .bfsdBasisContext(settings, result, "h0")[["settings"]]
  looks      <- max(length(h1Settings[["n1Seq"]]), length(h0Settings[["n1Seq"]]))
  rows       <- data.frame(look = seq_len(looks), stringsAsFactors = FALSE)

  if (settings[["isIndependentSamples"]]) {
    rows[["h1N1"]] <- .bfsdPadByLooks(h1Settings[["n1Seq"]], looks)
    rows[["h1N2"]] <- .bfsdPadByLooks(h1Settings[["n2Seq"]], looks)
    rows[["h0N1"]] <- .bfsdPadByLooks(h0Settings[["n1Seq"]], looks)
    rows[["h0N2"]] <- .bfsdPadByLooks(h0Settings[["n2Seq"]], looks)
  } else {
    rows[["h1N"]] <- .bfsdPadByLooks(h1Settings[["n1Seq"]], looks)
    rows[["h0N"]] <- .bfsdPadByLooks(h0Settings[["n1Seq"]], looks)
  }

  return(rows)
}

.bfsdPadByLooks <- function(x, lengthOut) {
  out <- rep(NA_real_, lengthOut)
  out[seq_along(x)] <- x
  return(out)
}

.bfsdLookRows <- function(settings) {
  rows <- data.frame(
    look = seq_along(settings[["n1Seq"]]),
    stringsAsFactors = FALSE
  )

  if (settings[["isIndependentSamples"]]) {
    rows[["n1"]] <- settings[["n1Seq"]]
    rows[["n2"]] <- settings[["n2Seq"]]
  } else {
    rows[["n"]] <- settings[["n1Seq"]]
  }

  return(rows)
}

.bfsdPopulateBoundariesTable <- function(table, settings, result, columnsReady = FALSE) {
  if (!isTRUE(columnsReady))
    .bfsdAddBoundariesColumns(table, settings)

  if (jaspBase::isTryError(result)) {
    table$setError(gettextf("Unable to compute stopping boundaries: %1$s", .bfdCleanError(result)))
    return()
  }

  context <- .bfsdCommonBasisContext(settings, result)
  rows    <- .bfsdBoundaryRows(context[["settings"]], context[["designResult"]][["design"]])
  table$setData(rows)

  table$addFootnote(gettext("Boundaries are shown on the test-statistic scale. Empty cells mean no finite statistic reaches that evidence threshold at that look."))

  if (.bfsdUsesSeparateLookSchedules(settings, result))
    table$addFootnote(gettextf("The design priors use separate look schedules; the boundaries are shown for the schedule ending at N = %1$s.", max(context[["n1Seq"]], na.rm = TRUE)))

  .bfdAddExplanationFootnotes(table, settings, .bfsdBoundariesTableExplanation())
}

.bfsdAddBoundariesColumns <- function(table, settings) {
  .bfsdAddLookColumns(table, settings, separate = FALSE)

  h1Overtitle <- .bfsdBoundaryEvidenceThresholdOvertitle(settings, "h1")
  h0Overtitle <- .bfsdBoundaryEvidenceThresholdOvertitle(settings, "h0")
  table$addColumnInfo(name = "h1Lower", title = gettext("Lower Statistic"), type = "number", overtitle = h1Overtitle)
  table$addColumnInfo(name = "h1Upper", title = gettext("Upper Statistic"), type = "number", overtitle = h1Overtitle)
  table$addColumnInfo(name = "h0Lower", title = gettext("Lower Statistic"), type = "number", overtitle = h0Overtitle)
  table$addColumnInfo(name = "h0Upper", title = gettext("Upper Statistic"), type = "number", overtitle = h0Overtitle)
}

.bfsdEmptyBoundariesRow <- function(settings) {
  sampleSizeColumns <- if (settings[["isIndependentSamples"]]) {
    c("n1", "n2")
  } else {
    "n"
  }

  return(.bfdEmptyTableRow(
    columns        = c("look", sampleSizeColumns, "h1Lower", "h1Upper", "h0Lower", "h0Upper"),
    integerColumns = c("look", sampleSizeColumns)
  ))
}

.bfsdBoundaryEvidenceThresholdOvertitle <- function(settings, target) {
  if (target == "h1")
    return(gettextf("Stop for H\u2081: %1$s", .bfdEvidenceThresholdLabel(settings, target)))

  return(gettextf("Stop for H\u2080: %1$s", .bfdEvidenceThresholdLabel(settings, target)))
}

.bfsdBoundaryRows <- function(settings, design) {
  zk1 <- design[["zk1"]]
  zk0 <- design[["zk0"]]

  # the directional "less" design is computed on the reflected scale (-z); report the boundaries for z itself
  if (.bfdUsesDirectionalZTest(settings) && identical(settings[["alternative"]], "less")) {
    zk1 <- -zk1
    zk0 <- -zk0
  }

  h1Direction <- .bfsdH1BoundaryDirection(settings)
  h0Direction <- if (is.null(h1Direction)) NULL else setdiff(c("positive", "negative"), h1Direction)
  h1 <- .bfsdBoundaryMatrix(zk1, zk0, h1Direction)
  h0 <- .bfsdBoundaryMatrix(zk0, zk1, h0Direction)

  rows <- .bfsdLookRows(settings)
  rows[["h1Lower"]] <- h1[1, ]
  rows[["h1Upper"]] <- h1[2, ]
  rows[["h0Lower"]] <- h0[1, ]
  rows[["h0Upper"]] <- h0[2, ]

  return(rows)
}

# Side on which a one-critical-value design stops for H1 ("positive": z above the boundary). NULL for designs with
# two critical values per look (two-sided priors with spread), whose boundaries already come as lower/upper rows.
.bfsdH1BoundaryDirection <- function(settings) {
  if (identical(settings[["alternative"]], "greater"))
    return("positive")

  if (identical(settings[["alternative"]], "less"))
    return("negative")

  if (isTRUE(settings[["isZTest"]]) && identical(settings[["analysisPriorDistribution"]], "point"))
    return(if (settings[["analysisPriorLocation"]] > settings[["nullValue"]]) "positive" else "negative")

  return(NULL)
}

.bfsdBoundaryMatrix <- function(boundary, otherBoundary, direction = NULL) {
  boundary <- replace(boundary, !is.finite(boundary), NA_real_)

  if (is.matrix(boundary))
    return(boundary)

  if (is.null(direction))
    direction <- if (all(boundary >= otherBoundary, na.rm = TRUE)) "positive" else "negative"

  out <- matrix(NA_real_, nrow = 2, ncol = length(boundary))

  if (direction == "positive") {
    out[2, ] <- boundary
  } else {
    out[1, ] <- boundary
  }

  return(out)
}

.bfsdPopulatePriorsTable <- function(table, settings) {
  .bfdAddPriorsTableColumns(table)
  table$setData(.bfdPriorsRows(settings))

  if (settings[["isTTest"]] && !identical(settings[["nullValue"]], 0))
    table$addFootnote(gettext("Sequential bfpwr t-test calculations are performed on the effect-size scale centered at the null value."))

  .bfdAddExplanationFootnotes(table, settings, .bfdPriorsTableExplanation())
}

.bfsdReport <- function(jaspResults, settings, result) {
  if (!is.null(jaspResults[["sequentialEvidenceReport"]]))
    return()

  html <- createJaspHtml(title = gettext("Report"))
  html$dependOn(.bfsdReportDependencies)
  html$position <- 0
  jaspResults[["sequentialEvidenceReport"]] <- html

  if (jaspBase::isTryError(result)) {
    html[["text"]] <- gettext("The report could not be generated because the Bayes factor sequential design could not be completed with the current settings.")
    return()
  }

  report <- try(
    {
      h1Context <- .bfsdBasisContext(settings, result, "h1")
      h0Context <- .bfsdBasisContext(settings, result, "h0")

      paragraph <- paste(c(
        .bfsdReportOpening(settings),
        .bfdReportPriorSentence(settings),
        .bfdReportThresholdSentence(settings),
        if (.bfsdUsesSampleSizeSearch(settings)) .bfdReportTargetSentence(settings, .bfdRequiredTargets(settings)),
        if (!.bfsdUsesSampleSizeSearch(settings)) .bfsdReportSampleSizeUnits(settings),
        .bfsdReportScheduleSentence(settings, result),
        .bfsdReportExpectedSampleSizeText(settings, result),
        .bfdReportProbabilitySentence(
          settings,
          h1Outcome = .bfsdFinalOutcome(h1Context[["designResult"]][["design"]]),
          h0Outcome = .bfsdFinalOutcome(h0Context[["designResult"]][["null"]])
        )
      ), collapse = " ")
      .bfdReportHtml(paragraph, settings)
    },
    silent = TRUE
  )
  if (jaspBase::isTryError(report)) {
    html[["text"]] <- gettextf("Unable to generate report: %1$s", .bfdCleanError(report))
    return()
  }

  html[["text"]] <- report
}

.bfsdReportOpening <- function(settings) {
  test <- .bfdReportTestComparison(settings)
  if (.bfsdUsesSampleSizeSearch(settings))
    return(gettextf("We performed a sequential Bayes factor design calculation to determine the required maximum sample size for %1$s.", test))

  gettextf("We performed a sequential Bayes factor design calculation for %1$s.", test)
}

.bfsdReportSampleSizeUnits <- function(settings) {
  switch(settings[["testType"]],
    paired = gettext("Sample sizes and batch sizes count participants (each participant providing two paired observations)."),
    two.sample = gettext("Sample sizes and batch sizes are given separately for groups 1 and 2."),
    general = gettext("Sample sizes and batch sizes are expressed in the units used to define the unit information SD."),
    gettext("Sample sizes and batch sizes count observations in the single sample.")
  )
}

.bfsdReportGroupMaxima <- function(settings) {
  n1 <- max(settings[["n1Seq"]])
  n2 <- max(settings[["n2Seq"]])
  gettextf("$n_max,1 = %1$s$ and $n_max,2 = %2$s$ (%3$s observations in total)",
           .bfsdReportSampleSizes(n1), .bfsdReportSampleSizes(n2), .bfsdReportSampleSizes(sum(n1, n2)))
}

.bfsdReportScheduleSentence <- function(settings, result = NULL) {
  if (.bfsdUsesSampleSizeSearch(settings) && !is.null(result))
    return(.bfsdReportSearchedScheduleSentence(settings, result))

  if (settings[["isIndependentSamples"]]) {
    return(gettextf(
      "The planned schedule ran from $n_min,1 = %1$s$ and $n_min,2 = %2$s$ to %3$s, using %4$s.",
      .bfsdReportSampleSizes(settings[["n1Seq"]][1]),
      .bfsdReportSampleSizes(settings[["n2Seq"]][1]),
      .bfsdReportGroupMaxima(settings),
      .bfsdReportBatchText(settings)
    ))
  }

  return(gettextf(
    "The planned schedule ran from $n_min = %1$s$ to $n_max = %3$s$, using %2$s.",
    .bfsdReportSampleSizes(settings[["n1Seq"]][1]),
    .bfsdReportBatchText(settings),
    .bfsdReportSampleSizes(max(settings[["n1Seq"]], na.rm = TRUE))
  ))
}

.bfsdReportSearchedScheduleSentence <- function(settings, result) {
  h1Context <- .bfsdBasisContext(settings, result, "h1")
  h0Context <- .bfsdBasisContext(settings, result, "h0")

  sentences <- if (identical(h1Context[["n1Seq"]], h0Context[["n1Seq"]]) && identical(h1Context[["n2Seq"]], h0Context[["n2Seq"]])) {
    .bfsdReportScheduleSentence(h1Context[["settings"]])
  } else {
    c(
      .bfsdReportDesignPriorScheduleSentence(h1Context[["settings"]], "h1"),
      .bfsdReportDesignPriorScheduleSentence(h0Context[["settings"]], "h0")
    )
  }

  units <- .bfsdReportSampleSizeUnits(settings)
  unreachedTargets <- .bfsdUnreachedTargetLabels(result, .bfdRequiredTargets(settings))
  if (length(unreachedTargets) > 0) {
    sentences <- c(sentences, gettextf(
      "The search did not reach the target probability of conclusive evidence for %1$s within the specified sample-size range.",
      paste(unreachedTargets, collapse = ", ")
    ))
  } else if (identical(settings[["sampleSizeBasis"]], "bothHypotheses")) {
    sentences <- c(.bfsdReportCommonMaximumSentence(settings, result), sentences)
    if (identical(settings[["testType"]], "paired"))
      units <- NULL  # The common maximum already describes the paired observations.
  }

  return(paste(c(units, sentences), collapse = " "))
}

.bfsdReportCommonMaximumSentence <- function(settings, result) {
  n1 <- .bfsdReportSampleSizes(max(settings[["n1Seq"]]))
  size <- if (settings[["isIndependentSamples"]]) {
    gettextf("$n_max,1 = %1$s$ and $n_max,2 = %2$s$", n1, .bfsdReportSampleSizes(max(settings[["n2Seq"]])))
  } else {
    gettextf("$n_max = %1$s$", n1)
  }
  if (identical(settings[["testType"]], "paired"))
    size <- .bfdReportPairedSampleSize(size, max(settings[["n1Seq"]]))

  # The two searches can reach their targets at different schedules. Check both
  # achieved probabilities at the common schedule before claiming joint success.
  if (!all(.bfsdTargetResults(settings, result)[["reached"]]))
    return(gettextf("The selected maximum sample size of %1$s did not meet both targets.", size))

  if (identical(settings[["lookScheduleType"]], "increase") || identical(settings[["sampleSizeSearchStrategy"]], "exhaustive"))
    return(gettextf("The smallest planned maximum sample size that met both targets was %1$s.", size))

  gettextf("Both targets were met at the selected maximum sample size of %1$s.", size)
}

.bfsdReportDesignPriorScheduleSentence <- function(contextSettings, under) {
  label <- if (under == "h1") gettext("H\u2081") else gettext("H\u2080")

  if (contextSettings[["isIndependentSamples"]]) {
    return(gettextf(
      "Under the %1$s design prior, the planned schedule ran from $n_min,1 = %2$s$ and $n_min,2 = %3$s$ to %4$s, using %5$s.",
      label,
      .bfsdReportSampleSizes(contextSettings[["n1Seq"]][1]),
      .bfsdReportSampleSizes(contextSettings[["n2Seq"]][1]),
      .bfsdReportGroupMaxima(contextSettings),
      .bfsdReportBatchText(contextSettings)
    ))
  }

  return(gettextf(
    "Under the %1$s design prior, the planned schedule ran from $n_min = %2$s$ to $n_max = %4$s$, using %3$s.",
    label,
    .bfsdReportSampleSizes(contextSettings[["n1Seq"]][1]),
    .bfsdReportBatchText(contextSettings),
    .bfsdReportSampleSizes(max(contextSettings[["n1Seq"]], na.rm = TRUE))
  ))
}

.bfsdReportBatchText <- function(settings) {
  n1Increments <- diff(settings[["n1Seq"]])

  if (length(n1Increments) == 0)
    return(gettext("a single planned look"))

  if (settings[["isIndependentSamples"]]) {
    n2Increments <- diff(settings[["n2Seq"]])
    if (.bfsdReportConstantIncrements(n1Increments) && .bfsdReportConstantIncrements(n2Increments)) {
      return(gettextf(
        "batches of %1$s in group 1 and %2$s in group 2",
        .bfsdReportSampleSizes(n1Increments[1]),
        .bfsdReportSampleSizes(n2Increments[1])
      ))
    }

    return(gettextf(
      "group 1 sample sizes of %1$s and group 2 sample sizes of %2$s at successive looks",
      .bfsdReportSampleSizes(settings[["n1Seq"]]),
      .bfsdReportSampleSizes(settings[["n2Seq"]])
    ))
  }

  if (.bfsdReportConstantIncrements(n1Increments))
    return(gettextf("batches of %1$s", .bfsdReportSampleSizes(n1Increments[1])))

  return(gettextf("sample sizes of %1$s at successive looks", .bfsdReportSampleSizes(settings[["n1Seq"]])))
}

.bfsdReportExpectedSampleSizeText <- function(settings, result) {
  h1 <- .bfsdExpectedSampleSizes(settings, result, "h1")
  h0 <- .bfsdExpectedSampleSizes(settings, result, "h0")

  if (settings[["isIndependentSamples"]]) {
    return(gettextf(
      "Under the H\u2081 design prior, the expected sample sizes were $E(n\u2081) = %1$s$ ($SD(n\u2081) = %2$s$) and $E(n\u2082) = %3$s$ ($SD(n\u2082) = %4$s$). Under the H\u2080 design prior, they were $E(n\u2081) = %5$s$ ($SD(n\u2081) = %6$s$) and $E(n\u2082) = %7$s$ ($SD(n\u2082) = %8$s$).",
      .bfdReportMomentNumber(h1[["n1"]][["mean"]]),
      .bfdReportMomentNumber(h1[["n1"]][["sd"]]),
      .bfdReportMomentNumber(h1[["n2"]][["mean"]]),
      .bfdReportMomentNumber(h1[["n2"]][["sd"]]),
      .bfdReportMomentNumber(h0[["n1"]][["mean"]]),
      .bfdReportMomentNumber(h0[["n1"]][["sd"]]),
      .bfdReportMomentNumber(h0[["n2"]][["mean"]]),
      .bfdReportMomentNumber(h0[["n2"]][["sd"]])
    ))
  }

  return(gettextf(
    "Under the H\u2081 design prior, the expected sample size was $E(n) = %1$s$ ($SD(n) = %2$s$). Under the H\u2080 design prior, it was $E(n) = %3$s$ ($SD(n) = %4$s$).",
    .bfdReportMomentNumber(h1[["n1"]][["mean"]]),
    .bfdReportMomentNumber(h1[["n1"]][["sd"]]),
    .bfdReportMomentNumber(h0[["n1"]][["mean"]]),
    .bfdReportMomentNumber(h0[["n1"]][["sd"]])
  ))
}

.bfsdReportConstantIncrements <- function(increments) {
  length(unique(increments)) == 1
}

.bfsdReportSampleSizes <- function(x) {
  paste(format(x, scientific = FALSE, trim = TRUE), collapse = ", ")
}

.bfsdRCode <- function(jaspResults, settings, result) {
  if (!is.null(jaspResults[["sequentialEvidenceRCode"]]))
    return()

  html <- createJaspHtml(title = gettext("R Code"))
  html$dependOn(.bfsdRCodeDependencies)
  html$position <- 15
  jaspResults[["sequentialEvidenceRCode"]] <- html

  if (jaspBase::isTryError(result)) {
    html[["text"]] <- gettext("R code could not be generated because the sequential design could not be computed.")
    return()
  }

  code <- try(.bfsdBfpwrCall(settings, result), silent = TRUE)
  if (jaspBase::isTryError(code)) {
    html[["text"]] <- gettextf("Unable to generate R code: %1$s", .bfdCleanError(code))
    return()
  }

  html[["text"]] <- .bfdCodeHtml(code)
}

.bfsdBfpwrCall <- function(settings, result) {
  calls <- vapply(c("h1", "h0"), function(target) {
    targetSettings <- .bfsdTargetContext(settings, result, target)[["settings"]]
    prefix <- if (target == "h1") "# Plan for evidence for H1" else "# Plan for evidence for H0"
    call <- if (targetSettings[["isZTest"]]) .bfsdZBfpwrCall(targetSettings, target) else .bfsdTBfpwrCall(targetSettings, target)
    paste(prefix, call, sep = "\n")
  }, character(1))

  return(paste(calls, collapse = "\n\n"))
}

.bfsdZBfpwrCall <- function(settings, target) {
  if (.bfsdUsesSampleSizeSearch(settings)) {
    return(.bfdFormatRCall(
      "bfpwr::nbf01seq",
      c(
        .bfsdMaximumSampleSizeSearchArguments(
          settings = settings,
          target   = target,
          nrange   = c(.bfsdSearchLowerBound(settings), ceiling(settings[["upperSearchBoundForMaximumSampleSize"]]))
        ),
        .bfsdIntegrationArguments(settings)
      )
    ))
  }

  return(.bfdFormatRCall("bfpwr::pbf01seq", .bfsdZDesignArguments(settings, under = target)))
}

.bfsdTBfpwrCall <- function(settings, target) {
  if (.bfsdUsesSampleSizeSearch(settings)) {
    return(.bfdFormatRCall(
      "bfpwr::ntbf01seq",
      c(
        .bfsdMaximumSampleSizeSearchArguments(
          settings = settings,
          target   = target,
          nrange   = c(.bfsdSearchLowerBound(settings), ceiling(settings[["upperSearchBoundForMaximumSampleSize"]]))
        ),
        .bfsdIntegrationArguments(settings)
      )
    ))
  }

  return(.bfdFormatRCall("bfpwr::ptbf01seq", .bfsdTDesignArguments(settings, under = target)))
}

.bfsdStoppingProbabilitiesPlot <- function(jaspResults, settings, result) {
  specs <- .bfdUnderPlotSpecs(settings, "sequentialEvidenceStoppingProbabilities", gettext("Cumulative Evidence Probabilities by Look"), 10)
  if (!any(vapply(specs, function(spec) is.null(jaspResults[[spec[["key"]]]]), logical(1))))
    return()

  plotData <- if (jaspBase::isTryError(result)) NULL else try(list(data = .bfsdStoppingProbabilityPlotData(settings, result)), silent = TRUE)

  for (spec in specs) {
    .bfsdStoppingProbabilitiesOutcomePlot(
      jaspResults = jaspResults,
      settings    = settings,
      result      = result,
      key         = spec[["key"]],
      title       = spec[["title"]],
      position    = spec[["position"]],
      under       = spec[["under"]],
      plotData    = plotData
    )
  }
}

.bfsdStoppingProbabilitiesOutcomePlot <- function(jaspResults, settings, result, key, title, position, under, plotData) {
  if (!is.null(jaspResults[[key]]))
    return()

  plot <- createJaspPlot(title = title, width = .bfdPlotWidth(settings), height = 350)
  plot$dependOn(.bfsdStoppingProbabilitiesPlotDependencies)
  plot$position <- position
  jaspResults[[key]] <- plot

  if (jaspBase::isTryError(result)) {
    plot$setError(gettextf("Unable to compute stopping probabilities: %1$s", .bfdCleanError(result)))
    return()
  }

  if (jaspBase::isTryError(plotData)) {
    plot$setError(gettextf("Unable to compute stopping probabilities: %1$s", .bfdCleanError(plotData)))
    return()
  }

  plotResult <- try(.bfsdBuildStoppingProbabilitiesPlot(settings, result, under, plotData), silent = TRUE)
  if (jaspBase::isTryError(plotResult)) {
    plot$setError(gettextf("Unable to compute stopping probabilities: %1$s", .bfdCleanError(plotResult)))
    return()
  }

  plot$plotObject <- plotResult
  .bfdAddExplanationHtml(
    parent       = jaspResults,
    key          = paste0(key, "Note"),
    settings     = settings,
    position     = position + 0.1,
    dependencies = .bfsdStoppingProbabilitiesPlotDependencies,
    text         = .bfsdStoppingProbabilitiesPlotExplanation()
  )
}

.bfsdBuildStoppingProbabilitiesPlot <- function(settings, result, under = NULL, plotData = NULL) {
  if (is.null(plotData))
    plotData <- list(data = .bfsdStoppingProbabilityPlotData(settings, result))

  data      <- .bfdFilterCurveData(plotData[["data"]], under)
  xLabel    <- .bfsdLookAxisLabel(settings)
  showUnder <- length(unique(data[["under"]])) > 1

  if (showUnder) {
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = n, y = probability, color = outcome, linetype = under)) +
      ggplot2::geom_line(linewidth = 1.1) +
      ggplot2::geom_point(size = 2) +
      .pwrPrettyIntegerXAxisScale(data[["n"]]) +
      .bfdProbabilityYScale() +
      ggplot2::labs(x = xLabel, y = gettext("Cumulative probability"), color = gettext("Evidence"), linetype = gettext("Design Prior"))
  } else {
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = n, y = probability, color = outcome)) +
      ggplot2::geom_line(linewidth = 1.1) +
      ggplot2::geom_point(size = 2) +
      .pwrPrettyIntegerXAxisScale(data[["n"]]) +
      .bfdProbabilityYScale() +
      ggplot2::labs(x = xLabel, y = gettext("Cumulative probability"), color = gettext("Evidence"))
  }

  if (.bfsdUsesSampleSizeSearch(settings)) {
    targets <- if (is.null(under)) c("h1", "h0") else intersect(c("h1", "h0"), under)
    if (length(targets) > 0) {
      plot <- plot + .bfdTargetPowerLine(settings, targets)
    }
  }

  linetypeValues <- if (showUnder) .bfdUnderLinetypeValues() else NULL
  return(.bfdApplyPlotTheme(plot, settings, linetypeValues = linetypeValues))
}

.bfsdStoppingProbabilityPlotData <- function(settings, result, under = NULL) {
  unders <- if (is.null(under)) c("h1", "h0") else under
  rows   <- lapply(unders, function(under) {
    context <- .bfsdBasisContext(settings, result, under)
    .bfsdStoppingProbabilityRows(
      settings = context[["settings"]],
      design   = context[["designResult"]][[if (under == "h0") "null" else "design"]],
      under    = under
    )
  })

  return(do.call(rbind, rows))
}

.bfsdStoppingProbabilityRows <- function(settings, design, under) {
  h1Outcome <- if (under == "h1") gettext("Conclusive") else gettext("Misleading")
  h0Outcome <- if (under == "h0") gettext("Conclusive") else gettext("Misleading")

  data.frame(
    n           = rep(.bfsdLookAxisValues(settings), 3),
    probability = c(design[["cumpH1"]], design[["cumpInc"]], design[["cumpH0"]]),
    outcome     = rep(c(h1Outcome, gettext("Inconclusive"), h0Outcome), each = length(settings[["n1Seq"]])),
    under       = .bfdUnderLabel(under),
    stringsAsFactors = FALSE
  )
}

.bfsdStoppingProbabilitiesPlotExplanation <- function() {
  gettext(
    "The conclusive and misleading curves show the probabilities of having reached the corresponding evidence threshold by each look. The inconclusive curve shows the probability of reaching neither threshold by that look."
  )
}

.bfsdStoppingBoundariesPlot <- function(jaspResults, settings, result) {
  .bfsdClearSplitStoppingBoundaryPlots(jaspResults)

  .bfsdStoppingBoundariesOutcomePlot(
    jaspResults = jaspResults,
    settings    = settings,
    result      = result,
    key         = "sequentialEvidenceStoppingBoundariesPlot",
    title       = gettext("Stopping Boundaries"),
    position    = 12
  )
}

.bfsdClearSplitStoppingBoundaryPlots <- function(jaspResults) {
  for (key in c("sequentialEvidenceStoppingBoundariesH1Plot", "sequentialEvidenceStoppingBoundariesH0Plot")) {
    if (!is.null(jaspResults[[key]]))
      jaspResults[[key]] <- NULL
  }
}

.bfsdStoppingBoundariesOutcomePlot <- function(jaspResults, settings, result, key, title, position) {
  if (!is.null(jaspResults[[key]]))
    return()

  plot <- createJaspPlot(title = title, width = .bfdPlotWidth(settings), height = 350)
  plot$dependOn(.bfsdStoppingBoundariesPlotDependencies)
  plot$position <- position
  jaspResults[[key]] <- plot

  if (jaspBase::isTryError(result)) {
    plot$setError(gettextf("Unable to compute stopping boundaries: %1$s", .bfdCleanError(result)))
    return()
  }

  plotData <- try({
    context <- .bfsdCommonBasisContext(settings, result)
    list(data = .bfsdBoundaryPlotData(context[["settings"]], context[["designResult"]][["design"]]))
  }, silent = TRUE)
  if (jaspBase::isTryError(plotData)) {
    plot$setError(gettextf("Unable to compute stopping boundaries: %1$s", .bfdCleanError(plotData)))
    return()
  }

  plotResult <- try(.bfsdBuildStoppingBoundariesPlot(settings, result, plotData), silent = TRUE)
  if (jaspBase::isTryError(plotResult)) {
    plot$setError(gettextf("Unable to compute stopping boundaries: %1$s", .bfdCleanError(plotResult)))
    return()
  }

  plot$plotObject <- plotResult
  .bfdAddExplanationHtml(
    parent       = jaspResults,
    key          = paste0(key, "Note"),
    settings     = settings,
    position     = position + 0.1,
    dependencies = .bfsdStoppingBoundariesPlotDependencies,
    text         = .bfsdStoppingBoundariesPlotExplanation(settings)
  )
}

.bfsdBuildStoppingBoundariesPlot <- function(settings, result, plotData = NULL) {
  data <- if (is.null(plotData)) {
    context <- .bfsdCommonBasisContext(settings, result)
    .bfsdBoundaryPlotData(context[["settings"]], context[["designResult"]][["design"]])
  } else {
    plotData[["data"]]
  }

  if (nrow(data) == 0)
    stop(gettext("No finite stopping boundaries are available for the current settings."))

  xLabel <- .bfsdLookAxisLabel(settings)
  yLabel <- .bfsdCriticalValueLabel(settings)

  # The interactive legend follows the layer order when it combines target and boundary.
  lines <- lapply(split(data, data[["boundary"]], drop = TRUE), function(rows) {
    ggplot2::geom_line(data = rows, linewidth = 1.1)
  })
  plot <- ggplot2::ggplot(data, ggplot2::aes(x = n, y = criticalValue, color = target, linetype = boundary)) +
    unname(lines) +
    ggplot2::geom_point(size = 2) +
    .pwrPrettyIntegerXAxisScale(data[["n"]]) +
    .pwrPrettyYAxisScale(c(0, data[["criticalValue"]])) +
    ggplot2::labs(x = xLabel, y = yLabel, color = gettext("Target"), linetype = gettext("Boundary")) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dotted", color = "#666666")

  return(.bfdApplyPlotTheme(plot, settings))
}

.bfsdStoppingBoundariesPlotExplanation <- function(settings) {
  gettextf(
    "Each curve gives the %1$s that corresponds to a Bayes factor stopping threshold at a look. Crossing a boundary triggers stopping for H\u2081 or H\u2080.",
    .bfsdCriticalValueLabel(settings, sentence = TRUE)
  )
}

.bfsdCriticalValueLabel <- function(settings, sentence = FALSE) {
  if (isTRUE(settings[["isTTest"]]))
    return(if (sentence) gettext("critical t-value") else gettext("Critical t-value"))

  if (isTRUE(settings[["isZTest"]]))
    return(if (sentence) gettext("critical z-value") else gettext("Critical z-value"))

  if (sentence)
    return(gettext("critical value"))

  return(gettext("Critical value"))
}

.bfsdBoundaryPlotData <- function(settings, design) {
  rows <- .bfsdBoundaryRows(settings, design)
  n    <- .bfsdLookAxisValues(settings)

  data <- rbind(
    data.frame(n = n, criticalValue = rows[["h1Lower"]], target = gettext("H\u2081"), boundary = gettext("Lower"), stringsAsFactors = FALSE),
    data.frame(n = n, criticalValue = rows[["h1Upper"]], target = gettext("H\u2081"), boundary = gettext("Upper"), stringsAsFactors = FALSE),
    data.frame(n = n, criticalValue = rows[["h0Lower"]], target = gettext("H\u2080"), boundary = gettext("Lower"), stringsAsFactors = FALSE),
    data.frame(n = n, criticalValue = rows[["h0Upper"]], target = gettext("H\u2080"), boundary = gettext("Upper"), stringsAsFactors = FALSE)
  )

  data <- data[is.finite(data[["criticalValue"]]), , drop = FALSE]

  data[["boundary"]] <- factor(data[["boundary"]], levels = c(gettext("Upper"), gettext("Lower")))
  return(data)
}

.bfsdLookAxisValues <- function(settings) {
  if (settings[["isIndependentSamples"]])
    return(settings[["n1Seq"]])

  return(settings[["n1Seq"]])
}

.bfsdLookAxisLabel <- function(settings) {
  if (settings[["isIndependentSamples"]])
    return(gettext("Sample size (group 1)"))

  return(gettext("Sample size"))
}

.bfsdPriorPlot <- function(jaspResults, settings) {
  .bfdPriorPlotContainer(
    jaspResults  = jaspResults,
    settings     = settings,
    key          = "sequentialEvidencePriorPlot",
    position     = 14,
    dependencies = .bfsdPriorPlotDependencies
  )
}
