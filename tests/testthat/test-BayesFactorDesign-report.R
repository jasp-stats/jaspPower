test_that("LaTeX report source keeps equations intact and escapes prose", {
  settings <- list(conclusiveEvidenceThresholdH1 = 10, conclusiveEvidenceThresholdH0 = 6)
  paragraph <- paste(
    jaspPower:::.bfdReportThresholdSentence(settings),
    jaspPower:::.bfdReportProbabilitySentence(
      settings,
      list(alternative = 0.8, null = 0.01),
      list(alternative = 0.02, null = 0.75)
    )
  )
  latex <- jaspPower:::.bfdReportHtml(paragraph, list(generateReportLatexFormattedOutput = TRUE))
  expect_match(latex, "<code>", fixed = TRUE)
  expect_match(latex, "$k_1 = 10$", fixed = TRUE)
  expect_match(latex, "$k_0 = 6$", fixed = TRUE)
  expect_match(latex, "$\\mathrm{BF}_{10} \\leq 1/6$", fixed = TRUE)
  expect_match(latex, "$\\Pr(\\mathrm{BF}_{10} \\geq 10 \\mid H_1) = 0.80$", fixed = TRUE)
  expect_match(latex, "$\\Pr(\\mathrm{BF}_{01} \\geq 6 \\mid H_0) = 0.75$", fixed = TRUE)
  expect_match(latex, "$\\Pr(\\mathrm{BF}_{10} \\leq 1/6 \\mid H_1) = 0.01$", fixed = TRUE)
  expect_match(latex, "$\\Pr(\\mathrm{BF}_{01} \\leq 1/10 \\mid H_0) = 0.02$", fixed = TRUE)
  plain <- jaspPower:::.bfdReportHtml(paragraph)
  expect_false(grepl("$", plain, fixed = TRUE))
  expect_match(plain, "Pr(BF\u2081\u2080 \u2265 10 | H\u2081) = 0.80", fixed = TRUE)
  expect_false(grepl("%", plain, fixed = TRUE))
})

test_that("both designs report point alternatives as exact z-test hypotheses", {
  options <- list(statisticalTest = "oneSampleZTest", nullValue = 0.3,
                  analysisPriorDistribution = "point", analysisPriorLocation = -0.5,
                  analysisPriorDirection = "greater")
  for (prepare in list(jaspPower:::.bfdPrepareSettings, jaspPower:::.bfsdPrepareSettings)) {
    settings <- prepare(options)
    expect_identical(jaspPower:::.bfdZAlternative(settings), "two.sided")
    report <- jaspPower:::.bfdReportTestComparison(settings)
    expect_match(report, "$H\u2080: \u03B8 = 0.3$ vs. $H\u2081: \u03B8 = -0.5$", fixed = TRUE)
    expect_match(jaspPower:::.bfdReportLatexText(report), "$H_0: \\theta = 0.3$ vs. $H_1: \\theta = -0.5$", fixed = TRUE)
    expect_false(grepl("sided", report))
  }
  expect_identical(jaspPower:::.bfsdH1BoundaryDirection(jaspPower:::.bfsdPrepareSettings(options)), "negative")
  expect_identical(jaspPower:::.bfdReportParameterSymbol(list(isTTest = TRUE)), "\u03B4")
  expect_identical(jaspPower:::.bfdReportParameterSymbol(list(isBinomial = TRUE)), "p")
})

test_that("report probabilities use a strict cutoff before rounding", {
  expect_identical(jaspPower:::.bfdReportProbability(0), "< 0.001")
  expect_identical(jaspPower:::.bfdReportProbability(0.0009999), "< 0.001")
  expect_identical(jaspPower:::.bfdReportProbability(0.001), "= 0.001")
  expect_identical(jaspPower:::.bfdReportProbability(0.003), "= 0.003")
  expect_identical(jaspPower:::.bfdReportProbability(0.009), "= 0.009")
  expect_identical(jaspPower:::.bfdReportProbability(0.069), "= 0.069")
  expect_identical(jaspPower:::.bfdReportProbability(0.99999), "= 0.99999")
})

test_that("fixed reports identify the sampling unit and sum the planned group sizes", {
  settings <- list(isIndependentSamples = FALSE, testType = "paired")
  expect_identical(jaspPower:::.bfdSampleSizeText(settings, 286), "$n = 286$ participants (each participant providing two paired observations)")
  expect_identical(jaspPower:::.bfdSampleSizeText(settings, 1), "$n = 1$ participant (providing two paired observations)")
  settings$testType <- "one.sample"
  expect_identical(jaspPower:::.bfdSampleSizeText(settings, 20), "$n = 20$ observations in total")
  settings$testType <- "binomial"
  expect_identical(jaspPower:::.bfdSampleSizeText(settings, 1), "$n = 1$ trial")
  settings$testType <- "general"
  expect_identical(jaspPower:::.bfdSampleSizeText(settings, 20), "$n = 20$ information units")

  settings <- list(isIndependentSamples = TRUE, sampleSizeAllocationRatio = 1.5)
  expect_identical(jaspPower:::.bfdSampleSizeText(settings, 25),
                   "$n\u2081 = 25$ in group 1 and $n\u2082 = 38$ in group 2 (63 observations in total)")
})

test_that("irregular sequential schedules report every actual group size", {
  settings <- list(
    isIndependentSamples = TRUE,
    n1Seq = c(10001L, 10006L, 10016L, 10021L, 10036L, 10046L, 10056L, 10066L),
    n2Seq = c(16L, 24L, 30L, 37L, 47L, 52L, 70L, 98L)
  )
  latex <- jaspPower:::.bfdReportLatexText(jaspPower:::.bfsdReportScheduleSentence(settings))
  expect_match(latex, "$n_{\\min,1} = 10001$", fixed = TRUE)
  expect_match(latex, "$n_{\\max,1} = 10066$", fixed = TRUE)
  expect_match(latex, "10164 observations in total", fixed = TRUE)
  expect_match(latex, "10001, 10006, 10016, 10021, 10036, 10046, 10056, 10066", fixed = TRUE)
  expect_match(latex, "16, 24, 30, 37, 47, 52, 70, 98", fixed = TRUE)
})

test_that("the sequential report qualifies a common maximum by the search and achieved probabilities", {
  settings <- list(calculationTarget = "sampleSize", sampleSizeBasis = "bothHypotheses",
                   testType = "paired", lookScheduleType = "increase", isIndependentSamples = FALSE, n1Seq = c(40, 50, 60),
                   probabilityOfConclusiveEvidenceUnderH1 = 0.8, probabilityOfConclusiveEvidenceUnderH0 = 0.7)
  result <- list(design = list(cumpH1 = 0.81), null = list(cumpH0 = 0.7),
                 solver = list(targetResults = data.frame(target = c("h1", "h0"), reached = c(TRUE, TRUE))))
  report <- function() jaspPower:::.bfdReportHtml(jaspPower:::.bfsdReportScheduleSentence(settings, result))
  expect_match(report(), "smallest planned maximum sample size that met both targets was n_max = 60 participants (each participant providing two paired observations)", fixed = TRUE)

  settings$lookScheduleType <- "even"
  settings$sampleSizeSearchStrategy <- "adaptive"
  settings$testType <- "two.sample"
  settings$isIndependentSamples <- TRUE
  settings$n2Seq <- c(60, 75, 90)
  expect_match(report(), "Both targets were met at the selected maximum sample size of n_max,1 = 60 and n_max,2 = 90", fixed = TRUE)
  settings$sampleSizeSearchStrategy <- "exhaustive"
  expect_match(report(), "smallest planned maximum", fixed = TRUE)

  result$null$cumpH0 <- 0.69
  expect_match(report(), "did not meet both targets", fixed = TRUE)
  result$solver$targetResults$reached[2] <- FALSE
  expect_match(report(), "search did not reach", fixed = TRUE)
  expect_false(grepl("smallest", report(), fixed = TRUE))
})

test_that("a single design target uses its own threshold", {
  settings <- list(conclusiveEvidenceThresholdH1 = 10, conclusiveEvidenceThresholdH0 = 6,
                   probabilityOfConclusiveEvidenceUnderH1 = 0.9, probabilityOfConclusiveEvidenceUnderH0 = 0.8)
  expect_match(jaspPower:::.bfdReportTargetSentence(settings, "h1"), "$Pr(BF\u2081\u2080 \u2265 10 | H\u2081) = 0.90$", fixed = TRUE)
  expect_match(jaspPower:::.bfdReportTargetSentence(settings, "h0"), "$Pr(BF\u2080\u2081 \u2265 6 | H\u2080) = 0.80$", fixed = TRUE)
})

test_that("a common binomial sample size is described using its achieved probabilities", {
  settings <- list(calculationTarget = "sampleSize", sampleSizeBasis = "bothHypotheses",
                   testType = "binomial", isBinomial = TRUE, isIndependentSamples = FALSE,
                   conclusiveEvidenceThresholdH1 = 3, conclusiveEvidenceThresholdH0 = 3,
                   probabilityOfConclusiveEvidenceUnderH1 = 0.5, probabilityOfConclusiveEvidenceUnderH0 = 0.5)
  report <- function(p0) jaspPower:::.bfdReportFixedPlanningSentence(settings, list(n1 = 25), c(alternative = 0.78), c(null = p0))
  expect_match(report(0.576), "Both targets were met at the selected sample size of $n = 25$ trials.", fixed = TRUE)
  expect_match(report(0.49), "did not meet both targets", fixed = TRUE)
})

test_that("a common paired sample size can miss the null target even after both searches succeed", {
  file <- testthat::test_path("jaspfiles", "other", "BayesFactor-Tutorial.jasp")
  options <- jaspTools::analysisOptions(file)[[2]]
  options$designNullPriorDistribution <- "normal"
  options$designNullPriorStandardDeviation <- 0.07
  options$designPriorMean <- 0.12
  options$conclusiveEvidenceThresholdH0 <- 3
  options$maximumSampleSize <- 5000
  settings <- jaspPower:::.bfdPrepareSettings(options)
  result <- jaspPower:::.bfdComputeResult(settings)
  h1 <- jaspPower:::.bfdDesignOutcomeProbabilities(settings, result$n1, "h1")
  h0 <- jaspPower:::.bfdDesignOutcomeProbabilities(settings, result$n1, "h0")
  expect_gte(h1[["alternative"]], jaspPower:::.bfdTargetPower(settings, "h1"))
  expect_lt(h0[["null"]], jaspPower:::.bfdTargetPower(settings, "h0"))
  expect_match(jaspPower:::.bfdReportFixedPlanningSentence(settings, result, h1, h0), "did not meet both targets", fixed = TRUE)
})

test_that("both prior justifications can be filled in after copying either report format", {
  file <- testthat::test_path("jaspfiles", "other", "BayesFactor-Tutorial.jasp")
  options <- jaspTools::analysisOptions(file)
  binomial <- options[[1]]
  binomial$statisticalTest <- "oneSampleProportion"
  binomial$nullPriorDistribution <- "beta"

  for (settings in list(jaspPower:::.bfdPrepareSettings(binomial), jaspPower:::.bfsdPrepareSettings(options[[3]]))) {
    priors <- jaspPower:::.bfdReportPriorSentence(settings)
    for (latex in c(FALSE, TRUE)) {
      settings$generateReportLatexFormattedOutput <- latex
      report <- jaspPower:::.bfdReportHtml(priors, settings)
      placeholders <- regmatches(report, gregexpr("\\[[^]]+\\]", report))[[1]]
      expect_identical(placeholders, c("[analysis prior justification]", "[design prior justification]"))
      expect_match(report, "[analysis prior justification] The design prior", fixed = TRUE)
    }
  }
})

test_that("software references use the cited software's metadata in both formats", {
  jasp <- "JASP Team (2027). JASP (Version 1.2.3) [Computer software]."
  package <- utils::bibentry("Manual", title = "bfpwr", year = "2028",
                             author = c(utils::person("Samuel", "Pawel"), utils::person("Franti\u0161ek", "Barto\u0161")))
  expect_match(jaspPower:::.bfdReportSoftwareSentence(FALSE, jasp, package), "JASP version 1.2.3 (JASP Team, 2027)", fixed = TRUE)
  expect_match(jaspPower:::.bfdReportSoftwareSentence(FALSE, jasp, package), "(Pawel & Barto\u0161, 2028)", fixed = TRUE)
  latex <- jaspPower:::.bfdReportSoftwareSentence(TRUE, jasp, package)
  expect_match(latex, "JASP version 1.2.3 (JASP Team, 2027)", fixed = TRUE)
  expect_match(latex, "(Pawel \\& Barto\u0161, 2028)", fixed = TRUE)
  expect_false(grepl("\\cite", latex, fixed = TRUE))
  expect_match(jaspPower:::.bfdReportSoftwareSentence(TRUE, NULL, package), "(JASP Team, n.d.)", fixed = TRUE)
})
