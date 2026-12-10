context("Other: BayesFactor-Tutorial")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/other/.

test_that("BayesFactorDesign (analysis 1) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "BayesFactor-Tutorial.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[1]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("BayesFactorDesign", dataset, opts)

  snapshotTableNode <- results[["results"]][["evidenceDesignOutcome"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-evidence-design-outcome")

  plotName <- results[["results"]][["evidencePriorPlot"]][["collection"]][["evidencePriorPlot_analysis"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_analysis-prior")

  plotName <- results[["results"]][["evidencePriorPlot"]][["collection"]][["evidencePriorPlot_design"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_design-prior")

  snapshotTableNode <- results[["results"]][["evidencePriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-evidence-priors")

  snapshotTableNode <- results[["results"]][["evidenceResults"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-evidence-results")

})

test_that("BayesFactorDesign (analysis 2) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "BayesFactor-Tutorial.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[2]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("BayesFactorDesign", dataset, opts)

  report <- results[["results"]][["evidenceReport"]][["rawtext"]]
  expect_match(report, "$n = 286$ participants", fixed = TRUE)
  expect_match(report, "[analysis prior justification]", fixed = TRUE)
  expect_match(report, "[design prior justification]", fixed = TRUE)

  snapshotTableNode <- results[["results"]][["evidenceDesignOutcome"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-evidence-design-outcome")

  snapshotTableNode <- results[["results"]][["evidencePriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-evidence-priors")

  snapshotTableNode <- results[["results"]][["evidenceResults"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-evidence-results")

})

test_that("BayesFactorSequentialDesign (analysis 3) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "BayesFactor-Tutorial.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[3]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("BayesFactorSequentialDesign", dataset, opts)

  snapshotTableNode <- results[["results"]][["sequentialEvidenceDesignOutcome"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-sequential-evidence-design-outcome")

  snapshotTableNode <- results[["results"]][["sequentialEvidencePriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-sequential-evidence-priors")

  snapshotTableNode <- results[["results"]][["sequentialEvidenceResults"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-sequential-evidence-results")

  snapshotTableNode <- results[["results"]][["sequentialEvidenceSampleSizeSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-sequential-evidence-sample-size-summary")

  snapshotTableNode <- results[["results"]][["sequentialEvidenceStagewiseTotal"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-sequential-evidence-stagewise-total")

})

test_that("BayesFactorSequentialDesign (analysis 4) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "BayesFactor-Tutorial.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[4]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("BayesFactorSequentialDesign", dataset, opts)

  report <- results[["results"]][["sequentialEvidenceReport"]][["rawtext"]]
  expect_match(report, "$n_{\\max} = 130$ participants", fixed = TRUE)
  expect_match(report, "$\\Pr(\\mathrm{BF}_{01} \\geq 6 \\mid H_0) = 0.824$", fixed = TRUE)
  expect_false(grepl("\\cite", report, fixed = TRUE))

  snapshotTableNode <- results[["results"]][["sequentialEvidenceDesignOutcome"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-sequential-evidence-design-outcome")

  snapshotTableNode <- results[["results"]][["sequentialEvidencePriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-sequential-evidence-priors")

  snapshotTableNode <- results[["results"]][["sequentialEvidenceResults"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-sequential-evidence-results")

  snapshotTableNode <- results[["results"]][["sequentialEvidenceSampleSizeSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-sequential-evidence-sample-size-summary")

  snapshotTableNode <- results[["results"]][["sequentialEvidenceStagewiseTotal"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-sequential-evidence-stagewise-total")

  plotName <- results[["results"]][["sequentialEvidenceStoppingProbabilitiesUnderH0Plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-1_cumulative-evidence-probabilities-by-look-design-prior-under-h-")

  plotName <- results[["results"]][["sequentialEvidenceStoppingProbabilitiesUnderH1Plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-2_cumulative-evidence-probabilities-by-look-design-prior-under-h-")

})

