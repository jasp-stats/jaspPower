context("Other: GroupSequential-Binary")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/other/.

test_that("GroupSequentialDesign (analysis 1) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "GroupSequential-Binary.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[1]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("GroupSequentialDesign", dataset, opts)

  snapshotTableNode <- results[["results"]][["classicalSequentialBoundaries"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-classical-sequential-boundaries")

  plotName <- results[["results"]][["classicalSequentialBoundariesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_stopping-boundaries")

  plotName <- results[["results"]][["classicalSequentialCrossingProbabilitiesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_boundary-crossing-probabilities")

  snapshotTableNode <- results[["results"]][["classicalSequentialCumulativeCrossingProbabilities"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-classical-sequential-cumulative-crossing-probabilities")

  snapshotTableNode <- results[["results"]][["classicalSequentialEffectScaleConversions"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-classical-sequential-effect-scale-conversions")

  snapshotTableNode <- results[["results"]][["classicalSequentialFinalCrossingProbabilities"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-classical-sequential-final-crossing-probabilities")

  snapshotTableNode <- results[["results"]][["classicalSequentialLookSchedule"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-classical-sequential-look-schedule")

  snapshotTableNode <- results[["results"]][["classicalSequentialNonBindingTypeIError"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-classical-sequential-non-binding-type-i-error")

  snapshotTableNode <- results[["results"]][["classicalSequentialPlanningDetails"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-classical-sequential-planning-details")

  snapshotTableNode <- results[["results"]][["classicalSequentialStagewiseCrossingProbabilities"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-classical-sequential-stagewise-crossing-probabilities")

  snapshotTableNode <- results[["results"]][["classicalSequentialSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-classical-sequential-summary")

})

test_that("GroupSequentialDesign (analysis 2) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "GroupSequential-Binary.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[2]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("GroupSequentialDesign", dataset, opts)

  snapshotTableNode <- results[["results"]][["classicalSequentialBoundaries"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-classical-sequential-boundaries")

  plotName <- results[["results"]][["classicalSequentialBoundariesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_stopping-boundaries")

  plotName <- results[["results"]][["classicalSequentialCrossingProbabilitiesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-2_boundary-crossing-probabilities")

  snapshotTableNode <- results[["results"]][["classicalSequentialCumulativeCrossingProbabilities"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-classical-sequential-cumulative-crossing-probabilities")

  snapshotTableNode <- results[["results"]][["classicalSequentialEffectScaleConversions"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-classical-sequential-effect-scale-conversions")

  snapshotTableNode <- results[["results"]][["classicalSequentialFinalCrossingProbabilities"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-classical-sequential-final-crossing-probabilities")

  snapshotTableNode <- results[["results"]][["classicalSequentialLookSchedule"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-classical-sequential-look-schedule")

  snapshotTableNode <- results[["results"]][["classicalSequentialNonBindingTypeIError"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-classical-sequential-non-binding-type-i-error")

  snapshotTableNode <- results[["results"]][["classicalSequentialPlanningDetails"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-classical-sequential-planning-details")

  snapshotTableNode <- results[["results"]][["classicalSequentialStagewiseCrossingProbabilities"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-classical-sequential-stagewise-crossing-probabilities")

  snapshotTableNode <- results[["results"]][["classicalSequentialSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-classical-sequential-summary")

})

test_that("GroupSequentialDesign (analysis 3) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "GroupSequential-Binary.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[3]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("GroupSequentialDesign", dataset, opts)

  snapshotTableNode <- results[["results"]][["classicalSequentialBoundaries"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-classical-sequential-boundaries")

  plotName <- results[["results"]][["classicalSequentialBoundariesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-1_stopping-boundaries")

  plotName <- results[["results"]][["classicalSequentialCrossingProbabilitiesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-2_boundary-crossing-probabilities")

  snapshotTableNode <- results[["results"]][["classicalSequentialCumulativeCrossingProbabilities"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-classical-sequential-cumulative-crossing-probabilities")

  snapshotTableNode <- results[["results"]][["classicalSequentialEffectScaleConversions"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-classical-sequential-effect-scale-conversions")

  snapshotTableNode <- results[["results"]][["classicalSequentialFinalCrossingProbabilities"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-classical-sequential-final-crossing-probabilities")

  snapshotTableNode <- results[["results"]][["classicalSequentialLookSchedule"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-classical-sequential-look-schedule")

  snapshotTableNode <- results[["results"]][["classicalSequentialNonBindingTypeIError"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-classical-sequential-non-binding-type-i-error")

  snapshotTableNode <- results[["results"]][["classicalSequentialPlanningDetails"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-classical-sequential-planning-details")

  snapshotTableNode <- results[["results"]][["classicalSequentialStagewiseCrossingProbabilities"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-classical-sequential-stagewise-crossing-probabilities")

  snapshotTableNode <- results[["results"]][["classicalSequentialSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-classical-sequential-summary")

})

