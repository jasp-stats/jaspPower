# Report-formatting regressions for the BayesFactorDesign analysis.

test_that("mathematical Bayes-factor notation bypasses translation lookups", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  functions <- c(".bfdReportEvidenceProbability", ".bfdEvidenceThresholdLabel", ".bfdReportReciprocalText",
                 ".bfdReportProbability", ".bfdReportNumber", ".bfdTargetLabel", ".bfdReportPointMassPhrase")
  lookup <- new.env(parent = environment(jaspPower:::.bfdReportEvidenceProbability))
  keys <- character()
  lookup$gettext <- function(message) { keys <<- c(keys, message); message }
  lookup$gettextf <- function(fmt, ...) sprintf(lookup$gettext(fmt), ...)
  for (name in functions) {
    fn <- get(name, envir = asNamespace("jaspPower"))
    environment(fn) <- lookup
    lookup[[name]] <- fn
  }
  settings <- list(conclusiveEvidenceThresholdH1 = 10, conclusiveEvidenceThresholdH0 = 20)
  for (under in c("h1", "h0")) for (misleading in c(FALSE, TRUE)) {
    keys <- character()
    text <- lookup$.bfdReportEvidenceProbability(settings, under, .8, misleading)
    expect_match(text, if (under == "h1") "H\u2081" else "H\u2080", fixed = TRUE)
    expect_length(keys, 0L)
    keys <- character()
    label <- lookup$.bfdTargetLabel(under)
    expect_match(label, if (under == "h1") "BF\u2081\u2080" else "BF\u2080\u2081", fixed = TRUE)
    expect_length(keys, 0L)
  }
  keys <- character()
  expect_identical(lookup$.bfdReportPointMassPhrase("p", .2), "$p = 0.2$")
  expect_length(keys, 0L)
})

test_that("Bayes-factor small-probability bounds respect the configured decimal mark", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  expect_identical(jaspPower:::.bfdReportProbability(.0001), "< 0.001")
  options(OutDec = ",")
  expect_identical(jaspPower:::.bfdReportProbability(.0001), "< 0,001")
  expect_identical(jaspPower:::.bfdReportProbability(.8), "= 0,80")
})

