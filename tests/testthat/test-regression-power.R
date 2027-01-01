# These tests use plain HTML/table hosts, not real jaspResults objects.
# Some cases call the production compute functions and numerical power helpers.
.powerVarianceSummary <- function(calculation, equalGroups, alternative, effectDirection) {
  explain <- jaspPower:::.populatePowerESTabTest2Var
  lookup <- new.env(parent = environment(explain))
  keys <- character()
  fragments <- character()
  lookup$gettextf <- function(fmt, ...) {
    values <- list(...)
    keys <<- c(keys, fmt)
    fragments <<- c(fragments, unlist(values[vapply(values, is.character, logical(1))]))
    sprintf(fmt, ...)
  }
  environment(explain) <- lookup
  host <- new.env()
  html <- new.env()
  captured <- new.env()
  makeActiveBinding("text", function(value) {
    captured$text <- value
    stop(structure(list(message = "Captured HTML", call = NULL),
                   class = c("capturedPowerHtml", "error", "condition")))
  }, html)
  host[["tabText"]] <- html
  host[["powerEStab"]] <- list()
  options <- list(calculation = calculation, effectDirection = effectDirection)
  result <- list(n1 = 21, n2 = if (equalGroups) 21 else 31,
                 es = c(2.12345, .45678), power = .82345, alpha = .04)
  inputs <- list(n_ratio = if (equalGroups) 1 else 1.5,
                 n1 = 20, n2 = if (equalGroups) 20 else 30,
                 es = if (effectDirection == "less") .45678 else 2.12345,
                 pow = .8, alpha = .05, alt = alternative)
  tryCatch(explain(host, options, result, inputs), capturedPowerHtml = function(e) NULL)
  return(list(text = captured$text, keys = keys, fragments = fragments))
}

test_that("two-variance summaries translate sidedness and group sizes in complete sentences", {
  for (calculation in c("sampleSize", "effectSize", "power")) {
    for (equalGroups in c(TRUE, FALSE)) {
      for (alternative in c("two.sided", "less", "greater")) {
        direction <- if (alternative == "less") "less" else "greater"
        output <- .powerVarianceSummary(calculation, equalGroups, alternative, direction)
        expect_length(output$keys, 2L)
        expect_match(output$keys[[1]], if (alternative == "two.sided") "two-sided" else "one-sided",
                     fixed = TRUE)
        expect_false(any(grepl("one-sided|two-sided|a sample size|group sample sizes", output$fragments)))
        expect_match(output$text, if (equalGroups) "in each group" else "respectively", fixed = TRUE)
      }
    }
  }
})

test_that("two-variance sensitivity explanations show a complete alternative hypothesis", {
  for (alternative in c("two.sided", "less", "greater")) {
    direction <- if (alternative == "less") "less" else "greater"
    output <- .powerVarianceSummary("power", TRUE, alternative, direction)
    hypothesis <- switch(alternative,
                         two.sided = "<i>\u03C1</i>\u22601",
                         less = "<i>\u03C1<1</i>",
                         greater = "<i>\u03C1>1</i>")
    expect_match(output$text, paste0("conclude that ", hypothesis, " when"), fixed = TRUE)
  }
})

test_that("two-variance distribution explanations use complete translation keys", {
  explain <- jaspPower:::.populateDistTextTest2Var
  lookup <- new.env(parent = environment(explain))
  keys <- character()
  fragments <- character()
  lookup$gettext <- function(message) {
    keys <<- c(keys, message)
    message
  }
  lookup$gettextf <- function(fmt, ...) {
    values <- list(...)
    fragments <<- c(fragments, unlist(values[vapply(values, is.character, logical(1))]))
    sprintf(lookup$gettext(fmt), ...)
  }
  environment(explain) <- lookup
  for (equalGroups in c(TRUE, FALSE)) {
    for (alternative in c("two.sided", "less", "greater")) {
      keys <- fragments <- character()
      host <- new.env()
      host[["distText"]] <- new.env()
      inputs <- list(n_ratio = if (equalGroups) 1 else 1.5,
                     n1 = 20, n2 = if (equalGroups) 20 else 30,
                     es = if (alternative == "less") .5 else 2,
                     pow = .8, alpha = .05, alt = alternative)
      explain(host, list(calculation = "power", effectDirection = "greater"),
              list(power = .8), inputs)
      expect_false("estimated" %in% keys)
      expect_false(any(grepl("criterion|criteria|one-sided|two-sided|a sample size|group sample sizes|When the variance ratio", fragments)))
      expect_true(any(grepl(if (alternative == "two.sided") "two-sided test" else "one-sided test", keys, fixed = TRUE)))
      expect_true(any(grepl(if (equalGroups) "Both assume a sample size" else "Both assume group sample sizes", keys, fixed = TRUE)))
    }
  }
})

test_that("two-variance sample-size curves translate group sizes in complete explanations", {
  explain <- jaspPower:::.populatePowerCurveNTextTest2Var
  lookup <- new.env(parent = environment(explain))
  keys <- fragments <- character()
  lookup$gettextf <- function(fmt, ...) {
    values <- list(...)
    keys <<- c(keys, fmt)
    fragments <<- c(fragments, unlist(values[vapply(values, is.character, logical(1))]))
    sprintf(fmt, ...)
  }
  environment(explain) <- lookup
  for (equalGroups in c(TRUE, FALSE)) {
    for (alternative in c("two.sided", "less", "greater")) {
      keys <- fragments <- character()
      host <- new.env()
      host[["curveNText"]] <- new.env()
      inputs <- list(n_ratio = if (equalGroups) 1 else 1.5,
                     n1 = 20, n2 = if (equalGroups) 20 else 30,
                     es = if (alternative == "less") .5 else 2,
                     pow = .8, alpha = .05, alt = alternative)
      explain(host, list(calculation = "power", effectDirection = "greater"),
              list(power = .8), inputs)
      expect_length(keys, 1L)
      expect_match(keys[[1]], "The power curve above shows", fixed = TRUE)
      expect_false(any(grepl("sample sizes", fragments, fixed = TRUE)))
      expect_match(host[["curveNText"]][["text"]],
                   if (equalGroups) "20 in each group" else "20 and 30, respectively",
                   fixed = TRUE)
    }
  }
})

test_that("two-variance effect-size curves translate sensitivity and group sizes in complete explanations", {
  explain <- jaspPower:::.populatePowerCurveESTextTest2Var
  lookup <- new.env(parent = environment(explain))
  keys <- fragments <- character()
  lookup$gettextf <- function(fmt, ...) {
    values <- list(...)
    keys <<- c(keys, fmt)
    fragments <<- c(fragments, unlist(values[vapply(values, is.character, logical(1))]))
    sprintf(fmt, ...)
  }
  environment(explain) <- lookup
  for (calculation in c("sampleSize", "effectSize", "power")) {
    for (equalGroups in c(TRUE, FALSE)) {
      for (alternative in c("two.sided", "less", "greater")) {
        direction <- if (alternative == "less") "less" else "greater"
        keys <- fragments <- character()
        host <- new.env()
        host[["curveESText"]] <- new.env()
        inputs <- list(n_ratio = if (equalGroups) 1 else 1.5,
                       n1 = 20, n2 = if (equalGroups) 20 else 30,
                       es = if (direction == "less") .5 else 2,
                       pow = .8, alpha = .05, alt = alternative)
        result <- list(n1 = 24, n2 = if (equalGroups) 24 else 36,
                       es = c(2, .5), power = .82)
        explain(host, list(calculation = calculation, effectDirection = direction), result, inputs)
        expect_length(keys, 2L)
        expect_match(keys[[1]], "The power curve above shows", fixed = TRUE)
        expect_match(keys[[1]], "approximately",
                     fixed = TRUE)
        expect_false(any(grepl("sample sizes|have power|sufficiently sensitive", fragments)))
      }
    }
  }
})

test_that("power introductions translate complete purpose and test-specific explanations", {
  explain <- jaspPower:::.populateIntro
  lookup <- new.env(parent = environment(explain))
  keys <- character()
  lookup$gettext <- function(message) {
    keys <<- c(keys, message)
    message
  }
  lookup$gettextf <- function(fmt, ...) sprintf(lookup$gettext(fmt), ...)
  environment(explain) <- lookup
  tests <- c("independentSamplesTTest", "pairedSamplesTTest", "oneSampleTTest", "oneSampleZTest",
             "oneSampleProportion", "twoSamplesProportion", "oneSampleVarianceRatio",
             "twoSamplesVarianceRatio", "oneSamplePoisson", "twoSamplesPoisson")
  for (test in tests) {
    for (calculation in c("sampleSize", "effectSize", "power")) {
      keys <- character()
      host <- new.env()
      host[["intro"]] <- new.env()
      explain(host, list(test = test, calculation = calculation, text = TRUE))
      expect_length(keys, 2L)
      expect_false(any(keys %in% c("power analysis", "when using")))
      expect_true(any(grepl("The purpose of a <i>power analysis</i>", keys, fixed = TRUE)))
      expect_true(any(grepl("You have chosen", keys, fixed = TRUE) & grepl("when using <i>", keys, fixed = TRUE)))
      expect_match(host[["intro"]][["text"]], "</i>.", fixed = TRUE)
    }
  }
})

test_that("disabled power introductions do not create or translate output", {
  explain <- jaspPower:::.populateIntro
  lookup <- new.env(parent = environment(explain))
  lookup$gettext <- lookup$gettextf <- function(...) stop("No text should be translated")
  lookup$createJaspHtml <- function(...) stop("No HTML should be created")
  environment(explain) <- lookup
  host <- new.env()
  expect_null(explain(host, list(test = "oneSampleProportion", calculation = "power", text = FALSE)))
  expect_null(host[["intro"]])
})

test_that("z and one-sample and paired t-test summaries translate complete design statements", {
  functions <- list(jaspPower:::.populatePowerESTabZtestOneS,
                    jaspPower:::.populatePowerESTabTtestOneS,
                    jaspPower:::.populatePowerESTabTtestPS)
  for (i in seq_along(functions)) {
    explain <- functions[[i]]
    lookup <- new.env(parent = environment(explain))
    keys <- fragments <- character()
    lookup$gettext <- function(message) {
      keys <<- c(keys, message)
      message
    }
    lookup$gettextf <- function(fmt, ...) {
      values <- list(...)
      fragments <<- c(fragments, unlist(values[vapply(values, is.character, logical(1))]))
      sprintf(lookup$gettext(fmt), ...)
    }
    environment(explain) <- lookup
    for (calculation in c("sampleSize", "effectSize", "power")) {
      for (alternative in c("two.sided", "greater")) {
        keys <- fragments <- character()
        host <- new.env()
        html <- new.env()
        captured <- new.env()
        makeActiveBinding("text", function(value) {
          captured$text <- value
          stop(structure(list(message = "Captured HTML", call = NULL),
                         class = c("capturedMeanSummary", "error", "condition")))
        }, html)
        host[["tabText"]] <- html
        result <- list(n = 21, es = .54321, power = .82)
        inputs <- list(n = 20, es = .43219, pow = .8, alpha = .05, alt = alternative)
        tryCatch(explain(host, list(calculation = calculation), result, inputs),
                 capturedMeanSummary = function(e) NULL)
        expect_length(keys, 2L)
        expect_match(keys[[1]], if (alternative == "two.sided") "two-sided" else "one-sided", fixed = TRUE)
        expect_false(any(grepl("one-sided|two-sided|a sample size|pairs", fragments)))
        expect_match(captured$text, if (i == 3) "pairs" else "a sample size", fixed = TRUE)
      }
    }
  }
})

test_that("z and one-sample and paired t-test distributions translate complete explanations", {
  functions <- list(jaspPower:::.populateDistTextZtestOneS,
                    jaspPower:::.populateDistTextTtestOneS,
                    jaspPower:::.populateDistTextTtestPS)
  for (i in seq_along(functions)) {
    explain <- functions[[i]]
    lookup <- new.env(parent = environment(explain))
    keys <- fragments <- character()
    lookup$gettext <- function(message) {
      keys <<- c(keys, message)
      message
    }
    lookup$gettextf <- function(fmt, ...) {
      values <- list(...)
      fragments <<- c(fragments, unlist(values[vapply(values, is.character, logical(1))]))
      sprintf(lookup$gettext(fmt), ...)
    }
    environment(explain) <- lookup
    for (calculation in c("sampleSize", "effectSize", "power")) {
      for (alternative in c("two.sided", "greater")) {
        keys <- fragments <- character()
        host <- new.env()
        host[["distText"]] <- new.env()
        result <- list(n = 21, es = .54321, power = .82)
        inputs <- list(n = 20, es = .43219, pow = .8, alpha = .05, alt = alternative)
        explain(host, list(calculation = calculation), result, inputs)
        expect_length(keys, 6L)
        expect_false("estimated" %in% keys)
        expect_false(any(grepl("one-sided|two-sided|criterion|criteria|a sample size|pairs", fragments)))
        expect_true(any(grepl(if (alternative == "two.sided") "two-sided test" else "one-sided test", keys, fixed = TRUE)))
        expect_match(host[["distText"]][["text"]], if (i == 3) "pairs" else "a sample size", fixed = TRUE)
      }
    }
  }
})

test_that("one-sided z and t-test explanations preserve the effect direction", {
  functions <- list(
    jaspPower:::.populatePowerESTabZtestOneS, jaspPower:::.populateDistTextZtestOneS,
    jaspPower:::.populatePowerCurveESTextZtestOneS, jaspPower:::.populatePowerCurveNTextZtestOneS,
    jaspPower:::.populatePowerESTabTtestOneS, jaspPower:::.populateDistTextTtestOneS,
    jaspPower:::.populatePowerCurveESTextTtestOneS, jaspPower:::.populatePowerCurveNTextTtestOneS,
    jaspPower:::.populatePowerESTabTtestPS, jaspPower:::.populateDistTextTtestPS,
    jaspPower:::.populatePowerCurveESTextTtestPS, jaspPower:::.populatePowerCurveNTextTtestPS
  )
  elements <- rep(c("tabText", "distText", "curveESText", "curveNText"), 3)
  for (i in seq_along(functions)) {
    explain <- functions[[i]]
    lookup <- new.env(parent = environment(explain))
    lookup$gettext <- function(message) message
    lookup$gettextf <- function(fmt, ...) sprintf(fmt, ...)
    environment(explain) <- lookup
    for (alternative in c("two.sided", "greater")) {
      host <- new.env()
      html <- new.env()
      captured <- new.env()
      makeActiveBinding("text", function(value) {
        captured$text <- value
        stop(structure(list(message = "Captured HTML", call = NULL),
                       class = c("capturedDirectionalText", "error", "condition")))
      }, html)
      host[[elements[[i]]]] <- html
      if (i <= 4) {
        power <- pwr::pwr.norm.test(n = 20, d = .5, sig.level = .05, alternative = alternative)$power
      } else {
        power <- pwr::pwr.t.test(n = 20, d = .5, sig.level = .05, alternative = alternative,
                                type = if (i <= 8) "one.sample" else "paired")$power
      }
      inputs <- list(n = 20, es = .5, pow = .8, alpha = .05, alt = alternative)
      tryCatch(explain(host, list(calculation = "power"), list(power = power), inputs),
               capturedDirectionalText = function(e) NULL)
      expect_match(captured$text, "\u03B4", fixed = TRUE)
      expect_identical(grepl("|\u03B4|", captured$text, fixed = TRUE), alternative == "two.sided")
      if (alternative == "greater")
        expect_false(grepl("\u2260", captured$text, fixed = TRUE))
    }
  }
})

test_that("z and t-test power curves translate complete explanations and identify sample-size axes", {
  functions <- list(
    jaspPower:::.populatePowerCurveESTextZtestOneS, jaspPower:::.populatePowerCurveNTextZtestOneS,
    jaspPower:::.populatePowerCurveESTextTtestOneS, jaspPower:::.populatePowerCurveNTextTtestOneS,
    jaspPower:::.populatePowerCurveESTextTtestPS, jaspPower:::.populatePowerCurveNTextTtestPS
  )
  for (i in seq_along(functions)) {
    explain <- functions[[i]]
    lookup <- new.env(parent = environment(explain))
    keys <- fragments <- character()
    lookup$gettext <- function(message) {
      keys <<- c(keys, message)
      message
    }
    lookup$gettextf <- function(fmt, ...) {
      values <- list(...)
      fragments <<- c(fragments, unlist(values[vapply(values, is.character, logical(1))]))
      sprintf(lookup$gettext(fmt), ...)
    }
    environment(explain) <- lookup
    effectSizeCurve <- i %% 2 == 1
    for (calculation in c("sampleSize", "effectSize", "power")) {
      for (alternative in c("two.sided", "greater")) {
        keys <- fragments <- character()
        host <- new.env()
        element <- if (effectSizeCurve) "curveESText" else "curveNText"
        host[[element]] <- new.env()
        explain(host, list(calculation = calculation), list(n = 21, es = .54321, power = .82),
                list(n = 20, es = .5, pow = .8, alpha = .05, alt = alternative))
        expect_length(keys, if (effectSizeCurve) 2L else 1L)
        expect_match(keys[[1]], "The power curve above shows", fixed = TRUE)
        expect_false(any(grepl("sample size|pairs|have power|sufficiently sensitive", fragments)))
        expect_match(host[[element]][["text"]], if (i >= 5) "pairs" else "a sample size", fixed = TRUE)
        if (!effectSizeCurve)
          expect_match(keys[[1]], "larger sample sizes", fixed = TRUE)
      }
    }
  }
})

test_that("one-variance explanations use complete keys for both effect directions", {
  functions <- list(jaspPower:::.populatePowerESTabTest1Var, jaspPower:::.populateDistTextTest1Var,
                    jaspPower:::.populatePowerCurveESTextTest1Var, jaspPower:::.populatePowerCurveNTextTest1Var)
  elements <- c("tabText", "distText", "curveESText", "curveNText")
  for (i in seq_along(functions)) {
    explain <- functions[[i]]
    lookup <- new.env(parent = environment(explain))
    keys <- fragments <- character()
    lookup$gettext <- function(message) {
      keys <<- c(keys, message)
      message
    }
    lookup$gettextf <- function(fmt, ...) {
      values <- list(...)
      fragments <<- c(fragments, unlist(values[vapply(values, is.character, logical(1))]))
      sprintf(lookup$gettext(fmt), ...)
    }
    environment(explain) <- lookup
    for (calculation in c("sampleSize", "effectSize", "power")) {
      for (alternative in c("two.sided", "less", "greater")) {
        directions <- if (alternative == "two.sided") c("less", "greater") else alternative
        for (direction in directions) {
          keys <- fragments <- character()
          host <- new.env()
          html <- new.env()
          captured <- new.env()
          makeActiveBinding("text", function(value) {
            captured$text <- value
            stop(structure(list(message = "Captured HTML", call = NULL),
                           class = c("capturedVarianceText", "error", "condition")))
          }, html)
          host[[elements[[i]]]] <- html
          ratio <- if (direction == "less") .45678 else 2.12345
          options <- list(calculation = calculation, alternative = if (alternative == "two.sided") "twoSided" else alternative,
                          effectDirection = direction)
          result <- list(n = 21, es = if (alternative == "two.sided") c(2.12345, .45678) else ratio, power = .82)
          inputs <- list(n = 20, es = ratio, pow = .8, alpha = .05, alt = alternative)
          tryCatch(explain(host, options, result, inputs), capturedVarianceText = function(e) NULL)
          expect_length(keys, c(2L, 7L, 2L, 1L)[[i]])
          expect_false(any(grepl("sample size|one-sided|two-sided|criterion|criteria|have power|sufficiently sensitive", fragments)))
          expect_true(any(grepl("a sample size", keys, fixed = TRUE)))
          if (i == 1 && alternative == "two.sided")
            expect_match(captured$text, "<i>\u03C1</i>\u22601 when", fixed = TRUE)
          if (i == 3)
            expect_match(captured$text, "more extreme variance ratios", fixed = TRUE)
        }
      }
    }
  }
})

test_that("one-variance text preserves direction and visible near-null ratios", {
  functions <- list(jaspPower:::.populatePowerESTabTest1Var, jaspPower:::.populateDistTextTest1Var,
                    jaspPower:::.populatePowerCurveESTextTest1Var, jaspPower:::.populatePowerCurveNTextTest1Var)
  elements <- c("tabText", "distText", "curveESText", "curveNText")
  for (i in seq_along(functions)) {
    explain <- functions[[i]]
    lookup <- new.env(parent = environment(explain))
    lookup$gettext <- function(message) message
    lookup$gettextf <- function(fmt, ...) sprintf(fmt, ...)
    environment(explain) <- lookup
    for (ratio in c(.999, 1.001, .9999, 1.0001)) {
      alternative <- if (ratio < 1) "less" else "greater"
      host <- new.env()
      html <- new.env()
      captured <- new.env()
      makeActiveBinding("text", function(value) {
        captured$text <- value
        stop(structure(list(message = "Captured HTML", call = NULL),
                       class = c("capturedNearNullText", "error", "condition")))
      }, html)
      host[[elements[[i]]]] <- html
      problem <- tryCatch({
        tryCatch(explain(host, list(calculation = "power", alternative = alternative, effectDirection = alternative),
                         list(power = .05), list(n = 20, es = ratio, pow = .8, alpha = .05, alt = alternative)),
                 capturedNearNullText = function(e) NULL)
        NULL
      }, error = function(e) conditionMessage(e))
      expect_null(problem)
      if (!is.null(problem)) next
      expect_match(captured$text, as.character(ratio), fixed = TRUE)
      direction <- if (i <= 2) {
        if (ratio < 1) "\u03C1\u2264</i>" else "\u03C1\u2265</i>"
      } else {
        if (ratio < 1) "\u03C1<</i>" else "\u03C1></i>"
      }
      expect_match(captured$text, direction, fixed = TRUE)
    }
  }
})

test_that("variance-ratio presentation supports comma decimal marks", {
  previous <- options(OutDec = ",")
  on.exit(options(previous))
  expect_identical(jaspPower:::.powerVarianceRatioText(.45678, 3), "0,457")
  expect_identical(jaspPower:::.powerVarianceRatioText(1.001, 2), "1,001")
  expect_identical(jaspPower:::.powerVarianceRatioText(.9999, 3), "0,9999")
  expect_identical(jaspPower:::.powerVarianceRatioText(1.0001, 3), "1,0001")
})

test_that("variance design explanations report power at the selected unrounded ratio", {
  explain <- jaspPower:::.populateDistTextTest1Var
  lookup <- new.env(parent = environment(explain))
  reported <- minimumPercent <- NULL
  lookup$gettext <- function(message) message
  lookup$gettextf <- function(fmt, ...) {
    values <- list(...)
    if (startsWith(fmt, "On the other hand"))
      minimumPercent <<- tail(values, 1)[[1]]
    if (startsWith(fmt, "The design's power for detecting effects"))
      reported <<- tail(values, 1)[[1]]
    sprintf(fmt, ...)
  }
  environment(explain) <- lookup
  for (ratio in c(.45678, .999, 1.001, 2.12345)) {
    for (alternative in c("two.sided", if (ratio < 1) "less" else "greater")) {
      reported <- minimumPercent <- NULL
      inputs <- list(n = 20, es = ratio, pow = .8, alpha = .05, alt = alternative)
      options <- list(calculation = "sampleSize", alternative = if (alternative == "two.sided") "twoSided" else alternative,
                      effectDirection = if (ratio < 1) "less" else "greater")
      result <- jaspPower:::.computeTest1Var(NULL, options, inputs)
      df <- result$n - 1
      expected <- switch(alternative,
        less = stats::pchisq(stats::qchisq(.05, df) / ratio, df),
        greater = stats::pchisq(stats::qchisq(.95, df) / ratio, df, lower.tail = FALSE),
        two.sided = stats::pchisq(stats::qchisq(.025, df) / ratio, df) +
                    stats::pchisq(stats::qchisq(.975, df) / ratio, df, lower.tail = FALSE))
      host <- new.env()
      host[["distText"]] <- new.env()
      problem <- tryCatch({explain(host, options, result, inputs); NULL}, error = function(e) conditionMessage(e))
      expect_null(problem)
      if (!is.null(problem)) next
      expect_equal(reported, round(expected, 3))
      expect_equal(minimumPercent, 100 * floor(expected * 1000) / 1000)
      expect_lte(minimumPercent / 100, expected)
      sign <- if (ratio < 1) "\u2264" else "\u2265"
      expect_match(host[["distText"]][["text"]],
                   paste0("On the other hand, if <i>\u03C1", sign, "</i>", as.character(ratio)), fixed = TRUE)
    }
  }
})

test_that("full-precision variance-ratio labels preserve the selected numeric value", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  ratios <- c(5.0958327731407556, .0020623691824495868, .45678, 1.001,
              1 - .Machine$double.eps, 1 + .Machine$double.eps,
              .Machine$double.xmin, .Machine$double.xmax)
  for (decimalMark in c(".", ",")) {
    options(OutDec = decimalMark)
    for (ratio in ratios) {
      label <- jaspPower:::.powerVarianceRatioText(ratio)
      parsed <- as.numeric(sub(decimalMark, ".", label, fixed = TRUE))
      expect_identical(parsed, ratio)
    }
  }
})

test_that("independent t-test explanations translate whole sentences for both group layouts", {
  functions <- list(jaspPower:::.populatePowerESTabTtestIS, jaspPower:::.populateDistTextTtestIS,
                    jaspPower:::.populatePowerCurveESTextTtestIS, jaspPower:::.populatePowerCurveNTextTtestIS)
  elements <- c("tabText", "distText", "curveESText", "curveNText")
  for (i in seq_along(functions)) {
    explain <- functions[[i]]
    lookup <- new.env(parent = environment(explain))
    keys <- fragments <- character()
    lookup$gettext <- function(message) {
      keys <<- c(keys, message)
      message
    }
    lookup$gettextf <- function(fmt, ...) {
      values <- list(...)
      fragments <<- c(fragments, unlist(values[vapply(values, is.character, logical(1))]))
      sprintf(lookup$gettext(fmt), ...)
    }
    environment(explain) <- lookup
    for (groupRatio in c(1, 1.5)) for (alternative in c("two.sided", "greater")) {
      for (calculation in c("sampleSize", "effectSize", "power")) {
        keys <- fragments <- character()
        inputs <- list(n1 = 20, n2 = ceiling(20 * groupRatio), n_ratio = groupRatio,
                       es = .45678, pow = .8, alpha = .05, alt = alternative)
        options <- list(calculation = calculation)
        result <- jaspPower:::.computeTtestIS(NULL, options, inputs)
        n1 <- if (calculation == "sampleSize") result$n1 else inputs$n1
        n2 <- if (calculation == "sampleSize") result$n2 else inputs$n2
        host <- new.env()
        html <- new.env()
        captured <- new.env()
        makeActiveBinding("text", function(value) {
          captured$text <- value
          stop(structure(list(message = "Captured HTML", call = NULL),
                         class = c("capturedIndependentText", "error", "condition")))
        }, html)
        host[[elements[[i]]]] <- html
        host[["powerEStab"]] <- list()
        tryCatch(explain(host, options, result, inputs), capturedIndependentText = function(e) NULL)
        expect_length(keys, c(2L, 6L, 2L, 1L)[[i]])
        if (i == 3) expect_true(any(grepl("approximate effect size", keys, fixed = TRUE)))
        expect_false(any(grepl("sample size|one-sided|two-sided|criterion|criteria|have power|sufficiently sensitive", fragments)))
        expect_identical(grepl("|\u03B4|", captured$text, fixed = TRUE), alternative == "two.sided" && i != 2)
        expect_match(captured$text, if (n1 == n2) "in each group" else paste0(n1, " and ", n2), fixed = TRUE)
      }
    }
  }
})

test_that("independent t-test distribution text reports power for the displayed selected effect", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  explain <- jaspPower:::.populateDistTextTtestIS
  lookup <- new.env(parent = environment(explain))
  reported <- displayedEffect <- NULL
  lookup$gettext <- function(message) message
  lookup$gettextf <- function(fmt, ...) {
    values <- list(...)
    if (startsWith(fmt, "If the true effect size is")) {
      displayedEffect <<- as.numeric(sub("^.*</i>", "", values[[1]]))
      reported <<- values[[2]]
    }
    sprintf(fmt, ...)
  }
  environment(explain) <- lookup
  for (groupRatio in c(1, 1.5)) for (alternative in c("two.sided", "greater")) {
    for (effect in c(.001, .45678)) {
      reported <- displayedEffect <- NULL
      inputs <- list(n1 = 20, n2 = ceiling(20 * groupRatio), n_ratio = groupRatio,
                     es = effect, pow = .8, alpha = .05, alt = alternative)
      options <- list(calculation = "sampleSize")
      result <- jaspPower:::.computeTtestIS(NULL, options, inputs)
      df <- result$n1 + result$n2 - 2
      ncp <- effect * sqrt(result$n1 * result$n2 / (result$n1 + result$n2))
      critical <- stats::qt(1 - .05 / if (alternative == "two.sided") 2 else 1, df)
      expected <- stats::pt(critical, df, ncp, lower.tail = FALSE) +
                  if (alternative == "two.sided") stats::pt(-critical, df, ncp) else 0
      host <- new.env()
      host[["distText"]] <- new.env()
      problem <- tryCatch({explain(host, options, result, inputs); NULL}, error = function(e) conditionMessage(e))
      expect_null(problem)
      if (!is.null(problem)) next
      expect_equal(reported, round(expected, 3))
      expect_lte(abs(reported - expected), .0005 + 1e-12)
      expect_identical(displayedEffect, effect)
    }
  }
})

test_that("high-power explanation thresholds respect comma decimal marks", {
  previous <- options(OutDec = ",")
  on.exit(options(previous))
  functions <- list(jaspPower:::.populateDistTextTest1Var, jaspPower:::.populateDistTextTtestIS)
  for (i in seq_along(functions)) {
    explain <- functions[[i]]
    lookup <- new.env(parent = environment(explain))
    lookup$gettext <- function(message) message
    lookup$gettextf <- function(fmt, ...) sprintf(fmt, ...)
    environment(explain) <- lookup
    host <- new.env()
    host[["distText"]] <- new.env()
    inputs <- if (i == 1) list(n = 100, es = 4, pow = .8, alpha = .05, alt = "greater") else
                         list(n1 = 100, n2 = 150, n_ratio = 1.5, es = 3, pow = .8, alpha = .05, alt = "greater")
    explain(host, list(calculation = "power", alternative = "greater", effectDirection = "greater"), list(power = 1), inputs)
    expect_match(host[["distText"]][["text"]], ">0,999", fixed = TRUE)
    expect_false(grepl(">0.999", host[["distText"]][["text"]], fixed = TRUE))
  }
})


test_that("shared power table footnotes respect both decimal marks", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  suffixes <- c("ZtestOneS", "TtestOneS", "TtestPS", "TtestIS", "Test1Var", "Test2Var", "Test1P", "Test2P")
  for (i in seq_along(suffixes)) for (alternative in c("two.sided", "greater")) {
    compute <- get(paste0(".compute", suffixes[[i]]), envir = asNamespace("jaspPower"))
    populate <- get(paste0(".populatePowerTab", suffixes[[i]]), envir = asNamespace("jaspPower"))
    inputs <- list(n = 40, n1 = 40, n2 = 60, n_ratio = 1.5,
                   es = if (i %in% c(5, 6) && alternative == "greater") 2 else .5,
                   p0 = .5, p1 = .8, pow = .9999, alpha = .05, alt = alternative)
    opts <- list(calculation = "sampleSize", alternative = alternative, effectDirection = "greater")
    result <- compute(NULL, opts, inputs)
    for (decimal in c(".", ",")) {
      options(OutDec = decimal)
      host <- new.env()
      table <- new.env()
      table$notes <- character()
      table$addColumns <- function(columns) NULL
      table$addFootnote <- function(text) table$notes <- c(table$notes, text)
      host[["powertab"]] <- table
      populate(host, opts, result, inputs)
      expect_length(table$notes, 1L)
      expect_match(table$notes, paste0(">0", decimal, "999"), fixed = TRUE)
    }
  }
})

test_that("shared half-power captions describe approximate points and retain vector shape", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  suffixes <- c("ZtestOneS", "TtestOneS", "TtestPS", "Test1Var", "Test2Var", "Test1P", "Test2P")
  for (i in seq_along(suffixes)) for (alternative in c("two.sided", "greater")) {
    compute <- get(paste0(".compute", suffixes[[i]]), envir = asNamespace("jaspPower"))
    captionSuffix <- if (i == 6) "Test1PTest1P" else suffixes[[i]]
    populate <- get(paste0(".populatePowerCurveESText", captionSuffix), envir = asNamespace("jaspPower"))
    lookup <- new.env(parent = environment(populate))
    caption <- key <- NULL
    lookup$gettext <- function(message) message
    lookup$gettextf <- function(fmt, ...) {
      if (startsWith(fmt, "An approximate") || startsWith(fmt, "We would be more than likely to miss")) {
        key <<- fmt
        caption <<- list(...)[[1]]
      }
      sprintf(fmt, ...)
    }
    environment(populate) <- lookup
    inputs <- list(n = 40, n1 = 40, n2 = 60, n_ratio = 1.5,
                   es = if (i %in% c(4, 5) && alternative == "greater") 2 else .5,
                   p0 = .5, p1 = .8, pow = .8, alpha = .05, alt = alternative)
    opts <- list(calculation = "power", alternative = alternative, effectDirection = "greater")
    result <- compute(NULL, opts, inputs)
    for (decimal in c(".", ",")) {
      options(OutDec = decimal)
      host <- new.env()
      host[["curveESText"]] <- new.env()
      populate(host, opts, result, inputs)
      expect_match(key, "An approximate", fixed = TRUE)
      expect_true(all(grepl("=</i>", caption, fixed = TRUE)))
      expect_true(all(grepl(decimal, sub("^.*</i>", "", caption), fixed = TRUE)))
      expect_length(host[["curveESText"]][["text"]], 1L)
    }
  }
})


test_that("two-variance curve text preserves near-null directions and selected ratios", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  for (ratio in c(.9999, 1.0001)) for (alternative in c("two.sided", if (ratio < 1) "less" else "greater")) {
    inputs <- list(n = 40, n1 = 40, n2 = 60, n_ratio = 1.5, es = ratio, pow = .8, alpha = .05, alt = alternative)
    opts <- list(calculation = "power", effectDirection = if (ratio < 1) "less" else "greater")
    result <- jaspPower:::.computeTest2Var(NULL, opts, inputs)
    for (i in 1:2) {
      explain <- if (i == 1) jaspPower:::.populatePowerCurveNTextTest2Var else jaspPower:::.populatePowerCurveESTextTest2Var
      lookup <- new.env(parent = environment(explain))
      shown <- NULL
      lookup$gettextf <- function(fmt, ...) {
        if (startsWith(fmt, "The power curve")) shown <<- list(...)
        sprintf(fmt, ...)
      }
      environment(explain) <- lookup
      host <- new.env()
      host[[if (i == 1) "curveNText" else "curveESText"]] <- new.env()
      explain(host, opts, result, inputs)
      if (i == 1) {
        expect_identical(as.numeric(shown[[3]]), ratio)
        if (alternative != "two.sided") expect_match(shown[[2]], if (ratio > 1) "\u03C1>" else "\u03C1<", fixed = TRUE)
      } else {
        label <- tail(shown, 1)[[1]]
        expect_identical(as.numeric(sub("^.*</i>", "", label)), ratio)
        expect_match(label, "\u03C1=", fixed = TRUE)
      }
    }
  }
})

test_that("two-variance distribution claims match the raw ratio and integer group sizes", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  explain <- jaspPower:::.populateDistTextTest2Var
  lookup <- new.env(parent = environment(explain))
  displayedRatio <- minimumPercent <- reported <- NULL
  lookup$gettext <- function(message) message
  lookup$gettextf <- function(fmt, ...) {
    values <- list(...)
    if (startsWith(fmt, "The figure")) displayedRatio <<- as.numeric(sub("^.*</i>", "", values[[2]]))
    if (startsWith(fmt, "On the other hand")) minimumPercent <<- values[[3]]
    if (startsWith(fmt, "The design's power")) reported <<- values[[2]]
    sprintf(fmt, ...)
  }
  environment(explain) <- lookup
  for (groupRatio in c(1, 1.3, 1.5)) for (ratio in c(.45678, .999, 1.001, 2.12345)) {
    for (alternative in c("two.sided", if (ratio < 1) "less" else "greater")) {
      inputs <- list(n = 40, n1 = 40, n2 = ceiling(40 * groupRatio), n_ratio = groupRatio,
                     es = ratio, pow = .8, alpha = .05, alt = alternative)
      opts <- list(calculation = "sampleSize", effectDirection = if (ratio < 1) "less" else "greater")
      result <- jaspPower:::.computeTest2Var(NULL, opts, inputs)
      df1 <- result$n1 - 1
      df2 <- result$n2 - 1
      expected <- switch(alternative,
                         less = stats::pf(stats::qf(.05, df1, df2) / ratio, df1, df2),
                         greater = stats::pf(stats::qf(.95, df1, df2) / ratio, df1, df2, lower.tail = FALSE),
                         two.sided = stats::pf(stats::qf(.025, df1, df2) / ratio, df1, df2) +
                                     stats::pf(stats::qf(.975, df1, df2) / ratio, df1, df2, lower.tail = FALSE))
      host <- new.env()
      host[["distText"]] <- new.env()
      explain(host, opts, result, inputs)
      expect_identical(displayedRatio, if (ratio < 1) 1 / ratio else ratio)
      expect_lte(minimumPercent / 100, expected + 1e-14)
      expect_equal(reported, round(expected, 3))
      expect_identical(grepl("inverse", host[["distText"]][["text"]], fixed = TRUE), ratio < 1)
    }
  }
})


test_that("two-variance summaries and curves report approximate power at the displayed point", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  functions <- list(jaspPower:::.populatePowerESTabTest2Var,
                    jaspPower:::.populatePowerCurveNTextTest2Var,
                    jaspPower:::.populatePowerCurveESTextTest2Var)
  elements <- c("tabText", "curveNText", "curveESText")
  for (calculation in c("sampleSize", "effectSize", "power")) for (groupRatio in c(1, 1.3, 1.5)) {
    for (ratio in c(.45678, 2.12345)) for (alternative in c("two.sided", if (ratio < 1) "less" else "greater")) {
      inputs <- list(n = 40, n1 = 40, n2 = ceiling(40 * groupRatio), n_ratio = groupRatio,
                     es = ratio, pow = .8, alpha = .05, alt = alternative)
      opts <- list(calculation = calculation, effectDirection = if (ratio < 1) "less" else "greater")
      result <- jaspPower:::.computeTest2Var(NULL, opts, inputs)
      n1 <- if (calculation == "sampleSize") result$n1 else inputs$n1
      n2 <- if (calculation == "sampleSize") result$n2 else inputs$n2
      for (i in seq_along(functions)) {
        explain <- functions[[i]]
        lookup <- new.env(parent = environment(explain))
        key <- values <- NULL
        lookup$gettextf <- function(fmt, ...) {
          if (is.null(key)) { key <<- fmt; values <<- list(...) }
          sprintf(fmt, ...)
        }
        environment(explain) <- lookup
        host <- new.env()
        html <- new.env()
        makeActiveBinding("text", function(value) {
          stop(structure(list(message = "Captured", call = NULL),
                         class = c("capturedVariancePoint", "error", "condition")))
        }, html)
        host[[elements[[i]]]] <- html
        host[["powerEStab"]] <- list()
        tryCatch(explain(host, opts, result, inputs), capturedVariancePoint = function(e) NULL)
        expect_match(key, "approximately", fixed = TRUE)
        expect_false(grepl("at least|power >|only be sufficiently|or more extreme|would need|probability greater", key))
        if (!grepl("approximately", key, fixed = TRUE)) next
        if (i == 1) {
          index <- if (n1 == n2) 2L else 3L
          point <- as.numeric(sub("^.*</i>", "", values[[index]]))
          reported <- values[[index + 1L]]
          expect_match(values[[index]], "\u03C1=", fixed = TRUE)
        } else if (i == 2) {
          point <- as.numeric(values[[3]])
          reported <- values[[1]]
        } else {
          point <- as.numeric(sub("^.*</i>", "", tail(values, 1)[[1]]))
          reported <- values[[length(values) - 1L]]
          expect_match(tail(values, 1)[[1]], "\u03C1=", fixed = TRUE)
        }
        df1 <- n1 - 1
        df2 <- n2 - 1
        expected <- switch(alternative,
                           less = stats::pf(stats::qf(.05, df1, df2) / point, df1, df2),
                           greater = stats::pf(stats::qf(.95, df1, df2) / point, df1, df2, lower.tail = FALSE),
                           two.sided = stats::pf(stats::qf(.025, df1, df2) / point, df1, df2) +
                                       stats::pf(stats::qf(.975, df1, df2) / point, df1, df2, lower.tail = FALSE))
        expect_identical(reported, signif(expected, 3))
      }
    }
  }
})


test_that("one-proportion explanations preserve signed effects, power and the selected two-sided branch", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  functions <- list(jaspPower:::.populatePowerESTabTest1PTest1P, jaspPower:::.populatePowerCurveNTextTest1P,
                    jaspPower:::.populatePowerCurveESTextTest1PTest1P, jaspPower:::.populateDistTextTest1P)
  elements <- c("tabText", "curveNText", "curveESText", "distText")
  for (calculation in c("sampleSize", "effectSize", "power")) for (alternative in c("two.sided", "less", "greater")) {
    for (direction in if (alternative == "two.sided") c("less", "greater") else alternative) {
      inputs <- list(n = 40, p0 = .5, p1 = if (direction == "less") .2 else .8,
                     pow = .8, alpha = .05, alt = alternative)
      opts <- list(calculation = calculation, effectDirection = direction)
      result <- jaspPower:::.computeTest1P(NULL, opts, inputs)
      n <- if (calculation == "sampleSize") result$n else inputs$n
      p1 <- if (calculation == "effectSize") {
        if (alternative == "two.sided" && direction == "less") result$p[2] else result$p[1]
      } else inputs$p1
      h <- 2 * (asin(sqrt(p1)) - asin(sqrt(inputs$p0)))
      critical <- stats::qnorm(1 - .05 / if (alternative == "two.sided") 2 else 1)
      expected <- switch(alternative,
                         two.sided = stats::pnorm(h * sqrt(n) - critical) + stats::pnorm(-h * sqrt(n) - critical),
                         less = stats::pnorm(-h * sqrt(n) - critical),
                         greater = stats::pnorm(h * sqrt(n) - critical))
      for (i in seq_along(functions)) {
        explain <- functions[[i]]
        lookup <- new.env(parent = environment(explain))
        point <- reported <- hypothesis <- null <- caption <- NULL
        lookup$gettext <- function(message) message
        lookup$gettextf <- function(fmt, ...) {
          values <- list(...)
          if (startsWith(fmt, "A design") || startsWith(fmt, "The power curve") || startsWith(fmt, "If the true effect")) {
            point <<- values[[if (i == 4) 1 else 2]]
            reported <<- values[[if (i == 4) 2 else 3]]
          }
          if (startsWith(fmt, "To evaluate")) hypothesis <<- values[[1]]
          if (startsWith(fmt, "If the null")) null <<- values[[1]]
          if (startsWith(fmt, "An approximate")) caption <<- values[[1]]
          sprintf(fmt, ...)
        }
        environment(explain) <- lookup
        host <- new.env()
        html <- new.env()
        makeActiveBinding("text", function(value) {
          expect_length(value, 1L)
          stop(structure(list(message = "Captured", call = NULL),
                         class = c("capturedProportionText", "error", "condition")))
        }, html)
        host[[elements[[i]]]] <- html
        host[["powerEStab"]] <- list()
        tryCatch(explain(host, opts, result, inputs), capturedProportionText = function(e) NULL)
        expect_false(is.null(point))
        if (is.null(point)) next
        expect_identical(as.numeric(sub("^.*</i>", "", point)), h)
        expect_identical(reported, signif(expected, 3))
        if (i == 1) expect_match(hypothesis, switch(alternative, two.sided = "h\u2260", less = "h<", greater = "h>"), fixed = TRUE)
        if (i == 3) {
          expect_length(caption, 1L)
          expect_identical(sign(as.numeric(sub("^.*</i>", "", caption))), if (direction == "less") -1 else 1)
        }
        if (i == 4) expect_match(null, switch(alternative, two.sided = "h=", less = "h\u2265", greater = "h\u2264"), fixed = TRUE)
      }
    }
  }
})

test_that("one-proportion distribution plots preserve signed shifts and the correct rejection tail", {
  explain <- jaspPower:::.preparePowerDistTest1P
  lookup <- new.env(parent = environment(explain))
  state <- NULL
  lookup$.plotPowerDist <- function(options, state) state
  environment(explain) <- lookup
  for (alternative in c("two.sided", "less", "greater")) for (p1 in c(.2, .8)) {
    inputs <- list(n = 40, p0 = .5, p1 = p1, pow = .8, alpha = .05, alt = alternative)
    opts <- list(calculation = "power", effectDirection = if (p1 < .5) "less" else "greater")
    result <- jaspPower:::.computeTest1P(NULL, opts, inputs)
    host <- new.env()
    host[["powerDist"]] <- new.env()
    explain(host, opts, result, inputs)
    state <- host[["powerDist"]]$plotObject
    h <- 2 * (asin(sqrt(p1)) - asin(sqrt(.5)))
    curve <- subset(state$curves, group == "Alt")
    expect_lt(abs(curve$x[which.max(curve$ymax)] - h), max(diff(curve$x)) * 1.01)
    expect_equal(curve$ymax, stats::dnorm(curve$x, mean = h, sd = 1 / sqrt(40)))
    nullCurve <- subset(state$curves, group == "Null")
    expect_equal(nullCurve$ymax, stats::dnorm(nullCurve$x, mean = 0, sd = 1 / sqrt(40)))
    critical <- stats::qnorm(1 - .05 / if (alternative == "two.sided") 2 else 1) / sqrt(40)
    if (alternative == "less") {
      expect_equal(state$rect$x1, -critical)
      expect_gt(state$rect$x2, max(state$lims$xlim))
    } else if (alternative == "greater") {
      expect_equal(state$rect$x2, critical)
      expect_lt(state$rect$x1, min(state$lims$xlim))
    } else {
      expect_equal(state$rect$x1, -critical)
      expect_equal(state$rect$x2, critical)
    }
  }
})

test_that("two-proportion explanations preserve signed effects, power and the selected two-sided branch", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  functions <- list(jaspPower:::.populatePowerESTabTest2P, jaspPower:::.populatePowerCurveNTextTest2P,
                    jaspPower:::.populatePowerCurveESTextTest2P, jaspPower:::.populateDistTextTest2P)
  elements <- c("tabText", "curveNText", "curveESText", "distText")
  for (groupRatio in c(1, 1.3)) for (calculation in c("sampleSize", "effectSize", "power")) for (alternative in c("two.sided", "less", "greater")) {
    for (direction in if (alternative == "two.sided") c("less", "greater") else alternative) {
      inputs <- list(n = 40, n1 = 40, n2 = ceiling(40 * groupRatio), n_ratio = groupRatio, es = .5, p0 = .5, p1 = if (direction == "less") .2 else .8,
                     pow = .8, alpha = .05, alt = alternative)
      opts <- list(calculation = calculation, effectDirection = direction)
      result <- jaspPower:::.computeTest2P(NULL, opts, inputs)
      n1 <- if (calculation == "sampleSize") result$n1 else inputs$n1
      n2 <- if (calculation == "sampleSize") result$n2 else inputs$n2
      n <- n1 * n2 / (n1 + n2)
      p1 <- if (calculation == "effectSize") {
        if (alternative == "two.sided" && direction == "less") result$p1[2] else result$p1[1]
      } else inputs$p1
      h <- 2 * (asin(sqrt(p1)) - asin(sqrt(inputs$p0)))
      critical <- stats::qnorm(1 - .05 / if (alternative == "two.sided") 2 else 1)
      expected <- switch(alternative,
                         two.sided = stats::pnorm(h * sqrt(n) - critical) + stats::pnorm(-h * sqrt(n) - critical),
                         less = stats::pnorm(-h * sqrt(n) - critical),
                         greater = stats::pnorm(h * sqrt(n) - critical))
      for (i in seq_along(functions)) {
        explain <- functions[[i]]
        lookup <- new.env(parent = environment(explain))
        point <- reported <- hypothesis <- null <- caption <- NULL
        lookup$gettext <- function(message) message
        lookup$gettextf <- function(fmt, ...) {
          values <- list(...)
          if (startsWith(fmt, "A design") || startsWith(fmt, "The power curve") || startsWith(fmt, "If the true effect")) {
            point <<- values[[if (i == 4) 1 else if (n1 == n2) 2 else 3]]
            reported <<- values[[if (i == 4) 2 else if (n1 == n2) 3 else 4]]
          }
          if (startsWith(fmt, "To evaluate")) hypothesis <<- values[[1]]
          if (startsWith(fmt, "If the null")) null <<- values[[1]]
          if (startsWith(fmt, "An approximate")) caption <<- values[[1]]
          sprintf(fmt, ...)
        }
        environment(explain) <- lookup
        host <- new.env()
        html <- new.env()
        makeActiveBinding("text", function(value) {
          expect_length(value, 1L)
          stop(structure(list(message = "Captured", call = NULL),
                         class = c("capturedProportionText", "error", "condition")))
        }, html)
        host[[elements[[i]]]] <- html
        host[["powerEStab"]] <- list()
        tryCatch(explain(host, opts, result, inputs), capturedProportionText = function(e) NULL)
        expect_false(is.null(point))
        if (is.null(point)) next
        expect_identical(as.numeric(sub("^.*</i>", "", point)), h)
        expect_identical(reported, signif(expected, 3))
        if (i == 1) expect_match(hypothesis, switch(alternative, two.sided = "h\u2260", less = "h<", greater = "h>"), fixed = TRUE)
        if (i == 3) {
          expect_length(caption, 1L)
          expect_identical(sign(as.numeric(sub("^.*</i>", "", caption))), if (direction == "less") -1 else 1)
        }
        if (i == 4) expect_match(null, switch(alternative, two.sided = "h=", less = "h\u2265", greater = "h\u2264"), fixed = TRUE)
      }
    }
  }
})

test_that("two-proportion distribution plots preserve signed shifts and the correct rejection tail", {
  explain <- jaspPower:::.preparePowerDistTest2P
  lookup <- new.env(parent = environment(explain))
  state <- NULL
  lookup$.plotPowerDist <- function(options, state) state
  environment(explain) <- lookup
  for (groupRatio in c(1, 1.3)) for (alternative in c("two.sided", "less", "greater")) for (p1 in c(.2, .8)) {
    inputs <- list(n = 40, n1 = 40, n2 = ceiling(40 * groupRatio), n_ratio = groupRatio, es = .5, p0 = .5, p1 = p1, pow = .8, alpha = .05, alt = alternative)
    opts <- list(calculation = "power", effectDirection = if (p1 < .5) "less" else "greater")
    result <- jaspPower:::.computeTest2P(NULL, opts, inputs)
    host <- new.env()
    host[["powerDist"]] <- new.env()
    explain(host, opts, result, inputs)
    state <- host[["powerDist"]]$plotObject
    h <- 2 * (asin(sqrt(p1)) - asin(sqrt(.5)))
    effectiveN <- inputs$n1 * inputs$n2 / (inputs$n1 + inputs$n2)
    curve <- subset(state$curves, group == "Alt")
    expect_lt(abs(curve$x[which.max(curve$ymax)] - h), max(diff(curve$x)) * 1.01)
    expect_equal(curve$ymax, stats::dnorm(curve$x, mean = h, sd = 1 / sqrt(effectiveN)))
    nullCurve <- subset(state$curves, group == "Null")
    expect_equal(nullCurve$ymax, stats::dnorm(nullCurve$x, mean = 0, sd = 1 / sqrt(effectiveN)))
    critical <- stats::qnorm(1 - .05 / if (alternative == "two.sided") 2 else 1) / sqrt(effectiveN)
    if (alternative == "less") {
      expect_equal(state$rect$x1, -critical)
      expect_gt(state$rect$x2, max(state$lims$xlim))
    } else if (alternative == "greater") {
      expect_equal(state$rect$x2, critical)
      expect_lt(state$rect$x1, min(state$lims$xlim))
    } else {
      expect_equal(state$rect$x1, -critical)
      expect_equal(state$rect$x2, critical)
    }
  }
})


test_that("unavailable half-power points do not suppress valid proportion explanations", {
  functions <- list(jaspPower:::.populatePowerCurveESTextTest1PTest1P, jaspPower:::.populatePowerCurveESTextTest2P)
  for (i in seq_along(functions)) {
    explain <- functions[[i]]
    lookup <- new.env(parent = environment(explain))
    lookup$gettext <- function(message) message
    lookup$gettextf <- function(fmt, ...) sprintf(fmt, ...)
    environment(explain) <- lookup
    inputs <- if (i == 1) list(n = 2, p0 = .001, p1 = .0001, pow = .8, alpha = .05, alt = "less") else
                            list(n = 2, n1 = 2, n2 = 2, n_ratio = 1, p0 = .5, p1 = .4, pow = .8, alpha = .05, alt = "two.sided")
    opts <- list(calculation = "power", effectDirection = "less")
    compute <- if (i == 1) jaspPower:::.computeTest1P else jaspPower:::.computeTest2P
    result <- compute(NULL, opts, inputs)
    host <- new.env()
    host[["curveESText"]] <- new.env()
    problem <- tryCatch({explain(host, opts, result, inputs); NULL}, error = function(e) conditionMessage(e))
    expect_null(problem)
    if (!is.null(problem)) next
    expect_length(host[["curveESText"]][["text"]], 1L)
    expect_match(host[["curveESText"]][["text"]], "not available in the selected direction", fixed = TRUE)
    expect_match(host[["curveESText"]][["text"]], "approximately", fixed = TRUE)
  }
})

test_that("proportion tables use the selected direction and explain unavailable or approximate boundaries", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  functions <- list(jaspPower:::.populatePowerESTabTest1PTest1P, jaspPower:::.populatePowerESTabTest2P)
  for (i in seq_along(functions)) for (unavailable in c(FALSE, TRUE)) {
    explain <- functions[[i]]
    lookup <- new.env(parent = environment(explain))
    lookup$gettext <- function(message) message
    lookup$gettextf <- function(fmt, ...) sprintf(fmt, ...)
    environment(explain) <- lookup
    n <- if (unavailable) 5 else 80
    p0 <- if (unavailable) .001 else .3
    inputs <- list(n = n, n1 = n, n2 = ceiling(n * 1.3), n_ratio = 1.3,
                   p0 = p0, p1 = p0 / 2, pow = .8, alpha = .05, alt = "two.sided")
    opts <- list(calculation = "power", effectDirection = "less")
    compute <- if (i == 1) jaspPower:::.computeTest1P else jaspPower:::.computeTest2P
    result <- compute(NULL, opts, inputs)
    host <- new.env()
    host[["tabText"]] <- new.env()
    table <- new.env()
    table$columns <- list()
    table$error <- NULL
    table$notes <- character()
    table$addColumns <- function(values) table$columns <- values
    table$setError <- function(message) table$error <- message
    table$addFootnote <- function(message) table$notes <- c(table$notes, message)
    host[["powerEStab"]] <- table
    explain(host, opts, result, inputs)
    expect_length(host[["tabText"]][["text"]], 1L)
    if (unavailable) {
      expect_false(is.null(table$error))
      expect_length(table$columns, 0L)
    } else {
      expect_null(table$error)
      expect_length(table$columns$es, 4L)
      expect_false(any(grepl("NA|NaN", table$columns$es)))
      expect_match(table$notes, "approximate", fixed = TRUE)
      displayedBoundary <- as.numeric(sub("^.*  ", "", table$columns$es[[1]]))
      effectiveN <- if (i == 1) n else inputs$n1 * inputs$n2 / (inputs$n1 + inputs$n2)
      critical <- stats::qnorm(.975)
      achieved <- stats::pnorm(displayedBoundary * sqrt(effectiveN) - critical) +
                  stats::pnorm(-displayedBoundary * sqrt(effectiveN) - critical)
      expect_lt(abs(achieved - .5), .005)
    }
  }
})

test_that("one-sided proportion table intervals exclude equally large effects with the opposite sign", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  functions <- list(jaspPower:::.populatePowerESTabTest1PTest1P, jaspPower:::.populatePowerESTabTest2P)
  for (i in seq_along(functions)) for (alternative in c("less", "greater")) {
    explain <- functions[[i]]
    lookup <- new.env(parent = environment(explain))
    lookup$gettext <- function(message) message
    lookup$gettextf <- function(fmt, ...) sprintf(fmt, ...)
    environment(explain) <- lookup
    inputs <- list(n = 80, n1 = 80, n2 = 104, n_ratio = 1.3, p0 = .5,
                   p1 = if (alternative == "less") .2 else .8, pow = .8, alpha = .05, alt = alternative)
    opts <- list(calculation = "power", effectDirection = alternative)
    compute <- if (i == 1) jaspPower:::.computeTest1P else jaspPower:::.computeTest2P
    result <- compute(NULL, opts, inputs)
    host <- new.env()
    host[["tabText"]] <- new.env()
    table <- new.env()
    table$columns <- list()
    table$addColumns <- function(values) table$columns <- values
    table$addFootnote <- function(message) NULL
    table$setError <- function(message) stop(message)
    host[["powerEStab"]] <- table
    explain(host, opts, result, inputs)
    expect_false(any(grepl("|h|", table$columns$es, fixed = TRUE)))
    tokens <- strsplit(trimws(table$columns$es[[4]]), "[[:space:]]+")[[1]]
    expect_identical(tokens[[1]], "h")
    expect_identical(tokens[[2]], if (alternative == "less") "\u2264" else "\u2265")
    boundary <- as.numeric(tokens[[3]])
    h <- 2 * (asin(sqrt(inputs$p1)) - asin(sqrt(inputs$p0)))
    if (alternative == "less") {
      expect_lte(h, boundary)
      expect_gt(-h, boundary)
    } else {
      expect_gte(h, boundary)
      expect_lt(-h, boundary)
    }
    effectiveN <- if (i == 1) inputs$n else inputs$n1 * inputs$n2 / (inputs$n1 + inputs$n2)
    ncp <- abs(h) * sqrt(effectiveN)
    expect_gt(stats::pnorm(ncp - stats::qnorm(.95)), .95)
    expect_lt(stats::pnorm(-ncp - stats::qnorm(.95)), .05)
  }
})

test_that("experimental Poisson contour text does not describe proportions", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  functions <- list(jaspPower:::.populateContourTextTest1Pois, jaspPower:::.populateContourTextTest2Pois)
  for (i in seq_along(functions)) {
    explain <- functions[[i]]
    lookup <- new.env(parent = environment(explain))
    keys <- character()
    lookup$gettext <- function(message) { keys <<- c(keys, message); message }
    lookup$gettextf <- function(fmt, ...) sprintf(lookup$gettext(fmt), ...)
    environment(explain) <- lookup
    host <- new.env()
    host[["contourText"]] <- new.env()
    inputs <- list(n = 20, n1 = 20, n2 = 30, n_ratio = 1.5, t1 = 2, t2 = 3,
                   p0 = 1, p1 = 2, pow = .8, alpha = .05, alt = "two.sided")
    explain(host, list(calc = "power", esType = "difference"), list(power = .82345), inputs)
    expect_length(keys, 1L)
    expect_match(keys[[1]], "Poisson", fixed = TRUE)
    expect_false(any(grepl("proportion|absolute difference", keys)))
    expect_match(host[["contourText"]][["text"]], "0.82345", fixed = TRUE)
  }
})

test_that("experimental two-Poisson distribution text uses one as the rate-ratio null", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  explain <- jaspPower:::.populateDistTextTest2Pois
  lookup <- new.env(parent = environment(explain))
  keys <- fragments <- character()
  null <- point <- NULL
  lookup$gettext <- function(message) { keys <<- c(keys, message); message }
  lookup$gettextf <- function(fmt, ...) {
    values <- list(...)
    fragments <<- c(fragments, unlist(values[vapply(values, is.character, logical(1))]))
    if (startsWith(fmt, "If the null")) null <<- values[[1]]
    if (startsWith(fmt, "The figure")) point <<- values[[1]]
    sprintf(lookup$gettext(fmt), ...)
  }
  environment(explain) <- lookup
  for (alternative in c("two.sided", "less", "greater")) {
    keys <- fragments <- character()
    host <- new.env()
    host[["distText"]] <- new.env()
    inputs <- list(n1 = 20, n2 = 30, n_ratio = 1.5, t1 = 2, t2 = 3,
                   p0 = 1, p1 = 1.0001, pow = .8, alpha = .05, alt = alternative)
    explain(host, list(calc = "power"), list(power = .82345), inputs)
    expect_match(point, "=</i>1", fixed = TRUE)
    expect_match(null, paste0(switch(alternative, two.sided = "=", less = "\u2265", greater = "\u2264"), "</i>1"), fixed = TRUE)
    expect_false(any(grepl("a sample size|group sample sizes|two-sided|one-sided|criterion|criteria|estimated", fragments)))
    expect_match(host[["distText"]][["text"]], "1.0001", fixed = TRUE)
    expect_false(grepl("\u03BB\u2081/\u03BB\u2082=</i>0", host[["distText"]][["text"]], fixed = TRUE))
  }
})

test_that("experimental one-Poisson ES text uses its defined baseline rate", {
  explain <- jaspPower:::.populatePowerCurveESTextTest1Pois
  lookup <- new.env(parent = environment(explain))
  lookup$gettext <- function(message) message
  lookup$gettextf <- function(fmt, ...) sprintf(fmt, ...)
  environment(explain) <- lookup
  for (alternative in c("two.sided", "less", "greater")) {
    host <- new.env()
    host[["curveESText"]] <- new.env()
    inputs <- list(n = 20, t1 = 2, p0 = 1, p1 = 2, pow = .8, alpha = .05, alt = alternative)
    problem <- tryCatch({explain(host, list(calc = "power"), list(power = .8), inputs); NULL},
                        error = function(e) conditionMessage(e))
    expect_null(problem)
    if (!is.null(problem)) next
    expect_length(host[["curveESText"]][["text"]], 1L)
    expect_match(host[["curveESText"]][["text"]], "50% power", fixed = TRUE)
  }
})

test_that("t-test demonstration curves are normalized on the signed effect-size scale", {
  plotters <- list(jaspPower:::.preparePowerDistTtestOneS,
                   jaspPower:::.preparePowerDistTtestPS,
                   jaspPower:::.preparePowerDistTtestIS)
  for (index in seq_along(plotters)) for (n in c(8, 40)) {
    for (d in c(-2, -.5, .5)) for (alternative in c("two.sided", "greater")) {
      plotter <- plotters[[index]]
      lookup <- new.env(parent = environment(plotter))
      lookup$.plotPowerDist <- function(options, state) state
      environment(plotter) <- lookup
      host <- new.env(); host$powerDist <- new.env()
      input <- list(n = n, n1 = n, n2 = 2 * n, es = d,
                    alpha = .05, alt = alternative, pow = .8)
      # R versions can emit this numerical precision condition
      # from the noncentral-t quantile. Retain the fixture and validate its
      # density and CDF mass below; reject any other warning.
      precisionWarnings <- character()
      withCallingHandlers(
        plotter(host, list(calculation = "power"), list(power = .8), input),
        warning = function(condition) {
          precisionWarnings <<- c(precisionWarnings, conditionMessage(condition))
          invokeRestart("muffleWarning")
        }
      )
      expect_true(all(grepl("full precision may not have been achieved in 'pnt{final}'",
                            precisionWarnings, fixed = TRUE)))
      state <- host$powerDist$plotObject
      effectiveN <- if (index == 3) 2 * n / 3 else n
      df <- if (index == 3) 3 * n - 2 else n - 1
      expect_gt(diff(state$lims$xlim), 0)
      expect_lte(state$lims$xlim[1], min(0, d))
      expect_gte(state$lims$xlim[2], max(0, d))
      for (group in c("Null", "Alt")) {
        curve <- state$curves[state$curves$group == group, ]
        ncp <- if (group == "Null") 0 else d * sqrt(effectiveN)
        limits <- if (ncp < 0) -rev(state$lims$xlim) else state$lims$xlim
        mass <- diff(stats::pt(limits * sqrt(effectiveN), df, ncp = abs(ncp)))
        expect_gte(mass, .998 - 1e-10)
        # The displayed coordinate is T/sqrt(effectiveN), so its PDF must
        # integrate to the CDF mass on that same interval.
        area <- sum(diff(curve$x) * (head(curve$ymax, -1) + tail(curve$ymax, -1)) / 2)
        expect_equal(area, as.numeric(mass), tolerance = 5e-4)
      }
    }
  }
})

test_that("z-test demonstration limits use the selected result rather than the input placeholder", {
  plotter <- jaspPower:::.preparePowerDistZtestOneS
  lookup <- new.env(parent = environment(plotter))
  lookup$.plotPowerDist <- function(options, state) state
  environment(plotter) <- lookup
  for (d in c(-2, 2)) {
    host <- new.env(); host$powerDist <- new.env()
    plotter(host, list(calculation = "effectSize"), list(es = d),
            list(n = 40, es = -d, alpha = .05, alt = "two.sided", pow = .8))
    state <- host$powerDist$plotObject
    expect_lte(state$lims$xlim[1], min(0, d))
    expect_gte(state$lims$xlim[2], max(0, d))
    for (center in c(0, d)) {
      expect_gte(diff(stats::pnorm(state$lims$xlim, mean = center, sd = 1 / sqrt(40))), .998)
    }
  }
})

test_that("mean-test distribution axes describe signed effects", {
  state <- list(curves = data.frame(x = c(-1, 0, 0, 1), ymin = 0,
                                   ymax = c(.1, .4, .4, .1), group = rep(c("Null", "Alt"), each = 2)),
                rect = data.frame(x1 = -.5, x2 = .5, y1 = 0, y2 = .5),
                lims = data.frame(xlim = c(-1, 1), ylim = c(0, .5)))
  for (test in c("oneSampleTTest", "pairedSamplesTTest", "independentSamplesTTest", "oneSampleZTest")) {
    plot <- jaspPower:::.plotPowerDist(list(test = test, alternative = "twoSided"), state)
    expect_match(plot$labels$x, "\u03B4", fixed = TRUE)
    expect_false(grepl("|", plot$labels$x, fixed = TRUE))
  }
})

test_that("distribution explanations match the number of criteria without fixed spatial claims", {
  explainers <- list(jaspPower:::.populateDistTextZtestOneS,
                     jaspPower:::.populateDistTextTtestOneS,
                     jaspPower:::.populateDistTextTtestPS,
                     jaspPower:::.populateDistTextTtestIS,
                     jaspPower:::.populateDistTextTest1Var,
                     jaspPower:::.populateDistTextTest2Var)
  for (index in seq_along(explainers)) for (alternative in c("greater", "two.sided")) {
    host <- new.env(); host$distText <- new.env()
    explainers[[index]](host, list(calculation = "power", alternative = if (alternative == "two.sided") "twoSided" else "greater"),
                       list(power = .8), list(n = 40, n1 = 40, n2 = 60, n_ratio = 1.5,
                                              es = if (index >= 5) .7 else -.5,
                                              alpha = .05, alt = alternative, pow = .8))
    text <- host$distText$text
    expect_match(text, if (alternative == "two.sided") "The vertical dashed lines show the criteria" else "The vertical dashed line shows the criterion", fixed = TRUE)
    expect_false(grepl("(left)", text, fixed = TRUE))
    expect_false(grepl("(right)", text, fixed = TRUE))
  }
})

test_that("mean demonstrations report pointwise rejection without false correct-detection claims", {
  previous <- options(OutDec = ".")
  on.exit(options(previous))
  explainers <- list(jaspPower:::.populateDistTextZtestOneS,
                     jaspPower:::.populateDistTextTtestOneS,
                     jaspPower:::.populateDistTextTtestPS,
                     jaspPower:::.populateDistTextTtestIS)
  for (index in seq_along(explainers)) for (d in c(-.5, -.004)) {
    for (alternative in c("two.sided", "greater")) for (calculation in c("power", "sampleSize", "effectSize", "alpha")) {
      explain <- explainers[[index]]
      lookup <- new.env(parent = environment(explain))
      calls <- list()
      lookup$gettextf <- function(fmt, ...) {
        calls[[length(calls) + 1L]] <<- list(key = fmt, values = list(...))
        sprintf(fmt, ...)
      }
      environment(explain) <- lookup
      host <- new.env(); host$distText <- new.env()
      input <- list(n = 20, n1 = 20, n2 = 30, n_ratio = 1.5,
                    es = if (calculation == "effectSize") -d else d,
                    alpha = .05, alt = alternative, pow = .8)
      result <- list(n = 24, n1 = 24, n2 = 36, es = d, alpha = .01, power = .999)
      explain(host, list(calculation = calculation), result, input)
      text <- host$distText$text
      point <- paste0("<i>\u03B4=</i>", d)
      expect_match(text, point, fixed = TRUE)
      expect_false(grepl(paste0("|\u03B4|=</i>", d), text, fixed = TRUE))
      expect_false(grepl("correctly claim", text, fixed = TRUE))
      expect_false(grepl("at least", text, fixed = TRUE))
      n <- if (calculation == "sampleSize") result$n else input$n
      alpha <- if (calculation == "alpha") result$alpha else input$alpha
      expectedPower <- if (index == 1) pwr::pwr.norm.test(n = n, d = d, sig.level = alpha, alternative = alternative)$power else if (index == 4)
        jaspPower:::.pwrT2NTest(n1 = if (calculation == "sampleSize") result$n1 else input$n1,
                             n2 = if (calculation == "sampleSize") result$n2 else input$n2,
                             d = d, sig.level = alpha, alternative = alternative)$power else
        pwr::pwr.t.test(n = n, d = d, sig.level = alpha, alternative = alternative,
                        type = if (index == 2) "one.sample" else "paired")$power
      claim <- Filter(function(call) startsWith(call$key, "If the true effect size is"), calls)[[1]]
      expect_identical(claim$values[[1]], point)
      expect_equal(claim$values[[2]], round(expectedPower, 3))
    }
  }
})
