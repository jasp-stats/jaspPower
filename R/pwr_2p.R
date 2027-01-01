# Originally based on https://github.com/richarddmorey/jpower/commit/3825ec1c368669c3cb1168e292b465e1d5141a2f

.runTest2P <- function(jaspResults, options) {
  stats <- .prepareStats(options)

  ## Compute results
  results <- try(.computeTest2P(jaspResults, options, stats))
  .checkResults(results)

  .initPowerTabTest2P(jaspResults, options, results, stats)

  if (options$text) {
    .initPowerESTabTest2P(jaspResults, options, results, stats)
  }

  ## Populate tables and plots.populateIntro(jaspResults, options)

  if (options$powerContour) {
    .preparePowerContourTest2P(jaspResults, options, results, stats)
    if (options$text) {
      .populateContourTextTest2P(jaspResults, options, results, stats)
    }
  }
  if (options$powerByEffectSize) {
    .preparePowerCurveESTest2P(jaspResults, options, results, stats)
    if (options$text) {
      .populatePowerCurveESTextTest2P(jaspResults, options, results, stats)
    }
  }
  if (options$powerBySampleSize) {
    .preparePowerCurveNTest2P(jaspResults, options, results, stats)
    if (options$text) {
      .populatePowerCurveNTextTest2P(jaspResults, options, results, stats)
    }
  }
  if (options$powerDemonstration) {
    .preparePowerDistTest2P(jaspResults, options, results, stats)
    if (options$text) {
      .populateDistTextTest2P(jaspResults, options, results, stats)
    }
  }
  if (options$saveDataset && options$savePath != "") {
    .generateDatasetTest2P(jaspResults, options, results, stats)
  }
}

#### Compute results ----
.computeTest2P <- function(jaspResults, options, stats) {
  ## Compute numbers for table
  pow.n <- NULL
  pow.p1 <- NULL
  pow.pow <- NULL
  if (options$calculation == "sampleSize") {
    pow.n <- ceiling(.pwr2P2NTest(n.ratio = stats$n_ratio, p0 = stats$p0, p1 = stats$p1, sig.level = stats$alpha, power = stats$pow, alternative = stats$alt)$n)
  }
  if (options$calculation == "effectSize") {
    pow.p1 <- .pwr2P2NTest(p0 = stats$p0, n = stats$n1, n.ratio = stats$n2 / stats$n1, power = stats$pow, sig.level = stats$alpha, alternative = stats$alt)$p1
  }
  if (options$calculation == "power") {
    pow.pow <- .pwr2P2NTest(n = stats$n1, n.ratio = stats$n2 / stats$n1, p0 = stats$p0, p1 = stats$p1, sig.level = stats$alpha, alternative = stats$alt)$power
  }

  return(list(n1 = pow.n, n2 = ceiling(pow.n * stats$n_ratio), p1 = pow.p1, power = pow.pow))
}

#### Init table ----
.initPowerTabTest2P <- function(jaspResults, options, results, stats) {
  table <- jaspResults[["powertab"]]

  if (is.null(table)) {
    # Create table if it doesn't exist yet
    table <- createJaspTable(title = gettext("A Priori Power Analysis"))
    table$dependOn(c(
      "test",
      "baselineProportion",
      "comparisonProportion",
      "effectSize",
      "effectDirection",
      "power",
      "sampleSize",
      "alternative",
      "alpha",
      "calculation",
      "sampleSizeRatio"
    ))
    table$position <- 2
    jaspResults[["powertab"]] <- table
  } else {
    return()
  }

  calc <- options$calculation

  if (calc == "sampleSize") {
    order <- c(1, 2, 3, 4, 5, 6, 7)
  } else if (calc == "effectSize") {
    order <- c(3, 5, 1, 2, 4, 6, 7)
  } else if (calc == "power") {
    order <- c(6, 1, 2, 3, 4, 5, 7)
  } else {
    order <- c(7, 1, 2, 3, 4, 5, 6)
  }

  colNames <- c("n1", "n2", "comparisonProportion", "baselineProportion", "effectSize", "power", "alpha")
  colLabels <- c(
    "N\u2081",
    "N\u2082",
    "p\u2081",
    "p\u2082",
    gettextf("Cohen's %s", "|<i>h</i>|"),
    gettext("Power"),
    "\u03B1"
  )
  colType <- c("integer", "integer", "number", "number", "number", "number", "number")

  for (i in seq_along(order)) {
    table$addColumnInfo(colNames[order[i]],
      title = colLabels[order[i]],
      overtitle = if (((calc == "sampleSize" || calc == "effectSize") && i > 2) || ((calc != "sampleSize" && calc != "effectSize") && i > 1)) "User Defined" else NULL,
      type = colType[order[i]]
    )
  }

  options$effectSize <- abs(2 * (asin(sqrt(options$comparisonProportion)) - asin(sqrt(options$baselineProportion))))

  row <- list()
  for (i in 2:length(order)) {
    row[[colNames[order[i]]]] <- options[[colNames[order[i]]]]
  }

  if (options$calculation != "sampleSize") {
    row[["n1"]] <- options[["sampleSize"]]
    row[["n2"]] <- ceiling(options[["sampleSize"]] * options[["sampleSizeRatio"]])
  }

  table$addRows(rowNames = 1, row)

  .populatePowerTabTest2P(jaspResults, options, results, stats)
}
.initPowerESTabTest2P <- function(jaspResults, options, results, stats) {
  table <- jaspResults[["powerEStab"]]

  if (is.null(table)) {
    # Create table if it doesn't exist yet
    table <- createJaspTable(title = gettext("Power by Effect Size"))
    table$dependOn(c(
      "test",
      "baselineProportion",
      "comparisonProportion",
      "effectSize",
      "effectDirection",
      "power",
      "sampleSize",
      "alternative",
      "alpha",
      "calculation",
      "sampleSizeRatio",
      "text"
    ))
    table$position <- 4
    jaspResults[["powerEStab"]] <- table
  } else {
    return()
  }

  table$addColumnInfo(
    name = "es",
    title = gettext("True effect size"),
    type = "string"
  )
  table$addColumnInfo(
    name = "power",
    title = gettext("Power to detect"),
    type = "string"
  )
  table$addColumnInfo(
    name = "desc",
    title = gettext("Description"),
    type = "string"
  )

  pow <- c("\u226450%", "50% \u2013 80%", "80% \u2013 95%", "\u226595%")
  desc <- c(
    gettext("Likely miss"),
    gettext("Good chance of missing"),
    gettext("Probably detect"),
    gettext("Almost surely detect")
  )

  for (i in 1:4) {
    row <- list("power" = pow[i], "desc" = desc[i])
    table$addRows(rowNames = i, row)
  }

  .populatePowerESTabTest2P(jaspResults, options, results, stats)
}
#### Populate table ----
.populatePowerESTabTest2P <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["tabText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text"))
    html$position <- 3
    jaspResults[["tabText"]] <- html
  }

  # This table is created in init
  table <- jaspResults[["powerEStab"]]

  calc <- options$calculation
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  n_ratio <- n2 / n1
  p0 <- lst$p0
  if (calc == "effectSize") p1 <- ifelse(lst$alt == "two.sided" && options$effectDirection == "less", r$p1[2], r$p1[1]) else p1 <- lst$p1
  h <- 2 * (asin(sqrt(p1)) - asin(sqrt(p0)))
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  approximatePower <- signif(.pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, p1 = p1, sig.level = alpha, alternative = alt)$power, 3)
  effectText <- paste0("<i>h=</i>", .powerExactNumberText(h))
  if (n1 == n2) {
    if (alt == "two.sided") {
      summaryText <- gettextf(
        "A design with a sample size of %1$s in each group can detect an effect size of %2$s with a probability of approximately %3$s, assuming a two-sided criterion for detection that allows for a maximum Type I error rate of %4$s.",
        n1, effectText, approximatePower, paste0("<i>\u03B1=</i>", alpha)
      )
    } else {
      summaryText <- gettextf(
        "A design with a sample size of %1$s in each group can detect an effect size of %2$s with a probability of approximately %3$s, assuming a one-sided criterion for detection that allows for a maximum Type I error rate of %4$s.",
        n1, effectText, approximatePower, paste0("<i>\u03B1=</i>", alpha)
      )
    }
  } else {
    if (alt == "two.sided") {
      summaryText <- gettextf(
        "A design with group sample sizes of %1$s and %2$s, respectively, can detect an effect size of %3$s with a probability of approximately %4$s, assuming a two-sided criterion for detection that allows for a maximum Type I error rate of %5$s.",
        n1, n2, effectText, approximatePower, paste0("<i>\u03B1=</i>", alpha)
      )
    } else {
      summaryText <- gettextf(
        "A design with group sample sizes of %1$s and %2$s, respectively, can detect an effect size of %3$s with a probability of approximately %4$s, assuming a one-sided criterion for detection that allows for a maximum Type I error rate of %5$s.",
        n1, n2, effectText, approximatePower, paste0("<i>\u03B1=</i>", alpha)
      )
    }
  }
  hypothesis <- switch(alt, two.sided = "<i>h\u2260</i>0", less = "<i>h<</i>0", greater = "<i>h></i>0")
  str <- paste0("<p>", summaryText, "</p><p>", gettextf(
    "To evaluate the design specified in the table, we can consider how sensitive it is to true effects of increasing sizes; that is, are we likely to correctly conclude that %1$s when the effect size is large enough to care about?",
    hypothesis
  ), "</p>")

  html[["text"]] <- str

  selectedRoot <- if (alt == "two.sided" && h < 0) 2L else 1L
  probs <- c(.5, .8, .95)
  probs_es <- try(sapply(probs, function(p) {
    abs(2 * (asin(sqrt(.pwr2P2NTest(
      n = n1, n.ratio = n_ratio, p0 = p0,
      sig.level = alpha, power = p,
      alternative = alt
    )$p1[selectedRoot])) - asin(sqrt(p0))))
  }))
  if (jaspBase::isTryError(probs_es) || any(!is.finite(probs_es))) {
    table$setError(gettext("The specified design leads to (an) unsolvable equation(s) while computing the values for this power table. Try to enter less extreme values for the parameters."))
    return()
  }

  if (alt == "less") {
    boundaries <- format(-round(probs_es, 3), nsmall = 3)
    esText <- c(
      sprintf("%1$s %2$s h < 0", boundaries[1], "\u2264"),
      sprintf("%1$s %2$s h < %3$s", boundaries[2], "\u2264", boundaries[1]),
      sprintf("%1$s %2$s h < %3$s", boundaries[3], "\u2264", boundaries[2]),
      sprintf("h %1$s %2$s", "\u2264", boundaries[3])
    )
  } else {
    symbol <- if (alt == "two.sided") "|h|" else "h"
    boundaries <- format(round(probs_es, 3), nsmall = 3)
    esText <- c(
      sprintf("0 < %1$s %2$s  %3$s", symbol, "\u2264", boundaries[1]),
      sprintf("%1$s < %2$s %3$s %4$s", boundaries[1], symbol, "\u2264", boundaries[2]),
      sprintf("%1$s < %2$s %3$s %4$s", boundaries[2], symbol, "\u2264", boundaries[3]),
      sprintf("%1$s %2$s %3$s", symbol, "\u2265", boundaries[3])
    )
  }

  cols <- list("es" = esText)
  table$addColumns(cols)
  table$addFootnote(gettext("Effect-size boundaries in this table are approximate."))
}

.populatePowerTabTest2P <- function(jaspResults, options, r, lst) {
  table <- jaspResults[["powertab"]]

  calc <- options$calculation
  n_ratio <- lst$n_ratio
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  p0 <- lst$p0
  if (calc == "effectSize") p1 <- ifelse(lst$alt == "two.sided" && options$effectDirection == "less", r$p1[2], r$p1[1]) else p1 <- lst$p1
  d <- abs(2 * (asin(sqrt(p1)) - asin(sqrt(p0))))
  power <- ifelse(calc == "power", r$power, lst$pow)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt

  if (calc == "sampleSize") {
    table$addColumns(list(n1 = n1))
    table$addColumns(list(n2 = n2))
  } else if (calc == "effectSize") {
    table$addColumns(list(comparisonProportion = p1))
    table$addColumns(list(effectSize = d))
  } else {
    row <- list()
    row[[calc]] <- r[[.pwrCalculationResultName(calc)]]
    table$addColumns(row)
  }
  if (calc == "sampleSize") {
    power_rounded <- round(.pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, p1 = p1, sig.level = alpha, alternative = alt)$power, 3)
    if (power_rounded == 1) {
      power_rounded <- paste0(">", .powerExactNumberText(.999))
    }
    table$addFootnote(paste(
      gettext("Due to the rounding of the sample size, the actual power can deviate from the target power."),
      "<b>",
      gettext("Actual power:"),
      power_rounded,
      "</b>"
    ))
  }
}

#### Plot functions ----
.preparePowerContourTest2P <- function(jaspResults, options, r, lst) {
  image <- jaspResults[["powerContour"]]
  if (is.null(image)) {
    image <- createJaspPlot(
      title = gettext("Power Contour"),
      width = 400,
      height = 350
    )
    image$dependOn(c(
      "test",
      "baselineProportion",
      "comparisonProportion",
      "effectSize",
      "effectDirection",
      "power",
      "sampleSize",
      "alternative",
      "alpha",
      "calculation",
      "sampleSizeRatio",
      "powerContour"
    ))
    image$position <- 5
    jaspResults[["powerContour"]] <- image
  }

  calc <- options$calculation
  n_ratio <- lst$n_ratio
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  p0 <- lst$p0
  if (calc == "effectSize") p1 <- ifelse(lst$alt == "two.sided" && options$effectDirection == "less", r$p1[2], r$p1[1]) else p1 <- lst$p1
  d <- abs(2 * (asin(sqrt(p1)) - asin(sqrt(p0))))
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  power <- ifelse(calc == "power",
    r$power,
    ifelse(calc == "sampleSize",
      .pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, p1 = p1, sig.level = alpha, alternative = alt)$power,
      lst$pow
    )
  )

  ps <- .pwrPlotDefaultSettings
  if (alt == "less" || (alt == "two.sided" && p1 < p0)) {
    ps$maxd <- abs(2 * (asin(sqrt(min(0.0001, p1))) - asin(sqrt(p0))))
  } else {
    ps$maxd <- abs(2 * (asin(sqrt(max(0.9999, p1))) - asin(sqrt(p0))))
  }

  maxn <- try(ceiling(.pwr2P2NTest(
    n.ratio = n_ratio,
    power = max(0.99, power),
    p0 = p0, p1 = p1,
    sig.level = alpha,
    alternative = alt
  )$n))
  if (jaspBase::isTryError(maxn)) {
    image$setError(.errorMessageUnsolvable(maxn))
    return()
  }

  if (n1 >= maxn && n1 >= ps$maxn) {
    maxn <- ceiling(n1 * ps$max.scale)
  } else if (maxn < ps$maxn) {
    if ((ps$maxn - n1) < 20) {
      maxn <- ps$maxn * ps$max.scale
    } else {
      maxn <- ps$maxn
    }
  }

  minn <- 2
  try <- try(.pwr2P2NTest(n = minn, n.ratio = n_ratio, p0 = p0, sig.level = alpha, power = power, alternative = alt))
  while (jaspBase::isTryError(try)) {
    minn <- minn + 1
    try <- try(.pwr2P2NTest(n = minn, n.ratio = n_ratio, p0 = p0, sig.level = alpha, power = power, alternative = alt))
  }

  nn <- unique(ceiling(exp(seq(log(minn), log(maxn), len = ps$lens)) - .001))
  dd <- seq(ps$mind, ps$maxd, len = ps$lens)

  if (alt == "less" || (alt == "two.sided" && p1 < p0)) {
    pp <- sin(0.5 * dd - asin(sqrt(p0)))^2
  } else {
    pp <- sin(0.5 * dd + asin(sqrt(p0)))^2
  }

  z.pwr <- try(sapply(pp, function(p1) {
    .pwr2P2NTest(
      n = nn, n.ratio = n_ratio,
      p0 = p0, p1 = p1,
      sig.level = alpha,
      alternative = alt
    )$power
  }))

  if (jaspBase::isTryError(z.pwr)) {
    image$setError(.errorMessageUnsolvable(z.pwr))
    return()
  }

  z.delta <- try(sapply(nn, function(N) {
    abs(2 * (asin(sqrt(.pwr2P2NTest(
      n = N, n.ratio = n_ratio, p0 = p0,
      sig.level = alpha, power = power,
      alternative = alt
    )$p1)) - asin(sqrt(p0))))
  }))
  if (jaspBase::isTryError(z.delta)) {
    image$setError(.errorMessageUnsolvable(z.delta))
    return()
  }

  state <- list(
    z.pwr = z.pwr,
    z.delta = z.delta,
    ps = ps,
    nn = nn,
    dd = dd,
    n1 = n1,
    n_ratio = n_ratio,
    delta = d,
    alpha = alpha,
    minn = minn,
    maxn = maxn
  )
  image$plotObject <- .plotPowerContour(options, state = state)
}
.populateContourTextTest2P <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["contourText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text", "powerContour"))
    html$position <- 6
    jaspResults[["contourText"]] <- html
  }

  str <- paste(
    "<p>",
    gettext(
      "The power contour plot shows how the sensitivity of the test changes with the hypothetical effect size and the sample sizes in the design. As we increase the sample sizes, smaller effect sizes become reliably detectable."
    ),
    "</p>",
    "<p>",
    gettext(
      "Conversely, if one is satisfied to reliably detect only larger effect sizes, smaller sample sizes are needed The point shows the power of the specified  design and effect size."
    ),
    "</p>"
  )

  html[["text"]] <- str
}
.preparePowerCurveESTest2P <- function(jaspResults, options, r, lst) {
  image <- jaspResults[["powerCurveES"]]
  if (is.null(image)) {
    image <- createJaspPlot(
      title = gettext("Power Curve by Effect Size"),
      width = 400,
      height = 350
    )
    image$dependOn(c(
      "test",
      "baselineProportion",
      "comparisonProportion",
      "effectSize",
      "effectDirection",
      "power",
      "sampleSize",
      "alternative",
      "alpha",
      "calculation",
      "sampleSizeRatio",
      "powerByEffectSize"
    ))
    image$position <- 7
    jaspResults[["powerCurveES"]] <- image
  }

  calc <- options$calculation
  n_ratio <- lst$n_ratio
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  p0 <- lst$p0
  if (calc == "effectSize") p1 <- ifelse(lst$alt == "two.sided" && options$effectDirection == "less", r$p1[2], r$p1[1]) else p1 <- lst$p1
  d <- abs(2 * (asin(sqrt(p1)) - asin(sqrt(p0))))
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  power <- ifelse(calc == "power",
    r$power,
    ifelse(calc == "sampleSize",
      .pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, p1 = p1, sig.level = alpha, alternative = alt)$power,
      lst$pow
    )
  )

  ps <- .pwrPlotDefaultSettings

  if (alt == "less" || (alt == "two.sided" && p1 < p0)) {
    ps$maxd <- abs(2 * (asin(sqrt(min(0.00001, p1))) - asin(sqrt(p0))))
  } else {
    ps$maxd <- abs(2 * (asin(sqrt(max(0.99999, p1))) - asin(sqrt(p0))))
  }

  dd <- seq(ps$mind, ps$maxd, len = ps$curve.n)
  if (alt == "less" || (alt == "two.sided" && p1 < p0)) {
    pp <- sin(0.5 * dd - asin(sqrt(p0)))^2
  } else {
    pp <- sin(0.5 * dd + asin(sqrt(p0)))^2
  }

  y <- try(.pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, p1 = pp, sig.level = alpha, alternative = alt)$power)
  if (jaspBase::isTryError(y)) {
    image$setError(.errorMessageUnsolvable(y))
    return()
  }
  if (power < 0.999) {
    y <- y[y < 0.999]
    dd <- dd[1:length(y)]
    dd <- seq(min(dd), max(dd), len = ps$curve.n)
    if (alt == "less" || (alt == "two.sided" && p1 < p0)) {
      pp <- sin(0.5 * dd - asin(sqrt(p0)))^2
    } else {
      pp <- sin(0.5 * dd + asin(sqrt(p0)))^2
    }
    y <- .pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, p1 = pp, sig.level = alpha, alternative = alt)$power
  }
  cols <- ps$pal(ps$pow.n.levels)
  yrect <- seq(0, 1, 1 / ps$pow.n.levels)

  state <- list(cols = cols, dd = dd, y = y, yrect = yrect, n1 = n1, n2 = n2, alpha = alpha, delta = d, pow = power)
  image$plotObject <- .plotPowerCurveES(options, state = state)
}
.populatePowerCurveESTextTest2P <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["curveESText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text", "powerByEffectSize"))
    html$position <- 8
    jaspResults[["curveESText"]] <- html
  }

  calc <- options$calculation
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  n_ratio <- n2 / n1
  p0 <- lst$p0
  if (calc == "effectSize") p1 <- ifelse(lst$alt == "two.sided" && options$effectDirection == "less", r$p1[2], r$p1[1]) else p1 <- lst$p1
  h <- 2 * (asin(sqrt(p1)) - asin(sqrt(p0)))
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  approximatePower <- signif(.pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, p1 = p1, sig.level = alpha, alternative = alt)$power, 3)
  effectText <- paste0("<i>h=</i>", .powerExactNumberText(h))
  halfPowerText <- gettext("An approximate effect size for 50 percent power is not available in the selected direction.")
  p50 <- try(.pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, sig.level = alpha, power = .5, alternative = alt)$p1, silent = TRUE)
  if (!jaspBase::isTryError(p50)) {
    p50 <- if (alt == "two.sided" && h < 0) p50[2] else p50[1]
    h50 <- 2 * (asin(sqrt(p50)) - asin(sqrt(p0)))
    if (is.finite(h50)) halfPowerText <- gettextf("An approximate effect size for 50%% power is %1$s.", paste0("<i>h=</i>", .powerExactNumberText(h50)))
  }
  if (n1 == n2) {
    curveText <- gettextf(
      "The power curve above shows how the sensitivity of the test and design changes with the effect size. With sample sizes of %1$s in each group, the power for an effect size of %2$s is approximately %3$s.",
      n1, effectText, approximatePower
    )
  } else {
    curveText <- gettextf(
      "The power curve above shows how the sensitivity of the test and design changes with the effect size. With group sample sizes of %1$s and %2$s, respectively, the power for an effect size of %3$s is approximately %4$s.",
      n1, n2, effectText, approximatePower
    )
  }
  str <- paste0("<p>", curveText, "</p>", "<p>", halfPowerText, "</p>")

  html[["text"]] <- str
}
.preparePowerCurveNTest2P <- function(jaspResults, options, r, lst) {
  image <- jaspResults[["powerCurveN"]]
  if (is.null(image)) {
    image <- createJaspPlot(title = gettext("Power Curve by N"), width = 400, height = 350)
    image$dependOn(c(
      "test",
      "baselineProportion",
      "comparisonProportion",
      "effectSize",
      "effectDirection",
      "power",
      "sampleSize",
      "alternative",
      "alpha",
      "calculation",
      "sampleSizeRatio",
      "powerBySampleSize",
      "logSampleSize"
    ))
    image$position <- 9
    jaspResults[["powerCurveN"]] <- image
  }

  calc <- options$calculation

  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  n_ratio <- lst$n_ratio
  p0 <- lst$p0
  if (calc == "effectSize") p1 <- ifelse(lst$alt == "two.sided" && options$effectDirection == "less", r$p1[2], r$p1[1]) else p1 <- lst$p1
  d <- abs(2 * (asin(sqrt(p1)) - asin(sqrt(p0))))
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  power <- ifelse(calc == "power",
    r$power,
    ifelse(calc == "sampleSize",
      .pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, p1 = p1, sig.level = alpha, alternative = alt)$power,
      lst$pow
    )
  )

  ps <- .pwrPlotDefaultSettings

  if (alt == "less" || (alt == "two.sided" && p1 < p0)) {
    ps$maxd <- abs(2 * (asin(sqrt(min(0.01, p1))) - asin(sqrt(p0))))
  } else {
    ps$maxd <- abs(2 * (asin(sqrt(max(0.99, p1))) - asin(sqrt(p0))))
  }

  maxn <- try(ceiling(.pwr2P2NTest(
    n.ratio = n_ratio,
    power = max(0.9999, power),
    p0 = p0,
    p1 = p1,
    sig.level = alpha,
    alternative = alt
  )$n))

  if (jaspBase::isTryError(maxn)) {
    image$setError(.errorMessageUnsolvable(maxn))
    return()
  } else if (n1 >= maxn && n1 >= ps$maxn) {
    maxn <- ceiling(n1 * ps$max.scale)
  }

  minn <- 2
  try <- try(.pwr2P2NTest(n = minn, n.ratio = n_ratio, p0 = p0, sig.level = alpha, power = power, alternative = alt))
  while (jaspBase::isTryError(try)) {
    minn <- minn + 1
    try <- try(.pwr2P2NTest(n = minn, n.ratio = n_ratio, p0 = p0, sig.level = alpha, power = power, alternative = alt))
  }

  nn <- seq(minn, maxn)

  y <- try(.pwr2P2NTest(
    n = nn,
    n.ratio = n_ratio,
    p0 = p0, p1 = p1, sig.level = alpha, alternative = alt
  )$power)
  if (jaspBase::isTryError(y)) {
    image$setError(.errorMessageUnsolvable(y))
    return()
  }

  cols <- ps$pal(ps$pow.n.levels)
  yrect <- seq(0, 1, 1 / ps$pow.n.levels)

  lims <- data.frame(
    xlim = c(minn, maxn),
    ylim = c(0, 1)
  )

  state <- list(n = n1, cols = cols, nn = nn, y = y, yrect = yrect, lims = lims, delta = d, alpha = alpha, n_ratio = n_ratio, pow = power)
  image$plotObject <- .plotPowerCurveN(options, state = state)
}
.preparePowerDistTest2P <- function(jaspResults, options, r, lst) {
  image <- jaspResults[["powerDist"]]
  if (is.null(image)) {
    image <- createJaspPlot(title = gettext("Power Demonstration"), width = 400, height = 300)
    image$dependOn(c(
      "test",
      "baselineProportion",
      "comparisonProportion",
      "effectSize",
      "effectDirection",
      "power",
      "sampleSize",
      "alternative",
      "alpha",
      "calculation",
      "sampleSizeRatio",
      "powerDemonstration"
    ))
    image$position <- 11
    jaspResults[["powerDist"]] <- image
  }

  calc <- options$calculation
  n_ratio <- lst$n_ratio
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  p0 <- lst$p0
  if (calc == "effectSize") p1 <- ifelse(lst$alt == "two.sided" && options$effectDirection == "less", r$p1[2], r$p1[1]) else p1 <- lst$p1
  d <- 2 * (asin(sqrt(p1)) - asin(sqrt(p0)))
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  power <- ifelse(calc == "power",
    r$power,
    ifelse(calc == "sampleSize",
      .pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, p1 = p1, sig.level = alpha, alternative = alt)$power,
      lst$pow
    )
  )


  effN <- n1 * n2 / (n1 + n2)
  ncp <- sqrt(effN) * d

  if (alt == "two.sided") {
    crit <- qnorm(p = 1 - alpha / 2) / sqrt(effN)
  } else if (alt == "less") {
    crit <- qnorm(p = alpha) / sqrt(effN)
  } else {
    crit <- qnorm(p = 1 - alpha) / sqrt(effN)
  }

  if (d > 0) {
    xlims <- c(qnorm(.001), qnorm(.999, mean = ncp)) / sqrt(effN)
  } else {
    xlims <- c(qnorm(.001, mean = ncp), qnorm(.999)) / sqrt(effN)
  }

  y.max <- dnorm(0) * sqrt(effN)

  xx <- seq(xlims[1], xlims[2], len = 100)
  yy.null <- dnorm(xx * sqrt(effN)) * sqrt(effN)
  yy.alt <- dnorm(xx * sqrt(effN), mean = ncp) * sqrt(effN)

  curves <- data.frame(
    x = rep(xx, 2),
    ymin = rep(0, length(xx) * 2),
    ymax = c(yy.null, yy.alt),
    group = rep(c("Null", "Alt"), each = length(xx))
  )

  if (alt == "two.sided") {
    rect <- data.frame(
      x1 = -crit, x2 = crit,
      y1 = 0, y2 = y.max * 1.1
    )
  } else if (alt == "less") {
    rect <- data.frame(
      x1 = crit, x2 = xlims[2] + 1,
      y1 = 0, y2 = y.max * 1.1
    )
  } else {
    rect <- data.frame(
      x1 = xlims[1] - 1, x2 = crit,
      y1 = 0, y2 = y.max * 1.1
    )
  }

  lims <- data.frame(
    xlim = c(xlims[1], xlims[2]),
    ylim = c(0, y.max * 1.1)
  )

  state <- list(curves = curves, rect = rect, lims = lims)
  image$plotObject <- .plotPowerDist(options, state = state)
}
.populatePowerCurveNTextTest2P <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["curveNText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text", "powerBySampleSize"))
    html$position <- 10
    jaspResults[["curveNText"]] <- html
  }

  calc <- options$calculation
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  n_ratio <- n2 / n1
  p0 <- lst$p0
  if (calc == "effectSize") p1 <- ifelse(lst$alt == "two.sided" && options$effectDirection == "less", r$p1[2], r$p1[1]) else p1 <- lst$p1
  h <- 2 * (asin(sqrt(p1)) - asin(sqrt(p0)))
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  approximatePower <- signif(.pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, p1 = p1, sig.level = alpha, alternative = alt)$power, 3)
  effectText <- paste0("<i>h=</i>", .powerExactNumberText(h))
  if (n1 == n2) {
    curveText <- gettextf(
      "The power curve above shows how the sensitivity of the test and design changes with the sample sizes. For an effect size of %2$s, sample sizes of %1$s in each group give power of approximately %3$s.",
      n1, effectText, approximatePower
    )
  } else {
    curveText <- gettextf(
      "The power curve above shows how the sensitivity of the test and design changes with the sample sizes. For an effect size of %3$s, group sample sizes of %1$s and %2$s, respectively, give power of approximately %4$s.",
      n1, n2, effectText, approximatePower
    )
  }
  str <- paste0("<p>", curveText, "</p>")

  html[["text"]] <- str
}
.populateDistTextTest2P <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["distText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text", "powerDemonstration"))
    html$position <- 12
    jaspResults[["distText"]] <- html
  }

  calc <- options$calculation
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  n_ratio <- n2 / n1
  p0 <- lst$p0
  if (calc == "effectSize") p1 <- ifelse(lst$alt == "two.sided" && options$effectDirection == "less", r$p1[2], r$p1[1]) else p1 <- lst$p1
  h <- 2 * (asin(sqrt(p1)) - asin(sqrt(p0)))
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  approximatePower <- signif(.pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, p1 = p1, sig.level = alpha, alternative = alt)$power, 3)
  effectText <- paste0("<i>h=</i>", .powerExactNumberText(h))
  sampleSizeText <- if (n1 == n2) gettextf("Both assume a sample size of %1$s in each group.", n1) else gettextf("Both assume group sample sizes of %1$s and %2$s, respectively.", n1, n2)
  if (alt == "two.sided") {
    criterionText <- gettextf("The vertical dashed lines show the criteria we would set for a two-sided test with %1$s.", paste0("<i>\u03B1=</i>", alpha))
    rejectionText <- gettext("When the observed effect size is far enough away from 0 to be more extreme than the criteria we say we 'reject' the null hypothesis.")
    nullText <- "<i>h=</i>0,"
  } else if (alt == "less") {
    criterionText <- gettextf("The vertical dashed line shows the criterion for a one-sided test of %1$s with %2$s.", "<i>h<</i>0", paste0("<i>\u03B1=</i>", alpha))
    rejectionText <- gettext("We reject the null hypothesis when the observed effect size is below the criterion.")
    nullText <- "<i>h\u2265</i>0,"
  } else {
    criterionText <- gettextf("The vertical dashed line shows the criterion for a one-sided test of %1$s with %2$s.", "<i>h></i>0", paste0("<i>\u03B1=</i>", alpha))
    rejectionText <- gettext("We reject the null hypothesis when the observed effect size is above the criterion.")
    nullText <- "<i>h\u2264</i>0,"
  }
  str <- paste0("<p>", gettextf(
    "The figure above shows two sampling distributions: the sampling distribution of the <i>estimated</i> effect size when %1$s, and when %2$s.", "<i>h=</i>0", effectText
  ), " ", sampleSizeText, "</p><p>", criterionText, " ", rejectionText, " ", gettextf(
    "If the null hypothesis were true and %1$s the evidence would lead us to wrongly reject the null hypothesis at most %2$s%% of the time.", nullText, 100 * alpha
  ), "</p><p>", gettextf(
    "If the true effect size is %1$s, the probability of rejecting the null hypothesis is approximately %2$s.", effectText, approximatePower
  ), "</p>")

  html[["text"]] <- str
}

#### Generate synthetic dataset ----
.generateDatasetTest2P <- function(jaspResults, options, r, lst) {
  datasetContainer <- jaspResults[["datasetcont"]]
  if (is.null(datasetContainer)) {
    # Create Container if it doesn't exist yet
    datasetContainer <- createJaspContainer(title = gettext("Synthetic Dataset"))
    datasetContainer$dependOn(c(
      "test",
      "baselineProportion",
      "comparisonProportion",
      "effectSize",
      "effectDirection",
      "power",
      "sampleSize",
      "alternative",
      "alpha",
      "calculation",
      "sampleSizeRatio",
      "savePath",
      "firstGroupMean",
      "secondGroupMean",
      "firstGroupSd",
      "secondGroupSd",
      "populationSd",
      "effectDirectionSyntheticDataset",
      "testValue",
      "setSeed",
      "seed"
    ))
    datasetContainer$position <- 12
    jaspResults[["datasetcont"]] <- datasetContainer

    generatedDataset <- createJaspState()
    characteristicsTable <- createJaspTable(title = gettext("Characteristics"))
    powerTable <- createJaspTable(gettext("Post Hoc Power Analysis"))
  } else {
    return()
  }

  # Generate dataset
  if (!grepl(".csv", options[["savePath"]], fixed = TRUE) && !grepl(".txt", options[["savePath"]], fixed = TRUE)) {
    .quitAnalysis(gettext("The generated dataset must be saved as a .csv or .txt file."))
  }

  calc <- options$calculation

  n_ratio <- lst$n_ratio
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  p0 <- lst$p0
  if (calc == "effectSize") p1 <- ifelse(lst$alt == "two.sided" && options$effectDirection == "less", r$p1[2], r$p1[1]) else p1 <- lst$p1
  if (p1 < p0) {
    p1 <- floor(p1 * n1) / n1
    p0 <- ceiling(p0 * n2) / n2
  } else {
    p1 <- ceiling(p1 * n1) / n1
    p0 <- floor(p0 * n2) / n2
  }
  d <- abs(2 * (asin(sqrt(p1)) - asin(sqrt(p0))))
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  power <- .pwr2P2NTest(n = n1, n.ratio = n_ratio, p0 = p0, p1 = p1, sig.level = alpha, alternative = alt)$power

  if (options[["setSeed"]]) {
    set.seed(options[["seed"]])
  }

  sample_indices_1 <- sample(x = seq(n1), size = p1 * n1, replace = FALSE)
  sample_indices_2 <- sample(x = seq(n2), size = p0 * n2, replace = FALSE)


  id <- seq(n1 + n2)
  group_1 <- rep(0, n1)
  group_1[sample_indices_1] <- 1
  group_2 <- rep(0, n2)
  group_2[sample_indices_2] <- 1
  dependent <- c(group_1, group_2)
  group <- c(rep(1, n1), rep(2, n2))

  dataset <- data.frame(cbind(id, dependent, group))

  csv <- try(write.csv(dataset, options[["savePath"]], row.names = FALSE))
  if (jaspBase::isTryError(csv)) {
    .quitAnalysis(gettext("The generated dataset could not be saved. Please make sure that the specified path exists and the specified csv file is closed."))
  }

  generatedDataset <- dataset

  datasetContainer[["generatedData"]] <- generatedDataset

  # Characteristics tab
  colNames <- c("n1", "n2", "p1", "p2")
  colLabels <- c(
    "N\u2081",
    "N\u2082",
    "p\u2081",
    "p\u2082"
  )
  colType <- c("integer", "integer", "number", "number")

  for (i in seq_along(colNames)) {
    characteristicsTable$addColumnInfo(colNames[i],
      title = colLabels[i],
      type = colType[i]
    )
  }

  characteristicsTable[["n1"]] <- n1
  characteristicsTable[["n2"]] <- n2
  characteristicsTable[["p1"]] <- p1
  characteristicsTable[["p2"]] <- p0
  characteristicsTable$addFootnote(gettextf("The synthetic dataset is saved as %s", options[["savePath"]]))

  datasetContainer[["characteristics"]] <- characteristicsTable

  # Post hoc power tab
  colNames <- c("es", "alt", "power", "alpha")
  colLabels <- c(
    gettextf("Cohen's %s", "|<i>h</i>|"),
    "Alternative hypothesis",
    gettext("Power"),
    "\u03B1"
  )
  colType <- c("number", "string", "number", "number")

  for (i in seq_along(colNames)) {
    powerTable$addColumnInfo(colNames[i],
      title = colLabels[i],
      type = colType[i]
    )
  }

  powerTable[["es"]] <- d
  powerTable[["alt"]] <- .pwrAlternativeLabel(alt)
  powerTable[["power"]] <- power
  powerTable[["alpha"]] <- alpha

  datasetContainer[["posthocpower"]] <- powerTable
}
