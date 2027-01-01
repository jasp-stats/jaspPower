# Originally based on https://github.com/richarddmorey/jpower/commit/3825ec1c368669c3cb1168e292b465e1d5141a2f

.runTtestIS <- function(jaspResults, options) {
  stats <- .prepareStats(options)

  ## Compute results
  results <- try(.computeTtestIS(jaspResults, options, stats))
  .checkResults(results)

  .initPowerTabTtestIS(jaspResults, options, results, stats)

  if (options$text) {
    .initPowerESTabTtestIS(jaspResults, options, results, stats)
  }

  ## Populate tables and plots.populateIntro(jaspResults, options)

  if (options$powerContour) {
    .preparePowerContourTtestIS(jaspResults, options, results, stats)
    if (options$text) {
      .populateContourTextTtestIS(jaspResults, options, results, stats)
    }
  }
  if (options$powerByEffectSize) {
    .preparePowerCurveESTtestIS(jaspResults, options, results, stats)
    if (options$text) {
      .populatePowerCurveESTextTtestIS(jaspResults, options, results, stats)
    }
  }
  if (options$powerBySampleSize) {
    .preparePowerCurveNTtestIS(jaspResults, options, results, stats)
    if (options$text) {
      .populatePowerCurveNTextTtestIS(jaspResults, options, results, stats)
    }
  }
  if (options$powerDemonstration) {
    .preparePowerDistTtestIS(jaspResults, options, results, stats)
    if (options$text) {
      .populateDistTextTtestIS(jaspResults, options, results, stats)
    }
  }
  if (options$saveDataset && options$savePath != "") {
    .generateDatasetTtestIS(jaspResults, options, results, stats)
  }
}

#### Compute results ----
.computeTtestIS <- function(jaspResults, options, stats) {
  ## Compute numbers for table
  pow.n <- NULL
  pow.es <- NULL
  pow.pow <- NULL
  if (options$calculation == "sampleSize") {
    pow.n <- ceiling(.pwrT2NRatio(n_ratio = stats$n_ratio, d = stats$es, sig.level = stats$alpha, power = stats$pow, alternative = stats$alt))
  }
  if (options$calculation == "effectSize") {
    pow.es <- .pwrT2NTest(n1 = stats$n1, n2 = stats$n2, power = stats$pow, sig.level = stats$alpha, alternative = stats$alt)$d
  }
  if (options$calculation == "power") {
    pow.pow <- .pwrT2NTest(n1 = stats$n1, n2 = stats$n2, d = stats$es, sig.level = stats$alpha, alternative = stats$alt)$power
  }

  return(list(n1 = pow.n, n2 = ceiling(pow.n * stats$n_ratio), es = pow.es, power = pow.pow))
}

#### Init table ----
.initPowerTabTtestIS <- function(jaspResults, options, results, stats) {
  table <- jaspResults[["powertab"]]

  if (is.null(table)) {
    # Create table if it doesn't exist yet
    table <- createJaspTable(title = gettext("A Priori Power Analysis"))
    table$dependOn(c(
      "test",
      "effectSize",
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
    order <- c(1, 2, 3, 4, 5)
  } else if (calc == "effectSize") {
    order <- c(3, 1, 2, 4, 5)
  } else if (calc == "power") {
    order <- c(4, 1, 2, 3, 5)
  } else {
    order <- c(5, 1, 2, 3, 4)
  }

  colNames <- c("n1", "n2", "effectSize", "power", "alpha")
  colLabels <- c(
    "N\u2081",
    "N\u2082",
    gettextf("Cohen's %s", "|\u03B4|"),
    gettext("Power"),
    "\u03B1"
  )
  colType <- c("integer", "integer", "number", "number", "number")

  for (i in seq_along(order)) {
    table$addColumnInfo(colNames[order[i]],
      title = colLabels[order[i]],
      overtitle = if (calc == "sampleSize" && i > 2 || calc != "sampleSize" && i > 1) "User Defined" else NULL,
      type = colType[order[i]]
    )
  }

  row <- list()
  for (i in 2:5) {
    row[[colNames[order[i]]]] <- options[[colNames[order[i]]]]
  }

  if (options$calculation != "sampleSize") {
    row[["n1"]] <- options[["sampleSize"]]
    row[["n2"]] <- ceiling(options[["sampleSize"]] * options[["sampleSizeRatio"]])
  }

  table$addRows(rowNames = 1, row)

  .populatePowerTabTtestIS(jaspResults, options, results, stats)
}
.initPowerESTabTtestIS <- function(jaspResults, options, results, stats) {
  table <- jaspResults[["powerEStab"]]

  if (is.null(table)) {
    # Create table if it doesn't exist yet
    table <- createJaspTable(title = gettext("Power by Effect Size"))
    table$dependOn(c(
      "test",
      "effectSize",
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

  .populatePowerESTabTtestIS(jaspResults, options, results, stats)
}
.populatePowerESTabTtestIS <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["tabText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text"))
    html$position <- 3
    jaspResults[["tabText"]] <- html
  }

  # This table is created in init
  table <- jaspResults[["powerEStab"]]

  ## Get options from interface
  calc <- options[["calculation"]]
  n_ratio <- lst$n_ratio
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  d <- ifelse(calc == "effectSize", r$es, lst$es)
  power <- ifelse(calc == "power", r$power, lst$pow)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt

  effectSymbol <- if (alt == "two.sided") "|\u03B4|" else "\u03B4"
  effectMagnitude <- if (alt == "two.sided") abs(d) else d
  effectText <- paste0("<i>", effectSymbol, "\u2265</i>", .powerExactNumberText(effectMagnitude))
  powerAtEffect <- .pwrT2NTest(n1 = n1, n2 = n2, d = d, sig.level = alpha, alternative = alt)$power
  probability <- min(.999, floor(powerAtEffect * 1000) / 1000)
  if (probability >= powerAtEffect && probability > 0)
    probability <- max(0, probability - .001)

  if (calc == "sampleSize") {
    if (n1 == n2) {
      if (alt == "two.sided") {
        str <- gettextf(
          "We would need a sample size of %1$s in each group to reliably (with probability greater than or equal to %2$s) detect an effect size of %3$s, assuming a two-sided criterion for detection that allows for a maximum Type I error rate of %4$s.",
          n1, probability, effectText, paste0("<i>\u03B1=</i>", alpha)
        )
      } else {
        str <- gettextf(
          "We would need a sample size of %1$s in each group to reliably (with probability greater than or equal to %2$s) detect an effect size of %3$s, assuming a one-sided criterion for detection that allows for a maximum Type I error rate of %4$s.",
          n1, probability, effectText, paste0("<i>\u03B1=</i>", alpha)
        )
      }
    } else {
      if (alt == "two.sided") {
        str <- gettextf(
          "We would need group sample sizes of %1$s and %2$s, respectively, to reliably (with probability greater than or equal to %3$s) detect an effect size of %4$s, assuming a two-sided criterion for detection that allows for a maximum Type I error rate of %5$s.",
          n1, n2, probability, effectText, paste0("<i>\u03B1=</i>", alpha)
        )
      } else {
        str <- gettextf(
          "We would need group sample sizes of %1$s and %2$s, respectively, to reliably (with probability greater than or equal to %3$s) detect an effect size of %4$s, assuming a one-sided criterion for detection that allows for a maximum Type I error rate of %5$s.",
          n1, n2, probability, effectText, paste0("<i>\u03B1=</i>", alpha)
        )
      }
    }
  } else if (calc == "effectSize") {
    if (n1 == n2) {
      if (alt == "two.sided") {
        str <- gettextf(
          "A design with a sample size of %1$s in each group will reliably (with probability greater than or equal to %2$s) detect effect sizes of %3$s, assuming a two-sided criterion for detection that allows for a maximum Type I error rate of %4$s.",
          n1, probability, effectText, paste0("<i>\u03B1=</i>", alpha)
        )
      } else {
        str <- gettextf(
          "A design with a sample size of %1$s in each group will reliably (with probability greater than or equal to %2$s) detect effect sizes of %3$s, assuming a one-sided criterion for detection that allows for a maximum Type I error rate of %4$s.",
          n1, probability, effectText, paste0("<i>\u03B1=</i>", alpha)
        )
      }
    } else {
      if (alt == "two.sided") {
        str <- gettextf(
          "A design with group sample sizes of %1$s and %2$s, respectively, will reliably (with probability greater than or equal to %3$s) detect effect sizes of %4$s, assuming a two-sided criterion for detection that allows for a maximum Type I error rate of %5$s.",
          n1, n2, probability, effectText, paste0("<i>\u03B1=</i>", alpha)
        )
      } else {
        str <- gettextf(
          "A design with group sample sizes of %1$s and %2$s, respectively, will reliably (with probability greater than or equal to %3$s) detect effect sizes of %4$s, assuming a one-sided criterion for detection that allows for a maximum Type I error rate of %5$s.",
          n1, n2, probability, effectText, paste0("<i>\u03B1=</i>", alpha)
        )
      }
    }
  } else if (calc == "power") {
    if (n1 == n2) {
      if (alt == "two.sided") {
        str <- gettextf(
          "A design with a sample size of %1$s in each group can detect effect sizes of %2$s with a probability of at least %3$s, assuming a two-sided criterion for detection that allows for a maximum Type I error rate of %4$s.",
          n1, effectText, probability, paste0("<i>\u03B1=</i>", alpha)
        )
      } else {
        str <- gettextf(
          "A design with a sample size of %1$s in each group can detect effect sizes of %2$s with a probability of at least %3$s, assuming a one-sided criterion for detection that allows for a maximum Type I error rate of %4$s.",
          n1, effectText, probability, paste0("<i>\u03B1=</i>", alpha)
        )
      }
    } else {
      if (alt == "two.sided") {
        str <- gettextf(
          "A design with group sample sizes of %1$s and %2$s, respectively, can detect effect sizes of %3$s with a probability of at least %4$s, assuming a two-sided criterion for detection that allows for a maximum Type I error rate of %5$s.",
          n1, n2, effectText, probability, paste0("<i>\u03B1=</i>", alpha)
        )
      } else {
        str <- gettextf(
          "A design with group sample sizes of %1$s and %2$s, respectively, can detect effect sizes of %3$s with a probability of at least %4$s, assuming a one-sided criterion for detection that allows for a maximum Type I error rate of %5$s.",
          n1, n2, effectText, probability, paste0("<i>\u03B1=</i>", alpha)
        )
      }
    }
  }

  hypo_text <- paste0("<i>", effectSymbol, ">0</i>")

  str <- paste0(
    str,
    "<p>",
    gettextf(
      "To evaluate the design specified in the table, we can consider how sensitive it is to true effects of increasing sizes; that is, are we likely to correctly conclude that %1$s when the effect size is large enough to care about?",
      hypo_text
    ),
    "</p>"
  )

  html[["text"]] <- str

  probs <- c(.5, .8, .95)
  probs_es <- try(sapply(probs, function(p) {
    .pwrT2NTest(
      n1 = n1, n2 = n2,
      sig.level = alpha, power = p,
      alternative = alt
    )$d
  }))
  if (jaspBase::isTryError(probs_es)) {
    table$setError(gettext("The specified design leads to (an) unsolvable equation(s) while computing the values for this power table. Try to enter less extreme values for the parameters."))
    return()
  }

  esText <- c(
    sprintf("0 < %1$s %2$s  %3$s", "|\u03B4|", "\u2264", format(round(probs_es[1], 3), nsmall = 3)),
    sprintf("%1$s < %2$s %3$s %4$s", format(round(probs_es[1], 3), nsmall = 3), "|\u03B4|", "\u2264", format(round(probs_es[2], 3), nsmall = 3)),
    sprintf("%1$s < %2$s %3$s %4$s", format(round(probs_es[2], 3), nsmall = 3), "|\u03B4|", "\u2264", format(round(probs_es[3], 3), nsmall = 3)),
    sprintf("%1$s %2$s %3$s", "|\u03B4|", "\u2265", format(round(probs_es[3], 3), nsmall = 3))
  )

  cols <- list("es" = esText)
  table$addColumns(cols)
}
#### Populate table ----
.populatePowerTabTtestIS <- function(jaspResults, options, r, lst) {
  table <- jaspResults[["powertab"]]

  calc <- options$calculation
  n_ratio <- lst$n_ratio
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  d <- ifelse(calc == "effectSize", r$es, lst$es)
  power <- ifelse(calc == "power", r$power, lst$pow)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt

  if (calc == "sampleSize") {
    table$addColumns(list(n1 = n1))
    table$addColumns(list(n2 = n2))

    power_rounded <- round(.pwrT2NTest(n1 = n1, n2 = n2, d = d, sig.level = alpha, alternative = alt)$power, 3)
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
  } else {
    row <- list()
    row[[calc]] <- r[[.pwrCalculationResultName(calc)]]
    table$addColumns(row)
  }
}

#### Plot functions ----
.preparePowerContourTtestIS <- function(jaspResults, options, r, lst) {
  image <- jaspResults[["powerContour"]]
  if (is.null(image)) {
    image <- createJaspPlot(
      title = gettext("Power Contour"),
      width = 400,
      height = 350
    )
    image$dependOn(c(
      "test",
      "effectSize",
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

  ps <- .pwrPlotDefaultSettings

  calc <- options$calculation

  n_ratio <- lst$n_ratio
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  d <- ifelse(calc == "effectSize", r$es, lst$es)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  power <- ifelse(calc == "power",
    r$power,
    ifelse(calc == "sampleSize",
      .pwrT2NTest(n1 = n1, n2 = n2, d = d, sig.level = alpha, alternative = alt)$power,
      lst$pow
    )
  )



  maxn <- try(.pwrT2NRatio(
    n_ratio = n_ratio,
    power = max(0.99, power),
    d = d,
    sig.level = alpha,
    alternative = alt
  ))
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

  minn <- ifelse(n_ratio < 1,
    max(ceiling(3 / (1 + n_ratio)), 2 / n_ratio),
    max(ceiling(3 / (1 + n_ratio)), 2 * n_ratio)
  )

  ps$maxd <- max(2, d * 1.2)

  nn <- unique(ceiling(exp(seq(log(minn), log(maxn), len = ps$lens)) - .001))
  dd <- seq(ps$mind, ps$maxd, len = ps$lens)
  nn2 <- ceiling(n_ratio * nn)

  z.pwr <- try(sapply(dd, function(delta) {
    .pwrT2NTest(
      n1 = nn, n2 = nn2,
      d = delta,
      sig.level = alpha,
      alternative = alt
    )$power
  }))

  if (jaspBase::isTryError(z.pwr)) {
    image$setError(.errorMessageUnsolvable(z.pwr))
    return()
  }

  z.delta <- try(sapply(nn, function(N) {
    n2 <- ceiling(n_ratio * N)
    .pwrT2NTest(
      n1 = N, n2 = n2,
      sig.level = alpha,
      power = power,
      alternative = alt
    )$d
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
.populateContourTextTtestIS <- function(jaspResults, options, r, lst) {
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
      "Conversely, if one is satisfied to reliably detect only larger effect sizes, smaller sample sizes are needed. The point shows the power of the specified design and effect size."
    ),
    "</p>"
  )

  html[["text"]] <- str
}
.preparePowerCurveESTtestIS <- function(jaspResults, options, r, lst) {
  image <- jaspResults[["powerCurveES"]]
  if (is.null(image)) {
    image <- createJaspPlot(
      title = gettext("Power Curve by Effect Size"),
      width = 400,
      height = 350
    )
    image$dependOn(c(
      "test",
      "effectSize",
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

  ps <- .pwrPlotDefaultSettings

  calc <- options$calculation

  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  d <- ifelse(calc == "effectSize", r$es, lst$es)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  power <- ifelse(calc == "power",
    r$power,
    ifelse(calc == "sampleSize",
      .pwrT2NTest(n1 = n1, n2 = n2, d = d, sig.level = alpha, alternative = alt)$power,
      lst$pow
    )
  )

  maxd <- try(.pwrT2NTest(n1 = n1, n2 = n2, power = max(0.999, power), sig.level = alpha, alternative = alt)$d)
  if (jaspBase::isTryError(maxd)) {
    maxd <- d
  }

  dd <- seq(ps$mind, maxd, len = ps$curve.n)

  y <- try(.pwrT2NTest(n1 = n1, n2 = n2, d = dd, sig.level = alpha, alternative = alt)$power)
  if (jaspBase::isTryError(y)) {
    image$setError(.errorMessageUnsolvable(y))
    return()
  }
  cols <- ps$pal(ps$pow.n.levels)
  yrect <- seq(0, 1, 1 / ps$pow.n.levels)

  state <- list(cols = cols, dd = dd, y = y, yrect = yrect, n1 = n1, n2 = n2, alpha = alpha, delta = d, pow = power)
  image$plotObject <- .plotPowerCurveES(options, state = state)
}
.populatePowerCurveESTextTtestIS <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["curveESText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text", "powerByEffectSize"))
    html$position <- 8
    jaspResults[["curveESText"]] <- html
  }

  ## Get options from interface
  calc <- options[["calculation"]]
  n_ratio <- lst$n_ratio
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  power <- ifelse(calc == "power", r$power, lst$pow)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  d <- ifelse(calc == "effectSize",
    r$es,
    ifelse(calc == "sampleSize",
      .pwrT2NTest(n1 = n1, n2 = n2, power = power, sig.level = alpha, alternative = alt)$d,
      lst$es
    )
  )
  effectSymbol <- if (alt == "two.sided") "|\u03B4|" else "\u03B4"
  effectMagnitude <- if (alt == "two.sided") abs(d) else d
  powerAtEffect <- .pwrT2NTest(n1 = n1, n2 = n2, d = d, sig.level = alpha, alternative = alt)$power
  probability <- min(.999, floor(powerAtEffect * 1000) / 1000)
  if (probability >= powerAtEffect && probability > 0)
    probability <- max(0, probability - .001)

  d50 <- try(.pwrT2NTest(n1 = n1, n2 = n2, sig.level = alpha, power = .5, alternative = alt)$d)
  if (jaspBase::isTryError(d50)) {
    return()
  }

  if (n1 == n2) {
    if (calc == "power") {
      curveText <- gettextf(
        "The power curve above shows how the sensitivity of the test and design is larger for larger effect sizes. If we obtained sample sizes of %1$s in each group our test and design would have power of at least %2$s for detecting effect sizes of %3$s.",
        n1, probability, paste0("<i>", effectSymbol, "></i>", .powerExactNumberText(effectMagnitude))
      )
    } else {
      curveText <- gettextf(
        "The power curve above shows how the sensitivity of the test and design is larger for larger effect sizes. If we obtained sample sizes of %1$s in each group our test and design would be sufficiently sensitive (power > %2$s) to effect sizes of %3$s.",
        n1, probability, paste0("<i>", effectSymbol, "></i>", .powerExactNumberText(effectMagnitude))
      )
    }
  } else {
    if (calc == "power") {
      curveText <- gettextf(
        "The power curve above shows how the sensitivity of the test and design is larger for larger effect sizes. If we obtained group sample sizes of %1$s and %2$s, respectively, our test and design would have power of at least %3$s for detecting effect sizes of %4$s.",
        n1, n2, probability, paste0("<i>", effectSymbol, "></i>", .powerExactNumberText(effectMagnitude))
      )
    } else {
      curveText <- gettextf(
        "The power curve above shows how the sensitivity of the test and design is larger for larger effect sizes. If we obtained group sample sizes of %1$s and %2$s, respectively, our test and design would be sufficiently sensitive (power > %3$s) to effect sizes of %4$s.",
        n1, n2, probability, paste0("<i>", effectSymbol, "></i>", .powerExactNumberText(effectMagnitude))
      )
    }
  }

  str <- paste0(
    "<p>", curveText, "</p><p>",
    gettextf("An approximate effect size for 50%% power is %1$s.", paste0("<i>", effectSymbol, "=</i>", .powerExactNumberText(if (alt == "two.sided") abs(d50) else d50))),
    "</p>"
  )

  html[["text"]] <- str
}
.preparePowerCurveNTtestIS <- function(jaspResults, options, r, lst) {
  image <- jaspResults[["powerCurveN"]]
  if (is.null(image)) {
    image <- createJaspPlot(title = gettext("Power Curve by N"), width = 400, height = 350)
    image$dependOn(c(
      "test",
      "effectSize",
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

  ps <- .pwrPlotDefaultSettings

  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  n_ratio <- lst$n_ratio
  d <- ifelse(calc == "effectSize", r$es, lst$es)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  power <- ifelse(calc == "power",
    r$power,
    ifelse(calc == "sampleSize",
      .pwrT2NTest(n1 = n1, n2 = n2, d = d, sig.level = alpha, alternative = alt)$power,
      lst$pow
    )
  )

  maxn <- try(.pwrT2NRatio(
    n_ratio = n_ratio,
    power = max(0.99999, power),
    d = d,
    sig.level = alpha,
    alternative = alt
  ))

  if (jaspBase::isTryError(maxn)) {
    image$setError(.errorMessageUnsolvable(maxn))
    return()
  } else if (n1 >= maxn && n1 >= ps$maxn) {
    maxn <- ceiling(n1 * ps$max.scale)
  }

  minn <- ifelse(n_ratio < 1,
    max(ceiling(3 / (1 + n_ratio)), 2 / n_ratio),
    max(ceiling(3 / (1 + n_ratio)), 2 * n_ratio)
  )

  nn <- seq(minn, maxn)

  y <- try(.pwrT2NTest(
    n1 = nn,
    n2 = ceiling(nn * lst$n_ratio),
    d = d, sig.level = alpha, alternative = alt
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
.preparePowerDistTtestIS <- function(jaspResults, options, r, lst) {
  image <- jaspResults[["powerDist"]]
  if (is.null(image)) {
    image <- createJaspPlot(title = gettext("Power Demonstration"), width = 400, height = 300)
    image$dependOn(c(
      "test",
      "effectSize",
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

  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  d <- ifelse(calc == "effectSize", r$es, lst$es)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  power <- ifelse(calc == "power",
    r$power,
    ifelse(calc == "sampleSize",
      .pwrT2NTest(n1 = n1, n2 = n2, d = d, sig.level = alpha, alternative = alt)$power,
      lst$pow
    )
  )

  effN <- n1 * n2 / (n1 + n2)
  df <- n1 + n2 - 2
  ncp <- sqrt(effN) * d

  if (alt == "two.sided") {
    crit <- qt(p = 1 - alpha / 2, df = df) / sqrt(effN)
  } else {
    crit <- qt(p = 1 - alpha, df = df) / sqrt(effN)
  }

  if (d < 0) {
    xlims <- c(-qt(0.999, df, -ncp), qt(0.999, df)) / sqrt(effN)
  } else {
    xlims <- c(qt(.001, df), qt(ifelse(d > 1, .999^(d^2), 0.999), df, ncp)) / sqrt(effN)
  }

  y.max <- dt(0, df) * sqrt(effN)

  xx <- seq(xlims[1], xlims[2], len = 500)
  yy.null <- dt(xx * sqrt(effN), df) * sqrt(effN)
  # Reflect negative noncentralities to avoid cancellation in the t tails.
  yy.alt <- dt(if (ncp < 0) -xx * sqrt(effN) else xx * sqrt(effN), df, abs(ncp)) * sqrt(effN)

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
.populatePowerCurveNTextTtestIS <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["curveNText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text", "powerBySampleSize"))
    html$position <- 10
    jaspResults[["curveNText"]] <- html
  }

  ## Get options from interface
  calc <- options[["calculation"]]
  n_ratio <- lst$n_ratio
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  d <- ifelse(calc == "effectSize", r$es, lst$es)
  effectMagnitude <- d
  power <- ifelse(calc == "power", r$power, lst$pow)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt

  effectSymbol <- if (alt == "two.sided") "|\u03B4|" else "\u03B4"
  if (alt == "two.sided") effectMagnitude <- abs(effectMagnitude)
  alternativeText <- paste0("<i>", effectSymbol, "></i>0")
  powerAtEffect <- .pwrT2NTest(n1 = n1, n2 = n2, d = d, sig.level = alpha, alternative = alt)$power
  probability <- min(.999, floor(powerAtEffect * 1000) / 1000)
  if (probability >= powerAtEffect && probability > 0)
    probability <- max(0, probability - .001)

  if (n1 == n2) {
    str <- gettextf(
      "The power curve above shows how the sensitivity of the test and design is larger for larger sample sizes. In order for our test and design to have sufficient sensitivity (power > %1$s) to detect that %2$s when the effect size is %3$s or larger, we would need sample sizes of at least %4$s in each group.",
      probability, alternativeText, .powerExactNumberText(effectMagnitude), n1
    )
  } else {
    str <- gettextf(
      "The power curve above shows how the sensitivity of the test and design is larger for larger sample sizes. In order for our test and design to have sufficient sensitivity (power > %1$s) to detect that %2$s when the effect size is %3$s or larger, we would need group sample sizes of at least %4$s and %5$s, respectively.",
      probability, alternativeText, .powerExactNumberText(effectMagnitude), n1, n2
    )
  }

  html[["text"]] <- str
}
.populateDistTextTtestIS <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["distText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text", "powerDemonstration"))
    html$position <- 12
    jaspResults[["distText"]] <- html
  }

  ## Get options from interface
  calc <- options[["calculation"]]
  n_ratio <- lst$n_ratio
  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  d <- ifelse(calc == "effectSize", r$es, lst$es)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  effectSymbol <- if (alt == "two.sided") "|\u03B4|" else "\u03B4"
  effectMagnitude <- if (alt == "two.sided") abs(d) else d
  power <- .pwrT2NTest(n1 = n1, n2 = n2, d = d, sig.level = alpha, alternative = alt)$power

  if (n1 == n2) {
    sampleSizeText <- gettextf("Both assume a sample size of %1$s in each group.", n1)
  } else {
    sampleSizeText <- gettextf("Both assume group sample sizes of %1$s and %2$s, respectively.", n1, n2)
  }

  if (alt == "two.sided") {
    nullText <- "<i>\u03B4=</i>0,"
    criterionText <- gettextf("The vertical dashed lines show the criteria we would set for a two-sided test with %1$s.", paste0("<i>\u03B1=</i>", alpha))
    rejectionText <- gettext("When the observed effect size is far enough away from 0 to be more extreme than the criteria we say we 'reject' the null hypothesis.")
  } else {
    nullText <- "<i>\u03B4\u2264</i>0,"
    criterionText <- gettextf("The vertical dashed lines show the criterion we would set for a one-sided test with %1$s.", paste0("<i>\u03B1=</i>", alpha))
    rejectionText <- gettext("When the observed effect size is far enough above 0 to exceed the criterion we say we 'reject' the null hypothesis.")
  }

  str <- paste0(
    "<p>",
    gettextf("The figure above shows two sampling distributions: the sampling distribution of the <i>estimated</i> effect size when %1$s, and when %2$s.", "<i>\u03B4=</i>0", paste0("<i>\u03B4=</i>", .powerExactNumberText(d))),
    " ", sampleSizeText,
    "</p><p>", criterionText, " ", rejectionText, " ",
    gettextf("If the null hypothesis were true and %1$s the evidence would lead us to wrongly reject the null hypothesis at most %2$s%% of the time.", nullText, 100 * alpha),
    "</p><p>",
    gettextf("On the other hand, if %1$s, the evidence would exceed the criterion &mdash; and hence we would correctly claim that %2$s &mdash; at least %3$s%% of the time.", paste0("<i>", effectSymbol, "\u2265</i>", .powerExactNumberText(effectMagnitude)), paste0("<i>", effectSymbol, "></i>0"), 100 * min(.999, floor(power * 1000) / 1000)),
    " ", gettextf("The design's power for detecting effects of %1$s is thus %2$s.", paste0("<i>", effectSymbol, "\u2265</i>", .powerExactNumberText(effectMagnitude)), if (round(power, 3) == 1) paste0(">", .powerExactNumberText(.999)) else round(power, 3)),
    "</p>"
  )

  html[["text"]] <- str
}

#### Generate synthetic dataset ----
.generateDatasetTtestIS <- function(jaspResults, options, r, lst) {
  datasetContainer <- jaspResults[["datasetcont"]]
  if (is.null(datasetContainer)) {
    # Create Container if it doesn't exist yet
    datasetContainer <- createJaspContainer(title = gettext("Synthetic Dataset"))
    datasetContainer$dependOn(c(
      "test",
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

  n1 <- ifelse(calc == "sampleSize", r$n1, lst$n1)
  n2 <- ifelse(calc == "sampleSize", r$n2, lst$n2)
  d <- ifelse(calc == "effectSize", r$es, lst$es)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt
  power <- ifelse(calc == "power",
    r$power,
    ifelse(calc == "sampleSize",
      .pwrT2NTest(n1 = n1, n2 = n2, d = d, sig.level = alpha, alternative = alt)$power,
      lst$pow
    )
  )
  df <- n1 + n2 - 2

  sd_1 <- options[["firstGroupSd"]]
  sd_2 <- options[["secondGroupSd"]]

  mean_2 <- options[["secondGroupMean"]]
  if (options[["effectDirectionSyntheticDataset"]] == "less") {
    mean_1 <- mean_2 - d * sqrt(((n1 - 1) * sd_1^2 + (n2 - 1) * sd_2^2) / df)
    if (alt == "greater") {
      alt <- "less"
    }
  } else {
    mean_1 <- mean_2 + d * sqrt(((n1 - 1) * sd_1^2 + (n2 - 1) * sd_2^2) / df)
    if (alt == "greater") {
      alt <- "greater"
    }
  }

  if (options[["setSeed"]]) {
    set.seed(options[["seed"]])
  }

  group_1 <- rnorm(n1, mean = 0, sd = sd_1)
  group_2 <- rnorm(n2, mean = 0, sd = sd_2)

  group_1 <- group_1 - mean(group_1)
  group_2 <- group_2 - mean(group_2)

  group_1 <- group_1 * (sd_1 / sd(group_1))
  group_2 <- group_2 * (sd_2 / sd(group_2))

  group_1 <- group_1 + mean_1
  group_2 <- group_2 + mean_2

  id <- seq.int(1, length(group_1) + length(group_2))
  dependent <- c(group_1, group_2)
  group <- c(rep(1, length(group_1)), rep(2, length(group_2)))

  dataset <- data.frame(cbind(id, dependent, group))

  csv <- try(write.csv(dataset, options[["savePath"]], row.names = FALSE))
  if (jaspBase::isTryError(csv)) {
    .quitAnalysis(gettext("The generated dataset could not be saved. Please make sure that the specified path exists and the specified csv file is closed."))
  }

  generatedDataset <- dataset

  datasetContainer[["generatedData"]] <- generatedDataset

  # Characteristics tab
  colNames <- c("n1", "n2", "mean1", "mean2", "s1", "s2")
  colLabels <- c(
    "N\u2081",
    "N\u2082",
    "\u0078\u0305\u2081",
    "\u0078\u0305\u2082",
    "s\u2081",
    "s\u2082"
  )
  colType <- c("integer", "integer", "number", "number", "number", "number")

  for (i in seq_along(colNames)) {
    characteristicsTable$addColumnInfo(colNames[i],
      title = colLabels[i],
      type = colType[i]
    )
  }

  characteristicsTable[["n1"]] <- n1
  characteristicsTable[["n2"]] <- n2
  characteristicsTable[["mean1"]] <- mean_1
  characteristicsTable[["mean2"]] <- mean_2
  characteristicsTable[["s1"]] <- sd_1
  characteristicsTable[["s2"]] <- sd_2
  characteristicsTable$addFootnote(gettextf("The synthetic dataset is saved as %s", options[["savePath"]]))

  datasetContainer[["characteristics"]] <- characteristicsTable

  # Post hoc Power tab
  colNames <- c("es", "alt", "power", "alpha")
  colLabels <- c(
    gettextf("Cohen's %s", "|\u03B4|"),
    gettext("Alternative hypothesis"),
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
