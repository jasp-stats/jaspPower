# Originally based on https://github.com/richarddmorey/jpower/commit/3825ec1c368669c3cb1168e292b465e1d5141a2f

.runTest1Pois <- function(jaspResults, options) {
  stats <- .prepareStats(options)

  ## Compute results
  results <- try(.computeTest1Pois(jaspResults, options, stats))
  .checkResults(results)

  .initPowerTabTest1Pois(jaspResults, options, results, stats)

  if (options$text) {
    .initPowerESTabTest1Pois(jaspResults, options, results, stats)
  }

  ## Populate tables and plots.populateIntro(jaspResults, options)

  if (options$powerContour) {
    .preparePowerContourTest1Pois(jaspResults, options, results, stats)
    if (options$text) {
      .populateContourTextTest1Pois(jaspResults, options, results, stats)
    }
  }
  if (options$powerByEffectSize) {
    .preparePowerCurveESTest1Pois(jaspResults, options, results, stats)
    if (options$text) {
      .populatePowerCurveESTextTest1Pois(jaspResults, options, results, stats)
    }
  }
  if (options$powerBySampleSize) {
    .preparePowerCurveNTest1Pois(jaspResults, options, results, stats)
    if (options$text) {
      .populatePowerCurveNTextTest1Pois(jaspResults, options, results, stats)
    }
  }
  if (options$powerDemonstration) {
    .preparePowerDistTest1Pois(jaspResults, options, results, stats)
    if (options$text) {
      .populateDistTextTest1Pois(jaspResults, options, results, stats)
    }
  }
  if (options$saveDataset && options$savePath != "") {
    # TODO: MISSING!!! WHY?!?!
    .generateDatasetTest1Pois(jaspResults, options, results, stats)
  }
}

# probs_es = NULL #??

#### Compute results ----
.computeTest1Pois <- function(jaspResults, options, stats) {
  ## Compute numbers for table
  pow.n <- ceiling(.pwrPoisTest(t = stats$t1, lambda0 = stats$p0, lambda1 = stats$p1, sig.level = stats$alpha, power = stats$pow, alternative = stats$alt)$n)
  pow.lambda1 <- .pwrPoisTest(t = stats$t1, n = stats$n, lambda0 = stats$p0, power = stats$pow, sig.level = stats$alpha, alternative = stats$alt)$lambda1
  pow.pow <- .pwrPoisTest(t = stats$t1, n = stats$n, lambda0 = stats$p0, lambda1 = stats$p1, sig.level = stats$alpha, alternative = stats$alt)$power

  # Calculate probs_es here to have access to stats list
  probs <- c(.5, .8, .95)
  probs_es <- sapply(probs, function(pr) {
    .pwrPoisTest(
      t = stats$t1,
      n = stats$n, lambda0 = stats$p0, sig.level = stats$alpha, power = pr,
      alternative = stats$alt
    )$lambda1
  })

  return(list(n = pow.n, lambda1 = pow.lambda1, power = pow.pow, probs_es = probs_es))
}


#### Init table ----
.initPowerTabTest1Pois <- function(jaspResults, options, results, stats) {
  table <- jaspResults[["powertab"]]
  if (is.null(table)) {
    # Create table if it doesn't exist yet
    table <- createJaspTable(title = gettext("A Priori Power Analysis"))
    table$dependOn(c(
      "test",
      "p0",
      "p1",
      "es",
      "power",
      "n",
      "alt",
      "alpha",
      "calc",
      "n_ratio"
    ))
    table$position <- 2
    jaspResults[["powertab"]] <- table
  } else {
    return()
  }

  calc <- options$calc

  if (calc == "n") {
    order <- c(1, 2, 3, 4, 5, 6, 7)
  } else if (calc == "es") {
    order <- c(4, 5, 1, 2, 3, 6, 7)
  } else if (calc == "power") {
    order <- c(6, 1, 2, 3, 4, 5, 7)
  } else {
    order <- c(7, 1, 2, 3, 4, 5, 6)
  }

  colNames <- c("n", "t", "p0", "p1", "es", "power", "alpha")
  colLabels <- c(
    "N",
    "t",
    gettextf("Hypothesized rate (%s)", "\u03BB\u2080"),
    gettextf("Comparison rate (%s)", "\u03BB\u2081"),
    gettextf("Effect size (%s)", "(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081"),
    gettext("Power"),
    "\u03B1"
  )
  colType <- c("integer", "number", "number", "number", "number", "number", "number")

  for (i in seq_along(order)) {
    table$addColumnInfo(colNames[order[i]],
      title = colLabels[order[i]],
      overtitle = ifelse((calc == "es" && i > 2) || (calc != "es" && i > 1), gettext("User Defined"), NULL),
      type = colType[order[i]]
    )
  }

  options$es <- (options$p1 - options$p0) / sqrt(options$p1)


  row <- list()
  if (calc != "es") {
    for (i in 2:6) {
      row[[colNames[order[i]]]] <- options[[colNames[order[i]]]]
    }
  } else {
    for (i in 3:6) {
      row[[colNames[order[i]]]] <- options[[colNames[order[i]]]]
    }
  }


  table$addRows(rowNames = 1, row)

  .populatePowerTabTest1Pois(jaspResults, options, results, stats)
}

.initPowerESTabTest1Pois <- function(jaspResults, options, results, stats) {
  table <- jaspResults[["powerEStab"]]
  if (is.null(table)) {
    # Create table if it doesn't exist yet
    table <- createJaspTable(title = gettext("Power by effect size"))
    table$dependOn(c(
      "test",
      "p0",
      "p1",
      "es",
      "power",
      "n",
      "alt",
      "alpha",
      "calc",
      "n_ratio",
      "text"
    ))
    table$position <- 4
    jaspResults[["powerEStab"]] <- table
  } else {
    return()
  }

  table$addColumnInfo(
    name = "es",
    title = gettextf("True effect size (%s)", "(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081"),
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

  .populatePowerESTabTest1Pois(jaspResults, options, results, stats)
}


#### Populate texts ----
.populateTabText <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["tabText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text"))
    html$position <- 3
    jaspResults[["tabText"]] <- html
  }

  ## Get options from interface
  calc <- options$calc
  n <- ifelse(calc == "n", r$n, lst$n)
  t <- lst$t1
  lambda0 <- lst$p0
  lambda1 <- ifelse(calc == "es", r$lambda1, lst$p1)
  d <- (lambda1 - lambda0) / sqrt(lambda1)
  power <- ifelse(calc == "power", r$power, lst$pow)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt

  effectText <- paste0("<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081=</i>", .powerExactNumberText((lambda1 - lambda0) / sqrt(lambda1)))
  if (alt == "two.sided") {
    summaryText <- gettextf(
      "The design uses a sample size of %1$s and an effect size of %2$s. The reported power is %3$s, with a two-sided criterion for detection and a maximum Type I error rate of %4$s.",
      n, effectText, .powerExactNumberText(power), paste0("<i>\u03B1=</i>", alpha)
    )
  } else {
    summaryText <- gettextf(
      "The design uses a sample size of %1$s and an effect size of %2$s. The reported power is %3$s, with a one-sided criterion for detection and a maximum Type I error rate of %4$s.",
      n, effectText, .powerExactNumberText(power), paste0("<i>\u03B1=</i>", alpha)
    )
  }
  hypothesis <- switch(alt, two.sided = "<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081\u2260</i>0", less = "<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081<</i>0", greater = "<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081></i>0")
  str <- paste0("<p>", summaryText, "</p><p>", gettextf(
    "To evaluate the design specified in the table, we can consider how sensitive it is to true effects of increasing sizes; that is, are we likely to correctly conclude that %1$s when the effect size is large enough to care about?",
    hypothesis
  ), "</p>")

  html[["text"]] <- str
}

.populateContourTextTest1Pois <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["contourText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text", "powerContour"))
    html$position <- 6
    jaspResults[["contourText"]] <- html
  }

  calc <- options$calc

  ## Get options from interface
  power <- ifelse(calc == "power", r$power, lst$pow)
  str <- paste0("<p>", gettextf(
    "The power contour plot shows how sensitivity changes with the Poisson effect size and sample size. The reported power is %1$s.",
    .powerExactNumberText(power)
  ), "</p>")

  html[["text"]] <- str
}

.populatePowerCurveESTextTest1Pois <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["curveESText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text", "powerCurveES"))
    html$position <- 8
    jaspResults[["curveESText"]] <- html
  }

  ## Get options from interface
  calc <- options$calc
  n <- ifelse(calc == "n", r$n, lst$n)
  t <- lst$t1
  lambda0 <- lst$p0
  lambda1 <- ifelse(calc == "es", r$lambda1, lst$p1)
  d <- (lambda1 - lambda0) / sqrt(lambda1)
  d <- round(d, 3)
  power <- ifelse(calc == "power", r$power, lst$pow)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt

  effectText <- paste0("<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081=</i>", .powerExactNumberText((lambda1 - lambda0) / sqrt(lambda1)))
  l50 <- .pwrPoisTest(t = t, n = n, lambda0 = lambda0, sig.level = alpha, power = .5, alternative = alt)$lambda1
  d50 <- (l50 - lambda0) / sqrt(l50)

  curveText <- gettextf(
    "The power curve above shows how sensitivity changes with the effect size. The design shown uses a sample size of %1$s, an effect size of %2$s and reported power of %3$s.",
    n, effectText, .powerExactNumberText(power)
  )
  str <- paste0("<p>", curveText, "</p>", "<p>", gettextf("An approximate effect size for 50%% power is %1$s.", paste0("<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081=</i>", vapply(as.numeric(d50), .powerExactNumberText, character(1)))), "</p>")

  html[["text"]] <- str
}

.populatePowerCurveNTextTest1Pois <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["curveNText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text", "powerCurveN"))
    html$position <- 10
    jaspResults[["curveNText"]] <- html
  }

  ## Get options from interface
  calc <- options$calc
  n <- ifelse(calc == "n", r$n, lst$n)
  t <- lst$t1
  lambda0 <- lst$p0
  lambda1 <- ifelse(calc == "es", r$lambda1, lst$p1)
  d <- (lambda1 - lambda0) / sqrt(lambda1)
  d <- round(d, 3)
  power <- ifelse(calc == "power", r$power, lst$pow)
  alt <- lst$alt

  effectText <- paste0("<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081=</i>", .powerExactNumberText((lambda1 - lambda0) / sqrt(lambda1)))
  curveText <- gettextf(
    "The power curve above shows how sensitivity changes with the sample size. The design shown uses a sample size of %1$s, an effect size of %2$s and reported power of %3$s.",
    n, effectText, .powerExactNumberText(power)
  )
  str <- paste0("<p>", curveText, "</p>")

  html[["text"]] <- str
}

.populateDistTextTest1Pois <- function(jaspResults, options, r, lst) {
  html <- jaspResults[["distText"]]
  if (is.null(html)) {
    html <- createJaspHtml()
    html$dependOn(c("test", "text", "powerDist"))
    html$position <- 12
    jaspResults[["distText"]] <- html
  }

  ## Get options from interface
  calc <- options$calc
  n <- ifelse(calc == "n", r$n, lst$n)
  t <- lst$t1
  lambda0 <- lst$p0
  lambda1 <- ifelse(calc == "es", r$lambda1, lst$p1)
  d <- (lambda1 - lambda0) / sqrt(lambda1)
  d <- round(d, 2)
  power <- ifelse(calc == "power", r$power, lst$pow)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt

  effectText <- paste0("<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081=</i>", .powerExactNumberText((lambda1 - lambda0) / sqrt(lambda1)))
  if (alt == "two.sided") {
    criterionText <- gettextf("The vertical dashed lines show the criteria we would set for a two-sided test with %1$s.", paste0("<i>\u03B1=</i>", alpha))
    rejectionText <- gettext("We reject the null hypothesis when the observed effect size falls outside the two criteria.")
    nullText <- "<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081=</i>0,"
  } else if (alt == "less") {
    criterionText <- gettextf("The vertical dashed line shows the criterion for a one-sided test of %1$s with %2$s.", "<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081<</i>0", paste0("<i>\u03B1=</i>", alpha))
    rejectionText <- gettext("We reject the null hypothesis when the observed effect size is below the criterion.")
    nullText <- "<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081\u2265</i>0,"
  } else {
    criterionText <- gettextf("The vertical dashed line shows the criterion for a one-sided test of %1$s with %2$s.", "<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081></i>0", paste0("<i>\u03B1=</i>", alpha))
    rejectionText <- gettext("We reject the null hypothesis when the observed effect size is above the criterion.")
    nullText <- "<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081\u2264</i>0,"
  }
  sampleSizeText <- gettextf("Both assume a sample size of %1$s.", n)
  str <- paste0("<p>", gettextf(
    "The figure shows two sampling distributions of the <i>estimated</i> effect size: one for %1$s and one for %2$s.", "<i>(\u03BB\u2081-\u03BB\u2080)/\u221A\u03BB\u2081=</i>0", effectText
  ), " ", sampleSizeText, "</p><p>", criterionText, " ", rejectionText, " ", gettextf(
    "If the null hypothesis were true and %1$s the evidence would lead us to wrongly reject the null hypothesis at most %2$s%% of the time.", nullText, 100 * alpha
  ), "</p><p>", gettextf(
    "For the effect size %1$s, the reported power is %2$s.", effectText, .powerExactNumberText(power)
  ), "</p>")

  html[["text"]] <- str
}


#### Populate table ----
.populatePowerTabTest1Pois <- function(jaspResults, options, results, stats) {
  table <- jaspResults[["powertab"]]
  if (calc == "es") {
    table$addColumns(list(p1 = results[["lambda1"]]))
    table$addColumns(list(es = (results[["lambda1"]] - options$p0) / sqrt(results[["lambda1"]])))
  } else {
    row <- list()
    row[[calc]] <- results[[calc]]
    table$addColumns(row)
  }
}

.populatePowerESTabTest1Pois <- function(jaspResults, options, r, lst) {
  table <- jaspResults[["powerEStab"]]

  p0 <- options$p0
  if (options$esType == "h") {
    probs_es <- sapply(results$probs_es, function(prob) {
      2 * (asin(sqrt(prob)) - asin(sqrt(p0)))
    })
  } else {
    probs_es <- sapply(results$probs_es, function(prob) {
      abs(prob - p0)
    })
  }

  dType_text <- ifelse(options$esType == "h", "<i>h</i>", "|\u0394p|")

  esText <- c(
    sprintf("0 < %1$s %2$s  %3$s", dType_text, "\u2264", format(round(probs_es[1], 3), nsmall = 3)),
    sprintf("%1$s < %2$s %3$s %4$s", format(round(probs_es[1], 3), nsmall = 3), dType_text, "\u2264", format(round(probs_es[2], 3), nsmall = 3)),
    sprintf("%1$s < %2$s %3$s %4$s", format(round(probs_es[2], 3), nsmall = 3), dType_text, "\u2264", format(round(probs_es[3], 3), nsmall = 3)),
    sprintf("%1$s %2$s %3$s", dType_text, "\u2265", format(round(probs_es[3], 3), nsmall = 3))
  )

  cols <- list("es" = esText)
  table$addColumns(cols)
}


#### Plot functions ----
.preparePowerContourTest1Pois <- function(jaspResults, options, r, lst) {
  image <- jaspResults[["powerContour"]]
  if (is.null(image)) {
    image <- createJaspPlot(title = gettext("Power Contour"), width = 400, height = 350)
    image$dependOn(c(
      "test",
      "p0",
      "p1",
      "es",
      "power",
      "n",
      "alt",
      "alpha",
      "calc",
      "n_ratio",
      "powerContour"
    ))
    image$position <- 5
    jaspResults[["powerContour"]] <- image
  }

  ps <- .pwrPlotDefaultSettings
  if (options$esType != "h") {
    ps$maxd <- 1 - p0
  }

  calc <- options$calc

  n <- ifelse(calc == "n", r$n, lst$n)
  t <- lst$t1
  lambda0 <- lst$p0
  lambda1 <- ifelse(calc == "es", r$lambda1, lst$p1)
  d <- (lambda1 - lambda0) / sqrt(lambda1)
  power <- ifelse(calc == "power", r$power, lst$pow)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt

  if (n >= ps$maxn) {
    maxn <- ceiling(n * ps$max.scale)
  } else {
    maxn <- ps$maxn
  }

  minn <- 2
  try <- try(.pwrPoisTest(t = t, n = minn, lambda0 = p0, sig.level = alpha, power = power, alternative = alt))
  while (jaspBase::isTryError(try)) {
    minn <- minn + 1
    try <- try(.pwrPoisTest(t = t, n = minn, lambda0 = p0, sig.level = alpha, power = power, alternative = alt))
  }

  nn <- unique(ceiling(exp(seq(log(minn), log(maxn), len = ps$lens)) - .001))
  dd <- seq(ps$mind, ps$maxd, len = ps$lens)
  if (options$esType == "h") {
    pp <- sin(0.5 * dd + asin(sqrt(p0)))^2
  } else {
    if (alt != "less") {
      pp <- p0 + dd
    } else {
      pp <- p0 - dd
    }
  }

  z.pwr <- sapply(pp, function(p1) {
    .pwrPoisTest(t = t, n = nn, lambda0 = p0, lambda1 = p1, sig.level = alpha, alternative = alt)$power
  })

  z.delta <- sapply(nn, function(N) {
    if (options$esType == "h") {
      2 * (asin(sqrt(.pwrPoisTest(t = t, n = N, lambda0 = p0, sig.level = alpha, power = power, alternative = alt)$lambda1)) - asin(sqrt(p0)))
    } else {
      abs(.pwrPoisTest(t = t, n = N, lambda0 = p0, sig.level = alpha, power = power, alternative = alt)$lambda1 - p0)
    }
  })

  state <- list(
    z.pwr = z.pwr,
    z.delta = z.delta,
    ps = ps,
    nn = nn,
    dd = dd,
    plambda1 = pp,
    n = n,
    delta = d,
    alpha = alpha,
    minn = minn,
    maxn = maxn
  )
  image$plotObject <- .plotPowerContour(options, state = state)
}

.preparePowerCurveESTest1Pois <- function(jaspResults, options, r, lst) {
  image <- jaspResults[["powerCurveES"]]
  if (is.null(image)) {
    image <- createJaspPlot(
      title = gettext("Power Curve by Effect Size"),
      width = 400,
      height = 350
    )
    image$dependOn(c(
      "test",
      "p0",
      "p1",
      "es",
      "power",
      "n",
      "alt",
      "alpha",
      "calc",
      "n_ratio",
      "powerCurveES"
    ))
    image$position <- 7
    jaspResults[["powerCurveES"]] <- image
  }

  ps <- .pwrPlotDefaultSettings
  if (options$esType != "h") {
    ps$maxd <- 1 - p0
  }

  calc <- options$calc

  n <- ifelse(calc == "n", r$n, lst$n)
  t <- lst$t1
  lambda0 <- lst$p0
  lambda1 <- ifelse(calc == "es", r$lambda1, lst$p1)
  d <- (lambda1 - lambda0) / sqrt(lambda1)
  power <- ifelse(calc == "power", r$power, lst$pow)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt

  dd <- seq(ps$mind, ps$maxd, len = ps$curve.n)
  if (options$esType == "h") {
    pp <- sin(0.5 * dd + asin(sqrt(p0)))^2
  } else {
    if (alt != "less") {
      pp <- p0 + dd
    } else {
      pp <- p0 - dd
    }
  }

  y <- .pwrPoisTest(t = t, n = n, lambda0 = p0, lambda1 = pp, sig.level = alpha, alternative = alt)$power
  cols <- ps$pal(ps$pow.n.levels)
  yrect <- seq(0, 1, 1 / ps$pow.n.levels)

  state <- list(cols = cols, dd = dd, y = y, yrect = yrect, n = n, alpha = alpha, delta = d, pow = power)
  image$plotObject <- .plotPowerCurveES(options, state = state)
}

.preparePowerCurveNTest1Pois <- function(jaspResults, options, r, lst) {
  image <- jaspResults[["powerCurveN"]]
  if (is.null(image)) {
    image <- createJaspPlot(
      title = gettext("Power Curve by N"),
      width = 400,
      height = 350
    )
    image$dependOn(c(
      "test",
      "p0",
      "p1",
      "es",
      "power",
      "n",
      "alt",
      "alpha",
      "calc",
      "n_ratio",
      "powerCurveN",
      "logSampleSize"
    ))
    image$position <- 9
    jaspResults[["powerCurveN"]] <- image
  }

  calc <- options$calc

  ps <- .pwrPlotDefaultSettings
  if (options$esType != "h") {
    ps$maxd <- 1 - p0
  }

  n <- ifelse(calc == "n", r$n, lst$n)
  t <- lst$t1
  lambda0 <- lst$p0
  lambda1 <- ifelse(calc == "es", r$lambda1, lst$p1)
  d <- (lambda1 - lambda0) / sqrt(lambda1)
  power <- ifelse(calc == "power", r$power, lst$pow)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt

  if (n >= ps$maxn) {
    maxn <- ceiling(n * ps$max.scale)
  } else {
    maxn <- ps$maxn
  }

  minn <- 3

  nn <- seq(minn, maxn)

  y <- .pwrPoisTest(t = t, n = nn, lambda0 = p0, lambda1 = p1, sig.level = alpha, alternative = alt)$power

  cols <- ps$pal(ps$pow.n.levels)
  yrect <- seq(0, 1, 1 / ps$pow.n.levels)

  lims <- data.frame(
    xlim = c(minn, maxn),
    ylim = c(0, 1)
  )

  state <- list(
    n = n,
    cols = cols,
    nn = nn,
    y = y,
    yrect = yrect,
    lims = lims,
    delta = d,
    alpha = alpha,
    pow = power
  )
  image$plotObject <- .plotPowerCurveN(options, state = state)
}

.preparePowerDistTest1Pois <- function(jaspResults, options, r, lst) {
  image <- jaspResults[["powerDist"]]
  if (is.null(image)) {
    image <- createJaspPlot(
      title = gettext("Power Demonstration"),
      width = 400,
      height = 300
    )
    image$dependOn(c(
      "test",
      "p0",
      "p1",
      "es",
      "power",
      "n",
      "alt",
      "alpha",
      "calc",
      "n_ratio",
      "powerDist"
    ))
    image$position <- 11
    jaspResults[["powerDist"]] <- image
  }

  calc <- options$calc

  n <- ifelse(calc == "n", r$n, lst$n)
  t <- lst$t1
  lambda0 <- lst$p0
  lambda1 <- ifelse(calc == "es", r$lambda1, lst$p1)
  d <- (lambda1 - lambda0) / sqrt(lambda1)
  power <- ifelse(calc == "power", r$power, lst$pow)
  alpha <- ifelse(calc == "alpha", r$alpha, lst$alpha)
  alt <- lst$alt

  effN <- n
  ncp <- sqrt(effN) * d

  if (alt == "two.sided") {
    crit <- qnorm(lambda1 = 1 - alpha / 2)
  } else {
    crit <- qnorm(lambda1 = 1 - alpha)
  }

  if (d > 0) {
    xlims <- c(qnorm(.001), qnorm(.999, mean = ncp)) / sqrt(effN)
  } else {
    xlims <- c(qnorm(.001, mean = ncp), qnorm(.999)) / sqrt(effN)
  }

  y.max <- dnorm(0) / sqrt(effN)

  xx <- seq(xlims[1], xlims[2], len = 100)
  yy.null <- dnorm(xx * sqrt(effN)) / sqrt(effN)
  yy.alt <- dnorm(xx * sqrt(effN), mean = ncp) / sqrt(effN)

  curves <- data.frame(
    x = rep(xx, 2),
    ymin = rep(0, length(xx) * 2),
    ymax = c(yy.null, yy.alt),
    groulambda1 = rep(c("Null", "Alt"), each = length(xx))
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
