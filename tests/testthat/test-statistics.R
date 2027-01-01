# -----------------------------------------------------------------------------
# AssumptionsLab
# A Jamovi module for statistical assumptions assessment and methodological
# decision support.
#
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
#
# This file is part of AssumptionsLab.
#
# AssumptionsLab is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License,
# or (at your option) any later version.
#
# AssumptionsLab is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
# See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with AssumptionsLab.
# If not, see https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------


# -----------------------------------------------------------------------------
# Statistics on ordinary data (jamovi audit of 1.8.3). Several problems in
# that audit went unnoticed because tryCatch() turned an error into a blank
# row. These tests expect a real number on ordinary data and, where possible,
# compare it with the reference function it comes from.
# ES: Estadísticos con datos normales (auditoría de jamovi de la 1.8.3).
# Varios problemas pasaron inadvertidos porque tryCatch() convertía un error
# en una fila vacía. Estas pruebas esperan un número real con datos normales
# y, cuando se puede, lo comparan con la función de referencia.
# -----------------------------------------------------------------------------

rowWith <- function(df, col, pattern) {
    df[grepl(pattern, df[[col]]), , drop = FALSE]
}

noticeTexts <- function(res) {
    items <- res$items
    txt <- character(0)
    for (item in items) {
        if (inherits(item, "Notice"))
            txt <- c(txt, item$content)
    }
    txt
}

test_that("multCheck's goodness of fit is the multinomial Hosmer-Lemeshow test", {
    skip_if_not_installed("generalhoslem")
    set.seed(20270101)
    n <- 300
    x1 <- rnorm(n); x2 <- rnorm(n)
    eta2 <- 0.5 * x1; eta3 <- -0.4 * x2
    pr <- cbind(1, exp(eta2), exp(eta3)); pr <- pr / rowSums(pr)
    y <- factor(apply(pr, 1, function(p) sample(c("a", "b", "c"), 1, prob = p)))
    data <- data.frame(y = y, x1 = x1, x2 = x2)

    res <- AssumptionsLab::multCheck(data = data, dep = "y", covs = c("x1", "x2"))
    gof <- res$goodnessOfFit$asDF
    expect_true(any(is.finite(as.numeric(gof$p))))

    fit <- nnet::multinom(y ~ x1 + x2, data = data, trace = FALSE)
    ref <- suppressWarnings(generalhoslem::logitgof(data$y, stats::fitted(fit), g = 10))
    expect_equal(as.numeric(gof$statistic[1]), unname(ref$statistic), tolerance = 1e-4)
    expect_equal(as.numeric(gof$p[1]), ref$p.value, tolerance = 1e-4)
})

test_that("ordCheck reports at least one finite goodness-of-fit p-value", {
    skip_if_not_installed("generalhoslem")
    set.seed(20270102)
    n <- 300
    x1 <- rnorm(n); g <- factor(sample(c("u", "v", "w"), n, TRUE))
    lat <- 0.8 * x1 + (g == "v") * 0.5 + stats::rlogis(n)
    y <- cut(lat, c(-Inf, -1, 0.5, Inf), labels = c("low", "mid", "high"), ordered_result = TRUE)
    data <- data.frame(y = y, x1 = x1, g = g)

    res <- AssumptionsLab::ordCheck(data = data, dep = "y", covs = "x1", factors = "g")
    gof <- res$goodnessOfFit$asDF
    expect_true(any(is.finite(suppressWarnings(as.numeric(gof$p)))))
})

test_that("regCheck's Ljung-Box does not subtract regression coefficients", {
    set.seed(20270103)
    n <- 80
    data <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
    data$y <- 1 + data$x1 - data$x2 + 0.5 * data$x3 + rnorm(n)

    res <- AssumptionsLab::regCheck(data = data, dep = "y", covs = c("x1", "x2", "x3"))
    ind <- rowWith(res$independence$asDF, "test", "Ljung-Box")
    fit <- lm(y ~ x1 + x2 + x3, data = data)
    ref <- stats::Box.test(stats::residuals(fit), lag = 10, type = "Ljung-Box")
    expect_equal(as.numeric(ind$p[1]), ref$p.value, tolerance = 1e-6)
})

test_that("pathCheck's Goldfeld-Quandt orders the cases by fitted values", {
    set.seed(20270104)
    n <- 120
    data <- data.frame(cov1 = rnorm(n))
    data$dep <- 0.6 * data$cov1 + rnorm(n)
    # A spreadsheet order that has nothing to do with the fitted values.
    # ES: un orden de la hoja sin relación con los valores ajustados.
    data <- data[sample(n), ]

    res <- AssumptionsLab::pathCheck(data = data, vars = c("cov1", "dep"),
                                     relations = list(list(i1 = "cov1", i2 = "dep")),
                                     isFinalized = TRUE)
    homo <- rowWith(res$homoscedasticity$asDF, "test", "Goldfeld")
    fit <- lm(dep ~ cov1, data = data)
    ref <- lmtest::gqtest(fit, order.by = stats::fitted(fit))
    expect_equal(as.numeric(homo$p[1]), ref$p.value, tolerance = 1e-6)
})

test_that("regCheck's transformation table matches the main normality table", {
    set.seed(20270105)
    n <- 150
    data <- data.frame(x1 = rnorm(n))
    data$y <- 10 + 2 * data$x1 + rnorm(n)

    res <- AssumptionsLab::regCheck(data = data, dep = "y", covs = "x1")
    tn <- res$transformationNormality$asDF
    fit <- lm(y ~ x1, data = data)
    e <- stats::residuals(fit)
    expect_equal(as.numeric(tn$lillieP[1]), nortest::lillie.test(e)$p.value, tolerance = 1e-6)
    expect_equal(as.numeric(tn$shapiroP[1]), stats::shapiro.test(e)$p.value, tolerance = 1e-6)

    # With normal residuals, a transformation can pass at most as many tests
    # as the original model, so none is a "possible improvement".
    # ES: con residuos normales ninguna transformación supera al original.
    ok <- function(i) sum(as.numeric(tn[i, c("shapiroP", "lillieP", "adP", "jbP", "skewP", "kurtP")]) >= .05, na.rm = TRUE)
    for (i in 2:nrow(tn)) {
        if (ok(i) <= ok(1))
            expect_false(identical(tn$evaluation[i], "Possible improvement"))
    }
})

test_that("regCheck's model fit statistics are numbers", {
    set.seed(20270106)
    data <- data.frame(x1 = rnorm(60))
    data$y <- 1 + data$x1 + rnorm(60)
    res <- AssumptionsLab::regCheck(data = data, dep = "y", covs = "x1")
    mf <- res$modelFit$asDF
    s <- summary(lm(y ~ x1, data = data))
    expect_equal(as.numeric(mf$r2[1]), s$r.squared, tolerance = 1e-8)
    expect_equal(as.numeric(mf$adjR2[1]), s$adj.r.squared, tolerance = 1e-8)
    expect_equal(as.numeric(mf$sigma[1]), s$sigma, tolerance = 1e-8)
})

test_that("logCheck's design table names the event and the reference level", {
    set.seed(20270107)
    n <- 120
    x1 <- rnorm(n)
    y <- factor(ifelse(stats::runif(n) < stats::plogis(0.8 * x1), "yes", "no"), levels = c("no", "yes"))
    res <- AssumptionsLab::logCheck(data = data.frame(y = y, x1 = x1), dep = "y", covs = "x1",
                                    showGuides = FALSE)
    design <- res$design$asDF
    expect_true("yes" %in% design$value)
    expect_true("no" %in% design$value)
})

test_that("timeCheck's ARIMA Ljung-Box counts only ARMA terms, and statistics are numbers", {
    set.seed(20270108)
    x <- as.numeric(stats::arima.sim(list(ar = 0.5), n = 150)) + 0.05 * seq_len(150)
    res <- AssumptionsLab::timeCheck(data = data.frame(s = x), series = "s",
                                     model = "arima", frequency = 1)
    diag <- res$diagnosticsResults$asDF
    expect_true(is.numeric(diag$statistic) || all(is.finite(suppressWarnings(as.numeric(diag$statistic[diag$statistic != ""])))))
    lb <- rowWith(diag, "test", "^Ljung-Box")
    expect_true(is.finite(as.numeric(lb$pvalue[1])))
    mf <- res$modelFit$asDF
    expect_true(is.finite(as.numeric(mf$aicc[1])))
    expect_match(mf$model[1], "^ARIMA\\(")
})

test_that("timeCheck warns about gaps inside the series but not at its ends", {
    set.seed(20270109)
    x <- as.numeric(stats::arima.sim(list(ar = 0.4), n = 80))
    inner <- x; inner[40] <- NA
    edges <- x; edges[c(1, 80)] <- NA
    gapMsg <- "missing values between observations"

    res_inner <- AssumptionsLab::timeCheck(data = data.frame(s = inner), series = "s",
                                           model = "arima", frequency = 1)
    expect_true(any(grepl(gapMsg, noticeTexts(res_inner))))

    res_edges <- AssumptionsLab::timeCheck(data = data.frame(s = edges), series = "s",
                                           model = "arima", frequency = 1)
    expect_false(any(grepl(gapMsg, noticeTexts(res_edges))))
})

test_that("timeCheck's VECM reports system stability with k - r unit roots set aside", {
    set.seed(20270110)
    n <- 150
    common <- cumsum(rnorm(n))
    data <- data.frame(a = common + rnorm(n), b = 0.5 * common + rnorm(n), c = cumsum(rnorm(n)))
    res <- AssumptionsLab::timeCheck(data = data, series = c("a", "b", "c"),
                                     model = "vecm", frequency = 1)
    diag <- res$diagnosticsResults$asDF
    st <- rowWith(diag, "test", "stability")
    expect_equal(nrow(st), 1)
    expect_true(is.finite(as.numeric(st$statistic[1])))
    expect_lt(as.numeric(st$statistic[1]), 1)
})

test_that("the faster distance-correlation test gives the same p-values", {
    brute <- function(x, y, B = 199, seed = 20260704) {
        obs <- AssumptionsLab:::.al_dcor_stat(x, y)
        set.seed(seed)
        perm <- vapply(seq_len(B), function(k) AssumptionsLab:::.al_dcor_stat(x, sample(y)), numeric(1))
        list(dcor = obs, p = (1 + sum(perm >= obs)) / (1 + B))
    }
    set.seed(20270111)
    x <- rnorm(60); y <- x^2 + rnorm(60)
    fast <- AssumptionsLab:::.al_dcor_test(x, y)
    ref <- brute(x, y)
    expect_equal(fast$dcor, ref$dcor, tolerance = 1e-10)
    expect_equal(fast$p, ref$p)
})
