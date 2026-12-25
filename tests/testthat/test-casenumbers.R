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
# Case numbers (jamovi audit of 1.8.0): every analysis that reports a case
# must use rownames(self$data), the row number jamovi shows, not the
# position among the complete cases. The data below mimic jamovi: row 3 is
# filtered out (so the row names skip it), row 2 has a missing value, and
# a planted outlier sits on spreadsheet row 41 (position 39 among the
# complete cases).
# ES: Números de caso (auditoría de jamovi de 1.8.0): todo análisis que
# informa de un caso debe usar rownames(self$data), el número de fila que
# muestra jamovi, y no la posición entre los casos completos. Los datos
# imitan a jamovi: la fila 3 está filtrada (los nombres de fila la saltan),
# la fila 2 tiene un valor perdido y un caso atípico plantado está en la
# fila 41 de la hoja (posición 39 entre los casos completos).
# -----------------------------------------------------------------------------

case_data <- function() {
    set.seed(11)
    n <- 60
    x <- stats::rnorm(n)
    y <- 1 + 0.5 * x + stats::rnorm(n, sd = 0.5)
    d <- data.frame(x = x, y = y)
    rownames(d) <- as.character(setdiff(seq_len(n + 1), 3))
    d["2", "x"] <- NA
    d["41", "x"] <- 4
    d["41", "y"] <- -6
    d$g <- factor(rep(c("a", "b", "c"), length.out = n))
    d$count <- as.integer(stats::rpois(n, exp(0.5 + 0.3 * ifelse(is.na(d$x), 0, d$x))))
    d["41", "count"] <- 40L
    d$bin <- factor(ifelse(d$y > 1, "yes", "no"))
    d["41", "bin"] <- "no"
    d$ord <- cut(d$y, c(-Inf, 0.5, 1.5, Inf), labels = c("low", "mid", "high"), ordered_result = TRUE)
    d["41", "ord"] <- "low"
    d$nom <- factor(as.character(d$ord))
    d
}

valid_rows <- function() setdiff(as.character(setdiff(1:61, 3)), "2")

expect_case_numbers <- function(cases, planted = 41) {
    cases <- cases[is.finite(cases)]
    expect_true(planted %in% cases)
    expect_true(all(as.character(cases) %in% valid_rows()))
}

test_that(".al_case_ids() returns the data's row names, and 1..n as fallback", {
    d <- case_data()
    keep <- stats::complete.cases(d)
    expect_equal(AssumptionsLab:::.al_case_ids(d, keep)[39], 41L)
    expect_equal(AssumptionsLab:::.al_case_ids(data.frame(a = 1:3, row.names = c("a", "b", "c"))), 1:3)
})

test_that("regCheck reports spreadsheet row numbers in the table and plot state", {
    res <- AssumptionsLab::regCheck(data = case_data(), dep = "y", covs = "x")
    expect_case_numbers(res$influence$asDF$case)
    expect_equal(res$influence$asDF$case[1], 41)
    st <- res$cooksDPlot$state
    if (!is.null(st$plotData)) st <- st$plotData
    expect_true(41 %in% st$case)
    expect_false(3 %in% st$case)
})

test_that("anovaCheck reports spreadsheet row numbers", {
    res <- AssumptionsLab::anovaCheck(data = case_data(), dep = "y", factors = "g", covs = "x")
    expect_case_numbers(res$influence$asDF$case)
})

test_that("countCheck reports spreadsheet row numbers and drops the complete-case note", {
    res <- AssumptionsLab::countCheck(data = case_data(), dep = "count", covs = "x")
    expect_case_numbers(res$influence$asDF$case)
    expect_equal(res$influencePlot$state$case[39], 41L)
    expect_false(grepl("complete cases", paste(unlist(lapply(res$influence$notes, function(z) z$note)), collapse = " ")))
})

test_that("logCheck reports spreadsheet row numbers", {
    res <- AssumptionsLab::logCheck(data = case_data(), dep = "bin", covs = "x")
    expect_true(all(as.character(res$influence$asDF$case[is.finite(res$influence$asDF$case)]) %in% valid_rows()))
    expect_equal(res$influencePlot$state$case[39], 41L)
})

test_that("ordCheck and multCheck report spreadsheet row numbers", {
    ord <- AssumptionsLab::ordCheck(data = case_data(), dep = "ord", covs = "x")
    expect_case_numbers(ord$influence$asDF$case)
    expect_equal(ord$influencePlot$state$case[39], 41L)
    mult <- AssumptionsLab::multCheck(data = case_data(), dep = "nom", covs = "x")
    expect_case_numbers(mult$influence$asDF$case)
    expect_equal(mult$influencePlot$state$case[39], 41L)
})

# jamovi audit of 1.8.1: Independent Groups, Related Groups and Path
# Analysis also report spreadsheet row numbers.
# ES: auditoría de jamovi de 1.8.1: Grupos independientes, Grupos
# relacionados y Análisis de rutas también informan del número de fila.

test_that("groupCheck reports spreadsheet row numbers in the case diagnostics", {
    res <- AssumptionsLab::groupCheck(data = case_data(), dep = "y", group = "g")
    cases <- res$caseDiagnostics$asDF$case
    expect_true(41 %in% cases)
    expect_true(all(as.character(cases[is.finite(cases)]) %in% as.character(setdiff(1:61, 3))))
})

test_that("relatedCheck reports spreadsheet row numbers in the outliers table", {
    d <- case_data()
    d$y2 <- d$y + stats::rnorm(nrow(d), sd = 0.2)
    res <- AssumptionsLab::relatedCheck(data = d, measures = c("x", "y2"))
    expect_case_numbers(res$outliers$asDF$case)
})

test_that("pathCheck reports spreadsheet row numbers in the outlier table", {
    res <- AssumptionsLab::pathCheck(
        data        = case_data(),
        vars        = c("x", "y"),
        relations   = list(list(i1 = "x", i2 = "y")),
        isFinalized = TRUE
    )
    expect_case_numbers(res$outlierTable$asDF$case)
})
