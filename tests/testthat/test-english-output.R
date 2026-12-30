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
# English results contain no Spanish text.
# ES: Los resultados en inglés no contienen texto en español.
#
# test-translations.R compares es.po with es.json, so it cannot see a string
# that was never wrapped in .() (jamovi audit of 1.8.2). This test runs each
# analysis in English on data that reaches the rows the audit found ("Not
# applicable", repeated-measures ANOVA, influence criteria) and looks for
# Spanish words in the whole printed result, notices included.
# ES: test-translations.R compara es.po con es.json, así que no ve un texto
# que nunca pasó por .() (auditoría de jamovi de la 1.8.2). Esta prueba
# ejecuta cada análisis en inglés con datos que llegan a las filas que señaló
# la auditoría y busca palabras en español en todo el resultado impreso,
# avisos incluidos.
# -----------------------------------------------------------------------------

spanish_pattern <- paste0(
    "No aplicable|No aplica|ANOVA de |res\\. stud\\.|No se pudo|",
    "\\bdebe\\b|\\bmedidas\\b|\\bresiduos\\b|\\bpruebas\\b|\\bdatos\\b|",
    "\\bdiagrama\\b|\\bsugieren\\b|\\bcasos\\b|",
    "\\b[0-9]+ de [0-9]+\\b"
)

expect_english_only <- function(fun, ...) {
    txt <- runAnalysisIn("en", fun, ...)
    hits <- regmatches(txt, gregexpr(spanish_pattern, txt, perl = TRUE))[[1]]
    expect(length(hits) == 0,
           paste("Spanish text in the English results:",
                 paste(unique(hits), collapse = ", ")))
    invisible(txt)
}

set.seed(20261230)
en_data <- data.frame(
    y  = c(rnorm(59), 8),
    x1 = rnorm(60),
    x2 = rnorm(60),
    g  = factor(rep(c("a", "b", "c"), each = 20))
)

test_that("regCheck in English has no Spanish text (not-applicable transformations, influence)", {
    txt <- expect_english_only(AssumptionsLab::regCheck,
        data = en_data, dep = "y", covs = c("x1", "x2"))
    expect_true(grepl("Not applicable", txt, fixed = TRUE))
})

test_that("anovaCheck in English has no Spanish text", {
    expect_english_only(AssumptionsLab::anovaCheck,
        data = en_data, dep = "y", factors = "g")
})

test_that("relatedCheck in English has no Spanish text (three measurements)", {
    set.seed(1)
    base <- rnorm(60)
    rel <- data.frame(t1 = base + rnorm(60), t2 = base + rnorm(60),
                      t3 = base + rnorm(60))
    txt <- expect_english_only(AssumptionsLab::relatedCheck,
        data = rel, measures = c("t1", "t2", "t3"))
    expect_true(grepl("Repeated-measures ANOVA", txt, fixed = TRUE))
})

test_that("pathCheck in English has no Spanish text", {
    expect_english_only(AssumptionsLab::pathCheck,
        data = en_data, vars = c("y", "x1", "x2"),
        relations = list(list(i1 = "x1", i2 = "y"), list(i1 = "x2", i2 = "y")),
        isFinalized = TRUE)
})

test_that("timeCheck in English has no Spanish text", {
    set.seed(20261232)
    ts_data <- data.frame(a = cumsum(rnorm(80)), b = cumsum(rnorm(80)),
                          z = rnorm(80))
    expect_english_only(AssumptionsLab::timeCheck,
        data = ts_data, series = c("a", "b"), exogenous = "z", model = "ets")
})
