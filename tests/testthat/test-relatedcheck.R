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
# relatedCheck edge-case tests.
# ES: Pruebas de casos límite de relatedCheck.
#
# relatedCheck evaluates paired/repeated-measures comparisons across two or
# more related numeric variables (measures). The module already guards on
# "fewer than two measures selected" and "fewer than three complete cases"
# with an explanatory intro message; these tests confirm those guards still
# fire under pathological input, and that everything downstream of them
# (normality, symmetry, sphericity for k >= 3, correlation comparisons)
# tolerates degenerate columns without an uncaught R error.
#
# ES: relatedCheck evalúa comparaciones pareadas/de medidas repetidas entre
# dos o más variables numéricas relacionadas (measures). El módulo ya
# protege contra "menos de dos medidas seleccionadas" y "menos de tres casos
# completos" con un mensaje explicativo en la introducción; estas pruebas
# confirman que esas protecciones siguen activándose ante entradas
# patológicas, y que todo lo que ocurre después de ellas (normalidad,
# simetría, esfericidad para k >= 3, comparaciones de correlación) tolera
# columnas degeneradas sin un error no controlado de R.
# -----------------------------------------------------------------------------

test_that("relatedCheck tolerates accented and symbol variable names", {

    data <- edgeSpecialNameData()

    expect_no_error(
        AssumptionsLab::relatedCheck(
            data     = data,
            measures = c("niño_años", "café ± más")
        )
    )
})

test_that("relatedCheck rejects a single-row data set (too few complete cases)", {

    data <- edgeSingleRowData()

    expect_error(
        AssumptionsLab::relatedCheck(
            data     = data,
            measures = c("dep", "outcome")
        )
    )
})

test_that("relatedCheck rejects when a measure is entirely NA (0 complete cases)", {

    data <- edgeAllNaData("outcome")

    expect_error(
        AssumptionsLab::relatedCheck(
            data     = data,
            measures = c("dep", "outcome")
        )
    )
})

test_that("relatedCheck tolerates a zero-variance measure", {

    data <- edgeConstantData("outcome")

    expect_no_error(
        AssumptionsLab::relatedCheck(
            data     = data,
            measures = c("dep", "outcome")
        )
    )
})

test_that("relatedCheck tolerates three or more related measures (sphericity path)", {

    data <- edgeBaseData()

    expect_no_error(
        AssumptionsLab::relatedCheck(
            data     = data,
            measures = c("dep", "outcome", "cov1")
        )
    )
})

test_that("relatedCheck returns quietly (no error) when only one measure is selected", {

    data <- edgeBaseData()

    expect_no_error(
        AssumptionsLab::relatedCheck(
            data     = data,
            measures = "dep"
        )
    )
})

# -----------------------------------------------------------------------------
# Mauchly's test matches stats::mauchly.test(). Before 1.8.3 the Helmert
# contrasts were not normalised, so W was about 0.75 for three measurements
# even under perfect sphericity and the test almost always rejected.
# ES: La prueba de Mauchly coincide con stats::mauchly.test(). Antes de la
# 1.8.3 los contrastes de Helmert no estaban normalizados, así que W rondaba
# 0.75 con tres mediciones aun con esfericidad perfecta y la prueba casi
# siempre rechazaba.
# -----------------------------------------------------------------------------
test_that("relatedCheck's Mauchly test matches stats::mauchly.test()", {
    for (k in 3:4) {
        set.seed(20261230 + k)
        base <- rnorm(60)
        rel <- as.data.frame(sapply(seq_len(k), function(j) base + rnorm(60, sd = j / 2)))
        names(rel) <- paste0("t", seq_len(k))
        ref <- stats::mauchly.test(lm(as.matrix(rel) ~ 1), X = ~1)

        res <- AssumptionsLab::relatedCheck(data = rel, measures = names(rel))
        sph <- res$sphericity$asDF
        row <- sph[grepl("Mauchly", sph$diagnostic), , drop = FALSE]
        expect_equal(as.numeric(row$value[1]), unname(ref$statistic), tolerance = 1e-6)
        expect_equal(as.numeric(row$p[1]), ref$p.value, tolerance = 1e-6)
    }
})
