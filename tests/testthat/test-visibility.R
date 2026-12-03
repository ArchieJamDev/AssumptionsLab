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
# Visibility declared in .r.yaml (jamovi audit of 1.8.0): Count's plots and
# the guides of Count and Group follow their options without R-side
# setVisible() calls.
# ES: Visibilidad declarada en .r.yaml (auditoría de jamovi de 1.8.0): los
# gráficos de Count y las guías de Count y Group siguen sus opciones
# sin llamadas a setVisible() desde R.
# -----------------------------------------------------------------------------

guide_items <- function(res) {
    Filter(function(item) identical(item$name, "intro") || grepl("Guide$", item$name), res$items)
}

test_that("countCheck plot visibility follows showPlots and each area option", {
    set.seed(3)
    d <- data.frame(x = stats::rnorm(80))
    d$y <- stats::rpois(80, exp(0.5 + 0.4 * d$x))
    res <- AssumptionsLab::countCheck(data = d, dep = "y", covs = "x", showPlots = TRUE,
                                      dispShowPlots = FALSE)
    expect_false(res$meanVariancePlot$visible)
    expect_true(res$influencePlot$visible)
    off <- AssumptionsLab::countCheck(data = d, dep = "y", covs = "x", showPlots = FALSE)
    expect_false(off$influencePlot$visible)
    expect_false(off$residualPlot$visible)
})

test_that("showGuides = FALSE hides every guide in Count and Group", {
    set.seed(4)
    d <- data.frame(x = stats::rnorm(80), g = factor(rep(c("a", "b"), 40)))
    d$y <- stats::rpois(80, exp(0.5 + 0.4 * d$x))
    d$m <- 0.5 * d$x + stats::rnorm(80)
    d$z <- 0.5 * d$m + stats::rnorm(80)
    count <- AssumptionsLab::countCheck(data = d, dep = "y", covs = "x", showGuides = FALSE)
    group <- AssumptionsLab::groupCheck(data = d, dep = "x", group = "g", showGuides = FALSE,
                                        showDistributionPlot = TRUE)
    for (res in list(count, group))
        for (item in guide_items(res))
            expect_false(item$visible, info = item$name)
    on <- AssumptionsLab::groupCheck(data = d, dep = "x", group = "g", showDistributionPlot = TRUE)
    expect_true(on$distributionPlotGuide$visible)
})
