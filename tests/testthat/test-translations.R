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
# Compiled translations (jamovi audit of 1.8.1): jmvcore::.() reads
# inst/i18n/es.json, so it must hold every entry of jamovi/i18n/es.po.
# Regenerate it with `Rscript data-raw/compile_translations.R`.
# ES: Traducciones compiladas (auditoría de jamovi de 1.8.1):
# jmvcore::.() lee inst/i18n/es.json, que debe tener cada entrada de
# jamovi/i18n/es.po. Se regenera con
# `Rscript data-raw/compile_translations.R`.
# -----------------------------------------------------------------------------

repo_file <- function(...) {
    for (root in c("../..", "../../..", "."))
        if (file.exists(file.path(root, ...))) return(file.path(root, ...))
    NULL
}

installed_es_json <- function() {
    path <- system.file("i18n", "es.json", package = "AssumptionsLab")
    if (!nzchar(path)) path <- repo_file("inst", "i18n", "es.json")
    path
}

test_that("inst/i18n/es.json matches jamovi/i18n/es.po", {
    po_path <- repo_file("jamovi", "i18n", "es.po")
    script <- repo_file("data-raw", "compile_translations.R")
    json_path <- installed_es_json()
    skip_if(is.null(po_path) || is.null(script) || is.null(json_path),
            "es.po, the compile script or es.json is not available")
    skip_if_not_installed("jsonlite")

    env <- new.env()
    sys.source(script, envir = env)
    po <- env$read_po(po_path)
    po <- po[nzchar(names(po)) & nzchar(po)]

    json <- jsonlite::fromJSON(json_path, simplifyVector = FALSE)
    msgs <- json$locale_data$messages
    msgs <- msgs[nzchar(names(msgs))]
    compiled <- vapply(msgs, function(x) x[[1]], character(1))

    expect_setequal(names(compiled), names(po))
    common <- intersect(names(po), names(compiled))
    expect_identical(unname(compiled[common]), unname(po[common]))
})

test_that("a recently changed string is translated in es.json", {
    json_path <- installed_es_json()
    skip_if(is.null(json_path), "es.json is not available")
    skip_if_not_installed("jsonlite")
    msgs <- jsonlite::fromJSON(json_path, simplifyVector = FALSE)$locale_data$messages
    expect_identical(msgs[["Assumption check for simple and multiple regression"]][[1]],
                     "Revisión de supuestos para regresión simple y múltiple")
    expect_null(msgs[["Assumption check for simple &amp; multiple regression"]])
})
