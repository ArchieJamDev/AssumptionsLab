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
# Compile jamovi/i18n/es.po into inst/i18n/es.json.
# ES: Compila jamovi/i18n/es.po en inst/i18n/es.json.
#
# jmvcore::.() reads inst/i18n/es.json, not the .po. jmvtools::prepare()
# writes it when the module is built with jamovi, but prepare() cannot run
# in CI ("jamovi could not be found"), so a package installed from GitHub
# kept an old es.json (jamovi audit of 1.8.1). Run this script from the
# repository root after editing es.po:
#
#     Rscript data-raw/compile_translations.R
#
# tests/testthat/test-translations.R fails when es.json and es.po differ.
#
# ES: jmvcore::.() lee inst/i18n/es.json, no el .po. jmvtools::prepare()
# lo escribe al compilar el módulo con jamovi, pero prepare() no funciona
# en CI, así que un paquete instalado desde GitHub conservaba un es.json
# viejo (auditoría de jamovi de 1.8.1). Ejecute este script desde la raíz
# del repositorio después de editar es.po. tests/testthat/test-
# translations.R falla si es.json y es.po no coinciden.
# -----------------------------------------------------------------------------

read_po <- function(path) {
    lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
    unquote <- function(x) {
        x <- sub('^[^"]*"', "", x)
        x <- sub('"\\s*$', "", x)
        vapply(x, function(s) eval(parse(text = paste0('"', s, '"'), encoding = "UTF-8")),
               character(1), USE.NAMES = FALSE)
    }
    ids <- character(); strs <- character()
    cur_id <- NULL; cur_str <- NULL; field <- NULL
    flush <- function() {
        if (!is.null(cur_id)) {
            ids <<- c(ids, cur_id)
            strs <<- c(strs, if (is.null(cur_str)) "" else cur_str)
        }
    }
    for (line in lines) {
        if (grepl("^msgid ", line)) {
            flush()
            cur_id <- paste(unquote(line), collapse = ""); cur_str <- NULL; field <- "id"
        } else if (grepl("^msgstr ", line)) {
            cur_str <- paste(unquote(line), collapse = ""); field <- "str"
        } else if (grepl('^\\s*"', line)) {
            if (identical(field, "id")) cur_id <- paste0(cur_id, unquote(line))
            else if (identical(field, "str")) cur_str <- paste0(cur_str, unquote(line))
        }
    }
    flush()
    stats::setNames(strs, ids)
}

compile_po <- function(po = "jamovi/i18n/es.po", out = "inst/i18n/es.json", lang = "es") {
    tr <- read_po(po)
    tr <- tr[nzchar(names(tr)) & nzchar(tr)]
    tr <- tr[sort(names(tr), method = "radix")]
    messages <- c(
        list(list(domain = "messages", lang = lang, plural_forms = "nplurals=2; plural=(n!=1);")),
        lapply(unname(tr), function(s) list(s)))
    # jsonlite cannot write an empty name, so the header entry ("") gets a
    # placeholder that is replaced afterwards.
    # ES: jsonlite no escribe un nombre vacío; la cabecera ("") usa un
    # marcador que se reemplaza después.
    names(messages) <- c("@@header@@", names(tr))
    json <- jsonlite::toJSON(list(domain = "messages", locale_data = list(messages = messages)),
                             auto_unbox = TRUE)
    json <- jsonlite::prettify(json, indent = 4)
    json <- sub('"@@header@@":', '"":', json, fixed = TRUE)
    writeLines(enc2utf8(as.character(json)), out, useBytes = TRUE)
    invisible(tr)
}

if (sys.nframe() == 0L)
    compile_po()
