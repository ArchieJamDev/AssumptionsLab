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
# Shared, purely structural helpers used across module .b.R files.
#
# This file holds ONLY code that was already byte-for-byte or behaviorally
# identical across two or more modules (verified before merging, per the
# AssumptionsLab de-duplication mapping). It does not change any threshold,
# color, axis, edge-case handling, or narrative text that existed before the
# merge. Narrative/interpretation text stays in texts.R and in each module's
# own .b.R file; this file is compute/translation plumbing only.
#
# ES: Helpers compartidos y puramente estructurales, usados por varios
# archivos .b.R de módulos.
#
# ES: Este archivo contiene SOLO código que ya era idéntico, en bytes o en
# comportamiento, entre dos o más módulos (verificado antes de fusionar,
# según el mapeo de duplicación de AssumptionsLab). No cambia ningún umbral,
# color, eje, manejo de casos borde, ni texto narrativo que existiera antes
# de la fusión. El texto narrativo/interpretativo se queda en texts.R y en
# el propio archivo .b.R de cada módulo; este archivo es solo plomería de
# cómputo/traducción.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .al_lang()
#
# Input: options - self$options of the running analysis.
# Output: an environment with `tr`, the translator of this run (jamovi's
#   Options$translate(), which uses the language jamovi sends with every
#   run), and `texts`, the translated text table (texts.R), built on first
#   use by .al_text().
#
# Report strings are English text inside jamovi's `.()` so the jamovi
# compiler extracts them into jamovi/i18n/es.po. Inside analysis methods and
# helpers `.` is bound to `lang$tr` (`. <- lang$tr`), because a helper has
# no `self` for jmvcore's own `.()` to find. A new `lang` is made at every
# run, so nothing is cached across runs: jmvcore creates a fresh translator
# for each analysis instance, so a change of jamovi's language reaches the
# next run (jmvcore 2.7.38, Options$translate()). This replaces the
# per-analysis Report Language option (`reportLang`) and the bilingual
# `.al_tr(lang, en, es)` selector that AssumptionsLab used until 1.6.0.
#
# ES: Los textos del informe son texto en inglés dentro de `.()` para que
# el compilador de jamovi los extraiga a jamovi/i18n/es.po. En los métodos y
# helpers `.` se enlaza a `lang$tr`, porque un helper no tiene `self` para
# que lo encuentre el `.()` de jmvcore. Se crea un `lang` nuevo en cada
# ejecución, así que nada queda guardado entre ejecuciones: jmvcore crea un
# traductor nuevo por cada instancia del análisis, de modo que un cambio de
# idioma en jamovi llega a la siguiente ejecución (jmvcore 2.7.38,
# Options$translate()). Esto reemplaza la opción Report Language
# (`reportLang`) de cada análisis y el selector bilingüe
# `.al_tr(lang, en, es)` que AssumptionsLab usó hasta la 1.6.0.
# -----------------------------------------------------------------------------
.al_lang <- function(options) {
    lang <- new.env(parent = emptyenv())
    lang$tr <- function(text) {
        if (is.null(text) || length(text) != 1 || is.na(text) || !nzchar(text))
            return(text)
        tryCatch(options$translate(text), error = function(e) text)
    }
    lang$texts <- NULL
    lang
}

# -----------------------------------------------------------------------------
# .al_bptest()
#
# Input: fit - a fitted model object accepted by lmtest::bptest() (e.g. an lm
#   object).
# Output: the htest object returned by lmtest::bptest(fit), unchanged; NULL if
#   the call errors (e.g. package unavailable, model not applicable).
#
# Thin, behavior-preserving wrapper. Both pathCheck and regCheck called
# `tryCatch(lmtest::bptest(fit), error = function(e) NULL)` independently and
# then read `$statistic`, `$parameter`, `$p.value` off the result in their own
# (differently formatted) ways downstream. Only the error-handled call itself
# is centralized here; each module keeps extracting fields and building its
# own result-table row exactly as before.
#
# ES: Envoltorio delgado que preserva el comportamiento. Tanto pathCheck como
# regCheck llamaban por separado
# `tryCatch(lmtest::bptest(fit), error = function(e) NULL)` y luego leían
# `$statistic`, `$parameter`, `$p.value` del resultado cada uno a su manera
# (con formato distinto) más abajo. Acá se centraliza solo la llamada con
# manejo de error; cada módulo sigue extrayendo los campos y armando su
# propia fila de tabla de resultados exactamente como antes.
# -----------------------------------------------------------------------------
.al_bptest <- function(fit) {
    tryCatch(lmtest::bptest(fit), error = function(e) NULL)
}

# -----------------------------------------------------------------------------
# .al_html_escape()
#
# Input: x - a character vector (or coercible to one).
# Output: x with &, <, >, " replaced by their HTML entities.
#
# Byte-identical across all 7 modules that had their own local copy
# (anovaCheck, groupCheck, logCheck, pathCheck, regCheck, relatedCheck,
# timeCheck) before this merge - a direct, zero-risk consolidation.
#
# ES: Idéntica byte a byte en los 7 módulos que tenían su propia copia local
# antes de esta fusión - una consolidación directa y de riesgo cero.
# -----------------------------------------------------------------------------
.al_html_escape <- function(x) {
    x <- as.character(x)
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x <- gsub('"', "&quot;", x, fixed = TRUE)
    x
}

# -----------------------------------------------------------------------------
# .al_html_block()
#
# Input: title - optional heading text (already translated), or NULL/""
#   to omit it; text - a character vector of already-translated fragments
#   (each element becomes its own paragraph when paragraphs = TRUE, or all
#   elements are joined with a space into one paragraph when
#   paragraphs = FALSE); paragraphs - see above; escape - if TRUE (default),
#   each fragment is HTML-escaped before insertion; pass FALSE only when the
#   caller has already built trusted inline markup (e.g. "<b>...</b>"
#   labels) with any dynamic values pre-escaped itself; raw - if TRUE, text
#   is treated as ALREADY-COMPLETE HTML (e.g. the output of
#   .al_html_list()) and is inserted as-is, with no <p> wrapping and no
#   escaping, regardless of the paragraphs/escape arguments.
# Output: an HTML string: a <div> (justified, page-break-safe) containing an
#   optional <h3> title and the assembled body.
#
# This consolidates what were 3 independently-evolved implementations
# across 6 modules (pathCheck, regCheck, logCheck, timeCheck used one
# variant without justification; groupCheck had the same variant but WITH
# `text-align: justify` already correctly added; relatedCheck used a third,
# differently-structured variant, also without justification). This merged
# version keeps groupCheck's justification (the only one that already had
# it - verified correct against its rendered output) and logCheck's escape
# parameter (the only module that needed it). No threshold, color, or
# narrative text changes - purely the HTML-assembly plumbing.
#
# ES: Esto consolida lo que eran 3 implementaciones evolucionadas por
# separado en 6 módulos (pathCheck, regCheck, logCheck, timeCheck usaban
# una variante sin justificar; groupCheck tenía la misma variante pero YA
# con `text-align: justify` agregado correctamente; relatedCheck usaba una
# tercera variante, estructurada distinto, también sin justificar). Esta
# versión fusionada conserva la justificación de groupCheck (la única que
# ya la tenía - verificada contra su salida renderizada) y el parámetro
# escape de logCheck (el único módulo que lo necesitaba). Sin cambios de
# umbral, color, ni texto narrativo - solo plomería de ensamblado HTML.
# -----------------------------------------------------------------------------
.al_html_block <- function(title = NULL, text, paragraphs = TRUE, escape = TRUE, raw = FALSE) {

    if (isTRUE(raw)) {
        body <- paste(text, collapse = "\n")
    } else {
        parts <- .al_clean_text(text)

        if (length(parts) == 0)
            return("")

        p_style <- "margin: 0.15em 0 0.65em 0; line-height: 1.40;"
        maybe_escape <- if (isTRUE(escape)) .al_html_escape else identity

        if (isTRUE(paragraphs)) {
            body <- paste0(
                "<p style=\"", p_style, "\">",
                maybe_escape(parts),
                "</p>",
                collapse = "\n"
            )
        } else {
            body <- paste0(
                "<p style=\"", p_style, "\">",
                maybe_escape(paste(parts, collapse = " ")),
                "</p>"
            )
        }
    }

    if (nzchar(body) == FALSE)
        return("")

    h_style <- "margin: 0.55em 0 0.50em 0; line-height: 1.25;"
    div_style <- paste(
        "max-width: 7.25in;",
        "width: 100%;",
        "box-sizing: border-box; text-align: justify;"
    )

    if (!is.null(title) && nzchar(title)) {
        body <- paste0(
            "<h3 style=\"", h_style, "\">",
            .al_html_escape(title),
            "</h3>\n",
            body
        )
    }

    paste0("<div style=\"", div_style, "\">\n", body, "\n</div>")
}

# -----------------------------------------------------------------------------
# .al_html_list()
#
# Input: items - a character vector of already-translated list items, WITHOUT
#   any leading "- " marker (the marker is drawn by the <li> itself);
#   ordered - FALSE (default) for a bulleted <ul>, TRUE for a numbered <ol>;
#   escape - if TRUE (default), each item is HTML-escaped.
# Output: a complete, justified <ul>/<ol> HTML string, or "" if items is
#   empty after cleaning. Pass the result to .al_html_block(..., raw = TRUE)
#   to add a title/wrapper around it.
#
# Before this function existed, every "Brief guide" bullet list in the
# suite was built by prefixing each translated sentence with a literal
# "- " and feeding the joined text through block96()/html_block() as plain
# prose. Those two functions independently trimmed and rejoined the text,
# which discarded the line breaks between items - so what was meant to be
# a list rendered as a single undifferentiated paragraph with hyphens
# embedded mid-sentence. This function replaces that pattern with a real
# HTML list, with each item as its own justified <li>.
#
# ES: Antes de que existiera esta función, cada lista con viñetas de "Brief
# guide" en la suite se armaba prefijando cada oración traducida con un
# "- " literal y pasando el texto unido por block96()/html_block() como
# prosa plana. Esas dos funciones recortaban y volvían a unir el texto por
# separado, lo cual descartaba los saltos de línea entre ítems - así que lo
# que debía ser una lista se renderizaba como un único párrafo
# indiferenciado con guiones incrustados a mitad de oración. Esta función
# reemplaza ese patrón por una lista HTML real, con cada ítem como su
# propio <li> justificado.
# -----------------------------------------------------------------------------
.al_html_list <- function(items, ordered = FALSE, escape = TRUE) {
    parts <- .al_clean_text(items)

    if (length(parts) == 0)
        return("")

    maybe_escape <- if (isTRUE(escape)) .al_html_escape else identity

    tag <- if (isTRUE(ordered)) "ol" else "ul"
    li_style <- "margin: 0 0 0.30em 0; line-height: 1.40; text-align: justify;"
    list_style <- "margin: 0.15em 0 0.65em 0; padding-left: 1.35em;"

    items_html <- paste0(
        "<li style=\"", li_style, "\">",
        maybe_escape(parts),
        "</li>",
        collapse = "\n"
    )

    paste0("<", tag, " style=\"", list_style, "\">\n", items_html, "\n</", tag, ">")
}

# -----------------------------------------------------------------------------
# .al_qname() / .al_strip_qname() / .al_add_row()
#
# .al_qname(x): backtick-quotes a variable name before it goes into a
# formula string. Without this, a predictor name containing a space or
# another character that isn't valid in a bare R identifier (common in
# jamovi datasets, e.g. imported from spreadsheet column headers) breaks
# as.formula()'s parser - this was reported as a real crash by jamovi's own
# module review (Sep 2026). Byte-identical in every module that had it
# (logCheck/ordCheck/multCheck/anovaCheck/regCheck), each as a local
# closure; consolidated here per finding #10 of that same review (a helper
# re-declared identically in every file is exactly how the formula-crash
# bug went unnoticed in the first place - one file's copy simply didn't
# exist). pathCheck built the same backtick-wrapping inline at its two
# as.formula() call sites instead of via a qname()-shaped helper; those are
# now routed through this function too, closing the same gap before it had
# a chance to drift.
#
# .al_strip_qname(x): the inverse, for display only - strips the backticks
# qname() added back off a name pulled from a fitted model (e.g.
# rownames(coef_table)), so the report shows the plain variable name.
# Previously only logCheck had this (the only module that needed to display
# a backtick-quoted coefficient name back to the user); kept available here
# for any future module that needs the same round-trip.
#
# .al_add_row(table, key, values): thin wrapper around Table$addRow(rowKey=,
# values=) - saves retyping the argument names at every call site. Byte-
# identical in logCheck/ordCheck/multCheck; every other module's row-adding
# needs grew a `reason`/`footnote` parameter during the Category B error-
# handling work (push_diag/add_homo/add_multi/...) and stayed genuinely
# module-specific, so only the plain 3-argument shape is consolidated here.
#
# ES: .al_qname(x): cita con comillas invertidas un nombre de variable
# antes de usarlo en una cadena de fórmula. Sin esto, un predictor con
# espacio u otro carácter no válido en un identificador de R (común en
# datasets de jamovi importados de encabezados de hoja de cálculo) rompe el
# parser de as.formula() - esto se reportó como un choque real en la
# revisión oficial del módulo por parte de jamovi (sep. 2026). Idéntica
# byte a byte en cada módulo que la tenía (logCheck/ordCheck/multCheck/
# anovaCheck/regCheck), cada una como closure local; consolidada acá según
# el hallazgo #10 de esa misma revisión (un ayudante redeclarado idéntico
# en cada archivo es exactamente cómo el bug de choque por fórmula pasó
# desapercibido en primer lugar - a un archivo simplemente le faltaba la
# copia). pathCheck construía el mismo entrecomillado con backticks en
# línea en sus dos puntos de llamada a as.formula() en vez de vía un
# ayudante con la forma de qname(); ahora también pasan por esta función,
# cerrando la misma brecha antes de que tuviera oportunidad de divergir.
#
# .al_strip_qname(x): la inversa, solo para mostrar - quita las comillas
# invertidas que agregó qname() de un nombre extraído de un modelo ajustado
# (p. ej. rownames(coef_table)), para que el informe muestre el nombre de
# variable simple. Antes solo logCheck la tenía (el único módulo que
# necesitaba mostrarle de vuelta al usuario un nombre de coeficiente citado
# con backticks); queda disponible acá para cualquier módulo futuro que
# necesite el mismo ida y vuelta.
#
# .al_add_row(table, key, values): envoltorio delgado sobre
# Table$addRow(rowKey=, values=) - evita retipear los nombres de argumento
# en cada punto de llamada. Idéntica byte a byte en logCheck/ordCheck/
# multCheck; en cada otro módulo la necesidad de agregar filas creció un
# parámetro reason/footnote durante el trabajo de manejo de errores de
# Categoría B (push_diag/add_homo/add_multi/...) y quedó genuinamente
# específica de cada módulo, así que acá solo se consolida la forma simple
# de 3 argumentos.
# -----------------------------------------------------------------------------
.al_qname <- function(x) {
    paste0("`", gsub("`", "", x), "`")
}

.al_strip_qname <- function(x) gsub("^`|`$", "", x)

# .al_design_matrix(predictors, data): predictor design matrix for the VIF
# block, built with the intercept (so a factor gets k - 1 treatment dummies)
# and returned without the intercept column. NULL if it cannot be built.
# ES: matriz de diseño de los predictores para el bloque de VIF, construida
# con intercepto (un factor da k - 1 dummies) y devuelta sin esa columna.
.al_design_matrix <- function(predictors, data) {
    design_formula <- stats::as.formula(paste("~", paste(.al_qname(predictors), collapse = " + ")))
    design_mat <- tryCatch(stats::model.matrix(design_formula, data = data), error = function(e) NULL)
    if (is.null(design_mat)) return(NULL)
    design_mat[, colnames(design_mat) != "(Intercept)", drop = FALSE]
}

# -----------------------------------------------------------------------------
# .al_init_rows() / .al_add_row()
#
# Rows whose keys are known from the options alone are laid out in .init()
# with .al_init_rows() (with their label cells, when those do not depend on
# the data), so the table shows its final shape before .run() computes
# anything. .run() then fills every row with .al_add_row(), which calls
# setRow() for a row that .init() already created and addRow() for one that
# only the data can tell (an outlying case, a factor level...). Rows keep
# the order in which they were created.
# ES: Las filas cuyas claves se conocen solo con las opciones se crean en
# .init() con .al_init_rows() (con sus celdas de etiqueta, cuando no dependen
# de los datos), así la tabla muestra su forma final antes de que .run()
# calcule nada. .run() rellena cada fila con .al_add_row(), que usa setRow()
# para una fila que .init() ya creó y addRow() para una que solo los datos
# pueden decir (un caso atípico, un nivel de un factor...). Las filas
# conservan el orden en que se crearon.
# -----------------------------------------------------------------------------
.al_has_row <- function(table, key) {
    keys <- tryCatch(table$rowKeys, error = function(e) list())
    length(keys) > 0 && isTRUE(key %in% keys)
}

.al_init_rows <- function(table, keys, values = NULL) {
    if (is.null(table))
        return(invisible(NULL))
    for (i in seq_along(keys)) {
        key <- keys[[i]]
        if (.al_has_row(table, key))
            next()
        row_values <- if (is.null(values)) list() else values[[i]]
        table$addRow(rowKey = key, values = row_values)
    }
    invisible(NULL)
}

# The residual-normality battery every module reports, in its table order:
# test label and statistic symbol, for laying out its rows in .init().
# ES: La batería de normalidad que reporta cada módulo, en el orden de su
# tabla: etiqueta de la prueba y símbolo del estadístico, para crear sus
# filas en .init().
.al_norm_battery_labels <- function(.) {
    list(
        list(test = "Shapiro-Wilk", statistic = "W"),
        list(test = .("Lilliefors (corrected K-S)"), statistic = "D"),
        list(test = "Anderson-Darling", statistic = "A²"),
        list(test = "Cram\u00e9r-von Mises", statistic = "W²"),
        list(test = "Shapiro-Francia", statistic = "W'"),
        list(test = .("Pearson chi-square"), statistic = "P"),
        list(test = "Jarque-Bera", statistic = "JB"),
        list(test = .("Skewness test"), statistic = "z"),
        list(test = .("Kurtosis test"), statistic = "z")
    )
}

.al_safe_key <- function(x) {
    x <- gsub("[^A-Za-z0-9_]+", "_", x)
    gsub("_+", "_", x)
}

.al_add_row <- function(table, key, values) {
    if (.al_has_row(table, key))
        table$setRow(rowKey = key, values = values)
    else
        table$addRow(rowKey = key, values = values)
}

# -----------------------------------------------------------------------------
# .al_nortest_battery()
#
# Input: x - a numeric vector already filtered to finite/non-NA values (the
#   caller's own residual or difference vector, exactly as it was passed to
#   each individual nortest:: call before this merge).
# Output: a named list with 5 elements - li, ad, cvm, sf, pt - each either the
#   htest object returned by the corresponding nortest:: function, or NULL if
#   that call errored. Field names match the local variable names every
#   calling module already used (li/ad/cvm/sf/pt), so callers can destructure
#   with `li <- b$li; ad <- b$ad; ...` and keep every downstream line (row
#   building, NA fallback, narrative text) completely unchanged.
#
# These 5 calls - Lilliefors, Anderson-Darling, Cramér-von Mises,
# Shapiro-Francia, Pearson chi-square - were verified byte-identical (same
# tryCatch/error-handling shape, no per-module guard condition) across
# anovaCheck, groupCheck, pathCheck, regCheck, and relatedCheck. Unlike
# Shapiro-Wilk and the manual Jarque-Bera/skewness/kurtosis formulas (which
# have a real guard-condition split between modules - see the mapping notes
# - and are intentionally NOT included here), these 5 have no divergence to
# reconcile, so consolidating them changes nothing about what gets computed.
#
# ES: Estas 5 llamadas - Lilliefors, Anderson-Darling, Cramér-von Mises,
# Shapiro-Francia, Pearson chi-cuadrado - se verificaron idénticas byte a
# byte (mismo manejo de tryCatch/error, sin ninguna guarda propia por
# módulo) en anovaCheck, groupCheck, pathCheck, regCheck y relatedCheck. A
# diferencia de Shapiro-Wilk y las fórmulas manuales de Jarque-Bera/
# asimetría/curtosis (que sí tienen una división real de guardas entre
# módulos - ver notas de mapeo - y quedan deliberadamente FUERA de acá),
# estas 5 no tienen ninguna divergencia que reconciliar, así que
# consolidarlas no cambia nada de lo que se calcula.
# -----------------------------------------------------------------------------
# Minimum-n requirements below are the `nortest` package's own hard
# constraints, confirmed empirically (not a style choice): lillie.test needs
# n>4, ad.test/cvm.test need n>7, sf.test needs 5<=n<=5000. A failure here is
# therefore almost always explained by sample size or a constant vector
# (lillie/ad/cvm error outright on a zero-variance x with a cryptic
# "missing value where TRUE/FALSE needed"; sf.test instead returns
# W=NA/p=NA without erroring at all - the same non-throwing "soft failure"
# gotcha as timeCheck's tseries tests, so a result is only accepted when
# its p-value is actually non-NA, not merely non-NULL).
# ES: Los requisitos mínimos de n de abajo son restricciones propias del
# paquete `nortest`, confirmadas empíricamente (no una elección de estilo):
# lillie.test exige n>4, ad.test/cvm.test exigen n>7, sf.test exige
# 5<=n<=5000. Un fallo aquí casi siempre se explica por el tamaño de
# muestra o un vector constante (lillie/ad/cvm fallan directamente con un
# vector de varianza cero, con un críptico "missing value where TRUE/FALSE
# is needed"; sf.test en cambio devuelve W=NA/p=NA sin fallar en absoluto -
# el mismo "fallo blando" sin lanzar error que en las pruebas de tseries de
# timeCheck, así que un resultado solo se acepta cuando su p-valor es
# realmente distinto de NA, no solo por no ser NULL).
.al_nortest_battery <- function(x) {
    n <- length(x)
    sx <- stats::sd(x, na.rm = TRUE)
    no_variation <- !is.finite(sx) || sx == 0

    run_one <- function(fit_fun, min_n, max_n = Inf) {
        if (n < min_n)
            return(list(result = NULL, reason = "n_too_small", min_n = min_n))
        if (n > max_n)
            return(list(result = NULL, reason = "n_too_large", min_n = max_n))
        if (no_variation)
            return(list(result = NULL, reason = "no_variation", min_n = NA))

        res <- tryCatch(fit_fun(), error = function(e) NULL)
        if (!is.null(res) && !is.na(res$p.value))
            list(result = res, reason = NULL, min_n = NA)
        else
            list(result = NULL, reason = "generic", min_n = NA)
    }

    li  <- run_one(function() nortest::lillie.test(x), min_n = 5)
    ad  <- run_one(function() nortest::ad.test(x), min_n = 8)
    cvm <- run_one(function() nortest::cvm.test(x), min_n = 8)
    sf  <- run_one(function() nortest::sf.test(x), min_n = 5, max_n = 5000)
    pt  <- run_one(function() nortest::pearson.test(x), min_n = 1)

    list(
        li = li$result, ad = ad$result, cvm = cvm$result, sf = sf$result, pt = pt$result,
        reasons = list(li = li, ad = ad, cvm = cvm, sf = sf, pt = pt)
    )
}

# -----------------------------------------------------------------------------
# .al_norm_reason_text()
#
# Input: info - one element of a battery's $reasons list (a
#   list(reason=, min_n=), or NULL if the test succeeded); . - the
#   translator of the run (`lang$tr`, see .al_lang()).
# Output: NULL if the test succeeded (info$reason is NULL), otherwise a
#   translated, test-agnostic explanation string ready to attach as a table
#   footnote via addFootnote().
#
# Shared translator for the reason codes .al_nortest_battery() and
# .al_norm_core_battery() return, so the five modules that call either
# battery do not each re-implement the same switch().
#
# ES: Traductor compartido para los códigos de razón que devuelven
# .al_nortest_battery() y .al_norm_core_battery(), para que los cinco
# módulos que llaman a cualquiera de las dos no reimplementen cada uno el
# mismo switch().
# -----------------------------------------------------------------------------
.al_norm_reason_text <- function(info, .) {
    if (is.null(info) || is.null(info$reason))
        return(NULL)

    switch(info$reason,
        n_too_small = jmvcore::format(.("Could not be computed - fewer than {minN} valid observations."), minN = info$min_n),
        n_too_large = jmvcore::format(.("Could not be computed - more than {minN} observations (outside this test's valid range)."), minN = info$min_n),
        no_variation = .("Could not be computed - the data have no variation (they are constant)."),
        .("Could not be computed for this data.")
    )
}

# -----------------------------------------------------------------------------
# .al_norm_core_battery()
#
# Input: x - a numeric vector already filtered to finite/non-NA values.
# Output: a named list with 4 elements:
#   sw   - the htest object from stats::shapiro.test(x), or NULL if the guard
#          below fails or the call errors;
#   jb   - list(value=, p=) for the manual Jarque-Bera statistic, or NULL;
#   skew - list(value=, p=) for the manual skewness z-test, or NULL;
#   kurt - list(value=, p=) for the manual kurtosis z-test, or NULL.
#
# Guard adopted as the suite-wide standard (Archie's decision, Aug 2026,
# refined after checking the technical basis for each threshold):
#   - Shapiro-Wilk requires 3 <= n <= 5000 (the documented valid range of
#     Royston's algorithm as implemented by stats::shapiro.test - not a
#     choice, a hard constraint of the function itself) AND sd(x) > 0.
#   - Jarque-Bera and the skewness z-test require n >= 8 AND sd(x) > 0.
#   - The kurtosis z-test requires n >= 20 AND sd(x) > 0 - a STRICTER,
#     SEPARATE threshold from skewness/JB. This is not arbitrary: the
#     skewness and kurtosis z-approximations (z = skew/sqrt(6/n),
#     z = (kurt-3)/sqrt(24/n)) converge to standard normal at different
#     rates, and the kurtosis estimator's convergence is documented as
#     markedly slower (Urzua, 1996, discussing why the original
#     Jarque-Bera statistic performs poorly in small/medium samples;
#     the n>8 / n>20 split specifically for the skewness vs. kurtosis
#     z-tests is documented in D'Agostino-style treatments, e.g. Real
#     Statistics Using Excel's exposition of the D'Agostino skewness and
#     kurtosis tests). relatedCheck's original jb_test_approx()/
#     skew_test_approx() (n>=8) and kurt_test_approx() (n>=20) already
#     had this split correct; groupCheck's uniform n>=8 for all three
#     (correct for JB/skewness, too lenient for kurtosis specifically)
#     and anovaCheck/regCheck/pathCheck's complete absence of any sd>0
#     guard are the two things this consolidation corrects, matching
#     everything to relatedCheck's originally-correct design.
#
# ES: Guarda adoptada como estándar de la suite (decisión de Archie,
# agosto 2026, refinada tras verificar la base técnica de cada umbral):
# Shapiro-Wilk exige 3 <= n <= 5000 (rango de validez documentado del
# algoritmo de Royston tal como lo implementa stats::shapiro.test - no es
# una elección, es una restricción dura de la función) Y sd(x) > 0;
# Jarque-Bera y la prueba z de asimetría exigen n >= 8 Y sd(x) > 0; la
# prueba z de curtosis exige n >= 20 Y sd(x) > 0 - un umbral MÁS
# ESTRICTO y SEPARADO del de asimetría, porque la aproximación normal de
# la curtosis converge mucho más lento (Urzúa, 1996; el corte n>8/n>20
# específico para asimetría vs. curtosis está documentado en
# tratamientos estilo D'Agostino, p. ej. Real Statistics Using Excel).
# relatedCheck ya tenía este corte correcto en sus propios closures;
# groupCheck (n>=8 parejo para las tres, correcto para JB/asimetría pero
# laxo para curtosis) y anovaCheck/regCheck/pathCheck (sin ninguna
# guarda de sd>0) son lo que esta consolidación corrige, alineando todo
# al diseño que relatedCheck ya tenía bien.
# -----------------------------------------------------------------------------
.al_norm_core_battery <- function(x) {
    n <- length(x)
    sx <- stats::sd(x)
    valid_sd <- is.finite(sx) && sx > 0

    sw <- NULL
    if (n >= 3 && n <= 5000 && valid_sd)
        sw <- tryCatch(stats::shapiro.test(x), error = function(e) NULL)

    jb <- NULL
    skew <- NULL
    kurt <- NULL

    m <- if (valid_sd) mean(x) else NA_real_

    if (n >= 8 && valid_sd) {
        # The classical Jarque-Bera skewness/kurtosis formulas (as in
        # tseries::jarque.bera.test, the reference implementation timeCheck
        # calls directly) divide the mean() central moment (a 1/n
        # denominator) by the population, ALSO-1/n standard deviation -
        # not stats::sd(x)'s Bessel-corrected 1/(n-1) version. Dividing by
        # sx (as this line did before) mixes the two conventions and
        # understates both statistics; cross-checked against
        # tseries::jarque.bera.test() on real study data, that mismatch
        # was large enough to move the JB statistic outside the 3rd
        # decimal place (JB=1.1653 vs. 1.3143 on the same vector) even
        # though it happened not to flip the significance conclusion in
        # that case. pop_sd below is the 1/n version that matches
        # tseries's own convention.
        # ES: Las fórmulas clásicas de asimetría/curtosis de Jarque-Bera
        # (como en tseries::jarque.bera.test, la implementación de
        # referencia que timeCheck llama directamente) dividen el momento
        # central de mean() (denominador 1/n) entre la desviación
        # estándar poblacional, TAMBIÉN 1/n - no la versión de
        # stats::sd(x) corregida por Bessel (1/(n-1)). Dividir entre sx
        # (como hacía esta línea antes) mezcla ambas convenciones y
        # subestima ambos estadísticos; verificado contra
        # tseries::jarque.bera.test() con datos reales de estudio, esa
        # discrepancia fue suficiente para mover el estadístico JB más
        # allá del tercer decimal (JB=1.1653 vs. 1.3143 sobre el mismo
        # vector), aunque en ese caso no cambió la conclusión de
        # significancia. pop_sd abajo es la versión 1/n que coincide con
        # la convención propia de tseries.
        pop_sd <- sqrt(mean((x - m) ^ 2))
        sk <- mean((x - m) ^ 3) / pop_sd ^ 3
        ku <- mean((x - m) ^ 4) / pop_sd ^ 4

        # Jarque-Bera still uses n>=8 (it inherits skewness's threshold,
        # matching relatedCheck's original jb_test_approx()); only the
        # standalone kurtosis z-test below gets the stricter n>=20 guard.
        # ES: Jarque-Bera sigue con n>=8 (hereda el umbral de asimetría,
        # igual que el jb_test_approx() original de relatedCheck); solo
        # la prueba z de curtosis independiente, abajo, lleva la guarda
        # más estricta de n>=20.
        jb_val <- n / 6 * (sk ^ 2 + ((ku - 3) ^ 2 / 4))
        jb <- list(value = jb_val, p = stats::pchisq(jb_val, df = 2, lower.tail = FALSE))

        z_sk <- sk / sqrt(6 / n)
        skew <- list(value = z_sk, p = 2 * stats::pnorm(abs(z_sk), lower.tail = FALSE))

        if (n >= 20) {
            z_ku <- (ku - 3) / sqrt(24 / n)
            kurt <- list(value = z_ku, p = 2 * stats::pnorm(abs(z_ku), lower.tail = FALSE))
        }
    }

    # Same reason-code convention as .al_nortest_battery(): "n_too_small"
    # (paired with the actual threshold that applies to that specific test -
    # 3 for Shapiro-Wilk, 8 for Jarque-Bera/skewness, 20 for kurtosis) or
    # "no_variation", translated by the shared .al_norm_reason_text().
    # ES: misma convención de códigos de razón que .al_nortest_battery()
    # ("n_too_small", emparejado con el umbral real de esa prueba concreta -
    # 3 para Shapiro-Wilk, 8 para Jarque-Bera/asimetría, 20 para curtosis) o
    # "no_variation", traducidos por el .al_norm_reason_text() compartido.
    reason_for <- function(result, min_n) {
        if (!is.null(result)) return(NULL)
        if (!valid_sd) return(list(reason = "no_variation", min_n = NA))
        list(reason = "n_too_small", min_n = min_n)
    }

    list(
        sw = sw, jb = jb, skew = skew, kurt = kurt,
        reasons = list(
            sw   = reason_for(sw, 3),
            jb   = reason_for(jb, 8),
            skew = reason_for(skew, 8),
            kurt = reason_for(kurt, 20)
        )
    )
}

# -----------------------------------------------------------------------------
# .al_levene_manual()
#
# Input: value - numeric vector (the raw variable in anovaCheck, or
#   regression residuals in regCheck); group - a factor/vector defining the
#   groups to compare (a real grouping variable in anovaCheck, or a binned
#   "low/medium/high" factor built from fitted values in regCheck) - may be
#   NULL; center - "mean" for classic Levene, "median" for Brown-Forsythe
#   (median-centered Levene).
# Output: list(value=, df=, p=) with the F statistic, numerator df, and
#   p-value from anova(lm(absolute_deviation ~ group)), or NULL if group is
#   NULL, has fewer than 2 levels after removing incomplete cases, or the
#   computation errors.
#
# anovaCheck's lev_test() and regCheck's levene_group_test() ran the exact
# same manual Levene algorithm (deviations from a per-group center, F-test
# via lm+anova, centre="mean" for Levene / "median" for Brown-Forsythe -
# genuinely DIFFERENT computations per call, unlike groupCheck's
# car::leveneTest-based rows, which are a separate, unaudited implementation
# left untouched per the de-duplication mapping). regCheck additionally
# guarded for a NULL or single-level `group` (its groups are bins of fitted
# values, which can legitimately collapse to one bin); anovaCheck's group is
# always a real, pre-validated factor, so this guard is inert there in
# practice - adding it is a defensive no-op for anovaCheck, not a behavior
# change in any realistic scenario, but is flagged here for transparency.
#
# ES: lev_test() de anovaCheck y levene_group_test() de regCheck corrían el
# mismo algoritmo manual de Levene (desviaciones respecto a un centro por
# grupo, prueba F vía lm+anova, centro="mean" para Levene / "median" para
# Brown-Forsythe - cómputos genuinamente DISTINTOS por llamada, a diferencia
# de las filas de groupCheck basadas en car::leveneTest, que son una
# implementación separada y no auditada, dejada intacta según el mapeo de
# duplicación). regCheck además se protegía contra un `group` NULL o de un
# solo nivel (sus grupos son bins de valores ajustados, que pueden colapsar
# a un solo bin legítimamente); el grupo de anovaCheck siempre es un factor
# real ya validado, así que esta guarda es inerte ahí en la práctica -
# agregarla es una protección defensiva sin cambio de comportamiento en
# ningún escenario realista, pero se deja constancia acá por transparencia.
# -----------------------------------------------------------------------------
.al_levene_manual <- function(value, group, center = c("mean", "median")) {
    center <- match.arg(center)

    if (is.null(group))
        return(NULL)

    d <- data.frame(value = value, group = group)
    d <- d[stats::complete.cases(d), , drop = FALSE]

    if (length(unique(d$group)) < 2)
        return(NULL)

    centers <- tapply(
        d$value,
        d$group,
        if (center == "mean") mean else stats::median,
        na.rm = TRUE
    )

    d$absdev <- abs(d$value - centers[d$group])
    fit_lev <- stats::lm(absdev ~ group, data = d)
    tab <- stats::anova(fit_lev)

    list(value = tab$`F value`[1], df = tab$Df[1], p = tab$`Pr(>F)`[1])
}

# -----------------------------------------------------------------------------
# .al_copent_test()
#
# Input: x, y - numeric vectors of equal length; B - number of permutations
#   used to build the null distribution (default 199, matching every
#   calling module's hardcoded default); seed - fixed seed, restored on
#   exit (see .al_local_seed()).
# Output: list(ce=, p=) with the observed copula entropy (copent::copent())
#   and its permutation p-value, or NULL if the copent package is
#   unavailable or the observed value cannot be computed.
#
# Verified byte-identical (after whitespace normalization) across
# anovaCheck, logCheck, regCheck, relatedCheck, and pathCheck - a fully
# self-contained function with no dependency on any other module-local
# closure, so this consolidation carries zero behavior-change risk.
# pathCheck's B/seed values come from its own user-facing options
# (self$options$permutations / permutationSeed), set at the call site
# before invoking this function — that call-site configurability was the
# reason pathCheck was first thought to need its own separate
# implementation, but the function body itself was identical all along,
# so pathCheck's local .copentTest() is now a thin wrapper delegating
# here (Aug 2026), preserving its own default B and every call site
# unchanged.
#
# ES: Verificada idéntica byte a byte (tras normalizar espacios) en
# anovaCheck, logCheck, regCheck, relatedCheck y pathCheck - una función
# totalmente autocontenida, sin depender de ningún otro closure local del
# módulo, así que esta consolidación no tiene ningún riesgo de cambiar
# comportamiento. Los valores de B/semilla de pathCheck vienen de sus
# propias opciones visibles al usuario (self$options$permutations /
# permutationSeed), fijadas en el sitio de la llamada antes de invocar
# esta función — esa configurabilidad en el sitio de la llamada fue la
# razón por la que inicialmente se pensó que pathCheck necesitaba su
# propia implementación separada, pero el cuerpo de la función era
# idéntico desde siempre, así que el .copentTest() local de pathCheck
# ahora es un envoltorio delgado que delega acá (agosto 2026),
# preservando su propio valor de B por defecto y sin tocar ningún sitio
# de llamada.
# -----------------------------------------------------------------------------
.al_copent_test <- function(x, y, B = 199, seed = 20260704) {
    # Same fixed seed as .al_dcor_test(), restored on exit: the estimator
    # and the permutations draw random numbers, and the report must be the
    # same on every run without touching the session's random state.
    # ES: Misma semilla fija que .al_dcor_test(), restaurada al salir.
    .al_local_seed(seed)

    x <- as.numeric(x); y <- as.numeric(y)
    obs <- tryCatch(copent::copent(cbind(x, y)), error = function(e) NA_real_)

    if (is.na(obs))
        return(NULL)

    null_vals <- vapply(seq_len(B), function(i) {
        tryCatch(copent::copent(cbind(x, sample(y))), error = function(e) NA_real_)
    }, numeric(1))

    null_vals <- null_vals[is.finite(null_vals)]

    if (length(null_vals) == 0)
        return(list(ce = obs, p = NA_real_))

    pval <- (sum(null_vals >= obs) + 1) / (length(null_vals) + 1)
    list(ce = obs, p = pval)
}

# -----------------------------------------------------------------------------
# .al_dcor_stat(x, y)
#
# Distance correlation (Szekely et al., 2007) between two numeric vectors,
# via the standard double-centered distance-matrix formula. Returns NA_real_
# (not 0) when the statistic is undefined for the pair (e.g. a constant
# variable, zero distance-variance denominator) or when n < 4.
#
# Verified byte-identical (after whitespace/name normalization) across
# anovaCheck, logCheck, regCheck, and relatedCheck - consolidated here per
# Archie's "prioritize shared functions" instruction (Sep 2026). pathCheck
# has its own private$.dCorTest() with a different interface (its own
# B/seed options wired at the call site) and is left untouched.
#
# ES: Correlacion de distancia (Szekely et al., 2007) entre dos vectores
# numericos, con la formula estandar de matrices de distancia doblemente
# centradas. Devuelve NA_real_ (no 0) cuando el estadistico queda
# indefinido para el par (p. ej. una variable constante, denominador de
# varianza de distancia cero) o cuando n < 4.
#
# Verificada identica byte a byte (tras normalizar espacios/nombres) en
# anovaCheck, logCheck, regCheck y relatedCheck - consolidada aqui por la
# instruccion de Archie de "priorizar funciones compartidas" (sep 2026).
# pathCheck tiene su propio private$.dCorTest() con una interfaz distinta
# (sus propias opciones de B/semilla fijadas en el sitio de la llamada) y
# se deja intacto.
# -----------------------------------------------------------------------------
.al_dcor_centered <- function(v) {
    d <- as.matrix(stats::dist(v))
    d - outer(rowMeans(d), colMeans(d), "+") + mean(d)
}

.al_dcor_stat <- function(x, y) {
    ok <- is.finite(x) & is.finite(y)
    x <- x[ok]; y <- y[ok]
    n <- length(x)
    if (n < 4) return(NA_real_)

    A <- .al_dcor_centered(x)
    Bm <- .al_dcor_centered(y)

    dcov2 <- mean(A * Bm)
    dvarx2 <- mean(A * A)
    dvary2 <- mean(Bm * Bm)

    denom <- sqrt(dvarx2 * dvary2)
    if (!is.finite(denom) || denom <= 0) return(NA_real_)

    sqrt(max(0, dcov2) / denom)
}

# -----------------------------------------------------------------------------
# .al_local_seed()
#
# Input: seed - the fixed seed; envir - the frame whose exit restores the
#   previous state (default: the caller).
# Output: none; called for its side effect.
#
# Fixed seeds keep the permutation p-values, the randomized quantile
# residuals and the plot jitter reproducible, but the R session is shared
# with every other analysis open in jamovi. This sets the seed and, when the
# calling function exits, puts the global random-number state back exactly
# as it was (or removes it, if there was none), so no other analysis starts
# from AssumptionsLab's seed. Same idea as withr::local_seed(), without the
# extra dependency.
#
# ES: Fija la semilla y, al salir de la función que llama, devuelve el
# estado global del generador aleatorio exactamente a como estaba (o lo
# elimina, si no existía), porque la sesión de R es compartida con los
# demás análisis de jamovi.
# -----------------------------------------------------------------------------
.al_local_seed <- function(seed, envir = parent.frame()) {
    genv <- globalenv()
    had_seed <- exists(".Random.seed", envir = genv, inherits = FALSE)
    old_seed <- if (had_seed) genv[[".Random.seed"]] else NULL
    restore <- function() {
        if (had_seed)
            assign(".Random.seed", old_seed, envir = genv)
        else if (exists(".Random.seed", envir = genv, inherits = FALSE))
            rm(".Random.seed", envir = genv)
    }
    do.call(base::on.exit, list(as.call(list(restore)), TRUE, FALSE), envir = envir)
    set.seed(seed)
    invisible(NULL)
}

# -----------------------------------------------------------------------------
# .al_dcor_test(x, y, B = 199, seed = 20260704)
#
# Permutation p-value for .al_dcor_stat(), consolidating each module's local
# dcor_pvalue(). Same fixed default B/seed as the 4 modules being
# consolidated (regCheck, logCheck, anovaCheck, relatedCheck all hardcoded
# reps=199/seed=20260704 identically) - preserved here rather than changed,
# per the no-behavior-change rule. pathCheck is untouched (own B/seed from
# user-facing options, wired at its own call sites).
#
# ES: Valor p por permutacion para .al_dcor_stat(), consolidando el
# dcor_pvalue() local de cada modulo. Mismo B/semilla fijos por defecto que
# los 4 modulos consolidados (regCheck, logCheck, anovaCheck, relatedCheck
# tenian reps=199/semilla=20260704 hardcodeados de forma identica) -
# preservados aqui en vez de cambiados, por la regla de no cambiar
# comportamiento. pathCheck queda intacto (su propio B/semilla desde
# opciones de usuario, fijadas en sus propios sitios de llamada).
# -----------------------------------------------------------------------------
.al_dcor_test <- function(x, y, B = 199, seed = 20260704) {
    ok <- is.finite(x) & is.finite(y)
    x <- x[ok]; y <- y[ok]
    n <- length(x)
    if (n < 4) return(list(dcor = NA_real_, p = NA_real_))

    # Both centred distance matrices are built once. Shuffling y only
    # reorders the rows and columns of its centred matrix, so each
    # permutation is Bm[i, i] - the same statistic as recomputing
    # .al_dcor_stat(x, sample(y)) with the same seed (jamovi audit of 1.8.3).
    # ES: las dos matrices de distancias centradas se calculan una sola vez.
    # Permutar y solo reordena filas y columnas de su matriz centrada, así
    # que cada permutación es Bm[i, i]: el mismo estadístico que recalcular
    # .al_dcor_stat(x, sample(y)) con la misma semilla.
    A <- .al_dcor_centered(x)
    Bm <- .al_dcor_centered(y)
    denom <- sqrt(mean(A * A) * mean(Bm * Bm))
    if (!is.finite(denom) || denom <= 0) return(list(dcor = NA_real_, p = NA_real_))

    obs <- sqrt(max(0, mean(A * Bm)) / denom)

    .al_local_seed(seed)
    perm <- vapply(seq_len(B), function(k) {
        i <- sample.int(n)
        sqrt(max(0, mean(A * Bm[i, i])) / denom)
    }, numeric(1))

    p <- (1 + sum(perm >= obs, na.rm = TRUE)) / (1 + B)
    list(dcor = obs, p = p)
}

# -----------------------------------------------------------------------------
# .al_permutation_note(lang, B, seed)
#
# Bilingual method-transparency sentence for the dCor/CE permutation tests:
# states B, seed, and the minimum achievable p at that resolution (floor =
# 1/(B+1)), so a p printed at the floor is read as "p <= floor" (Monte
# Carlo), not as an exact value. Added per Archie's request (Sep 2026) to
# extend to relatedCheck/logCheck/anovaCheck/regCheck the transparency
# pathCheck already had. pathCheck keeps its own inline version untouched,
# since its B/seed are user-configurable and its sentence additionally
# invites raising B for a final report - not applicable to these 4
# modules, where B/seed are fixed and not exposed as options.
#
# ES: Oracion bilingue de transparencia metodologica para las pruebas de
# permutacion de dCor/CE: indica B, semilla y el p minimo alcanzable a esa
# resolucion (piso = 1/(B+1)), para que un p impreso en el piso se lea
# como "p <= piso" (Monte Carlo), no como un valor exacto. Agregada por
# pedido de Archie (sep 2026) para extender a relatedCheck/logCheck/
# anovaCheck/regCheck la transparencia que pathCheck ya tenia. pathCheck
# conserva su propia version inline sin tocar, ya que su B/semilla son
# configurables por el usuario y su oracion invita ademas a subir B para
# un informe final - no aplica a estos 4 modulos, donde B/semilla son
# fijos y no estan expuestos como opciones.
# -----------------------------------------------------------------------------
.al_permutation_note <- function(lang, B, seed) {
    . <- lang$tr
    floor_p <- 1 / (B + 1)
    floor_p_str <- sub("^0", "", sprintf("%.3f", floor_p))
    jmvcore::format(.("Method: dCor and CE p-values are obtained by permutation (B = {B} permutations, seed = {seed}). The minimum achievable p at this resolution is {floorPStr}; a p equal to this value should be read as p ≤ {floorPStr} (Monte Carlo), not as an exact value."), B = sprintf("%d", B), seed = sprintf("%d", seed), floorPStr = floor_p_str, floorPStr = floor_p_str)
}

# -----------------------------------------------------------------------------
# .al_dcor_na_note(lang)
#
# Bilingual clarifying sentence for correlation-matrix notes: explains that a
# blank/NA dCor cell means the statistic was undefined for that pair (zero
# variance in one variable, or too few complete cases), not that dependence
# was measured as zero. Added per Archie's decision, Aug 2026, alongside
# unifying dcor_stat()'s invalid-denominator return value to NA_real_
# (previously 0 in anovaCheck/regCheck/pathCheck) to make that convention
# explicit to the reader wherever the correlation matrices appear.
#
# ES: Oración bilingüe aclaratoria para las notas de la matriz de
# correlación: explica que una celda vacía/NA en dCor significa que el
# estadístico quedó indefinido para ese par (varianza cero en alguna
# variable, o muy pocos casos completos), no que la dependencia se midió
# como cero. Agregada por decisión de Archie, agosto 2026, junto con
# unificar el valor de retorno de dcor_stat() ante un denominador inválido
# a NA_real_ (antes 0 en anovaCheck/regCheck/pathCheck), para dejarle
# explícita esa convención al lector donde sea que aparezcan las matrices.
# -----------------------------------------------------------------------------
.al_dcor_na_note <- function(lang) {
    . <- lang$tr
    .("A blank dCor cell means the statistic could not be computed for that pair (e.g. one of the variables has zero variance, or there are too few complete cases) - it does not imply zero dependence.")
}

# -----------------------------------------------------------------------------
# .al_p_sig()
#
# Input: p - a p-value (any length/type accepted by clean_num: coerced to
#   numeric, first element taken, NA/NaN/Inf all normalized to NA_real_).
# Output: "***" / "**" / "*" / "" per the standard .001/.01/.05 thresholds.
#
# Verified identical logic in anovaCheck, logCheck, regCheck, and
# relatedCheck (all wrap p through clean_num() first). groupCheck had its
# own version that skipped clean_num() and checked only is.na()/is.nan()
# directly - functionally equivalent for any real p-value (a p-value is
# never Inf or a multi-element vector in practice), so adopting the
# clean_num()-wrapped version everywhere, including groupCheck, is a
# defensive no-op there and a real consolidation for the other four.
#
# ES: Lógica idéntica verificada en anovaCheck, logCheck, regCheck y
# relatedCheck (los cuatro envuelven p con clean_num() primero). groupCheck
# tenía su propia versión que se saltaba clean_num() y solo chequeaba
# is.na()/is.nan() directamente - funcionalmente equivalente para cualquier
# p real (un p-value nunca es Inf ni un vector de varios elementos en la
# práctica), así que adoptar la versión con clean_num() en todos lados,
# incluido groupCheck, es una protección defensiva sin efecto ahí y una
# consolidación real para los otros cuatro.
# -----------------------------------------------------------------------------
.al_p_sig <- function(p) {
    p <- .al_clean_num(p)

    if (is.na(p))
        return("")
    if (p < .001)
        return("***")
    if (p < .01)
        return("**")
    if (p < .05)
        return("*")
    ""
}

# -----------------------------------------------------------------------------
# .al_clean_num()
#
# Shared implementation of the clean_num() helper every module already
# defined identically (length-0 or non-finite -> NA_real_, otherwise the
# first element coerced to numeric). Extracted here only so .al_p_sig() has
# something to call; each module's own local clean_num() is untouched and
# keeps being used everywhere else it already was.
#
# ES: Implementación compartida del ayudante clean_num() que cada módulo ya
# definía idéntico (longitud 0 o no finito -> NA_real_, si no, el primer
# elemento convertido a numérico). Se extrae acá solo para que .al_p_sig()
# tenga qué llamar; el clean_num() local de cada módulo queda intacto y
# sigue usándose en todo lo demás donde ya se usaba.
# -----------------------------------------------------------------------------
.al_clean_num <- function(x) {
    if (length(x) == 0)
        return(NA_real_)

    x <- suppressWarnings(as.numeric(x[1]))

    if (is.na(x) || is.nan(x) || is.infinite(x))
        return(NA_real_)

    x
}

# -----------------------------------------------------------------------------
# .al_fmt_r() / .al_apa_cell()
#
# .al_fmt_r(r, digits): formats a correlation coefficient APA-style (fixed
#   decimals, leading zero dropped - ".394" not "0.394"), or "" if r is NA.
# .al_apa_cell(r, p, digits): .al_fmt_r(r) with a significance-stars suffix
#   from .al_p_sig(p) appended, or "" if r is NA.
#
# Verified byte-identical across anovaCheck, logCheck, regCheck, and
# relatedCheck's correlation-matrix builders. pathCheck has its own
# .fmtR()/.apaCell() using p_sig_stars() (no clean_num wrapping) - left
# untouched, matching the decision to keep pathCheck's whole
# correlation-matrix engine (configurable permutations/seed) separate.
#
# ES: Verificadas idénticas byte a byte en los constructores de matriz de
# correlación de anovaCheck, logCheck, regCheck y relatedCheck. pathCheck
# tiene su propio .fmtR()/.apaCell() con p_sig_stars() (sin pasar por
# clean_num) - se deja intacto, siguiendo la decisión de mantener aparte
# todo el motor de matriz de correlación de pathCheck (permutaciones/
# semilla configurables).
# -----------------------------------------------------------------------------
.al_fmt_r <- function(r, digits = 3) {
    if (is.na(r))
        return("")

    s <- sprintf(paste0("%.", digits, "f"), r)
    sub("^(-?)0\\.", "\\1.", s)
}

.al_apa_cell <- function(r, p, digits = 3) {
    if (is.na(r))
        return("")

    paste0(.al_fmt_r(r, digits), .al_p_sig(p))
}

# -----------------------------------------------------------------------------
# .al_influence_diagnostics()
#
# Input: n - number of complete cases; p_model - true number of estimated
#   model parameters (length(coef(fit)), NOT the raw count of selected
#   predictor variables - see the leverage-threshold bug family noted
#   throughout this project's de-duplication mapping); residuals_stud,
#   leverage, cooks_d, dffits - numeric vectors of length n from the fitted
#   model; top_n - how many top-ranked cases to keep (default 20).
# Output: list(cook_cut=, lev_cut=, dffits_cut=, stud_cut=, criteria=
#   [character vector, one "triggered criteria" string per case, "" if
#   none], problem= [TRUE if any case triggered any criterion], ord=
#   [indices of the top_n cases by composite score, for the table loop]).
#
# Verified byte-identical (after normalizing brace style) between anovaCheck
# and regCheck: same 4 thresholds (|studentized residual|>3, leverage>2p/n,
# Cook's D>4/n, |DFFITS|>2*sqrt(p/n)), same composite ranking (cooks_d +
# leverage + |stud.resid|/10), same top-20 cap. logCheck (simpler 2-criteria
# OR-flag, no cap), pathCheck (combines Mahalanobis D² + leverage + Cook's
# D from the largest-predictor equation, ordered by Mahalanobis), and
# groupCheck (Cook's D + univariate Mahalanobis z², no leverage/DFFITS at
# all) are each a deliberately different design for their own model type
# and are intentionally NOT included here - see the de-duplication mapping
# notes for why groupCheck's and pathCheck's "Mahalanobis" must never be
# merged despite the shared name (different statistics entirely).
#
# ES: Verificada idéntica byte a byte (normalizando el estilo de llaves)
# entre anovaCheck y regCheck: mismos 4 umbrales, mismo ranking compuesto,
# mismo tope de 20. logCheck (2 criterios OR, sin tope), pathCheck (combina
# Mahalanobis D² + leverage + Cook's D de la ecuación con más predictores,
# ordenado por Mahalanobis) y groupCheck (Cook's D + Mahalanobis
# univariado z², sin leverage/DFFITS) son cada uno un diseño
# deliberadamente distinto para su propio tipo de modelo y quedan
# intencionalmente FUERA de acá - ver las notas del mapeo de duplicación
# sobre por qué el "Mahalanobis" de groupCheck y pathCheck nunca deben
# fusionarse pese al nombre compartido (son estadísticos distintos).
# -----------------------------------------------------------------------------
.al_influence_diagnostics <- function(., n, p_model, residuals_stud, leverage, cooks_d, dffits, top_n = 20) {
    cook_cut <- 4 / n
    lev_cut <- 2 * p_model / n
    dffits_cut <- 2 * sqrt(p_model / n)
    stud_cut <- 3

    criteria <- character(n)

    for (i in seq_len(n)) {
        f <- c()

        if (!is.na(.al_clean_num(residuals_stud[i])) &&
            abs(residuals_stud[i]) > stud_cut)
            f <- c(f, jmvcore::format(.("|studentized residual| > {value}"), value = round(stud_cut, 3)))

        if (!is.na(.al_clean_num(leverage[i])) &&
            leverage[i] > lev_cut)
            f <- c(f, paste0("leverage > ", round(lev_cut, 4)))

        if (!is.na(.al_clean_num(cooks_d[i])) &&
            cooks_d[i] > cook_cut)
            f <- c(f, paste0("Cook's D > ", round(cook_cut, 4)))

        if (!is.na(.al_clean_num(dffits[i])) &&
            abs(dffits[i]) > dffits_cut)
            f <- c(f, paste0("|DFFITS| > ", round(dffits_cut, 4)))

        criteria[i] <- paste(f, collapse = "; ")
    }

    problem <- any(nzchar(criteria), na.rm = TRUE)

    ord_score <- rep(0, n)
    ord_score <- ord_score + ifelse(is.na(cooks_d), 0, cooks_d)
    ord_score <- ord_score + ifelse(is.na(leverage), 0, leverage)
    ord_score <- ord_score + ifelse(is.na(residuals_stud), 0, abs(residuals_stud) / 10)

    ord <- order(ord_score, decreasing = TRUE, na.last = TRUE)
    ord <- ord[seq_len(min(top_n, length(ord)))]

    list(
        cook_cut = cook_cut,
        lev_cut = lev_cut,
        dffits_cut = dffits_cut,
        stud_cut = stud_cut,
        criteria = criteria,
        problem = problem,
        ord = ord
    )
}

# -----------------------------------------------------------------------------
# .al_notice()
#
# Adds a native jamovi notice (jmvcore::Notice) next to the result item
# `near`, the way MokkenLab and EGAnetLab report a section that cannot run,
# instead of an Html block that appears and disappears. `type` is "warning"
# or "error". Notices are rebuilt on every run, so each run adds its own.
# ES: Agrega un aviso nativo de jamovi (jmvcore::Notice) junto al elemento
# `near`, como hacen MokkenLab y EGAnetLab cuando una sección no puede
# ejecutarse, en vez de un bloque Html que aparece y desaparece. `type` es
# "warning" o "error". Los avisos se reconstruyen en cada ejecución.
# -----------------------------------------------------------------------------
.al_notice <- function(self, near, content, type = "warning", before = TRUE) {
    items <- self$results$items
    names_now <- vapply(items, function(item) item$name, character(1))
    name <- paste0(near, "Notice")
    k <- 1
    while (name %in% names_now) {
        k <- k + 1
        name <- paste0(near, "Notice", k)
    }
    notice <- jmvcore::Notice$new(
        self$options,
        name = name,
        type = if (identical(type, "error")) jmvcore::NoticeType$ERROR else jmvcore::NoticeType$WARNING,
        content = paste(content, collapse = " "))
    pos <- match(near, names_now)
    index <- if (is.na(pos)) 1 else if (isTRUE(before)) pos else pos + 1
    self$results$insert(index, notice)
    invisible(notice)
}

# -----------------------------------------------------------------------------
# .al_apply_guides(analysis)
#
# Input: analysis - the running analysis (`self`).
# Output: none; called for its side effect.
#
# "Help" (showGuides, on by default) controls the fixed teaching
# text: the introduction and every `*Guide` element. Their visibility is
# declared in each .r.yaml as `(showGuides && ...)`. Count, Group, Related,
# Path and Time Series declare all of it there and do not call this. The
# linear, ANOVA and logistic family still need it for two kinds of guide:
# the covariate guides, declared `(covs)`, because jmvcore evaluates
# `visible` in R and `(showGuides && covs)` fails there when covs is a
# variable list; and the plot guides whose visibility .run() sets from R.
# Called through on.exit() at the start of .run(), it hides those guides
# when the option is off. Applied interpretations are not guides.
#
# ES: "Help" ("Ayudas", showGuides) controla el texto didáctico fijo: la
# introducción y cada elemento `*Guide`, declarados en cada .r.yaml como
# `(showGuides && ...)`. Count, Group, Related, Path y Series temporales lo
# declaran todo allí y no llaman a esta función. Regresión, ANOVA y la
# familia logística aún la necesitan para las guías de covariables,
# declaradas `(covs)`, porque jmvcore evalúa `visible` en R y
# `(showGuides && covs)` falla allí con una lista de variables, y para las
# guías de gráficos cuya visibilidad fija .run() desde R.
# -----------------------------------------------------------------------------
.al_apply_guides <- function(analysis) {
    if (!identical(analysis$options$showGuides, FALSE))
        return(invisible(NULL))
    for (item in analysis$results$items) {
        name <- item$name
        if (identical(name, "intro") || grepl("Guide$", name))
            item$setVisible(FALSE)
    }
    invisible(NULL)
}

# Case numbers as jamovi shows them: the row names of self$data (the
# spreadsheet row numbers, which stay correct when rows are filtered or
# dropped for missing values). `keep` selects the rows used by the model,
# e.g. a complete.cases() mask. Falls back to 1..n if the row names are
# not integers.
# ES: Números de caso tal como los muestra jamovi: los nombres de fila de
# self$data (el número de fila de la hoja, correcto aunque haya filtros o
# filas excluidas por datos perdidos). `keep` elige las filas del modelo,
# p. ej. una máscara de complete.cases(). Si los nombres de fila no son
# enteros, se usa 1..n.
.al_case_ids <- function(data, keep = NULL) {
    n <- nrow(data)
    ids <- suppressWarnings(as.integer(rownames(data)))
    if (length(ids) != n || anyNA(ids))
        ids <- seq_len(n)
    if (is.null(keep)) ids else ids[keep]
}

# -----------------------------------------------------------------------------
# .al_empirical_logit_bins(x, y, bins) / .al_lin_bins(options)
#
# Input: x - a numeric predictor; y - a 0/1 outcome of the same length;
#   bins - the number of quantile bins (option linBins).
# Output: a data frame with one row per bin (mean_x, logit, n), or NULL when
#   x has fewer than three distinct values.
#
# Logistic, Ordinal and Multinomial compute these bins in .run() and store
# only them in the linearity plot's state, not the model data (jamovi audit
# of 1.8.2): the state is saved in the .omv file and the plot only draws a
# few points per predictor. linBins is in the plot's clearWith, so changing
# it recomputes the state.
# ES: Logística, Ordinal y Multinomial calculan estos grupos en .run() y
# guardan solo eso en el state del gráfico de linealidad, no los datos del
# modelo (auditoría de jamovi de la 1.8.2): el state se guarda en el .omv y
# el gráfico solo dibuja unos pocos puntos por predictor. linBins está en el
# clearWith del gráfico, así que al cambiarlo se recalcula el state.
# -----------------------------------------------------------------------------
.al_lin_bins <- function(options) {
    bins <- tryCatch(as.integer(options$linBins), error = function(e) 8L)
    if (length(bins) == 0 || is.na(bins) || bins < 4) bins <- 8L
    bins
}

.al_empirical_logit_bins <- function(x, y, bins = 8) {
    ok <- !is.na(x) & !is.na(y)
    x <- x[ok]; y <- y[ok]
    if (length(unique(x)) < 3)
        return(NULL)

    probs <- seq(0, 1, length.out = bins + 1)
    qs <- unique(stats::quantile(x, probs = probs, na.rm = TRUE))
    if (length(qs) < 3)
        return(NULL)

    grp <- cut(x, breaks = qs, include.lowest = TRUE)
    mean_x <- tapply(x, grp, mean)
    n_grp <- tapply(y, grp, length)
    events_grp <- tapply(y, grp, sum)
    p_hat <- (events_grp + 0.5) / (n_grp + 1)
    logit_hat <- log(p_hat / (1 - p_hat))

    data.frame(
        mean_x = as.numeric(mean_x),
        logit = as.numeric(logit_hat),
        n = as.numeric(n_grp)
    )
}

# -----------------------------------------------------------------------------
# .al_brant_test(predictors, data)
#
# Brant's test via brant::brant(). brant() rebuilds the model frame from
# model$call, evaluating the names stored there in its caller's frame, and
# passes the data through data.frame() (which turns "my var" into
# "my.var"). So the model is refitted here with simple internal names
# (v001, v002, ...) and with the formula and data themselves stored in the
# call; the real predictor names are restored in the row names. Returns the
# brant matrix (columns X2, df, probability; first row "Omnibus") or NULL.
# ES: brant() reconstruye el marco de datos a partir de model$call,
# evaluando los nombres guardados allí en el entorno de quien lo llama, y
# pasa los datos por data.frame() (que convierte "mi var" en "mi.var"). Por
# eso aquí se reajusta el modelo con nombres internos simples y con la
# fórmula y los datos guardados en la propia llamada; los nombres reales se
# restauran en las filas. Devuelve la matriz de brant o NULL.
# -----------------------------------------------------------------------------
.al_brant_test <- function(predictors, data) {
    safe <- sprintf("v%03d", seq_along(predictors))
    d <- data.frame(dep_ord = data$dep_ord)
    for (i in seq_along(predictors)) d[[safe[i]]] <- data[[predictors[i]]]
    f <- stats::as.formula(paste("dep_ord ~", paste(safe, collapse = " + ")))
    fit <- tryCatch(MASS::polr(f, data = d, Hess = TRUE, method = "logistic"), error = function(e) NULL)
    if (is.null(fit)) return(NULL)
    fit$call$formula <- f
    fit$call$data <- d
    out <- NULL
    tryCatch(utils::capture.output(out <- suppressWarnings(brant::brant(fit))),
             error = function(e) NULL)
    if (!is.matrix(out)) return(NULL)
    if (!all(c("X2", "df", "probability") %in% colnames(out))) return(NULL)
    rn <- rownames(out)
    for (i in seq_along(safe)) {
        hit <- startsWith(rn, safe[i])
        rn[hit] <- paste0(predictors[i], substring(rn[hit], nchar(safe[i]) + 1L))
    }
    rownames(out) <- rn
    out
}
