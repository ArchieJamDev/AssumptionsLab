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
# Series Temporales.
# ES: Series Temporales.
#
# This file implements timeCheck: a methodological guide and diagnostic
# battery for time-series modeling. For a selected temporal model (ARIMA,
# SARIMA, ETS, VAR, VECM, GARCH) it shows the static matrix of assumptions,
# diagnostics, methodological role, and associated decision that a
# methodologically defensible analysis with that model should review, and it
# runs the minimum recommended battery of diagnostic tests on the selected
# series. Every empirical result is reported as a graded evidence tier (no
# evidence against / moderate evidence / clear evidence of deviation) with a
# concrete recommended methodological action, never as an absolute
# "assumption met/not met" label — see the Documento Maestro's guidance on
# not over-interpreting assumption tests.
#
# ES: Este archivo implementa timeCheck: una guía metodológica y una batería
# de diagnóstico para el modelado de series temporales. Para un modelo
# temporal seleccionado (ARIMA, SARIMA, ETS, VAR, VECM, GARCH) muestra la
# matriz estática de supuestos, diagnósticos, función metodológica y decisión
# asociada que un análisis metodológicamente defendible con ese modelo debería
# revisar, y ejecuta la batería mínima recomendada de pruebas diagnósticas
# sobre la(s) serie(s) seleccionada(s). Cada resultado empírico se reporta
# como un nivel de evidencia gradual (sin evidencia de incumplimiento /
# evidencia moderada / evidencia clara de incumplimiento) acompañado de una
# acción metodológica concreta, nunca como una etiqueta absoluta de "supuesto
# cumplido/no cumplido" — ver la guía del Documento Maestro sobre no
# sobre-interpretar las pruebas de supuestos.
#
# Responsibilities
# 1. Read the selected series, model, and seasonal frequency.
# 2. Resolve every section's text via the shared .al_text() repository
#    (texts.R, section "time"), translated through `.()`.
# 3. Populate the static model profile and assumption/condition tables.
# 4. Run the minimum recommended diagnostic battery for the selected model,
#    classify each result into a graded evidence tier, and attach a concrete
#    recommended action, wrapping every external computation defensively so
#    a missing package or a numerically unstable fit degrades gracefully
#    instead of failing the whole analysis.
#
# ES: Responsabilidades
# 1. Leer la serie seleccionada, el modelo y la frecuencia estacional.
# 2. Resolver el texto de cada sección vía el repositorio compartido
#    .al_text() (texts.R, sección "time"), traducido con `.()`.
# 3. Poblar las tablas estáticas de perfil del modelo y de supuestos/
#    condiciones.
# 4. Ejecutar la batería mínima de diagnóstico recomendada para el modelo
#    seleccionado, clasificar cada resultado en un nivel de evidencia gradual
#    y adjuntar una acción recomendada concreta, envolviendo cada cómputo
#    externo de forma defensiva para que un paquete faltante o un ajuste
#    numéricamente inestable degrade con gracia en vez de fallar todo el
#    análisis.
#
# Workflow
# 1. Read the selected series, model, exogenous variables, and seasonal
#    frequency.
# 2. Bind the translator `.` and the shared statistical/diagnostic
#    helpers.
# 3. Populate the model profile and the static assumption/condition
#    matrix for the selected model.
# 4. Guard: verify enough series are selected and the required packages
#    are installed before running anything.
# 5. Assemble the numeric series data, dropping incomplete rows.
# 6. Fit the selected model (ARIMA, SARIMA, ETS, VAR, VECM, or GARCH) and
#    run its diagnostic battery: stationarity, residual independence/
#    heteroscedasticity/normality, and model-specific checks, populating
#    the forecast/residual plot data along the way.
# 7. Populate plot visibility from the diagnostics' plot data.
# 8. Assemble the cited methodological foundations for the selected
#    model.
# 9. Build the guide, interpretation, and scope panels.
#
# ES: Flujo de trabajo
# 1. Leer la serie o series seleccionadas, el modelo, las variables
#    exógenas y la frecuencia estacional.
# 2. Enlazar el traductor `.` y los auxiliares estadísticos/diagnósticos
#    compartidos.
# 3. Poblar el perfil del modelo y la matriz estática de supuestos/
#    condiciones para el modelo seleccionado.
# 4. Guarda: verificar que haya series suficientes seleccionadas y que
#    los paquetes requeridos estén instalados antes de ejecutar nada.
# 5. Ensamblar los datos numéricos de las series, descartando las filas
#    incompletas.
# 6. Ajustar el modelo seleccionado (ARIMA, SARIMA, ETS, VAR, VECM o
#    GARCH) y ejecutar su batería de diagnóstico: estacionariedad,
#    independencia/heteroscedasticidad/normalidad de los residuos y
#    verificaciones propias del modelo, poblando de paso los datos de
#    los gráficos de pronóstico/residuos.
# 7. Poblar la visibilidad de los gráficos a partir de los datos de
#    diagnóstico.
# 8. Ensamblar los fundamentos metodológicos citados para el modelo
#    seleccionado.
# 9. Construir los paneles de guía, interpretación y alcance.
# -----------------------------------------------------------------------------

timeCheckClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "timeCheckClass",
    inherit = timeCheckBase,
    private = list(
        .plotModel = NULL,
        .plotSeriesData = NULL,
        .plotIsDate = FALSE,
        .plotAcfData = NULL,
        .plotPacfData = NULL,
        .plotResidualsData = NULL,
        .plotVolatilityData = NULL,
        .plotN = NULL,

        # -----------------------------------------------------------------------------
        # The model profile and the conditions/decisions matrices depend only on
        # the options (series, model, regressors), so they are built whole here,
        # before .run() computes anything.
        # ES: El perfil del modelo y las matrices de condiciones/decisiones
        # dependen solo de las opciones (series, modelo, regresores), así que se
        # construyen enteras aquí, antes de que .run() calcule nada.
        # -----------------------------------------------------------------------------
        .init = function() {
            lang <- .al_lang(self$options)
            . <- lang$tr
            txt <- function(section, key) .al_text(lang, section, key)
            model <- self$options$model
            private$.fillModelProfile(self$options$series, self$options$exogenous, model, ., txt)
            private$.fillConditions(model, txt)
        },

        # Builds the "methodological reading" prose from the synthesis rows
        # collected by push_diag().
        # ES: construye la prosa de la "lectura metodológica" a partir de las filas
        # de síntesis que acumula push_diag().
        .readingHelpers = function(., txt) {
            domain_groups <- list(
                stationarity       = c("stationarity"),
                residualAutocorr   = c("ljungBox", "ljungBoxSeasonal", "serial"),
                heteroscedasticity = c("archLM"),
                normality          = c("jarqueBera"),
                stability          = c("roots", "stability", "cusum", "nyblom"),
                cointegration      = c("johansen"),
                garchPersistence   = c("persistence"),
                garchAsymmetry     = c("signBias"),
                garchGof           = c("gof")
            )

            model_domains <- list(
                arima  = c("stationarity", "residualAutocorr", "heteroscedasticity", "normality", "stability"),
                sarima = c("stationarity", "residualAutocorr", "heteroscedasticity", "normality", "stability"),
                ets    = c("residualAutocorr", "heteroscedasticity", "normality"),
                var    = c("stationarity", "stability", "residualAutocorr", "heteroscedasticity", "normality"),
                vecm   = c("stationarity", "cointegration", "stability", "residualAutocorr", "heteroscedasticity", "normality"),
                garch  = c("stationarity", "residualAutocorr", "heteroscedasticity", "garchPersistence", "garchAsymmetry", "normality", "garchGof")
            )

            # Groups results by diagnostic domain and turns them into real prose via
            # texts.R templates. Returns NULL (not an empty string) when the domain has
            # no rows or no authored template yet, so the caller can drop it cleanly
            # instead of leaving a blank paragraph.
            # ES: Agrupa resultados por dominio de diagnóstico y los convierte en prosa
            # real vía las plantillas de texts.R. Devuelve NULL (no cadena vacía)
            # cuando el dominio no tiene filas o aún no tiene plantilla autorada, para
            # que quien lo llama lo descarte limpiamente en vez de dejar un párrafo
            # vacío.
            synthesize_domain <- function(domain_key, rows) {
                if (length(rows) == 0) return(NULL)
                templ <- txt("time", "reading")[[domain_key]]
                if (is.null(templ)) return(NULL)

                # Tests that could not be computed are not evidence either way:
                # leave them out of the counts (jamovi audit of 1.8.4), and say
                # so when none of the domain's tests could be computed.
                # Informational rows are set aside when real tests are present
                # (e.g. the VECM's unit-root tests on the levels).
                # ES: las pruebas no calculables no son evidencia en ningún
                # sentido: se dejan fuera del conteo, y se dice cuando ninguna
                # del dominio pudo calcularse. Las filas informativas se apartan
                # si hay pruebas reales (p. ej. las pruebas en niveles del VECM).
                all_tests <- vapply(rows, function(r) r$test, character(1))
                rows <- Filter(function(r) !identical(r$tier, "na"), rows)
                if (length(rows) == 0) {
                    if (length(all_tests) == 1 && !is.null(templ$single$na))
                        return(jmvcore::format(templ$single$na, test = all_tests[1]))
                    return(jmvcore::format(.("None of these tests could be computed for this run: {tests}."),
                                           tests = paste(all_tests, collapse = ", ")))
                }
                real <- Filter(function(r) !identical(r$tier, "info"), rows)
                if (length(real) > 0) rows <- real

                tiers <- vapply(rows, function(r) r$tier, character(1))
                tests <- vapply(rows, function(r) r$test, character(1))
                n <- length(rows)

                if (n == 1) {
                    frag <- templ$single[[tiers[1]]]
                    if (is.null(frag)) return(NULL)
                    return(jmvcore::format(frag, test = tests[1]))
                }

                # Some domains (currently: cointegration/johansen) never produce a
                # real none/moderate/clear classification — both the trace and the
                # max-eigenvalue tests are always reported as "info" (a suggested
                # rank, not evidence against an assumption). Without this branch
                # they would fall into all_deviant below, wrongly implying the tests
                # "agree in signaling" something.
                # ES: Algunos dominios (por ahora: cointegration/johansen) nunca
                # producen una clasificación real de none/moderate/clear — tanto la
                # prueba de traza como la de máximo autovalor siempre se reportan
                # como "info" (un rango sugerido, no evidencia en contra de un
                # supuesto). Sin esta rama caerían en all_deviant más abajo,
                # implicando incorrectamente que las pruebas "coinciden en señalar"
                # algo.
                if (all(tiers == "info")) {
                    if (is.null(templ$informational)) return(NULL)
                    return(templ$informational)
                }

                if (all(tiers == "none")) {
                    if (is.null(templ$all_none)) return(NULL)
                    jmvcore::format(templ$all_none, n = n)
                } else if (!any(tiers == "none")) {
                    if (is.null(templ$all_deviant)) return(NULL)
                    jmvcore::format(templ$all_deviant, n = n)
                } else {
                    if (is.null(templ$mixed)) return(NULL)
                    dissenting <- tests[tiers != "none"]
                    n_agree <- sum(tiers == "none")
                    verb <- if (length(dissenting) == 1) .("does") else .("do")
                    jmvcore::format(templ$mixed, nAgree = n_agree, n = n, dissenting = paste(dissenting, collapse = ", "), verb = verb)
                }
            }

            # Assembles the full "Lectura metodológica" panel for the selected model by
            # walking its applicable domains in order and concatenating each domain's
            # synthesized paragraph, closing with an overall convergence read. Falls
            # back to the static generic text (texts.R "time.interpretation") whenever
            # nothing could be synthesized — e.g. the fit failed, or no domain for this
            # model has an authored template yet — so the panel is never left empty.
            # ES: Ensambla el panel "Lectura metodológica" completo para el modelo
            # seleccionado recorriendo sus dominios aplicables en orden y concatenando
            # el párrafo sintetizado de cada uno, cerrando con una lectura de
            # convergencia general. Recae en el texto genérico estático (texts.R
            # "time.interpretation") cuando no se pudo sintetizar nada — p. ej. el
            # ajuste falló, o ningún dominio de este modelo tiene plantilla autorada
            # todavía — para que el panel nunca quede vacío.
            build_methodological_reading <- function(model, synthesis_rows, model_fitted = TRUE) {
                domains <- model_domains[[model]]
                if (is.null(domains) || length(synthesis_rows) == 0)
                    return(txt("time", "interpretation"))

                paragraphs <- character(0)
                for (dk in domains) {
                    keys <- domain_groups[[dk]]
                    rows <- Filter(function(r) r$domain %in% keys, synthesis_rows)
                    frag <- synthesize_domain(dk, rows)
                    if (!is.null(frag) && nzchar(frag)) paragraphs <- c(paragraphs, frag)
                }
                if (length(paragraphs) == 0) return(txt("time", "interpretation"))

                all_tiers <- vapply(synthesis_rows, function(r) r$tier, character(1))
                closing <- if (!isTRUE(model_fitted))
                    .("The model could not be fitted, or its diagnostics could not be completed, so these results cannot support an overall verdict on its assumptions.")
                else if (any(all_tiers == "clear"))
                    .("Taken together, at least one diagnostic area shows clear evidence of deviation and should be addressed before relying on this fit.")
                else if (any(all_tiers == "moderate"))
                    .("Taken together, the evidence is mixed: some diagnostics raise moderate concerns worth reviewing.")
                else
                    .("Taken together, the diagnostic battery shows no clear evidence against the assumptions checked for this model.")

                paste(c(paragraphs, closing), collapse = " ")
            }

            list(build_methodological_reading = build_methodological_reading)
        },

        # Translator-bound helpers shared by every model (text lookup, HTML
        # setters, p-value formatting, evidence classification, ARCH-LM test),
        # returned as a list. The accumulators that push_diag() writes through
        # `<<-` stay in .run().
        # ES: auxiliares compartidos por todos los modelos, en una lista. Los
        # acumuladores que escribe push_diag() con `<<-` se quedan en .run().
        .runHelpers = function(., lang) {
            txt <- function(section, key) {
                .al_text(lang, section, key)
            }

            html_escape <- .al_html_escape

            html_block <- .al_html_block

            set_html_safe <- function(name, html) {
                element <- tryCatch(self$results[[name]], error = function(e) NULL)
                if (is.null(element)) return(invisible(FALSE))
                tryCatch(element$setContent(html), error = function(e) invisible(FALSE))
                invisible(TRUE)
            }

            # -----------------------------------------------------------------------------
            # Statistical helpers shared by every model.
            # ES: Auxiliares estadísticos compartidos por todos los modelos.
            # -----------------------------------------------------------------------------
            alpha_moderate <- 0.05
            alpha_clear <- 0.01

            fmt_p <- function(p) {
                if (is.null(p) || length(p) == 0 || is.na(p)) return("\u2014")
                p <- as.numeric(p)
                if (p < .001) return("< .001")
                formatC(p, digits = 3, format = "f")
            }

            fmt_stat <- function(x, digits = 3) {
                if (is.null(x) || length(x) == 0 || is.na(x)) return("\u2014")
                formatC(as.numeric(x), digits = digits, format = "f")
            }

            classify <- function(p, direction = "low_bad") {
                if (is.null(p) || length(p) == 0 || is.na(p))
                    return(list(tier = "na", label = .("Not computable")))
                p <- as.numeric(p)
                if (identical(direction, "low_good")) {
                    # H0 is the deviation itself (e.g. "unit root present"). Rejecting
                    # H0 (p <= alpha_moderate) is evidence FOR the assumption, at any
                    # strength below that threshold — a p of .015 and a p of .001 both
                    # mean "reject the unit root", so both read as "no evidence of
                    # deviation". The moderate/clear tiers apply only once we fail to
                    # reject, i.e. once p climbs past alpha_moderate.
                    # ES: H0 es la desviación misma (p. ej. "hay raíz unitaria").
                    # Rechazar H0 (p <= alpha_moderate) es evidencia A FAVOR del
                    # supuesto, con cualquier fuerza por debajo de ese umbral — un p de
                    # .015 y uno de .001 significan ambos "se rechaza la raíz unitaria",
                    # así que ambos se leen como "sin evidencia de incumplimiento". Los
                    # niveles moderado/claro aplican solo cuando no se rechaza, es
                    # decir, cuando p supera a alpha_moderate.
                    if (p <= alpha_moderate) tier <- "none"
                    else if (p <= alpha_moderate * 2) tier <- "moderate"
                    else tier <- "clear"
                } else {
                    if (p >= alpha_moderate) tier <- "none"
                    else if (p >= alpha_clear) tier <- "moderate"
                    else tier <- "clear"
                }
                label <- switch(tier,
                    none = .("No evidence against"),
                    moderate = .("Moderate evidence"),
                    clear = .("Clear evidence of deviation")
                )
                list(tier = tier, label = label)
            }

            # Manual ARCH-LM (Engle, 1982): regresses squared residuals on their own
            # lags; n*R^2 ~ chi-square(lags) under H0 of no ARCH effects. Implemented
            # locally with base stats so the module does not need an extra package
            # just for this one test.
            # ES: ARCH-LM manual (Engle, 1982): regresa los residuos al cuadrado sobre
            # sus propios rezagos; n*R^2 ~ chi-cuadrado(rezagos) bajo H0 de ausencia de
            # efectos ARCH. Implementado localmente con stats base para no requerir un
            # paquete adicional solo para esta prueba.
            arch_lm_test <- function(resid, lags = 12) {
                resid <- as.numeric(resid)
                resid <- resid[!is.na(resid)]
                n <- length(resid)
                if (n < (lags + 10)) return(list(statistic = NA, p.value = NA))
                e2 <- resid^2
                y <- e2[(lags + 1):n]
                x <- sapply(1:lags, function(k) e2[(lags + 1 - k):(n - k)])
                colnames(x) <- paste0("lag", 1:lags)
                df_reg <- as.data.frame(x)
                df_reg$y <- y
                fit <- tryCatch(stats::lm(y ~ ., data = df_reg), error = function(e) NULL)
                if (is.null(fit)) return(list(statistic = NA, p.value = NA))
                r2 <- summary(fit)$r.squared
                stat <- length(y) * r2
                p <- 1 - stats::pchisq(stat, df = lags)
                list(statistic = stat, p.value = p)
            }

            list(txt = txt, html_block = html_block, set_html_safe = set_html_safe, fmt_stat = fmt_stat, classify = classify, arch_lm_test = arch_lm_test)
        },

        # Assembles the numeric series (and external regressors) over the complete
        # cases and stores the series plot state.
        # ES: ensambla las series numéricas (y regresores externos) sobre los casos
        # completos y guarda el state del gráfico de la serie.
        .assembleSeries = function(date_var, exogenous, model, series) {
                . <- .al_lang(self$options)$tr
                raw_data <- self$data
                series_mat <- sapply(series, function(v) jmvcore::toNumeric(raw_data[[v]]))
                if (is.null(dim(series_mat))) series_mat <- matrix(series_mat, ncol = length(series))
                colnames(series_mat) <- series

                has_xreg <- model %in% c("arima", "sarima") && !is.null(exogenous) && length(exogenous) > 0
                if (has_xreg) {
                    xreg_mat <- sapply(exogenous, function(v) jmvcore::toNumeric(raw_data[[v]]))
                    if (is.null(dim(xreg_mat))) xreg_mat <- matrix(xreg_mat, ncol = length(exogenous))
                    colnames(xreg_mat) <- exogenous
                    combined_mat <- cbind(series_mat, xreg_mat)
                } else {
                    xreg_mat <- NULL
                    combined_mat <- series_mat
                }

                complete_rows <- stats::complete.cases(combined_mat)
                n_total <- nrow(combined_mat)
                n_complete <- sum(complete_rows)
                series_mat <- series_mat[complete_rows, , drop = FALSE]
                if (has_xreg) xreg_mat <- xreg_mat[complete_rows, , drop = FALSE]

                x_labels <- if (!is.null(date_var)) {
                    tryCatch({
                        raw_dates <- raw_data[[date_var]][complete_rows]
                        parsed <- as.Date(as.character(raw_dates))
                        if (all(is.na(parsed))) as.character(raw_dates) else parsed
                    }, error = function(e) NULL)
                } else {
                    NULL
                }
                if (is.null(x_labels) || length(x_labels) != nrow(series_mat))
                    x_labels <- seq_len(nrow(series_mat))

                # The tests use the order of the rows, not the dates, so rows
                # that are not in date order make every lag wrong (jamovi
                # audit of 1.8.4).
                # ES: las pruebas usan el orden de las filas, no las fechas, así
                # que filas fuera de orden hacen que todos los rezagos fallen.
                if (inherits(x_labels, "Date") && length(x_labels) > 1 &&
                    isTRUE(any(diff(as.numeric(x_labels)) <= 0, na.rm = TRUE)))
                    .al_notice(self, "diagnosticsResults",
                        .("The dates are not in increasing order. The tests use the order of the rows, so sort the data by date before relying on these diagnostics."))

                if (nrow(series_mat) > 0) {
                    private$.plotSeriesData <- do.call(rbind, lapply(series, function(v) {
                        data.frame(
                            x = x_labels,
                            y = as.numeric(series_mat[, v]),
                            series = v,
                            stringsAsFactors = FALSE
                        )
                    }))
                    private$.plotIsDate <- inherits(x_labels, "Date")

                    # jamovi review finding (HIGH severity): exporting results to PDF/
                    # image renders each Image in a fresh context where private$ fields
                    # (live only within the .run() instance that set them) are empty, so
                    # plot data must survive export via setState()/image$state instead —
                    # same pattern already used by ordcheck.b.R (linearityPlot/
                    # influencePlot) and groupcheck.b.R (distributionPlot and others).
                    # ES: hallazgo de la revisión de jamovi (severidad ALTA): exportar
                    # resultados a PDF/imagen renderiza cada Image en un contexto nuevo
                    # donde los campos private$ (vivos solo dentro de la instancia de
                    # .run() que los fijó) están vacíos, así que los datos del gráfico
                    # deben sobrevivir a la exportación vía setState()/image$state — el
                    # mismo patrón ya usado en ordcheck.b.R (linearityPlot/
                    # influencePlot) y groupcheck.b.R (distributionPlot y otros).
                    self$results$seriesPlot$setState(list(
                        data = private$.plotSeriesData,
                        isDate = private$.plotIsDate
                    ))
                }

            # TRUE when rows were dropped between observations (not only at
            # the start or end), so lags and seasons are no longer evenly spaced.
            # ES: TRUE cuando se quitaron filas entre observaciones (no solo al
            # principio o al final), así que los rezagos ya no son equidistantes.
            idx <- which(complete_rows)
            internal_gaps <- length(idx) > 0 && any(diff(idx) > 1)

            list(series_mat = series_mat, xreg_mat = xreg_mat, n_total = n_total,
                 n_complete = n_complete, internal_gaps = internal_gaps)
        },

        .run = function() {

            series <- self$options$series
            date_var <- self$options$dateVar
            exogenous <- self$options$exogenous
            model <- self$options$model
            freq <- self$options$frequency
            if (is.null(freq) || is.na(freq) || freq < 1) freq <- 1

            private$.plotModel <- model
            private$.plotSeriesData <- NULL
            private$.plotIsDate <- FALSE
            private$.plotAcfData <- NULL
            private$.plotPacfData <- NULL
            private$.plotResidualsData <- NULL
            private$.plotVolatilityData <- NULL
            private$.plotN <- NULL

            # -----------------------------------------------------------------------------
            # Translator for this run (AssumptionsLab standard, see shared-helpers.R).
            # ES: Traductor de esta ejecución (estándar AssumptionsLab).
            # -----------------------------------------------------------------------------
            lang <- .al_lang(self$options)

            . <- lang$tr

            .res <- private$.runHelpers(., lang)
            txt <- .res$txt
            html_block <- .res$html_block
            set_html_safe <- .res$set_html_safe
            fmt_stat <- .res$fmt_stat
            classify <- .res$classify
            arch_lm_test <- .res$arch_lm_test

            # -----------------------------------------------------------------------------
            # Diagnostic row accumulator. Each call classifies one test result into a
            # graded evidence tier and, when the tier is "moderate" or "clear" (or the
            # row is purely informational), attaches the model-specific recommended
            # action fetched from texts.R ("time" section, "actions" key).
            # ES: Acumulador de filas de diagnóstico. Cada llamada clasifica un
            # resultado de prueba en un nivel de evidencia gradual y, cuando el nivel es
            # "moderada" o "clara" (o la fila es puramente informativa), adjunta la
            # acción recomendada específica del modelo, obtenida de texts.R (sección
            # "time", clave "actions").
            # -----------------------------------------------------------------------------
            results_rows <- list()
            actions_rows <- list()
            model_actions <- NULL

            # -----------------------------------------------------------------------------
            # Synthesis accumulator for the "Lectura metodológica" panel. Parallel to
            # results_rows but internal-only (never rendered as a jamovi table): each
            # entry keeps the raw evidence tier and test label under its action_key
            # ("domain"), so build_methodological_reading() can group results by
            # diagnostic domain and generate real prose from the actual run instead of
            # static text. See texts.R "time.reading" for the templates.
            # ES: Acumulador de síntesis para el panel "Lectura metodológica". Paralelo
            # a results_rows pero solo interno (nunca se renderiza como tabla jamovi):
            # cada entrada guarda el nivel de evidencia crudo y la etiqueta de la
            # prueba bajo su action_key ("dominio"), para que
            # build_methodological_reading() pueda agrupar resultados por dominio de
            # diagnóstico y generar prosa real a partir de la corrida en vez de texto
            # estático. Ver texts.R "time.reading" para las plantillas.
            # -----------------------------------------------------------------------------
            synthesis_rows <- list()
            model_fitted <- FALSE

            # Long explanatory sentences (e.g. push_note() notices, or the GARCH
            # pre-fit ARCH-LM elaboration) no longer go directly into the narrow
            # "Evidencia" cell -- that's what was forcing horizontal scroll in the
            # live results panel. Instead the cell holds a short label and the full
            # text is attached as a table footnote (renders wrapped, below the
            # table) via note_footnotes, applied after the table rows are added.
            # ES: Las oraciones largas (p. ej. los avisos de push_note(), o la
            # aclaración del ARCH-LM previo al ajuste en GARCH) ya no van directo a
            # la celda estrecha de "Evidencia" -- eso era lo que forzaba el scroll
            # horizontal en el panel de resultados en vivo. En su lugar, la celda
            # lleva una etiqueta corta y el texto completo se adjunta como nota al
            # pie de la tabla (se renderiza envuelto, debajo de la tabla) vía
            # note_footnotes, aplicado después de agregar las filas.
            note_footnotes <- list()

            .res <- private$.readingHelpers(., txt)
            build_methodological_reading <- .res$build_methodological_reading

            push_diag <- function(test, statistic, p, direction = "low_bad",
                                   action_key = NULL, force_action = FALSE,
                                   evidence_override = NULL, tier_override = NULL,
                                   footnote = NULL) {
                if (!is.null(tier_override)) {
                    default_label <- switch(tier_override,
                        none = .("No evidence against"),
                        moderate = .("Moderate evidence"),
                        clear = .("Clear evidence of deviation"),
                        .("Informational")
                    )
                    cl <- list(tier = tier_override,
                               label = if (!is.null(evidence_override)) evidence_override else default_label)
                } else if (!is.null(evidence_override)) {
                    cl <- list(tier = "info", label = evidence_override)
                } else {
                    cl <- classify(p, direction)
                }
                # A number column, so the value follows jamovi's number format.
                # ES: columna numérica, para que siga el formato de jamovi.
                statistic_num <- suppressWarnings(as.numeric(statistic))
                statistic_num <- if (length(statistic_num) == 1 && is.finite(statistic_num)) statistic_num else ""
                row_idx <- as.integer(length(results_rows) + 1)
                results_rows[[row_idx]] <<- list(
                    test = test,
                    statistic = statistic_num,
                    pvalue = if (is.null(p) || length(p) == 0 || is.na(p)) "" else as.numeric(p),
                    evidence = cl$label
                )
                if (!is.null(footnote))
                    note_footnotes[[length(note_footnotes) + 1]] <<- list(row = row_idx, text = footnote)
                show_action <- isTRUE(force_action) || cl$tier %in% c("moderate", "clear")
                if (show_action && !is.null(action_key)) {
                    action_entry <- if (!is.null(model_actions)) model_actions[[action_key]] else NULL
                    connector <- switch(cl$tier,
                        clear = .("It is recommended to {suggestion}"),
                        moderate = .("It may be worth considering {suggestion}"),
                        .("It may be advisable to consider {suggestion}")
                    )
                    if (is.null(action_entry)) {
                        action_text <- .("No specific recommendation is registered for this diagnostic.")
                    } else if (is.list(action_entry)) {
                        just <- action_entry$justification
                        sugg <- action_entry$suggestion
                        action_text <- paste0(
                            if (!is.null(just) && nzchar(just)) paste0(just, " ") else "",
                            jmvcore::format(connector, suggestion = sugg)
                        )
                    } else {
                        # Backward-compatible fallback for any action entry still stored
                        # as a plain string rather than list(justification=, suggestion=).
                        action_text <- action_entry
                    }
                    actions_rows[[length(actions_rows) + 1]] <<- list(test = test, action = action_text)
                }
                if (!is.null(action_key)) {
                    synthesis_rows[[length(synthesis_rows) + 1]] <<- list(
                        domain = action_key,
                        tier = cl$tier,
                        test = test
                    )
                }
                invisible(NULL)
            }

            push_note <- function(message) {
                row_idx <- as.integer(length(results_rows) + 1)
                results_rows[[row_idx]] <<- list(
                    test = .("Note"),
                    statistic = "\u2014",
                    pvalue = "",
                    evidence = .("See note below")
                )
                note_footnotes[[length(note_footnotes) + 1]] <<- list(row = row_idx, text = message)
                invisible(NULL)
            }

            # -----------------------------------------------------------------------------
            # Model description: what the selected model is, when to use it, what it
            # offers and its main limitations, so this decision is not left implicit.
            # ES: Descripción del modelo: qué es el modelo seleccionado, cuándo usarlo,
            # qué ofrece y sus principales limitaciones, para que esta decisión no
            # quede implícita.
            # -----------------------------------------------------------------------------
            model_descriptions <- txt("time", "modelDescriptions")
            model_description <- model_descriptions[[model]]
            if (!is.null(model_description))
                set_html_safe("modelDescription", html_block(NULL, model_description, paragraphs = FALSE))

            # -----------------------------------------------------------------------------
            # Guard: decide whether the diagnostic battery can run at all (enough
            # series selected), before touching any data. The model packages are
            # in Imports, so they are always installed.
            # ES: Guarda: decide si la batería de diagnóstico puede ejecutarse (series
            # suficientes seleccionadas), antes de tocar cualquier dato. Los paquetes
            # de los modelos están en Imports, así que siempre están instalados.
            # -----------------------------------------------------------------------------
            n_series <- if (is.null(series)) 0 else length(series)
            needs_multivariate <- model %in% c("var", "vecm")
            min_series_needed <- if (needs_multivariate) 2 else 1

            notice <- NULL

            if (n_series == 0) {
                notice <- .("Select at least one time series to run the diagnostics below.")
            } else if (n_series < min_series_needed) {
                notice <- .("VAR and VECM require at least two series. Add another series or choose a univariate model.")
            }

            if (!is.null(notice)) {
                # A native jamovi notice above the diagnostics, which stay
                # in place (empty) instead of disappearing.
                # ES: Un aviso nativo de jamovi sobre los diagnósticos, que
                # quedan en su lugar (vacíos) en vez de ocultarse.
                .al_notice(self, "diagnosticsResults", notice)
                self$results$diagnosticsResults$deleteRows()
                self$results$diagnosticsActions$deleteRows()
            } else {

                model_actions <- txt("time", "actions")[[model]]

                # -----------------------------------------------------------------------------
                # ARIMA, SARIMA, ETS and GARCH analyse one series. Keep only the first
                # one before the complete-case step, so that gaps in the other series
                # do not remove observations, and say which one was analysed. External
                # regressors only enter ARIMA and SARIMA; say so when they are ignored.
                # ES: ARIMA, SARIMA, ETS y GARCH analizan una sola serie. Se conserva
                # solo la primera antes del paso de casos completos, para que los huecos
                # de las demás series no quiten observaciones, y se dice cuál se analizó.
                # Los regresores externos solo entran en ARIMA y SARIMA; se avisa cuando
                # se ignoran.
                # -----------------------------------------------------------------------------
                if (!needs_multivariate && length(series) > 1) {
                    .al_notice(self, "diagnosticsResults", jmvcore::format(
                        .("This model uses one series. Only {used} was analyzed; choose VAR or VECM to analyze several series together."),
                        used = series[1]))
                    series <- series[1]
                }

                if (!model %in% c("arima", "sarima") && length(exogenous) > 0) {
                    .al_notice(self, "diagnosticsResults", jmvcore::format(
                        .("External variables are only used by ARIMA and SARIMA, so this model leaves out: {vars}."),
                        vars = paste(exogenous, collapse = ", ")))
                }

                # -----------------------------------------------------------------------------
                # Assemble the numeric data for the selected series. Rows with any
                # missing value across the selected series are dropped (complete cases);
                # this shifts temporal spacing when missingness is not at the edges,
                # so a native notice warns the user when it happens.
                # ES: Ensamblar los datos numéricos de las series seleccionadas. Se
                # descartan las filas con algún valor faltante en las series
                # seleccionadas (casos completos); esto puede alterar el espaciado
                # temporal si la falta de datos no está en los bordes, lo cual se
                # advierte al usuario cuando ocurre.
                # -----------------------------------------------------------------------------
                .res <- private$.assembleSeries(date_var, exogenous, model, series)
                series_mat <- .res$series_mat
                xreg_mat <- .res$xreg_mat
                n_total <- .res$n_total
                n_complete <- .res$n_complete

                if (isTRUE(.res$internal_gaps)) {
                    .al_notice(self, "diagnosticsResults",
                        .("The series has missing values between observations. They were removed, so lags and seasonal periods are not evenly spaced and the diagnostics may be misleading."))
                }

                if (n_complete < n_total) {
                    push_note(jmvcore::format(.("{nTotal} row(s) with missing data were excluded ({nComplete} of {nTotal2} used)."), nTotal = n_total - n_complete, nComplete = n_complete, nTotal2 = n_total))
                }

                min_obs <- if (needs_multivariate) 30 else 20
                model_fitted <- FALSE

                if (n_complete < min_obs) {

                    push_note(jmvcore::format(.("Too few complete observations ({nComplete}) to run this model's diagnostics reliably; at least {minObs} are recommended."), nComplete = n_complete, minObs = min_obs))

                } else {

                    diag_result <- tryCatch({
                        model_fitted <- switch(model,
                            arima = private$.computeArima(series_mat[, 1], freq, ., push_diag, push_note, arch_lm_test, fmt_stat, xreg_mat),
                            sarima = private$.computeSarima(series_mat[, 1], freq, ., push_diag, push_note, arch_lm_test, fmt_stat, xreg_mat),
                            ets = private$.computeEts(series_mat[, 1], freq, ., push_diag, push_note, arch_lm_test, fmt_stat),
                            var = private$.computeVar(series_mat, ., push_diag, push_note, arch_lm_test, fmt_stat),
                            vecm = private$.computeVecm(series_mat, ., push_diag, push_note, arch_lm_test, fmt_stat),
                            garch = private$.computeGarch(series_mat[, 1], ., push_diag, push_note, arch_lm_test, fmt_stat),
                            push_note(.("Unknown model."))
                        )
                        model_fitted <- isTRUE(model_fitted)
                        NULL
                    }, error = function(e) {
                        conditionMessage(e)
                    })

                    if (!is.null(diag_result)) {
                        push_note(jmvcore::format(.("The diagnostic battery could not complete: {diagResult}"), diagResult = diag_result))
                    }
                }

                for (i in seq_along(results_rows))
                    .al_add_row(self$results$diagnosticsResults, i, values = results_rows[[i]])

                for (fn in note_footnotes)
                    self$results$diagnosticsResults$addFootnote(col = "evidence", note = fn$text, rowNo = fn$row)

                for (i in seq_along(actions_rows))
                    .al_add_row(self$results$diagnosticsActions, i, values = actions_rows[[i]])
            }

            # -----------------------------------------------------------------------------
            # Plot visibility is declared in timecheck.r.yaml (showPlots and the model
            # each plot applies to). Here, once the series are selected, a plot that
            # applies to the model but could not be computed gets an error that says
            # why, instead of an empty frame.
            # ES: La visibilidad de los gráficos se declara en timecheck.r.yaml
            # (showPlots y el modelo al que aplica cada gráfico). Aquí, con las series
            # ya seleccionadas, un gráfico que aplica al modelo pero no pudo calcularse
            # recibe un error que explica por qué, en vez de un marco vacío.
            # -----------------------------------------------------------------------------
            if (isTRUE(self$options$showPlots) && is.null(notice))
                private$.setPlotErrors(model, .)

            private$.fillFoundations(model, txt, html_block, set_html_safe)

            # -----------------------------------------------------------------------------
            # Guide / interpretation / scope panels.
            # ES: Paneles de guía / interpretación / alcance.
            # -----------------------------------------------------------------------------
            set_html_safe("intro", html_block(NULL, txt("time", "intro"), paragraphs = FALSE))
            set_html_safe("interpretation", html_block(NULL, build_methodological_reading(model, synthesis_rows, model_fitted), paragraphs = FALSE))
            set_html_safe("implementationNotes", html_block(NULL, txt("time", "scopeNote"), paragraphs = FALSE))
        },

        .fillModelProfile = function(series, exogenous, model, ., txt) {
            # -----------------------------------------------------------------------------
            # Model profile: which series (if any) and which model are active.
            # ES: Perfil del modelo: qué serie (si la hay) y qué modelo están activos.
            # -----------------------------------------------------------------------------
            model_labels <- txt("time", "modelLabels")
            model_label <- model_labels[[model]]
            if (is.null(model_label))
                model_label <- model

            # Univariate models analyse only the first series (see .run()).
            # ES: Los modelos univariantes analizan solo la primera serie (ver .run()).
            if (!model %in% c("var", "vecm") && length(series) > 1)
                series <- series[1]

            series_value <- if (is.null(series) || length(series) == 0) {
                txt("time", "noSeriesSelected")
            } else {
                paste(series, collapse = ", ")
            }

            profile_table <- self$results$modelProfile
            profile_table$deleteRows()
            .al_add_row(profile_table, "series", values = list(
                element = txt("time", "seriesRowLabel"),
                value = series_value
            ))
            .al_add_row(profile_table, "model", values = list(
                element = txt("time", "modelRowLabel"),
                value = model_label
            ))

            if (model %in% c("arima", "sarima") && !is.null(exogenous) && length(exogenous) > 0) {
                .al_add_row(profile_table, "exogenous", values = list(
                    element = .("External regressors (ARIMAX/SARIMAX)"),
                    value = paste(exogenous, collapse = ", ")
                ))
            }

            invisible(NULL)
        },

        .fillConditions = function(model, txt) {
            # -----------------------------------------------------------------------------
            # Static assumption/condition matrix for the selected model, split into two
            # narrower tables so no row is cut off in the results panel.
            # ES: Matriz estática de supuestos/condiciones para el modelo seleccionado,
            # dividida en dos tablas más angostas para que ninguna fila quede cortada
            # en el panel de resultados.
            # -----------------------------------------------------------------------------
            matrix_data <- txt("time", "matrix")
            model_rows <- matrix_data[[model]]

            conditions_table <- self$results$conditionsMatrix
            decisions_table <- self$results$decisionsMatrix
            conditions_table$deleteRows()
            decisions_table$deleteRows()

            if (!is.null(model_rows)) {
                for (i in seq_along(model_rows)) {
                    row <- model_rows[[i]]
                    .al_add_row(conditions_table, i, values = list(
                        area = row[1],
                        condition = row[2],
                        diagnostic = row[3]
                    ))
                    .al_add_row(decisions_table, i, values = list(
                        area = row[1],
                        condition = row[2],
                        role = row[4],
                        decision = row[5]
                    ))
                }
            }

            invisible(NULL)
        },

        .fillFoundations = function(model, txt, html_block, set_html_safe) {
            # -----------------------------------------------------------------------------
            # Methodological foundations: for the selected model, concatenate the
            # relevant cited foundation blocks (texts.R "time.foundations") so every
            # empirical test shown above is backed by its primary methodological
            # source, following the Documento Maestro's bibliographic-integration
            # principle.
            # ES: Fundamentos metodológicos: para el modelo seleccionado, concatena
            # los bloques de fundamento citados relevantes (texts.R
            # "time.foundations") para que cada prueba empírica mostrada arriba esté
            # respaldada por su fuente metodológica primaria, siguiendo el principio
            # de integración bibliográfica del Documento Maestro.
            # -----------------------------------------------------------------------------
            foundation_keys <- switch(model,
                arima = c("unitRoot", "ljungBox", "archGarch", "jarqueBera", "autoArima"),
                sarima = c("unitRoot", "seasonalUnitRoot", "ljungBox", "archGarch", "jarqueBera", "autoArima"),
                ets = c("ljungBox", "archGarch", "jarqueBera"),
                var = c("unitRoot", "varFoundations", "parameterStability"),
                vecm = c("unitRoot", "cointegration", "varFoundations", "parameterStability"),
                garch = c("unitRoot", "archGarch", "parameterStability", "asymmetricGarch"),
                character(0)
            )

            foundations_data <- txt("time", "foundations")
            foundations_parts <- vapply(foundation_keys, function(k) {
                block <- foundations_data[[k]]
                if (is.null(block) || length(block) < 2) return("")
                html_block(block[1], block[-1], paragraphs = FALSE)
            }, character(1))
            foundations_parts <- foundations_parts[nzchar(foundations_parts)]
            set_html_safe("foundations", paste(foundations_parts, collapse = "\n"))

            invisible(NULL)
        },

        # -----------------------------------------------------------------------------
        # ARIMA diagnostics: stationarity (ADF/PP/KPSS + ndiffs), a fitted ARIMA
        # model's residual independence (Ljung-Box), residual conditional
        # heteroscedasticity (ARCH-LM), residual normality (Jarque-Bera), AR/MA
        # root stability, and information criteria.
        # ES: Diagnósticos ARIMA: estacionariedad (ADF/PP/KPSS + ndiffs), la
        # independencia de los residuos de un modelo ARIMA ajustado (Ljung-Box), la
        # heterocedasticidad condicional residual (ARCH-LM), la normalidad residual
        # (Jarque-Bera), la estabilidad de las raíces AR/MA y los criterios de
        # información.
        # -----------------------------------------------------------------------------
        # -----------------------------------------------------------------------------
        # Shared ACF/PACF computation for the plots, used by every univariate model
        # (ARIMA, SARIMA, ETS, GARCH). Computed on the raw series independently of
        # whether the model itself was successfully fitted, since ACF/PACF are
        # useful even when a fit fails.
        # ES: Cómputo compartido de ACF/PACF para los gráficos, usado por todos los
        # modelos univariados (ARIMA, SARIMA, ETS, GARCH). Se calcula sobre la serie
        # cruda independientemente de si el modelo en sí se ajustó con éxito, ya que
        # ACF/PACF son útiles incluso cuando un ajuste falla.
        # -----------------------------------------------------------------------------
        .computeAcfPacf = function(x) {
            x <- as.numeric(stats::na.omit(x))
            n <- length(x)
            if (n < 8) return(invisible(NULL))

            max_lag <- min(n - 1, max(10, floor(10 * log10(n))))

            acf_res <- tryCatch(stats::acf(x, lag.max = max_lag, plot = FALSE), error = function(e) NULL)
            if (!is.null(acf_res) && length(acf_res$lag) > 1) {
                private$.plotAcfData <- data.frame(
                    lag = as.numeric(acf_res$lag)[-1],
                    value = as.numeric(acf_res$acf)[-1]
                )
                self$results$acfPlot$setState(list(data = private$.plotAcfData, n = n))
            }

            pacf_res <- tryCatch(stats::pacf(x, lag.max = max_lag, plot = FALSE), error = function(e) NULL)
            if (!is.null(pacf_res) && length(pacf_res$lag) > 0) {
                private$.plotPacfData <- data.frame(
                    lag = as.numeric(pacf_res$lag),
                    value = as.numeric(pacf_res$acf)
                )
                self$results$pacfPlot$setState(list(data = private$.plotPacfData, n = n))
            }

            private$.plotN <- n
            invisible(NULL)
        },

        # Fitted ARIMA/SARIMA/ETS model with its AICc and BIC, in their
        # own table with number columns.
        # ES: modelo ARIMA/SARIMA/ETS ajustado con su AICc y BIC, en una
        # tabla propia con columnas numéricas.
        .fillModelFit = function(fit) {
            label <- tryCatch({
                if (inherits(fit, "ets")) {
                    fit$method
                } else {
                    a <- fit$arma
                    lab <- sprintf("ARIMA(%d,%d,%d)", a[1], a[6], a[2])
                    if (a[5] > 1 && (a[3] + a[4] + a[7]) > 0)
                        lab <- paste0(lab, sprintf("(%d,%d,%d)[%d]", a[3], a[7], a[4], a[5]))
                    lab
                }
            }, error = function(e) "")
            num <- function(x) if (length(x) == 1 && is.finite(x)) as.numeric(x) else ""
            .al_add_row(self$results$modelFit, "fit", list(
                model = label, aicc = num(fit$aicc), bic = num(fit$bic)))
            invisible(NULL)
        },

        .computeArima = function(x, freq, ., push_diag, push_note, arch_lm_test, fmt_stat, xreg = NULL) {
            . <- .al_lang(self$options)$tr

            x <- as.numeric(stats::na.omit(x))
            n <- length(x)
            private$.computeAcfPacf(x)

            # auto.arima() chooses the differencing itself, so the unit-root
            # tests on the original series only guide the choice of d and stay
            # out of the overall verdict (jamovi audit of 1.8.4).
            # ES: auto.arima() elige la diferenciación, así que las pruebas en
            # la serie original solo orientan la elección de d y quedan fuera
            # del veredicto final.
            private$.pushStationarityBattery(x, ., push_diag, informational = TRUE,
                first_footnote = .("These tests use the original series and only guide the choice of the differencing order (d). auto.arima chose the differencing of the fitted model, so they are not part of the overall verdict."))

            nd <- tryCatch(forecast::ndiffs(x), error = function(e) NA)
            push_diag(.("Suggested differencing (ndiffs)"),
                      as.character(nd), NA, evidence_override = .("Informational"),
                      action_key = "ndiffs", force_action = (!is.na(nd) && nd > 0))

            has_xreg <- !is.null(xreg) && nrow(xreg) == n
            if (has_xreg)
                push_note(.("External regressors were included: this is an ARIMAX fit, not a plain ARIMA."))

            fit <- tryCatch(
                if (has_xreg) forecast::auto.arima(x, xreg = xreg, seasonal = FALSE)
                else forecast::auto.arima(x, seasonal = FALSE),
                error = function(e) NULL
            )
            if (is.null(fit)) {
                push_note(.("The ARIMA model could not be fitted (auto.arima)."))
                return(invisible(FALSE))
            }

            resid <- as.numeric(stats::residuals(fit))
            private$.plotResidualsData <- data.frame(x = seq_along(resid), residual = resid)
            self$results$residualsPlot$setState(private$.plotResidualsData)
            # Only ARMA terms (p + q + P + Q) reduce the Ljung-Box df;
            # intercept, drift and external regressors do not.
            # ES: solo los términos ARMA restan grados de libertad.
            n_params <- sum(fit$arma[1:4])
            private$.pushResidualBattery(resid, ., push_diag, arch_lm_test, n_params)

            roots_ok <- tryCatch({
                ar_coef <- fit$model$phi
                ma_coef <- fit$model$theta
                min_mod <- Inf
                if (!is.null(ar_coef) && length(ar_coef) > 0 && any(ar_coef != 0)) {
                    r <- polyroot(c(1, -ar_coef))
                    min_mod <- min(min_mod, Mod(r))
                }
                if (!is.null(ma_coef) && length(ma_coef) > 0 && any(ma_coef != 0)) {
                    r <- polyroot(c(1, ma_coef))
                    min_mod <- min(min_mod, Mod(r))
                }
                min_mod
            }, error = function(e) NA)

            if (!is.na(roots_ok) && is.finite(roots_ok)) {
                ok <- roots_ok > 1
                push_diag(.("AR/MA root stability"),
                          roots_ok, NA,
                          evidence_override = if (ok) .("No evidence against")
                                              else .("Clear evidence of deviation"),
                          tier_override = if (ok) "none" else "clear",
                          action_key = "roots", force_action = !ok)
            } else if (is.na(roots_ok)) {
                push_diag(.("AR/MA root stability"), NA, NA,
                          evidence_override = .("Not computable"),
                          tier_override = "na", footnote = .("Root stability could not be computed for this model's AR/MA polynomial."))
            } else {
                push_diag(.("AR/MA root stability"), NA, NA,
                          evidence_override = .("Not applicable"),
                          tier_override = "na", footnote = .("The selected model has no AR or MA terms, so there is no polynomial whose roots to check."))
            }

            private$.fillModelFit(fit)

            invisible(TRUE)
        },

        # -----------------------------------------------------------------------------
        # SARIMA diagnostics: everything ARIMA checks, plus seasonal unit-root
        # evidence (OCSB, Canova-Hansen via nsdiffs) and a seasonal-lag Ljung-Box on
        # the fitted seasonal model's residuals.
        # ES: Diagnósticos SARIMA: todo lo que revisa ARIMA, más evidencia de raíz
        # unitaria estacional (OCSB, Canova-Hansen vía nsdiffs) y un Ljung-Box a
        # rezago estacional sobre los residuos del modelo estacional ajustado.
        # -----------------------------------------------------------------------------
        .computeSarima = function(x, freq, ., push_diag, push_note, arch_lm_test, fmt_stat, xreg = NULL) {
            . <- .al_lang(self$options)$tr

            x <- as.numeric(stats::na.omit(x))
            n <- length(x)
            private$.computeAcfPacf(x)

            # auto.arima() chooses the differencing itself, so the unit-root
            # tests on the original series only guide the choice of d and stay
            # out of the overall verdict (jamovi audit of 1.8.4).
            # ES: auto.arima() elige la diferenciación, así que las pruebas en
            # la serie original solo orientan la elección de d y quedan fuera
            # del veredicto final.
            private$.pushStationarityBattery(x, ., push_diag, informational = TRUE,
                first_footnote = .("These tests use the original series and only guide the choice of the differencing order (d). auto.arima chose the differencing of the fitted model, so they are not part of the overall verdict."))

            nd <- tryCatch(forecast::ndiffs(x), error = function(e) NA)
            push_diag(.("Suggested non-seasonal differencing (ndiffs)"),
                      as.character(nd), NA, evidence_override = .("Informational"),
                      action_key = "ndiffs", force_action = (!is.na(nd) && nd > 0))

            xt <- stats::ts(x, frequency = freq)

            if (freq > 1) {
                nsd <- tryCatch(forecast::nsdiffs(xt, test = "ch"), error = function(e) NA)
                push_diag(.("Suggested seasonal differencing (Canova-Hansen)"),
                          as.character(nsd), NA, evidence_override = .("Informational"),
                          action_key = "nsdiffs", force_action = (!is.na(nsd) && nsd > 0))

                nso <- tryCatch(forecast::nsdiffs(xt, test = "ocsb"), error = function(e) NA)
                push_diag(.("Suggested seasonal differencing (OCSB)"),
                          as.character(nso), NA, evidence_override = .("Informational"),
                          action_key = "nsdiffs", force_action = (!is.na(nso) && nso > 0))
            } else {
                push_note(.("Seasonal frequency is 1 (no seasonal cycle); seasonal diagnostics were skipped."))
            }

            has_xreg <- !is.null(xreg) && nrow(xreg) == n
            if (has_xreg)
                push_note(.("External regressors were included: this is a SARIMAX fit, not a plain SARIMA."))

            fit <- tryCatch(
                if (has_xreg) forecast::auto.arima(xt, xreg = xreg, seasonal = (freq > 1))
                else forecast::auto.arima(xt, seasonal = (freq > 1)),
                error = function(e) NULL
            )
            if (is.null(fit)) {
                push_note(.("The SARIMA model could not be fitted (auto.arima)."))
                return(invisible(FALSE))
            }

            resid <- as.numeric(stats::residuals(fit))
            private$.plotResidualsData <- data.frame(x = seq_along(resid), residual = resid)
            self$results$residualsPlot$setState(private$.plotResidualsData)
            # Only ARMA terms (p + q + P + Q) reduce the Ljung-Box df;
            # intercept, drift and external regressors do not.
            # ES: solo los términos ARMA restan grados de libertad.
            n_params <- sum(fit$arma[1:4])

            private$.pushResidualBattery(resid, ., push_diag, arch_lm_test, n_params)

            if (freq > 1 && n > 2 * freq) {
                lb_lag_s <- min(3 * freq, n - 1)
                lb_s <- tryCatch(stats::Box.test(resid, lag = lb_lag_s, type = "Ljung-Box",
                                                  fitdf = min(n_params, lb_lag_s - 1)),
                                  error = function(e) NULL)
                if (!is.null(lb_s) && is.finite(lb_s$statistic) && !is.na(lb_s$p.value)) {
                    push_diag(.("Ljung-Box at seasonal lags"),
                              lb_s$statistic, lb_s$p.value, "low_bad", "ljungBoxSeasonal")
                } else {
                    push_diag(.("Ljung-Box at seasonal lags"), NA, NA,
                              "low_bad", "ljungBoxSeasonal", footnote = jmvcore::format(.("Could not be computed with {value} residuals at the seasonal lag order ({lbLagS})."), value = n, lbLagS = lb_lag_s))
                }
            }

            roots_ok <- tryCatch({
                ar_coef <- fit$model$phi
                ma_coef <- fit$model$theta
                min_mod <- Inf
                if (!is.null(ar_coef) && length(ar_coef) > 0 && any(ar_coef != 0)) {
                    r <- polyroot(c(1, -ar_coef))
                    min_mod <- min(min_mod, Mod(r))
                }
                if (!is.null(ma_coef) && length(ma_coef) > 0 && any(ma_coef != 0)) {
                    r <- polyroot(c(1, ma_coef))
                    min_mod <- min(min_mod, Mod(r))
                }
                min_mod
            }, error = function(e) NA)

            if (!is.na(roots_ok) && is.finite(roots_ok)) {
                ok <- roots_ok > 1
                push_diag(.("AR/MA root stability"),
                          roots_ok, NA,
                          evidence_override = if (ok) .("No evidence against")
                                              else .("Clear evidence of deviation"),
                          tier_override = if (ok) "none" else "clear",
                          action_key = "roots", force_action = !ok)
            } else if (is.na(roots_ok)) {
                push_diag(.("AR/MA root stability"), NA, NA,
                          evidence_override = .("Not computable"),
                          tier_override = "na", footnote = .("Root stability could not be computed for this model's AR/MA polynomial."))
            } else {
                push_diag(.("AR/MA root stability"), NA, NA,
                          evidence_override = .("Not applicable"),
                          tier_override = "na", footnote = .("The selected model has no AR or MA terms, so there is no polynomial whose roots to check."))
            }

            private$.fillModelFit(fit)

            invisible(TRUE)
        },

        # -----------------------------------------------------------------------------
        # ETS diagnostics: residual independence (Ljung-Box), residual conditional
        # heteroscedasticity (ARCH-LM), residual normality (Jarque-Bera), and
        # information criteria. No unit-root testing: ETS models level, trend, and
        # seasonality directly rather than assuming a fixed differencing order.
        # ES: Diagnósticos ETS: independencia de los residuos (Ljung-Box),
        # heterocedasticidad condicional residual (ARCH-LM), normalidad residual
        # (Jarque-Bera) y criterios de información. Sin prueba de raíz unitaria: ETS
        # modela nivel, tendencia y estacionalidad directamente en vez de asumir un
        # orden de diferenciación fijo.
        # -----------------------------------------------------------------------------
        .computeEts = function(x, freq, ., push_diag, push_note, arch_lm_test, fmt_stat) {
            . <- .al_lang(self$options)$tr

            x <- as.numeric(stats::na.omit(x))
            n <- length(x)
            private$.computeAcfPacf(x)
            xt <- stats::ts(x, frequency = freq)

            fit <- tryCatch(forecast::ets(xt), error = function(e) NULL)
            if (is.null(fit)) {
                push_note(.("The ETS model could not be fitted."))
                return(invisible(FALSE))
            }

            resid <- as.numeric(stats::residuals(fit))
            private$.plotResidualsData <- data.frame(x = seq_along(resid), residual = resid)
            self$results$residualsPlot$setState(private$.plotResidualsData)

            private$.pushResidualBattery(resid, ., push_diag, arch_lm_test)

            private$.fillModelFit(fit)

            invisible(TRUE)
        },

        # -----------------------------------------------------------------------------
        # Precondition check shared by every ADF/PP/KPSS call. A failed unit-root
        # test is rarely a random computational glitch - it is almost always because
        # the series is too short for the test's own minimum lag/df requirements, or
        # because it has no variation at all (a constant series has zero
        # differences, which makes the underlying regression degenerate). Detecting
        # these up front turns a silently-vanished row into a specific,
        # methodologically grounded explanation instead of a generic failure.
        # ES: Verificación de precondición compartida por cada llamada a ADF/PP/KPSS.
        # Que una prueba de raíz unitaria falle rara vez es un fallo computacional
        # aleatorio - casi siempre es porque la serie es demasiado corta para los
        # requisitos mínimos de rezago/grados de libertad de la propia prueba, o
        # porque no tiene ninguna variación (una serie constante tiene diferencias
        # nulas, lo que degenera la regresión subyacente). Detectar esto de antemano
        # convierte una fila que desaparece en silencio en una explicación
        # específica y metodológicamente fundamentada, en vez de un fallo genérico.
        # -----------------------------------------------------------------------------
        .tsPrecheckReason = function(x, .) {
            . <- .al_lang(self$options)$tr
            x <- x[is.finite(x)]
            n <- length(x)
            if (n < 8) {
                return(jmvcore::format(.("the series has only {value} usable observations (fewer than the ~8 these tests need)"), value = n))
            }
            sd_x <- stats::sd(x, na.rm = TRUE)
            if (!is.finite(sd_x) || sd_x == 0) {
                return(.("the series has no variation (it is constant)"))
            }
            NULL
        },

        # -----------------------------------------------------------------------------
        # Shared per-variable stationarity loop (ADF/PP/KPSS) used by ARIMA, SARIMA,
        # GARCH, VAR and VECM. Every test is pushed as a row - never silently
        # omitted - falling back to a "Not computable" tier (the same convention
        # already used for a failed ARCH-LM) with a footnote naming the specific
        # methodological reason when one is known, matching how the module treats
        # every other diagnostic: no comparison the reader cannot audit disappears
        # without a trace.
        # ES: Bucle compartido de estacionariedad por variable (ADF/PP/KPSS) usado
        # por ARIMA, SARIMA, GARCH, VAR y VECM. Cada prueba se agrega como fila -
        # nunca se omite en silencio - recurriendo al nivel "No calculable" (la
        # misma convención ya usada para un ARCH-LM fallido) con una nota al pie que
        # nombra la razón metodológica específica cuando se conoce, igual que el
        # módulo trata cualquier otro diagnóstico: ninguna comparación que el
        # lector no pueda auditar desaparece sin dejar rastro.
        # -----------------------------------------------------------------------------
        .stationarityPerVariable = function(mat, ., push_diag, informational = FALSE, first_footnote = NULL) {
            for (v in colnames(mat)) {
                xv <- as.numeric(mat[, v])
                private$.pushStationarityBattery(xv, ., push_diag, label = paste0(" (", v, ")"),
                    informational = informational, first_footnote = first_footnote)
                first_footnote <- NULL
            }
            invisible(NULL)
        },

        # informational = TRUE shows the tests with their statistic and p but
        # as "Informational", outside the verdict (ARIMA/SARIMA on the original
        # series, VECM on the levels). first_footnote goes on the first row.
        # ES: informational = TRUE muestra las pruebas con su estadístico y p
        # pero como "Informativo", fuera del veredicto. first_footnote va en la
        # primera fila.
        .pushStationarityBattery = function(x, ., push_diag, label = "", informational = FALSE, first_footnote = NULL) {
            . <- .al_lang(self$options)$tr
            reason <- private$.tsPrecheckReason(x, .)

            run_one <- function(name, fit_fun, direction, p_range) {
                label_txt <- paste0(name, label)
                extra_note <- first_footnote
                first_footnote <<- NULL
                join_notes <- function(...) {
                    notes <- Filter(function(z) !is.null(z) && nzchar(z), list(...))
                    if (length(notes) == 0) NULL else paste(unlist(notes), collapse = " ")
                }
                res <- tryCatch(suppressWarnings(fit_fun()), error = function(e) NULL)
                # Some of these tests do not throw on a degenerate input (e.g.
                # tseries::adf.test() on a constant series returns statistic = NaN,
                # p.value = NA instead of erroring) - that is still a failure to
                # report, not a real result, so it is treated the same as a
                # caught error below rather than silently showing "NaN"/"NA".
                # ES: algunas de estas pruebas no lanzan error ante una entrada
                # degenerada (p. ej. tseries::adf.test() en una serie constante
                # devuelve statistic = NaN, p.value = NA en vez de fallar) - eso
                # sigue siendo un fallo que reportar, no un resultado real, así
                # que se trata igual que un error capturado más abajo en vez de
                # mostrar "NaN"/"NA" en silencio.
                if (!is.null(res) && is.finite(res$statistic) && !is.na(res$p.value)) {
                    p <- as.numeric(res$p.value)
                    # tseries reads these p-values from tables and cuts them
                    # off at the ends, so a value at a limit is a bound.
                    # ES: tseries lee estos p de tablas y los recorta en los
                    # extremos, así que un valor en el límite es una cota.
                    limit_note <- if (p <= p_range[1] + 1e-10)
                        jmvcore::format(.("The p-value is at the lower limit of the test's table: p is {limit} or smaller."), limit = format(p_range[1]))
                    else if (p >= p_range[2] - 1e-10)
                        jmvcore::format(.("The p-value is at the upper limit of the test's table: p is {limit} or larger."), limit = format(p_range[2]))
                    else NULL
                    if (isTRUE(informational)) {
                        push_diag(label_txt, res$statistic, p, direction, "stationarity",
                                  tier_override = "info", evidence_override = .("Informational"),
                                  footnote = join_notes(extra_note, limit_note))
                    } else if (identical(direction, "low_bad") && p <= p_range[1] + 1e-10) {
                        # KPSS: p = .01 means p <= .01, which is clear evidence.
                        # ES: KPSS: p = .01 significa p <= .01, evidencia clara.
                        push_diag(label_txt, res$statistic, p, direction, "stationarity",
                                  tier_override = "clear", footnote = join_notes(extra_note, limit_note))
                    } else {
                        push_diag(label_txt, res$statistic, p, direction, "stationarity",
                                  footnote = join_notes(extra_note, limit_note))
                    }
                    return(invisible(NULL))
                }
                fnote <- if (!is.null(reason))
                    jmvcore::format(.("{labelTxt} could not be computed because {reason}."), labelTxt = label_txt, reason = reason)
                else
                    jmvcore::format(.("{labelTxt} could not be computed for this series."), labelTxt = label_txt)
                push_diag(label_txt, NA, NA, direction, "stationarity",
                          tier_override = if (isTRUE(informational)) "na" else NULL,
                          evidence_override = if (isTRUE(informational)) .("Not computable") else NULL,
                          footnote = join_notes(extra_note, fnote))
            }

            run_one(.("ADF (unit root)"), function() tseries::adf.test(x), "low_good", c(0.01, 0.99))
            run_one(.("Phillips-Perron (unit root)"), function() tseries::pp.test(x), "low_good", c(0.01, 0.99))
            run_one("KPSS", function() tseries::kpss.test(x, null = "Level"), "low_bad", c(0.01, 0.10))

            invisible(NULL)
        },

        # -----------------------------------------------------------------------------
        # Shared residual battery (Ljung-Box, ARCH-LM, Jarque-Bera) used by ARIMA,
        # SARIMA, ETS and GARCH. ARCH-LM already degraded gracefully (arch_lm_test()
        # itself returns NA statistic/p rather than erroring), which is exactly the
        # "always show the row, tier it Not computable" convention this extends to
        # Ljung-Box and Jarque-Bera. A failed Ljung-Box here is almost always too
        # few residuals for the chosen lag order, not a random glitch - the same
        # methodological-cause-first spirit as .tsPrecheckReason().
        # ES: Batería de residuos compartida (Ljung-Box, ARCH-LM, Jarque-Bera)
        # usada por ARIMA, SARIMA, ETS y GARCH. ARCH-LM ya degradaba con gracia
        # (arch_lm_test() en sí devuelve estadístico/p en NA en vez de fallar), que
        # es exactamente la convención "mostrar siempre la fila, con nivel No
        # calculable" que esto extiende a Ljung-Box y Jarque-Bera. Que Ljung-Box
        # falle aquí casi siempre es por muy pocos residuos para el orden de rezago
        # elegido, no un fallo aleatorio - el mismo espíritu de causa-metodológica-
        # primero que .tsPrecheckReason().
        # -----------------------------------------------------------------------------
        .pushResidualBattery = function(resid, ., push_diag, arch_lm_test, n_params = 0) {
            . <- .al_lang(self$options)$tr
            resid <- as.numeric(resid)
            resid <- resid[is.finite(resid)]
            n <- length(resid)
            lb_lag <- min(20, max(8, floor(n / 5)))
            sd_resid <- stats::sd(resid, na.rm = TRUE)
            no_variation <- !is.finite(sd_resid) || sd_resid == 0

            lb_reason <- if (n <= lb_lag) jmvcore::format(.("there are only {value} residuals for the chosen lag order ({lbLag})"), value = n, lbLag = lb_lag) else if (no_variation) .("the residuals have no variation") else NULL

            lb <- tryCatch(
                stats::Box.test(resid, lag = lb_lag, type = "Ljung-Box", fitdf = min(n_params, lb_lag - 1)),
                error = function(e) NULL
            )
            # Box.test() does not always throw on a degenerate input (e.g.
            # constant residuals return statistic = NaN, p.value = NA) - that is
            # still a failure to report, not a real result.
            # ES: Box.test() no siempre lanza error ante una entrada degenerada
            # (p. ej. residuos constantes devuelven statistic = NaN, p.value = NA)
            # - eso sigue siendo un fallo que reportar, no un resultado real.
            if (!is.null(lb) && is.finite(lb$statistic) && !is.na(lb$p.value)) {
                push_diag(.("Ljung-Box (residuals)"),
                          lb$statistic, lb$p.value, "low_bad", "ljungBox")
            } else {
                fnote <- if (!is.null(lb_reason))
                    jmvcore::format(.("Ljung-Box could not be computed because {lbReason}."), lbReason = lb_reason)
                else
                    .("Ljung-Box could not be computed for these residuals.")
                push_diag(.("Ljung-Box (residuals)"), NA, NA, "low_bad", "ljungBox", footnote = fnote)
            }

            arch <- arch_lm_test(resid, lags = min(12, max(4, floor(n / 10))))
            push_diag(.("ARCH-LM (residuals)"),
                      arch$statistic, arch$p.value, "low_bad", "archLM")

            jb_reason <- if (n < 3)
                .("there are fewer than 3 residuals")
            else if (no_variation)
                .("the residuals have no variation")
            else
                NULL

            jb <- tryCatch(tseries::jarque.bera.test(resid), error = function(e) NULL)
            if (!is.null(jb) && is.finite(jb$statistic) && !is.na(jb$p.value)) {
                push_diag(.("Jarque-Bera (residuals)"),
                          jb$statistic, jb$p.value, "low_bad", "jarqueBera")
            } else {
                fnote <- if (!is.null(jb_reason))
                    jmvcore::format(.("Jarque-Bera could not be computed because {jbReason}."), jbReason = jb_reason)
                else
                    .("Jarque-Bera could not be computed for these residuals.")
                push_diag(.("Jarque-Bera (residuals)"), NA, NA, "low_bad", "jarqueBera", footnote = fnote)
            }

            invisible(NULL)
        },

        # -----------------------------------------------------------------------------
        # VAR diagnostics: per-variable stationarity, lag-order suggestion
        # (VARselect), system stability (companion-matrix roots), residual serial
        # correlation (multivariate Portmanteau), residual conditional
        # heteroscedasticity (multivariate ARCH-LM), residual multivariate
        # normality, and per-equation parameter stability (OLS-CUSUM).
        # ES: Diagnósticos VAR: estacionariedad por variable, sugerencia de orden de
        # rezago (VARselect), estabilidad del sistema (raíces de la matriz
        # compañera), correlación serial residual (Portmanteau multivariante),
        # heterocedasticidad condicional residual (ARCH-LM multivariante),
        # normalidad multivariante residual, y estabilidad paramétrica por ecuación
        # (OLS-CUSUM).
        # -----------------------------------------------------------------------------
        .computeVar = function(mat, ., push_diag, push_note, arch_lm_test, fmt_stat) {
            . <- .al_lang(self$options)$tr

            private$.stationarityPerVariable(mat, ., push_diag)

            n <- nrow(mat)
            k <- ncol(mat)
            lag_max <- max(1, min(10, floor(n / (k * 3)) - 1))

            sel <- tryCatch(vars::VARselect(mat, lag.max = max(1, lag_max), type = "const"),
                             error = function(e) NULL)
            p_lag <- 1
            if (!is.null(sel)) {
                p_lag <- unname(sel$selection["AIC(n)"])
                if (is.na(p_lag) || p_lag < 1) p_lag <- 1
                push_diag(.("Suggested lag order (VARselect, AIC)"),
                          as.character(p_lag), NA, evidence_override = .("Informational"))
            }

            fit <- tryCatch(vars::VAR(mat, p = p_lag, type = "const"), error = function(e) NULL)
            if (is.null(fit)) {
                push_note(.("The VAR model could not be fitted."))
                return(invisible(FALSE))
            }

            rts <- tryCatch(vars::roots(fit, modulus = TRUE), error = function(e) NULL)
            if (!is.null(rts) && length(rts) > 0 && !all(is.na(rts))) {
                max_mod <- max(rts, na.rm = TRUE)
                ok <- isTRUE(max_mod < 1)
                push_diag(.("VAR stability (companion-matrix roots)"),
                          max_mod, NA,
                          evidence_override = if (ok) .("No evidence against")
                                              else .("Clear evidence of deviation"),
                          tier_override = if (ok) "none" else "clear",
                          action_key = "stability", force_action = !ok)
            }

            pt_lags <- max(p_lag + 4, min(16, floor(n / 5)))
            serial <- tryCatch(vars::serial.test(fit, lags.pt = pt_lags, type = "PT.asymptotic"),
                                error = function(e) NULL)
            if (!is.null(serial) && !is.null(serial$serial))
                push_diag(.("Portmanteau (multivariate residual autocorrelation)"),
                          serial$serial$statistic, serial$serial$p.value, "low_bad", "serial")

            arch_mv <- tryCatch(vars::arch.test(fit, lags.multi = min(5, p_lag + 2), multivariate.only = TRUE),
                                 error = function(e) NULL)
            if (!is.null(arch_mv) && !is.null(arch_mv$arch.mul))
                push_diag(.("ARCH-LM (multivariate)"),
                          arch_mv$arch.mul$statistic, arch_mv$arch.mul$p.value, "low_bad", "archLM")

            norm_mv <- tryCatch(vars::normality.test(fit, multivariate.only = TRUE), error = function(e) NULL)
            if (!is.null(norm_mv) && !is.null(norm_mv$jb.mul) && !is.null(norm_mv$jb.mul$JB))
                push_diag(.("Jarque-Bera (multivariate normality)"),
                          norm_mv$jb.mul$JB$statistic, norm_mv$jb.mul$JB$p.value, "low_bad", "jarqueBera")

            cusum_p <- tryCatch({
                ps <- vapply(fit$varresult, function(eq) {
                    efp_fit <- strucchange::efp(formula(eq), data = eq$model, type = "OLS-CUSUM")
                    sc <- strucchange::sctest(efp_fit)
                    sc$p.value
                }, numeric(1))
                ps
            }, error = function(e) NULL)
            if (!is.null(cusum_p) && length(cusum_p) > 0 && !all(is.na(cusum_p))) {
                worst_p <- min(cusum_p, na.rm = TRUE)
                push_diag(.("OLS-CUSUM (parameter stability, worst equation)"),
                          NA, worst_p, "low_bad", "cusum")
            }

            invisible(TRUE)
        },

        # -----------------------------------------------------------------------------
        # VECM diagnostics: per-variable stationarity, lag-order suggestion, Johansen
        # trace and maximum-eigenvalue cointegration tests (rank suggested against
        # the 5% critical values), and — once converted to its equivalent VAR
        # representation via vec2var — the same residual serial-correlation,
        # ARCH-LM, and normality diagnostics used for VAR.
        # ES: Diagnósticos VECM: estacionariedad por variable, sugerencia de orden
        # de rezago, pruebas de cointegración de Johansen (traza y máximo
        # autovalor; rango sugerido contra los valores críticos al 5%) y, una vez
        # convertido a su representación VAR equivalente vía vec2var, los mismos
        # diagnósticos de correlación serial residual, ARCH-LM y normalidad usados
        # para VAR.
        # -----------------------------------------------------------------------------
        .computeVecm = function(mat, ., push_diag, push_note, arch_lm_test, fmt_stat) {
            . <- .al_lang(self$options)$tr

            # A VECM is meant for series that are non-stationary in levels and
            # stationary in first differences (jamovi audit of 1.8.4): the
            # tests on the levels are informational, and the verdict comes
            # from the tests on the differences.
            # ES: un VECM es para series no estacionarias en niveles y
            # estacionarias en primeras diferencias: las pruebas en niveles
            # son informativas y el veredicto sale de las diferencias.
            private$.stationarityPerVariable(mat, ., push_diag, informational = TRUE,
                first_footnote = .("A VECM expects each series to be non-stationary in levels, so the tests on the levels are informational. The tests on the first differences, below, should show stationarity."))
            for (v in colnames(mat)) {
                private$.pushStationarityBattery(diff(as.numeric(mat[, v])), ., push_diag,
                    label = paste0(" (", jmvcore::format(.("first difference of {var}"), var = v), ")"))
            }

            n <- nrow(mat)
            k <- ncol(mat)
            lag_max <- max(2, min(10, floor(n / (k * 3)) - 1))

            sel <- tryCatch(vars::VARselect(mat, lag.max = max(2, lag_max), type = "const"),
                             error = function(e) NULL)
            k_lag <- 2
            if (!is.null(sel)) {
                k_lag <- unname(sel$selection["AIC(n)"])
                if (is.na(k_lag) || k_lag < 2) k_lag <- 2
                push_diag(.("Suggested lag order (VARselect, AIC)"),
                          as.character(k_lag), NA, evidence_override = .("Informational"))
            }

            jo_trace <- tryCatch(urca::ca.jo(mat, type = "trace", ecdet = "const", K = k_lag),
                                  error = function(e) NULL)
            jo_eigen <- tryCatch(urca::ca.jo(mat, type = "eigen", ecdet = "const", K = k_lag),
                                  error = function(e) NULL)

            determine_rank <- function(jo) {
                teststat <- jo@teststat
                cval <- jo@cval[, "5pct"]
                m <- length(teststat)
                rank <- 0
                for (i in m:1) {
                    if (teststat[i] > cval[i]) rank <- rank + 1
                    else break
                }
                rank
            }

            rank <- 1
            if (!is.null(jo_trace)) {
                rank_trace <- tryCatch(determine_rank(jo_trace), error = function(e) NA)
                if (!is.na(rank_trace)) {
                    push_diag(.("Johansen trace test (suggested rank)"),
                              rank_trace, NA,
                              evidence_override = .("Informational"),
                              action_key = "johansen", force_action = TRUE)
                    rank <- rank_trace
                }
            }
            if (!is.null(jo_eigen)) {
                rank_eigen <- tryCatch(determine_rank(jo_eigen), error = function(e) NA)
                if (!is.na(rank_eigen))
                    push_diag(.("Johansen max-eigenvalue test (suggested rank)"),
                              rank_eigen, NA,
                              evidence_override = .("Informational"),
                              action_key = "johansen", force_action = TRUE)
            }

            if (is.null(jo_trace)) {
                push_note(.("The Johansen test could not be computed."))
                return(invisible(FALSE))
            }

            # Rank 0 (no cointegration) or k (full rank, series stationary in
            # levels) means a VECM is not supported; say so instead of
            # changing the rank silently.
            # ES: rango 0 (sin cointegración) o k (rango completo, series
            # estacionarias en niveles) significa que un VECM no tiene
            # sustento; se dice en vez de cambiar el rango en silencio.
            if (rank <= 0 || rank >= k) {
                .al_notice(self, "diagnosticsResults", if (rank <= 0)
                    .("The Johansen trace test found no cointegration, so a VECM is not supported. The results below assume one cointegrating relationship; consider a VAR in differences.")
                else
                    jmvcore::format(.("The Johansen trace test suggests full rank ({k}), which points to series that are stationary in levels, so a VECM is not needed. The results below assume {r} cointegrating relationship(s); consider a VAR in levels."), k = k, r = k - 1))
                push_diag(.("VECM supported by the cointegration rank"), rank, NA,
                          tier_override = "clear",
                          evidence_override = if (rank <= 0) .("No: no cointegration") else .("No: full rank"),
                          action_key = "vecmSupport", force_action = TRUE)
            }
            rank <- max(1, min(rank, k - 1))

            v2v <- tryCatch(vars::vec2var(jo_trace, r = rank), error = function(e) NULL)
            if (is.null(v2v)) {
                push_note(.("The cointegrating VECM could not be converted to its VAR representation (vec2var)."))
                return(invisible(FALSE))
            }

            # vars::roots() only accepts VAR() objects, so the roots come
            # from the companion matrix of v2v$A. A VECM with k series and
            # rank r has k - r unit roots by construction; the system is
            # stable when the remaining roots are inside the unit circle.
            # ES: vars::roots() solo acepta objetos de VAR(), así que las
            # raíces salen de la matriz compañera de v2v$A. Un VECM con k
            # series y rango r tiene k - r raíces unitarias por construcción;
            # el sistema es estable si las demás están dentro del círculo
            # unidad.
            rts <- tryCatch({
                A <- v2v$A
                kk <- ncol(A[[1]])
                pp <- length(A)
                top <- do.call(cbind, A)
                comp <- if (pp > 1)
                    rbind(top, cbind(diag(kk * (pp - 1)), matrix(0, kk * (pp - 1), kk)))
                else top
                sort(Mod(eigen(comp, only.values = TRUE)$values), decreasing = TRUE)
            }, error = function(e) NULL)
            n_unit <- k - rank
            if (!is.null(rts) && length(rts) > n_unit && all(is.finite(rts))) {
                unit_ok <- all(abs(rts[seq_len(n_unit)] - 1) < 1e-4)
                max_mod <- rts[n_unit + 1]
                ok <- unit_ok && isTRUE(max_mod < 1)
                push_diag(.("System stability (largest root besides the k - r unit roots)"),
                          max_mod, NA,
                          evidence_override = if (ok) .("No evidence against")
                                              else .("Clear evidence of deviation"),
                          tier_override = if (ok) "none" else "clear",
                          action_key = "stability", force_action = !ok)
            } else {
                push_note(.("The stability of the VECM (companion-matrix roots) could not be computed."))
            }

            pt_lags <- max(k_lag + 4, min(16, floor(n / 5)))
            serial <- tryCatch(vars::serial.test(v2v, lags.pt = pt_lags, type = "PT.asymptotic"),
                                error = function(e) NULL)
            if (!is.null(serial) && !is.null(serial$serial))
                push_diag(.("Portmanteau (multivariate residual autocorrelation)"),
                          serial$serial$statistic, serial$serial$p.value, "low_bad", "serial")

            arch_mv <- tryCatch(vars::arch.test(v2v, lags.multi = min(5, k_lag + 2), multivariate.only = TRUE),
                                 error = function(e) NULL)
            if (!is.null(arch_mv) && !is.null(arch_mv$arch.mul))
                push_diag(.("ARCH-LM (multivariate)"),
                          arch_mv$arch.mul$statistic, arch_mv$arch.mul$p.value, "low_bad", "archLM")

            norm_mv <- tryCatch(vars::normality.test(v2v, multivariate.only = TRUE), error = function(e) NULL)
            if (!is.null(norm_mv) && !is.null(norm_mv$jb.mul) && !is.null(norm_mv$jb.mul$JB))
                push_diag(.("Jarque-Bera (multivariate normality)"),
                          norm_mv$jb.mul$JB$statistic, norm_mv$jb.mul$JB$p.value, "low_bad", "jarqueBera")

            invisible(TRUE)
        },

        # -----------------------------------------------------------------------------
        # GARCH diagnostics: stationarity of the provided series (assumed to already
        # be a returns-type series, not raw price levels), a pre-fit ARCH-LM check
        # that justifies modeling conditional heteroscedasticity, then — once a
        # GARCH(1,1) is fitted — standardized-residual serial correlation, residual
        # ARCH-LM, variance persistence, sign-bias (asymmetry) testing, and Nyblom
        # parameter-stability testing.
        # ES: Diagnósticos GARCH: estacionariedad de la serie provista (se asume que
        # ya es una serie de retornos, no niveles de precio), una prueba ARCH-LM
        # previa al ajuste que justifica modelar heterocedasticidad condicional, y —
        # una vez ajustado un GARCH(1,1) — correlación serial de los residuos
        # estandarizados, ARCH-LM residual, persistencia de la varianza, prueba de
        # sesgo de signo (asimetría) y prueba de estabilidad de Nyblom.
        # -----------------------------------------------------------------------------
        .computeGarch = function(x, ., push_diag, push_note, arch_lm_test, fmt_stat) {
            . <- .al_lang(self$options)$tr

            x <- as.numeric(stats::na.omit(x))
            n <- length(x)
            private$.computeAcfPacf(x)

            push_note(.("GARCH assumes the selected series already represents returns (or another approximately mean-stationary series), not raw price levels."))

            private$.pushStationarityBattery(x, ., push_diag)

            pre <- arch_lm_test(x - mean(x), lags = min(12, max(4, floor(n / 10))))
            pre_cl_ok <- !is.na(pre$p.value) && pre$p.value < 0.05
            push_diag(.("ARCH-LM (pre-fit, on the series)"),
                      pre$statistic, pre$p.value,
                      evidence_override = if (pre_cl_ok)
                          .("ARCH effects detected")
                          else
                          .("No clear ARCH effects"),
                      footnote = if (pre_cl_ok)
                          .("ARCH effects detected — modeling conditional heteroscedasticity is justified.")
                          else
                          .("No clear ARCH effects detected in the raw series."))

            spec <- tryCatch(rugarch::ugarchspec(
                variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                mean.model = list(armaOrder = c(0, 0), include.mean = TRUE)
            ), error = function(e) NULL)

            fit <- if (!is.null(spec))
                tryCatch(rugarch::ugarchfit(spec = spec, data = x, solver = "hybrid"), error = function(e) NULL)
            else NULL

            converged <- !is.null(fit) && tryCatch(isTRUE(fit@fit$convergence == 0), error = function(e) FALSE)
            if (!converged) {
                push_note(.("The GARCH(1,1) model did not converge; post-fit diagnostics were skipped."))
                return(invisible(FALSE))
            }

            std_resid <- tryCatch(as.numeric(rugarch::residuals(fit, standardize = TRUE)),
                                   error = function(e) NULL)

            if (!is.null(std_resid)) {
                private$.plotResidualsData <- data.frame(x = seq_along(std_resid), residual = std_resid)
                self$results$residualsPlot$setState(private$.plotResidualsData)

                lb_lag <- min(20, max(8, floor(n / 5)))
                lb <- tryCatch(stats::Box.test(std_resid, lag = lb_lag, type = "Ljung-Box"),
                                error = function(e) NULL)
                if (!is.null(lb) && is.finite(lb$statistic) && !is.na(lb$p.value)) {
                    push_diag(.("Ljung-Box (standardized residuals)"),
                              lb$statistic, lb$p.value, "low_bad", "ljungBox")
                } else {
                    push_diag(.("Ljung-Box (standardized residuals)"), NA, NA,
                              "low_bad", "ljungBox", footnote = jmvcore::format(.("Could not be computed with {stdResid} standardized residuals at this lag order ({lbLag})."), stdResid = length(std_resid), lbLag = lb_lag))
                }

                arch_post <- arch_lm_test(std_resid, lags = min(12, max(4, floor(n / 10))))
                push_diag(.("ARCH-LM (standardized residuals)"),
                          arch_post$statistic, arch_post$p.value, "low_bad", "archLM")
            }

            sigma_vals <- tryCatch(as.numeric(rugarch::sigma(fit)), error = function(e) NULL)
            if (!is.null(sigma_vals) && length(sigma_vals) > 0) {
                private$.plotVolatilityData <- data.frame(x = seq_along(sigma_vals), sigma = sigma_vals)
                self$results$volatilityPlot$setState(private$.plotVolatilityData)
            }

            tryCatch({
                coefs <- rugarch::coef(fit)
                a1 <- unname(coefs["alpha1"])
                b1 <- unname(coefs["beta1"])
                if (!is.na(a1) && !is.na(b1)) {
                    persistence <- a1 + b1
                    near_unit <- isTRUE(persistence >= 0.98)
                    push_diag(.("Variance persistence (alpha1 + beta1)"),
                              persistence, NA,
                              evidence_override = if (near_unit)
                                  .("Very high (near-integrated variance)")
                                  else .("Within a typical range"),
                              tier_override = if (near_unit) "clear" else "none",
                              action_key = "persistence", force_action = near_unit)
                }
            }, error = function(e) NULL)

            tryCatch({
                sb <- rugarch::signbias(fit)
                if (!is.null(sb) && isTRUE(nrow(sb) >= 1)) {
                    joint_row <- as.data.frame(sb)[nrow(sb), , drop = FALSE]
                    p_col <- which(grepl("prob", colnames(joint_row), ignore.case = TRUE))[1]
                    stat_col <- which(grepl("t.value|t-value|statistic", colnames(joint_row), ignore.case = TRUE))[1]
                    if (!is.na(p_col)) {
                        p_val <- as.numeric(joint_row[1, p_col])
                        stat_val <- if (!is.na(stat_col)) as.numeric(joint_row[1, stat_col]) else NA
                        if (!is.na(p_val))
                            push_diag(.("Sign bias (joint effect)"),
                                      stat_val, p_val, "low_bad", "signBias")
                    }
                }
            }, error = function(e) NULL)

            # rugarch::nyblom() returns JointStat and JointCritical (10%, 5%,
            # 1%); nyb$Joint partly matched both and gave NULL (jamovi audit
            # of 1.8.4). A failed diagnostic now gets its own row.
            # ES: rugarch::nyblom() devuelve JointStat y JointCritical; nyb$Joint
            # coincidía en parte con ambos y daba NULL. Un diagnóstico fallido
            # ahora tiene su propia fila.
            nyb_done <- tryCatch({
                nyb <- rugarch::nyblom(fit)
                jstat <- suppressWarnings(as.numeric(nyb[["JointStat"]]))
                jc <- nyb[["JointCritical"]]
                crit5 <- if ("5%" %in% names(jc)) as.numeric(jc[["5%"]]) else if (length(jc) >= 2) as.numeric(jc[2]) else NA_real_
                if (length(jstat) == 1 && is.finite(jstat) && isTRUE(is.finite(crit5))) {
                    ok <- jstat < crit5
                    push_diag(.("Nyblom (joint parameter stability)"),
                              jstat, NA,
                              evidence_override = if (ok) .("No evidence against")
                                                  else .("Clear evidence of deviation"),
                              tier_override = if (ok) "none" else "clear",
                              action_key = "nyblom", force_action = !ok,
                              footnote = jmvcore::format(.("Joint statistic compared with its 5% critical value ({crit})."), crit = formatC(crit5, digits = 3, format = "f")))
                    TRUE
                } else FALSE
            }, error = function(e) FALSE)
            if (!isTRUE(nyb_done))
                push_diag(.("Nyblom (joint parameter stability)"), NA, NA,
                          evidence_override = .("Not computable"), tier_override = "na",
                          action_key = "nyblom",
                          footnote = .("The Nyblom stability test could not be computed for this fit."))

            # rugarch::gof() returns a plain matrix (group, statistic,
            # p-value(g-1)), not an object with a @gof slot.
            # ES: rugarch::gof() devuelve una matriz simple, no un objeto con
            # ranura @gof.
            gof_done <- tryCatch({
                gof_mat <- rugarch::gof(fit, groups = c(20, 30, 40, 50))
                p_col <- which(grepl("p-value|p.value", colnames(gof_mat), ignore.case = TRUE))[1]
                stat_col <- which(grepl("statistic", colnames(gof_mat), ignore.case = TRUE))[1]
                if (is.na(stat_col)) stat_col <- 2L
                p_val <- if (!is.na(p_col)) as.numeric(gof_mat[1, p_col]) else NA_real_
                if (is.finite(p_val)) {
                    push_diag(.("Goodness of fit (20 groups)"),
                              as.numeric(gof_mat[1, stat_col]), p_val, "low_bad", "gof")
                    TRUE
                } else FALSE
            }, error = function(e) FALSE)
            if (!isTRUE(gof_done))
                push_diag(.("Goodness of fit (20 groups)"), NA, NA,
                          evidence_override = .("Not computable"), tier_override = "na",
                          action_key = "gof",
                          footnote = .("The goodness-of-fit test could not be computed for this fit."))

            invisible(TRUE)
        },

        # -----------------------------------------------------------------------------
        # Shared plotting helpers (style, palette, guard), matching
        # the exact pattern used across the rest of AssumptionsLab (see regCheck).
        # ES: Auxiliares de graficación compartidos (estilo, paleta, guarda), calcados del patrón usado en el resto de
        # AssumptionsLab (ver regCheck).
        # -----------------------------------------------------------------------------

        # Plot theme/palette migrated to jamovi's native ggtheme/theme
        # mechanism - see logcheck.b.R's .plotColors()/.plotSeriesColors()
        # (the pilot for this change, 2026-09-17) for the full rationale,
        # and anovacheck.b.R's .plotThemeExtra() for the "small adjustments
        # layered after ggtheme" pattern used here too.
        # ES: Tema/paleta de gráficos migrado al mecanismo nativo
        # ggtheme/theme de jamovi - ver .plotColors()/.plotSeriesColors()
        # de logcheck.b.R (el piloto de este cambio, 2026-09-17) para el
        # razonamiento completo, y .plotThemeExtra() de anovacheck.b.R
        # para el patrón de "ajustes pequeños colocados después de
        # ggtheme" usado también aquí.
        .plotColors = function(theme) {
            base_color <- if (!is.null(theme$color) && length(theme$color) >= 1) theme$color[1] else "#333333"
            accent_color <- if (!is.null(theme$color) && length(theme$color) >= 2) theme$color[2] else "#2C7FB8"
            accent_fill <- if (!is.null(theme$fill) && length(theme$fill) >= 2) theme$fill[2] else "#A6CEE3"

            list(
                point = base_color, line = base_color, ref = "gray50",
                alert = accent_color, smooth = accent_color, fill = accent_fill
            )
        },

        # Plot colors always follow the palette chosen in jamovi's settings:
        # NULL lets ggtheme's own discrete scale color each series. The
        # module's own palette option (Okabe-Ito, viridis) was removed, as
        # jamovi asked in the MokkenLab and EGAnetLab audits.
        # ES: Los colores siguen siempre la paleta elegida en jamovi: NULL
        # deja que la escala discreta de ggtheme coloree cada serie. Se quitó
        # la opción de paleta propia del módulo (Okabe-Ito, viridis), como
        # pidió jamovi en las auditorías de MokkenLab y EGAnetLab.
        .plotSeriesColors = function() {
            NULL
        },

        .plotThemeExtra = function() {
            ggplot2::theme(
                plot.title = ggplot2::element_blank(),
                plot.subtitle = ggplot2::element_text(size = 9.5),
                axis.title = ggplot2::element_text(size = 9.5),
                axis.text = ggplot2::element_text(size = 8.5),
                legend.title = ggplot2::element_text(size = 9),
                legend.text = ggplot2::element_text(size = 8.5),
                legend.position = "bottom",
                panel.grid.major = ggplot2::element_line(linewidth = 0.25, color = "grey90"),
                plot.margin = ggplot2::margin(4, 6, 4, 6)
            )
        },

        # image$state (set via setState() at computation time, see above) is what
        # survives into the export render context; a live private$ field does not
        # (see the jamovi-review comment near the first setState() call in this
        # file). The state shape differs per plot — seriesPlot/acfPlot/pacfPlot
        # store list(data = <data.frame>, ...), residualsPlot/volatilityPlot store
        # the data.frame directly — so this guard unwraps either shape before
        # checking it is present and non-empty.
        # ES: image$state (fijado vía setState() en el momento del cómputo, ver
        # arriba) es lo que sobrevive al contexto de renderizado de exportación; un
        # campo private$ en vivo no (ver el comentario de la revisión de jamovi
        # junto a la primera llamada a setState() en este archivo). La forma del
        # estado difiere según el gráfico — seriesPlot/acfPlot/pacfPlot guardan
        # list(data = <data.frame>, ...), residualsPlot/volatilityPlot guardan el
        # data.frame directamente — así que esta guarda desenvuelve cualquiera de
        # las dos formas antes de verificar que esté presente y no vacía.
        .requirePlot = function(image) {
            if (!isTRUE(self$options$showPlots))
                return(FALSE)

            # No data: either nothing is selected yet (the image stays empty) or
            # .setPlotErrors() already gave the image its error in .run().
            # ES: Sin datos: o aún no hay nada seleccionado (la imagen queda vacía)
            # o .setPlotErrors() ya le dio su error a la imagen en .run().
            st <- image$state
            d <- if (is.list(st) && !is.data.frame(st)) st$data else st
            if (is.null(st) || is.null(d) || (is.data.frame(d) && nrow(d) == 0))
                return(FALSE)

            TRUE
        },

        # -----------------------------------------------------------------------------
        # Gives each plot that applies to the chosen model, but has no data after
        # the diagnostics ran, an error that explains why. Which plots apply to
        # which model mirrors the visible: expressions in timecheck.r.yaml.
        # ES: Da a cada gráfico que aplica al modelo elegido, pero quedó sin datos
        # tras los diagnósticos, un error que explica por qué. Qué gráficos aplican
        # a qué modelo replica las expresiones visible: de timecheck.r.yaml.
        # -----------------------------------------------------------------------------
        .setPlotErrors = function(model, .) {
            no_data <- function(d) is.null(d) || (is.data.frame(d) && nrow(d) == 0)
            set_error <- function(name, message) {
                image <- tryCatch(self$results[[name]], error = function(e) NULL)
                if (!is.null(image))
                    tryCatch(image$setError(message), error = function(e) NULL)
            }

            if (no_data(private$.plotSeriesData))
                set_error("seriesPlot", .("The series could not be plotted because no complete observations are available."))

            if (model %in% c("arima", "sarima", "ets", "garch")) {
                if (no_data(private$.plotAcfData))
                    set_error("acfPlot", .("The autocorrelation function could not be computed because there are too few complete observations."))
                if (no_data(private$.plotPacfData))
                    set_error("pacfPlot", .("The partial autocorrelation function could not be computed because there are too few complete observations."))
                if (no_data(private$.plotResidualsData))
                    set_error("residualsPlot", .("No residuals are available because there are too few complete observations or the model could not be fitted."))
            }

            if (model == "garch" && no_data(private$.plotVolatilityData))
                set_error("volatilityPlot", .("No conditional volatility is available because there are too few complete observations or the GARCH model could not be fitted."))

            invisible(NULL)
        },

        .plotSeries = function(image, ggtheme, theme, ...) {
            . <- .al_lang(self$options)$tr
            if (!private$.requirePlot(image)) return()

            st <- image$state
            d <- st$data
            n_series <- length(unique(d$series))
            pal <- private$.plotColors(theme)

            plot <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y))

            series_colors <- NULL
            if (n_series > 1) {
                series_unique <- unique(as.character(d$series))
                series_colors <- private$.plotSeriesColors()
                if (!is.null(series_colors)) {
                    series_colors <- rep(series_colors, length.out = max(1, length(series_unique)))
                    series_colors <- stats::setNames(series_colors, series_unique)
                }

                plot <- plot +
                    ggplot2::geom_line(ggplot2::aes(color = series), linewidth = 0.7) +
                    ggplot2::labs(color = NULL)
            } else {
                plot <- plot +
                    ggplot2::geom_line(linewidth = 0.7, color = pal$line)
            }

            plot <- plot +
                ggplot2::labs(
                    x = if (isTRUE(st$isDate))
                        .("Date")
                    else
                        .("Observation"),
                    y = .("Value")
                ) +
                ggtheme + private$.plotThemeExtra()

            # scale_color_manual must be added AFTER ggtheme: ggtheme carries
            # its own discrete colour scale, and whichever scale is added
            # last wins for a given aesthetic (see logcheck.b.R's
            # .plotLinearity for the same ordering).
            # ES: scale_color_manual debe agregarse DESPUÉS de ggtheme:
            # ggtheme trae su propia escala discreta de color, y para una
            # misma estética gana la escala agregada al final (ver
            # .plotLinearity en logcheck.b.R para el mismo orden).
            if (!is.null(series_colors))
                plot <- plot + ggplot2::scale_color_manual(values = series_colors, name = NULL)

            print(plot)
        },

        .plotAcf = function(image, ggtheme, theme, ...) {
            . <- .al_lang(self$options)$tr
            if (!private$.requirePlot(image)) return()

            st <- image$state
            d <- st$data
            n <- st$n
            bound <- if (!is.null(n) && n > 0) 1.96 / sqrt(n) else NA
            pal <- private$.plotColors(theme)

            plot <- ggplot2::ggplot(d, ggplot2::aes(x = lag, y = value)) +
                ggplot2::geom_hline(yintercept = 0, color = pal$ref)

            if (!is.na(bound)) {
                plot <- plot +
                    ggplot2::geom_hline(yintercept = c(-bound, bound), linetype = "dashed",
                                         color = pal$alert)
            }

            plot <- plot +
                ggplot2::geom_segment(ggplot2::aes(xend = lag, yend = 0),
                                       color = pal$line, linewidth = 0.6) +
                ggplot2::labs(
                    x = .("Lag"),
                    y = "ACF"
                ) +
                ggtheme + private$.plotThemeExtra()

            print(plot)
        },

        .plotPacf = function(image, ggtheme, theme, ...) {
            . <- .al_lang(self$options)$tr
            if (!private$.requirePlot(image)) return()

            st <- image$state
            d <- st$data
            n <- st$n
            bound <- if (!is.null(n) && n > 0) 1.96 / sqrt(n) else NA
            pal <- private$.plotColors(theme)

            plot <- ggplot2::ggplot(d, ggplot2::aes(x = lag, y = value)) +
                ggplot2::geom_hline(yintercept = 0, color = pal$ref)

            if (!is.na(bound)) {
                plot <- plot +
                    ggplot2::geom_hline(yintercept = c(-bound, bound), linetype = "dashed",
                                         color = pal$alert)
            }

            plot <- plot +
                ggplot2::geom_segment(ggplot2::aes(xend = lag, yend = 0),
                                       color = pal$line, linewidth = 0.6) +
                ggplot2::labs(
                    x = .("Lag"),
                    y = "PACF"
                ) +
                ggtheme + private$.plotThemeExtra()

            print(plot)
        },

        .plotResiduals = function(image, ggtheme, theme, ...) {
            . <- .al_lang(self$options)$tr
            if (!private$.requirePlot(image)) return()

            d <- image$state
            pal <- private$.plotColors(theme)

            plot <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = residual)) +
                ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = pal$ref) +
                ggplot2::geom_line(color = pal$line, linewidth = 0.5, alpha = 0.8) +
                ggplot2::geom_point(color = pal$point, size = 1.1, alpha = 0.7) +
                ggplot2::labs(
                    x = .("Observation"),
                    y = .("Residual")
                ) +
                ggtheme + private$.plotThemeExtra()

            print(plot)
        },

        .plotVolatility = function(image, ggtheme, theme, ...) {
            . <- .al_lang(self$options)$tr
            if (!private$.requirePlot(image)) return()

            d <- image$state
            pal <- private$.plotColors(theme)

            plot <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = sigma)) +
                ggplot2::geom_line(color = pal$line, linewidth = 0.7) +
                ggplot2::labs(
                    x = .("Observation"),
                    y = .("Conditional standard deviation")
                ) +
                ggtheme + private$.plotThemeExtra()

            print(plot)
        }
    )
)
