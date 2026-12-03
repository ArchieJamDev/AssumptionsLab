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
# Path Analysis & Structural Validation.
# ES: Análisis de Ruta y Validación Estructural.
#
# This file implements pathCheck: a recursive path-analysis module that
# estimates one OLS regression per endogenous variable and reports the
# methodological assumption diagnostics that decide whether the resulting
# path coefficients are trustworthy (multivariate outliers, residual
# normality and homoscedasticity per equation, multicollinearity, Mardia
# multivariate normality, Pearson/dCor/copula-entropy dependence structure,
# and sample-size adequacy).
#
# ES: Este archivo implementa pathCheck: un módulo de análisis de rutas
# recursivo que estima una regresión OLS por variable endógena y reporta
# los diagnósticos de supuestos metodológicos que deciden si los
# coeficientes de ruta resultantes son confiables (atípicos multivariados,
# normalidad y homoscedasticidad de residuos por ecuación, multicolinealidad,
# normalidad multivariada de Mardia, estructura de dependencia
# Pearson/dCor/entropía copular, y adecuación del tamaño de muestra).
#
# Responsibilities
# 1. Let the user specify the path model live (variables + directed
#    relations) and validate its structure (no duplicate/self/cyclic
#    relations, every dependent has a predictor, the model is connected)
#    before allowing it to be finalized.
# 2. Once finalized, fit one lm() per endogenous variable and assemble the
#    path coefficients, R², and indirect/total effects.
# 3. Compute and report the full assumption-diagnostic battery for the
#    fitted equations.
# 4. Render the path diagram (SVG) and the per-equation residual
#    diagnostic plots.
# 5. Assemble a final methodological verdict that summarizes every
#    diagnostic area at a glance.
#
# ES: Responsabilidades
# 1. Permitir que el usuario especifique el modelo de ruta en vivo
#    (variables + relaciones dirigidas) y validar su estructura (sin
#    relaciones duplicadas/autolazos/ciclos, cada dependiente con
#    predictor, modelo conectado) antes de permitir que se finalice.
# 2. Una vez finalizado, ajustar un lm() por variable endógena y ensamblar
#    los coeficientes de ruta, R² y efectos indirectos/totales.
# 3. Calcular y reportar la batería completa de diagnósticos de supuestos
#    para las ecuaciones ajustadas.
# 4. Renderizar el diagrama de ruta (SVG) y los gráficos de diagnóstico de
#    residuos por ecuación.
# 5. Ensamblar un veredicto metodológico final que resuma cada área
#    diagnóstica de un vistazo.
#
# Workflow
# 1. Specify: the user builds the model (vars + relations); the model
#    structure is validated live, on every change.
# 2. Finalize: once isFinalized is checked and the model is valid, the
#    model locks and estimation runs.
# 3. Estimate: fit one lm() per endogenous variable (recursive system).
# 4. Diagnose: compute outliers, normality, homoscedasticity,
#    multicollinearity, Mardia, correlation structure, and sample-size
#    adequacy from the fitted equations.
# 5. Interpret: build the applied-interpretation text for every diagnostic
#    area, in jamovi's language.
# 6. Summarize: assemble the final model-diagnostic verdict table.
#
# ES: Flujo de trabajo
# 1. Especificar: el usuario construye el modelo (variables + relaciones);
#    la estructura del modelo se valida en vivo, en cada cambio.
# 2. Finalizar: una vez marcado isFinalized y con el modelo válido, el
#    modelo se bloquea y corre la estimación.
# 3. Estimar: ajustar un lm() por variable endógena (sistema recursivo).
# 4. Diagnosticar: calcular atípicos, normalidad, homoscedasticidad,
#    multicolinealidad, Mardia, estructura de correlación y adecuación del
#    tamaño de muestra a partir de las ecuaciones ajustadas.
# 5. Interpretar: construir el texto de interpretación aplicada para cada
#    área diagnóstica, en el idioma de jamovi.
# 6. Resumir: ensamblar la tabla de veredicto final de diagnóstico del
#    modelo.
#
# Report text follows jamovi's language through `.()` and `.al_lang()`,
# the same convention as the rest of the suite (shared-helpers.R, texts.R).
# ES: El texto del informe sigue el idioma de jamovi mediante `.()` y
# `.al_lang()`, la misma convención que el resto de la suite.
# -----------------------------------------------------------------------------

pathCheckClass <- R6::R6Class(
    "pathCheckClass",
    inherit = pathCheckBase,
    private = list(

        .pathFits = NULL,
        .edgeStats = NULL,
        .pathEdges = NULL,
        .pathVars = NULL,

        # -----------------------------------------------------------------------------
        # Internal utilities.
        # ES: Utilidades internas.
        # -----------------------------------------------------------------------------


        # Plot theme/palette migrated to jamovi's native ggtheme/theme
        # mechanism - see logcheck.b.R's .plotColors()/.plotSeriesColors()
        # (the pilot for this change, 2026-09-17) for the full rationale.
        # .plotColors(theme) derives every fixed color (including the path
        # diagram's node fill/border, edge text, and significant-vs-not
        # edge colors) from jamovi's own base/accent theme instead of a
        # local plotStyle option that duplicated jamovi's Theme setting.
        # The path diagram (.plotPathDiagram) draws with ggplot2::
        # theme_void() - a structural node/edge diagram, not a data plot -
        # so it has no axes/grid/legend for ggtheme to style and never
        # receives ggtheme, only `theme` (matching groupcheck.b.R's same
        # choice for its own non-data-plot base-R graphics). The
        # residual-histograms plot (.plotResidualHistograms) is a genuine
        # ggplot2 data plot and follows the standard pattern in full,
        # including .plotSeriesColors() for its per-dependent-variable
        # fill/colour.
        # ES: Tema/paleta de gráficos migrado al mecanismo nativo
        # ggtheme/theme de jamovi - ver .plotColors()/.plotSeriesColors()
        # de logcheck.b.R (el piloto de este cambio, 2026-09-17) para el
        # razonamiento completo. .plotColors(theme) deriva cada color fijo
        # (incluyendo el relleno/borde de nodo del diagrama de ruta, el
        # texto de arista y los colores de arista significativa/no
        # significativa) del propio tema base/acento de jamovi en vez de
        # una opción local plotStyle que duplicaba el ajuste de Tema de
        # jamovi. El diagrama de ruta (.plotPathDiagram) se dibuja con
        # ggplot2::theme_void() - un diagrama estructural de nodos/
        # aristas, no un gráfico de datos - así que no tiene ejes/
        # cuadrícula/leyenda que ggtheme pueda estilizar y nunca recibe
        # ggtheme, solo theme (igual que la misma decisión de
        # groupcheck.b.R para sus propios gráficos base de R que no son
        # de datos). El gráfico de histogramas de residuos
        # (.plotResidualHistograms) es un gráfico de datos genuino de
        # ggplot2 y sigue el patrón estándar por completo, incluyendo
        # .plotSeriesColors() para su relleno/color por variable
        # dependiente.
        .plotColors = function(theme) {
            base_color <- if (!is.null(theme$color) && length(theme$color) >= 1) theme$color[1] else "#333333"
            accent_color <- if (!is.null(theme$color) && length(theme$color) >= 2) theme$color[2] else "#2C7FB8"
            accent_fill <- if (!is.null(theme$fill) && length(theme$fill) >= 2) theme$fill[2] else "#A6CEE3"

            list(
                point = base_color, line = base_color, ref = "gray50",
                alert = accent_color, smooth = accent_color, fill = accent_fill,
                nodeFill = accent_fill, nodeLine = accent_color, text = accent_color,
                edgeSig = accent_color, edgeNs = "gray70"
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
                axis.title = ggplot2::element_text(size = 9.5),
                axis.text = ggplot2::element_text(size = 8.5),
                strip.text = ggplot2::element_text(size = 9.5, face = "bold")
            )
        },

        .buildEdges = function(relations) {
            # Cada 'pair' trae i1 (predictor) e i2 (dependiente).
            edges <- list()
            for (pair in relations) {
                pred <- pair$i1
                dep  <- pair$i2
                if (is.null(pred) || is.null(dep) || is.na(pred) || is.na(dep))
                    next()
                edges[[length(edges) + 1]] <- list(pred = pred, dep = dep)
            }
            edges
        },

        # Detección de ciclos en el grafo dirigido pred -> dep (DFS clásico)
        .hasCycle = function(edges) {
            if (length(edges) == 0) return(FALSE)
            nodes <- unique(unlist(lapply(edges, function(e) c(e$pred, e$dep))))
            adj <- stats::setNames(vector("list", length(nodes)), nodes)
            for (n in nodes) adj[[n]] <- character(0)
            for (e in edges) adj[[e$pred]] <- c(adj[[e$pred]], e$dep)

            WHITE <- 0L; GRAY <- 1L; BLACK <- 2L
            color <- stats::setNames(rep(WHITE, length(nodes)), nodes)

            visit <- function(u) {
                color[u] <<- GRAY
                for (v in adj[[u]]) {
                    if (color[v] == GRAY) return(TRUE)
                    if (color[v] == WHITE && visit(v)) return(TRUE)
                }
                color[u] <<- BLACK
                FALSE
            }

            for (n in nodes) {
                if (color[n] == WHITE) {
                    if (visit(n)) return(TRUE)
                }
            }
            FALSE
        },

        # Componentes conexas del grafo no dirigido (para "modelo conectado")
        .connectedComponents = function(vars, edges) {
            parent <- stats::setNames(vars, vars)
            find <- function(x) { while (parent[x] != x) x <- parent[x]; x }
            union <- function(a, b) {
                ra <- find(a); rb <- find(b)
                if (ra != rb) parent[ra] <<- rb
            }
            for (e in edges) {
                if (e$pred %in% vars && e$dep %in% vars) union(e$pred, e$dep)
            }
            roots <- vapply(vars, find, character(1))
            length(unique(roots))
        },

        # Correlación de distancia (dCor, Székely, Rizzo & Bakirov, 2007), base R puro.
        .dCor = function(x, y) {
            x <- as.numeric(x); y <- as.numeric(y)
            n <- length(x)
            distMatrixX <- as.matrix(stats::dist(x))
            distMatrixY <- as.matrix(stats::dist(y))
            ra <- rowMeans(distMatrixX); rb <- rowMeans(distMatrixY)
            A <- distMatrixX - matrix(ra, n, n) - matrix(ra, n, n, byrow = TRUE) + mean(distMatrixX)
            B <- distMatrixY - matrix(rb, n, n) - matrix(rb, n, n, byrow = TRUE) + mean(distMatrixY)
            dcov2  <- mean(A * B)
            dvarX2 <- mean(A * A)
            dvarY2 <- mean(B * B)
            denom  <- dvarX2 * dvarY2
            # NA (not 0): an invalid/zero distance-variance denominator
            # means dCor is undefined for this pair (e.g. a constant
            # variable), not that dependence was measured as exactly zero.
            # Unified suite-wide per Archie's decision, Aug 2026 - matches
            # what logCheck/relatedCheck already did.
            # ES: NA (no 0): un denominador de varianza de distancia
            # inválido/cero significa que dCor no está definido para ese
            # par (p. ej. una variable constante), no que la dependencia se
            # midió como exactamente cero. Unificado en toda la suite -
            # coincide con lo que logCheck/relatedCheck ya hacían.
            if (!is.finite(denom) || denom <= 0) return(NA_real_)
            sqrt(max(dcov2, 0) / sqrt(denom))
        },

        # Prueba de independencia basada en dCor, con valor p por permutación
        # (Székely & Rizzo, 2013; el estimador de dCor tampoco tiene una
        # distribución nula analítica simple para muestras finitas).
        .dCorTest = function(x, y, B = 999) {
            obs <- private$.dCor(x, y)
            null_vals <- vapply(seq_len(B), function(i) private$.dCor(x, sample(y)), numeric(1))
            null_vals <- null_vals[is.finite(null_vals)]
            if (length(null_vals) == 0) return(list(dcor = obs, p = NA_real_))
            pval <- (sum(null_vals >= obs) + 1) / (length(null_vals) + 1)
            list(dcor = obs, p = pval)
        },

        # Delegates to the shared .al_copent_test() (shared-helpers.R)
        # instead of reimplementing the same permutation-based copula
        # entropy test locally — the body was byte-identical.
        # ES: Delega en la función compartida .al_copent_test()
        # (shared-helpers.R) en vez de reimplementar localmente la misma
        # prueba de entropía copular basada en permutaciones — el cuerpo
        # era idéntico byte a byte.
        .copentTest = function(x, y, B = 999, seed = 2026) {
            .al_copent_test(x, y, B = B, seed = seed)
        },

        # -----------------------------------------------------------------------------
        # jamovi lifecycle.
        # ES: ciclo de vida de jamovi.
        # -----------------------------------------------------------------------------

        .init = function() {
            private$.initCorrelationMatrix()

            # The model structure (exogenous/endogenous variables) and the
            # specified model depend only on the options (variables and
            # relations), so their tables are built whole here, before .run()
            # computes anything.
            # ES: La estructura del modelo (variables exógenas/endógenas) y el
            # modelo especificado dependen solo de las opciones (variables y
            # relaciones), así que sus tablas se construyen enteras aquí, antes
            # de que .run() calcule nada.
            . <- .al_lang(self$options)$tr
            vars  <- self$options$vars
            edges <- private$.buildEdges(self$options$relations)
            deps  <- unique(vapply(edges, function(e) e$dep, character(1)))
            private$.fillStructure(., .al_html_block, function(name, html) {
                element <- tryCatch(self$results[[name]], error = function(e) NULL)
                if (!is.null(element)) tryCatch(element$setContent(html), error = function(e) NULL)
                invisible(TRUE)
            }, edges, setdiff(vars, deps), deps)
            private$.fillSpecifiedModel(., edges, deps)
        },

        # Las matrices de Pearson y dCor tienen una columna numerada por
        # variable del modelo (formato APA 7: encabezados "1", "2", ... y las
        # etiquetas de fila llevan el nombre completo), agregadas dinámicamente
        # aquí (además de la columna 'var' ya fija en pathcheck.r.yaml).
        .initCorrelationMatrix = function() {
            vars <- self$options$vars
            for (tableName in c("pearsonMatrixTable", "dcorMatrixTable")) {
                table <- tryCatch(self$results[[tableName]], error = function(e) NULL)
                if (is.null(table)) next()
                for (i in seq_along(vars)) {
                    colName <- paste0("c", i)
                    existing <- tryCatch(table$getColumn(colName), error = function(e) NULL)
                    if (is.null(existing)) {
                        tryCatch(
                            table$addColumn(name = colName, title = as.character(i), type = "number"),
                            error = function(e) NULL
                        )
                    }
                }
            }
            invisible(TRUE)
        },

        .run = function() {
            # Hide the fixed guides when "Explanations" is off (see
            # .al_apply_guides()). ES: oculta las guías fijas si está desactivado.
            on.exit(.al_apply_guides(self), add = TRUE)
            lang <- .al_lang(self$options)
            . <- lang$tr

            html_escape <- .al_html_escape

            html_block <- .al_html_block

            html_guide <- function(title, section, key) {
                html_block(title, .al_html_list(.al_text(lang, section, key)), raw = TRUE)
            }

            set_html_safe <- function(name, html) {
                element <- tryCatch(self$results[[name]], error = function(e) NULL)
                if (is.null(element)) return(invisible(FALSE))
                tryCatch(element$setContent(html), error = function(e) invisible(FALSE))
                invisible(TRUE)
            }

            # Delegates to the shared .al_p_sig() (shared-helpers.R) instead
            # of reimplementing the same threshold logic locally. The local
            # version also lacked an NA guard before the comparisons.
            # ES: Delega en la función compartida .al_p_sig()
            # (shared-helpers.R) en vez de reimplementar localmente la
            # misma lógica de umbrales. La versión local tampoco protegía
            # contra NA antes de las comparaciones.
            p_sig_stars <- .al_p_sig

            format_p <- function(p) {
                if (is.na(p)) return("NA")
                if (p < .001) return("< .001")
                sprintf("= %.3f", p)
            }

            # -----------------------------------------------------------------------------
            # Report introduction.
            # ES: Introducción del informe.
            # -----------------------------------------------------------------------------
            set_html_safe("intro", paste0("<div style=\"max-width: 7.25in; width: 100%; box-sizing: border-box;\">", "<p style=\"font-weight: 700; margin: 0 0 0.10em 0; line-height: 1.25;\">", "AssumptionsLab", "</p>", "<p style=\"margin: 0 0 0.35em 0; line-height: 1.25;\">", .("Assumption check for path analysis"), "</p>", "<p style=\"margin: 0 0 0.25em 0;\">", " ", "</p>", "<p style=\"margin: 0; line-height: 1.35;\">", .("Use this analysis when you want to review whether a path model has defensible methodological assumptions. The goal is not only to compute tests, but to help justify the statistical decision with evidence obtained from your own data."), "</p>", "<p style=\"margin: 0 0 0.25em 0;\">", " ", "</p>", "</div>"))



            vars      <- self$options$vars
            relations <- self$options$relations
            isFinalized <- self$options$isFinalized
            edges <- private$.buildEdges(relations)
            private$.pathVars  <- vars
            private$.pathEdges <- edges

            # jamovi's review team found that pathDiagram/residualPlots rendered
            # correctly in the live results panel but exported blank to PDF/image:
            # export re-renders each Image from a fresh instance whose `private$`
            # fields are empty, so a render function that reads plot data from
            # `private$` (instead of `image$state`, which IS serialized and does
            # survive) has nothing to draw from. The diagram is meant to be visible
            # while the user is still building the model, before "Finalize Model" is
            # checked, so its state is seeded here - ahead of every early return
            # below - with fits = NULL, and overwritten once the equations are
            # actually fitted further down.
            # ES: el equipo de revisión de jamovi encontró que pathDiagram/
            # residualPlots se renderizaban correctamente en el panel de resultados
            # en vivo pero se exportaban en blanco a PDF/imagen: la exportación
            # vuelve a renderizar cada Image desde una instancia nueva cuyos campos
            # `private$` están vacíos, así que una función de renderizado que lee
            # los datos del gráfico desde `private$` (en vez de `image$state`, que SÍ
            # se serializa y sobrevive) no tiene de dónde dibujar. El diagrama debe
            # permanecer visible mientras el usuario aún construye el modelo, antes
            # de marcar "Finalizar Modelo", así que su estado se siembra aquí - antes
            # de cualquier retorno anticipado más abajo - con fits = NULL, y se
            # sobreescribe una vez que las ecuaciones se ajustan realmente más abajo.
            self$results$pathDiagram$setState(list(fits = NULL))

            deps       <- unique(vapply(edges, function(e) e$dep,  character(1)))
            predsAll   <- unique(vapply(edges, function(e) e$pred, character(1)))
            involved   <- unique(c(deps, predsAll))
            exogenous  <- setdiff(vars, deps)
            endogenous <- deps
            isolated   <- setdiff(vars, involved)

            nCases <- if (length(vars) > 0)
                sum(stats::complete.cases(self$data[, vars, drop = FALSE]))
            else
                NA_integer_
            casesPerRelation <- if (length(edges) > 0 && !is.na(nCases))
                nCases / length(edges)
            else
                NA_real_

            # -----------------------------------------------------------------------------
            # "Current model" (live summary).
            # ES: "Modelo actual" (resumen en vivo).
            # -----------------------------------------------------------------------------
            self$results$modelSummary$setRow(rowNo = 1, values = list(
                nVars      = length(vars),
                nRelations = length(edges),
                nEndog     = length(endogenous),
                nExog      = length(exogenous),
                nCases     = nCases,
                casesPerRelation = casesPerRelation
            ))

            # NULL means the model is not finalized or not valid: stop here.
            step <- private$.validateModel(., html_guide, set_html_safe, vars, isFinalized, edges, deps, isolated)
            if (is.null(step)) return()
            data <- step$data
            fits <- step$fits
            edgeStats <- step$edgeStats

            private$.fillResidualCovariances(., html_block, set_html_safe, fits)

            private$.interpretCoefficients(., html_block, set_html_safe, format_p, fits, edgeStats)

            step <- private$.checkOutliers(., html_block, html_guide, set_html_safe, data, fits)
            covData <- step$covData
            mahaResult <- step$mahaResult
            nFlaggedD2 <- step$nFlaggedD2

            step <- private$.checkNormality(., html_block, html_guide, set_html_safe, p_sig_stars, data, fits)
            nNormalityFail <- step$nNormalityFail
            nNormalityTotal <- step$nNormalityTotal

            step <- private$.checkHomoscedasticity(., html_block, html_guide, set_html_safe, p_sig_stars, fits)
            nHomoFail <- step$nHomoFail
            nHomoTotal <- step$nHomoTotal

            step <- private$.checkMulticollinearity(., html_block, html_guide, set_html_safe, fits)
            maxVif <- step$maxVif
            maxVifLabel <- step$maxVifLabel

            mardiaFail <- private$.checkMardia(., html_block, html_guide, set_html_safe, p_sig_stars, format_p, covData)

            step <- private$.fillCorrelations(lang, ., html_block, html_guide, set_html_safe, p_sig_stars, vars, edges, covData)
            nCeSig <- step$nCeSig
            nCeTotal <- step$nCeTotal
            connectedSigPairs <- step$connectedSigPairs
            flaggedPairs <- step$flaggedPairs
            flaggedCeSig <- step$flaggedCeSig

            mediationRows <- private$.fillEffects(., html_block, html_guide, set_html_safe, p_sig_stars, format_p, edges, edgeStats)

            step <- private$.checkSampleSize(., html_block, set_html_safe, edges, fits, covData)
            sizeCriteria <- step$sizeCriteria
            nMet <- step$nMet

            private$.fillConclusion(., html_block, set_html_safe, mahaResult, nNormalityFail, nNormalityTotal, nHomoFail, nHomoTotal, maxVif, maxVifLabel, mediationRows, sizeCriteria, nMet, nFlaggedD2, mardiaFail, nCeSig, nCeTotal, connectedSigPairs, flaggedPairs, flaggedCeSig)
        },

        .fillStructure = function(., html_block, set_html_safe, edges, exogenous, endogenous) {
            # -----------------------------------------------------------------------------
            # Model structure: exogenous / endogenous (showExogenous/showEndogenous).
            # ES: Estructura del modelo: exógenas / endógenas (showExogenous/showEndogenous).
            # -----------------------------------------------------------------------------
            set_html_safe("modelStructureGuide", html_block(
                .("Model Structure"),
                .("Exogenous variables have no incoming paths in the specified model (no other variable predicts them); endogenous variables are predicted by at least one other variable. Use this list as a sanity check that the model reflects the structure you intended, before reading the rest of the report."),
                paragraphs = FALSE
            ))

            exogTable <- self$results$exogenousTable
            exogTable$deleteRows()
            for (v in exogenous) {
                nOut <- sum(vapply(edges, function(e) identical(e$pred, v), logical(1)))
                .al_add_row(exogTable, v, values = list(variable = v, outgoingPaths = nOut))
            }

            endogTable <- self$results$endogenousTable
            endogTable$deleteRows()
            for (v in endogenous) {
                nIn <- sum(vapply(edges, function(e) identical(e$dep, v), logical(1)))
                .al_add_row(endogTable, v, values = list(variable = v, incomingPaths = nIn))
            }

            invisible(NULL)
        },

        .fillSpecifiedModel = function(., edges, deps) {
            # -----------------------------------------------------------------------------
            # "Specified model" (grouped by dependent).
            # ES: "Modelo especificado" (agrupado por dependiente).
            # -----------------------------------------------------------------------------
            self$results$specifiedModel$deleteRows()
            if (length(edges) == 0) {
                .al_add_row(self$results$specifiedModel, "empty", values = list(
                    dependent  = "—",
                    predictors = .("No relations have been defined yet.")
                ))
            } else {
                for (d in deps) {
                    preds_d <- vapply(
                        Filter(function(e) identical(e$dep, d), edges),
                        function(e) e$pred, character(1))
                    .al_add_row(self$results$specifiedModel, d, values = list(
                        dependent  = d,
                        predictors = paste(unique(preds_d), collapse = " + ")
                    ))
                }
            }

            invisible(NULL)
        },

        .validateModel = function(., html_guide, set_html_safe, vars, isFinalized, edges, deps, isolated) {
            # -----------------------------------------------------------------------------
            # Methodological validation (always live).
            # ES: Validación metodológica (siempre en vivo).
            # -----------------------------------------------------------------------------
            self$results$validationSummary$deleteRows()
            addCheck <- function(key, check, ok, detailsOk, detailsFail) {
                .al_add_row(self$results$validationSummary, key, values = list(
                    check   = check,
                    status  = if (ok) "\u2714" else "\u26A0",
                    details = if (ok) detailsOk else detailsFail
                ))
            }

            if (length(vars) < 2 || length(edges) == 0) {
                addCheck("spec", .("Specification"), FALSE,
                    "", .("Add at least two variables and one relation between them."))
            } else {
                edgeKeys <- vapply(edges, function(e) paste(e$pred, e$dep, sep = " -> "), character(1))
                hasDup   <- any(duplicated(edgeKeys))
                addCheck("dup", .("No duplicate relations"), !hasDup,
                    .("No duplicate relations."),
                    .("There are repeated relations; remove the duplicates."))

                selfLoop <- any(vapply(edges, function(e) identical(e$pred, e$dep), logical(1)))
                addCheck("self", .("No self-loops"), !selfLoop,
                    .("No variable predicts itself."),
                    .("A variable cannot predict itself; fix that relation."))

                hasCycle <- private$.hasCycle(edges)
                addCheck("cycle", .("No cycles"), !hasCycle,
                    .("The model is recursive (no feedback loops)."),
                    .("A cycle was detected; a recursive (OLS) model does not allow feedback loops."))

                addCheck("hasPred", .("All dependent variables have predictors"), TRUE,
                    .("Every dependent variable has at least one predictor."), "")

                nComp <- private$.connectedComponents(vars, edges)
                addCheck("connected", .("Connected model"), nComp == 1,
                    .("All variables form a single connected model."),
                    .("The model has subgroups of variables with no relation between them."))

                if (length(isolated) > 0) {
                    addCheck("isolated",
                        jmvcore::format(
                            if (length(isolated) == 1)
                                .("{variables} does not take part in any relation")
                            else
                                .("{variables} do not take part in any relation"),
                            variables = paste(isolated, collapse = ", ")),
                        FALSE, "",
                        .("Add a relation for this variable or remove it from the model."))
                }

                ready <- !hasDup && !selfLoop && !hasCycle && nComp == 1 && length(isolated) == 0
                addCheck("ready", .("Model ready for analysis"), ready,
                    .("The model satisfies all validations and can be finalized."),
                    .("Resolve the alerts above before finalizing the model."))
            }

            # El diagrama se renderiza siempre que haya variables, sin esperar a
            # 'Finalizar modelo', para que el investigador vea el modelo mientras lo construye.

            # -----------------------------------------------------------------------------
            # Estimation (only after finalizing, with a valid model).
            # ES: Estimación (solo tras finalizar y con modelo válido).
            # -----------------------------------------------------------------------------
            if (!isFinalized || length(deps) == 0)
                return()

            edgeKeys <- vapply(edges, function(e) paste(e$pred, e$dep, sep = " -> "), character(1))
            invalid <- any(duplicated(edgeKeys)) ||
                any(vapply(edges, function(e) identical(e$pred, e$dep), logical(1))) ||
                private$.hasCycle(edges)
            if (invalid) return()

            data <- self$data[, vars, drop = FALSE]
            data <- jmvcore::naOmit(data)

            set_html_safe("equationsGuide", html_guide(.("Model Design"), "path", "designGuide"))

            coefTable <- self$results$pathCoefficients
            r2Table   <- self$results$rSquaredTable

            fits <- list()
            edgeStats <- list()

            for (d in deps) {
                preds_d <- unique(vapply(
                    Filter(function(e) identical(e$dep, d), edges),
                    function(e) e$pred, character(1)))

                yx <- data[, c(d, preds_d), drop = FALSE]
                for (col in names(yx)) yx[[col]] <- jmvcore::toNumeric(yx[[col]])

                # .al_qname(): shared-helpers.R (formula-breaking-on-spaces
                # fix, Sep 2026 jamovi review) - see the note there.
                # ES: .al_qname(): shared-helpers.R (arreglo para
                # fórmula-rota-con-espacios, revisión de jamovi sep. 2026)
                # - ver la nota en ese archivo.
                form <- as.formula(paste0(.al_qname(d), " ~ ", paste(.al_qname(preds_d), collapse = " + ")))
                fit  <- try(stats::lm(form, data = yx), silent = TRUE)
                if (inherits(fit, "try-error")) next()

                fits[[d]] <- list(fit = fit, preds = preds_d, data = yx)

                s <- summary(fit)
                co <- s$coefficients
                sdY <- stats::sd(yx[[d]])

                # A predictor whose name is not syntactically valid on its own (a
                # space, an accent, or a symbol such as the "café ± más" case exercised
                # in tests/testthat/test-pathcheck.R) is backtick-quoted in the formula
                # built above, and lm()/summary.lm() then report that predictor's
                # coefficient row under the LITERAL backtick-quoted string (e.g.
                # "`café ± más`", backticks included as characters), not under the bare
                # predictor name. Matching `p` directly against rownames(co) therefore
                # always failed for such predictors - silently treating every one of
                # them as aliased/dropped, which then starved edgeStats of an entry and
                # crashed the applied-interpretation narrative below on abs(NULL).
                # Stripping one leading/trailing backtick from each rowname before
                # matching restores correct lookup for both syntactic and
                # non-syntactic predictor names.
                # ES: un predictor cuyo nombre no es sintácticamente válido por sí
                # mismo (un espacio, un acento, o un símbolo como el caso "café ± más"
                # que ejercitan las pruebas en tests/testthat/test-pathcheck.R) queda
                # citado con comillas invertidas en la fórmula construida arriba, y
                # lm()/summary.lm() reportan entonces la fila de coeficiente de ese
                # predictor bajo la cadena LITERAL citada con comillas invertidas (p.
                # ej. "`café ± más`", comillas invertidas incluidas como caracteres), no
                # bajo el nombre desnudo del predictor. Comparar `p` directamente contra
                # rownames(co) por lo tanto siempre fallaba para tales predictores -
                # tratando en silencio a cada uno de ellos como confundido/eliminado, lo
                # que dejaba a edgeStats sin una entrada y hacía fallar la narrativa de
                # interpretación aplicada más abajo con abs(NULL). Quitar una comilla
                # invertida inicial/final de cada nombre de fila antes de comparar
                # restaura la búsqueda correcta tanto para nombres de predictor
                # sintácticos como no sintácticos.
                co_rownames_bare <- gsub("^`|`$", "", rownames(co))

                for (p in preds_d) {
                    rn_idx <- match(p, co_rownames_bare)
                    if (is.na(rn_idx)) next()
                    rn <- rownames(co)[rn_idx]
                    sdX <- stats::sd(yx[[p]])
                    beta <- co[rn, "Estimate"] * (sdX / sdY)
                    edgeStats[[paste(p, d, sep = "->")]] <- list(
                        est = co[rn, "Estimate"], se = co[rn, "Std. Error"],
                        t = co[rn, "t value"], p = co[rn, "Pr(>|t|)"], beta = beta
                    )
                    .al_add_row(coefTable, paste(d, p, sep = "|"), values = list(
                        dep   = d,
                        pred  = p,
                        est   = co[rn, "Estimate"],
                        se    = co[rn, "Std. Error"],
                        t     = co[rn, "t value"],
                        p     = co[rn, "Pr(>|t|)"],
                        beta  = beta
                    ))
                }

                .al_add_row(r2Table, d, values = list(
                    var   = d,
                    r2    = s$r.squared,
                    adjR2 = s$adj.r.squared
                ))
            }

            private$.pathFits <- fits
            private$.edgeStats <- edgeStats

            # Only the pieces the two plots actually read (coefficient table,
            # R², and residuals) are kept - not the raw lm() fit objects, and
            # not the per-equation source data (fitted model objects carry an
            # environment, a call record and a copy of their data, so they -
            # and any of their pieces that isn't actually drawn - serialize
            # far larger than they look; jamovi's review flagged storing more
            # than a plot needs as unnecessary bloat in every exported/saved
            # results file). Matches how state is packaged elsewhere in the
            # suite (e.g. ordcheck.b.R/groupcheck.b.R).
            # ES: solo se conservan las piezas que ambos gráficos realmente leen
            # (tabla de coeficientes, R², y residuos) - no los objetos de ajuste
            # lm() crudos, ni los datos fuente por ecuación (los objetos de
            # ajuste llevan un entorno, un registro de la llamada y una copia de
            # sus datos, así que ellos - y cualquier pieza suya que no se dibuje
            # realmente - se serializan mucho más grandes de lo que parecen; la
            # revisión de jamovi señaló que guardar más de lo que un gráfico
            # necesita es peso innecesario en cada archivo de resultados
            # exportado o guardado). Coincide con cómo se empaqueta el estado en
            # el resto de la suite (p. ej. ordcheck.b.R/groupcheck.b.R).
            # Each plot gets only its own pieces: the diagram reads the
            # coefficient table, R² and the standard deviations of the
            # equation's variables (for the standardized betas); the residual
            # plots read only the residuals.
            # ES: Cada gráfico recibe solo sus piezas: el diagrama lee la tabla
            # de coeficientes, el R² y las desviaciones típicas de las variables
            # de la ecuación (para las betas estandarizadas); los gráficos de
            # residuos leen solo los residuos.
            diagramFits <- lapply(fits, function(f) list(
                coefficients = summary(f$fit)$coefficients,
                r2           = summary(f$fit)$r.squared,
                sds          = vapply(f$data, function(v) tryCatch(stats::sd(v), error = function(e) NA_real_), numeric(1))
            ))
            residualFits <- lapply(fits, function(f) list(
                residuals = stats::residuals(f$fit)
            ))
            self$results$pathDiagram$setState(list(fits = diagramFits))
            self$results$residualPlots$setState(list(fits = residualFits))

            if (length(fits) == 0) return()

            list(data = data, fits = fits, edgeStats = edgeStats)
        },

        .fillResidualCovariances = function(., html_block, set_html_safe, fits) {
            # -----------------------------------------------------------------------------
            # Residual covariances between endogenous variables (showCovs).
            # ES: Covarianzas residuales entre endógenas (showCovs).
            # -----------------------------------------------------------------------------
            # Covarianzas/correlaciones de error entre ecuaciones: información estándar
            # en reporting de path analysis cuando hay errores correlacionados por
            # diseño (ninguna otra parte del módulo la muestra). Los residuos de todas
            # las ecuaciones están alineados por fila porque `data` ya fue reducida a
            # casos completos sobre TODAS las variables del modelo antes de ajustar cada
            # ecuación (arriba), así que ninguna ecuación pierde filas adicionales.
            depsWithFit <- names(fits)
            if (length(depsWithFit) >= 2) {
                set_html_safe("residualCovarianceGuide", html_block(
                    .("Residual Covariances"),
                    .("When two endogenous variables share unmodeled causes, the residuals of their equations correlate even though no direct path connects them. Reporting these residual (error) covariances is standard practice in path analysis whenever correlated errors are plausible by design."),
                    paragraphs = FALSE
                ))

                covTable <- self$results$residualCovarianceTable
                covTable$deleteRows()
                resids <- lapply(fits[depsWithFit], function(f) stats::residuals(f$fit))
                pairs <- utils::combn(depsWithFit, 2, simplify = FALSE)
                for (pr in pairs) {
                    r1 <- resids[[pr[1]]]; r2 <- resids[[pr[2]]]
                    n <- min(length(r1), length(r2))
                    if (n < 3) next()
                    .al_add_row(covTable, paste(pr, collapse = "|"), values = list(
                        var1 = pr[1],
                        var2 = pr[2],
                        covariance  = stats::cov(r1, r2),
                        correlation = stats::cor(r1, r2)
                    ))
                }
            }

            invisible(NULL)
        },

        .interpretCoefficients = function(., html_block, set_html_safe, format_p, fits, edgeStats) {
            # -----------------------------------------------------------------------------
            # Applied interpretation of coefficients (per-equation narrative).
            # ES: Interpretación aplicada de los coeficientes (narrativa por ecuación).
            # -----------------------------------------------------------------------------
            nSig <- sum(vapply(fits, function(f) {
                co <- summary(f$fit)$coefficients
                co_rns_bare <- gsub("^`|`$", "", rownames(co))
                rns <- f$preds
                matched <- co_rns_bare %in% rns
                sum(co[matched, "Pr(>|t|)"] < .05)
            }, numeric(1)))
            nCoef <- sum(vapply(fits, function(f) length(f$preds), numeric(1)))

            depLines <- character(0)
            for (d in names(fits)) {
                f <- fits[[d]]
                s <- summary(f$fit)

                # Not every predictor in f$preds necessarily has an edgeStats entry:
                # a predictor that is genuinely aliased/rank-deficient in this equation
                # (e.g. a constant covariate, or a saturated fit with as few complete
                # cases as parameters - both exercised in
                # tests/testthat/test-pathcheck.R) is deliberately skipped when
                # edgeStats is built above, so it is excluded here too rather than
                # feeding a NULL beta/p into abs()/comparisons below.
                # ES: no todo predictor en f$preds tiene necesariamente una entrada en
                # edgeStats: un predictor genuinamente confundido/con rango deficiente
                # en esta ecuación (p. ej. una covariable constante, o un ajuste
                # saturado con tan pocos casos completos como parámetros - ambos
                # ejercitados en tests/testthat/test-pathcheck.R) se omite
                # deliberadamente al construir edgeStats arriba, así que también se
                # excluye aquí en lugar de alimentar un beta/p NULL a abs()/
                # comparaciones más abajo.
                preds_d <- Filter(
                    function(pr) !is.null(edgeStats[[paste(pr, d, sep = "->")]]),
                    f$preds
                )

                if (length(preds_d) == 0) next()

                rowsInfo <- lapply(preds_d, function(pr) {
                    es <- edgeStats[[paste(pr, d, sep = "->")]]
                    list(pred = pr, beta = es$beta, p = es$p)
                })
                absBetas <- vapply(rowsInfo, function(r) abs(r$beta), numeric(1))
                strongestIdx <- which.max(absBetas)
                predSentences <- vapply(seq_along(rowsInfo), function(i) {
                    r <- rowsInfo[[i]]
                    dirWord <- if (r$beta >= 0) .("positively") else .("negatively")
                    sigWord <- if (!is.na(r$p) && r$p < .05)
                        .("significantly")
                    else
                        .("without statistical significance")
                    template <- if (i == strongestIdx && length(rowsInfo) > 1)
                        .("{pred} predicts {d} {dirWord} and {sigWord} (β = {beta}, p {p}) (strongest direct predictor in this equation)")
                    else
                        .("{pred} predicts {d} {dirWord} and {sigWord} (β = {beta}, p {p})")
                    jmvcore::format(template, pred = r$pred, d = d, dirWord = dirWord, sigWord = sigWord, beta = sprintf("%.3f", r$beta), p = format_p(r$p))
                }, character(1))
                eqLine <- jmvcore::format(.("Equation for {d} (R² = {rSquared}, adjusted R² = {adjRSquared}): {predSentences}."), d = d, rSquared = sprintf("%.3f", s$r.squared), adjRSquared = sprintf("%.3f", s$adj.r.squared), predSentences = paste(predSentences, collapse = "; "))
                depLines <- c(depLines, eqLine)
            }

            set_html_safe("coefficientsInterpretation", html_block(
                .("Applied Interpretation"),
                c(jmvcore::format(.("{nSig} of {nCoef} path coefficient(s) are statistically significant (p < .05)."), nSig = sprintf("%d", nSig), nCoef = sprintf("%d", nCoef)),
                  depLines,
                  .("Common error: interpreting a path coefficient as if it were the total effect; it only reflects the direct effect within its own equation. If a predictor also reaches the outcome through a mediator, see the \"Direct, Indirect and Total Effects\" section for the full decomposition."))
            ))

            invisible(NULL)
        },

        .checkOutliers = function(., html_block, html_guide, set_html_safe, data, fits) {
            nFlaggedD2 <- NULL

            # -----------------------------------------------------------------------------
            # Multivariate outliers.
            # ES: Valores atípicos multivariados.
            # -----------------------------------------------------------------------------
            set_html_safe("outlierGuide", html_guide(.("Multivariate Outliers"),
                                                       "path", "outlierAnalysisGuide"))

            outlierTable <- self$results$outlierTable
            outlierTable$deleteRows()

            covData <- data
            for (col in names(covData)) covData[[col]] <- jmvcore::toNumeric(covData[[col]])
            covData <- stats::na.omit(covData)

            mahaResult <- tryCatch({
                center <- colMeans(covData)
                S <- stats::cov(covData)
                d2 <- stats::mahalanobis(covData, center, S)
                dfM <- ncol(covData)
                pD2 <- stats::pchisq(d2, df = dfM, lower.tail = FALSE)
                thresholdD2 <- stats::qchisq(0.975, df = dfM)
                list(d2 = d2, p = pD2, threshold = thresholdD2)
            }, error = function(e) NULL)

            # Leverage/Cook's D: se usan de la ecuación con más predictores (la más
            # completa), como referencia más exigente dentro del sistema de ecuaciones.
            mainFit <- fits[[names(which.max(vapply(fits, function(f) length(f$preds), integer(1))))]]
            leverage <- tryCatch(stats::hatvalues(mainFit$fit), error = function(e) NULL)
            cooksD   <- tryCatch(stats::cooks.distance(mainFit$fit), error = function(e) NULL)
            pMain    <- length(stats::coef(mainFit$fit))
            nMain    <- nrow(mainFit$data)
            levThreshold  <- 2 * pMain / nMain
            cookThreshold <- 4 / nMain

            if (!is.null(mahaResult) && !is.null(leverage) && !is.null(cooksD)) {
                n <- length(mahaResult$d2)
                ord <- order(mahaResult$d2, decreasing = TRUE)
                shown <- ord[seq_len(min(20, n))]

                for (i in shown) {
                    crit <- character(0)

                    # Too few complete cases to estimate a covariance matrix (e.g. the
                    # single-row data set exercised in
                    # tests/testthat/test-pathcheck.R) leaves stats::cov() returning NA,
                    # which propagates into mahalanobis() as NaN/NA d2 values; NA/NaN
                    # compared with `>` yields NA, and NA inside an `if()` condition is
                    # a fatal R error rather than a case simply not being flagged. Each
                    # criterion is therefore only evaluated once confirmed finite, the
                    # same NA-safe pattern used by .al_influence_diagnostics() in
                    # shared-helpers.R and by logCheck's own influence loop.
                    # ES: muy pocos casos completos para estimar una matriz de
                    # covarianza (p. ej. el conjunto de datos de una sola fila
                    # ejercitado en tests/testthat/test-pathcheck.R) deja que
                    # stats::cov() devuelva NA, que se propaga a mahalanobis() como
                    # valores d2 NaN/NA; NA/NaN comparado con `>` produce NA, y un NA
                    # dentro de una condici\u00F3n `if()` es un error fatal de R en lugar de
                    # que el caso simplemente no se marque. Por eso cada criterio solo
                    # se eval\u00FAa una vez confirmado que es finito, el mismo patr\u00F3n
                    # seguro ante NA que usa .al_influence_diagnostics() en
                    # shared-helpers.R y el propio bucle de influencia de logCheck.
                    if (!is.na(mahaResult$d2[i]) && !is.na(mahaResult$threshold) &&
                        mahaResult$d2[i] > mahaResult$threshold)
                        crit <- c(crit, sprintf("D\u00B2 > %.2f", mahaResult$threshold))
                    if (i <= length(leverage) && !is.na(leverage[i]) && leverage[i] > levThreshold)
                        crit <- c(crit, sprintf("Leverage > %.4f", levThreshold))
                    if (i <= length(cooksD) && !is.na(cooksD[i]) && cooksD[i] > cookThreshold)
                        crit <- c(crit, sprintf("Cook > %.4f", cookThreshold))
                    if (length(crit) == 0) next()

                    .al_add_row(outlierTable, i, values = list(
                        case     = i,
                        d2       = mahaResult$d2[i],
                        pD2      = mahaResult$p[i],
                        leverage = if (i <= length(leverage)) leverage[i] else NA_real_,
                        cooksD   = if (i <= length(cooksD)) cooksD[i] else NA_real_,
                        criteria = paste(crit, collapse = "; ")
                    ))
                }

                nFlaggedD2 <- sum(mahaResult$d2 > mahaResult$threshold, na.rm = TRUE)
                set_html_safe("outlierGuide", paste0(
                    html_guide(.("Multivariate Outliers"), "path", "outlierAnalysisGuide"),
                    html_block(NULL, jmvcore::format(.("{nFlaggedD2} of {value} cases ({nFlaggedD22}%) exceed the Mahalanobis D² threshold (p < .025)."), nFlaggedD2 = sprintf("%d", nFlaggedD2), value = sprintf("%d", n), nFlaggedD22 = sprintf("%.1f", 100 * nFlaggedD2 / n)), paragraphs = FALSE)
                ))
            }

            list(covData = covData, mahaResult = mahaResult, nFlaggedD2 = nFlaggedD2)
        },

        .checkNormality = function(., html_block, html_guide, set_html_safe, p_sig_stars, data, fits) {
            # -----------------------------------------------------------------------------
            # Residual normality per equation.
            # ES: Normalidad de residuos por ecuación.
            # -----------------------------------------------------------------------------
            set_html_safe("normalityGuide", html_guide(.("Residual Normality"), "path", "normalityGuide"))
            normTable <- self$results$residualNormality
            normTable$deleteRows()

            nNormalityFail <- 0
            nNormalityTotal <- 0
            normFailByDep <- list()
            normTotalByDep <- list()
            normFailedTestsByDep <- list()

            for (d in names(fits)) {
                res <- stats::residuals(fits[[d]]$fit)
                normFailByDep[[d]] <- 0
                normTotalByDep[[d]] <- 0
                normFailedTestsByDep[[d]] <- character(0)

                add_norm <- function(testName, statistic, p, reason = NULL) {
                    key <- paste(d, testName, sep = "|")
                    .al_add_row(normTable, key, values = list(
                        dep = d, test = testName, statistic = statistic, p = p, pSig = p_sig_stars(p)
                    ))
                    if (!is.null(reason) && is.na(p))
                        tryCatch(
                            normTable$addFootnote(col = "p", note = reason, rowKey = key),
                            error = function(e) invisible(NULL)
                        )
                    nNormalityTotal <<- nNormalityTotal + 1
                    normTotalByDep[[d]] <<- normTotalByDep[[d]] + 1
                    if (!is.na(p) && p < .05) {
                        nNormalityFail <<- nNormalityFail + 1
                        normFailByDep[[d]] <<- normFailByDep[[d]] + 1
                        normFailedTestsByDep[[d]] <<- c(normFailedTestsByDep[[d]], testName)
                    }
                }

                # Shapiro-Wilk / Jarque-Bera / skewness / kurtosis: guard
                # unified suite-wide (n>=3,<=5000 & sd>0 for SW; n>=8 & sd>0
                # for the rest) per Archie's decision, Aug 2026 - see
                # .al_norm_core_battery().
                # ES: guarda unificada para toda la suite - ver
                # .al_norm_core_battery() en shared-helpers.R.
                .nc_res <- .al_norm_core_battery(res)
                sw <- .nc_res$sw
                if (!is.null(sw))
                    add_norm("Shapiro-Wilk", unname(sw$statistic), sw$p.value)
                else
                    add_norm("Shapiro-Wilk", NA_real_, NA_real_, reason = .al_norm_reason_text(.nc_res$reasons$sw, .))

                # Lilliefors / Anderson-Darling / Cramér-von Mises / Shapiro-Francia /
                # Pearson chi-square: identical tryCatch calls in every module,
                # consolidated in shared-helpers.R (.al_nortest_battery).
                # ES: idénticas en todos los módulos, consolidadas en shared-helpers.R.
                .nt_res <- .al_nortest_battery(res)
                ad <- .nt_res$ad; li <- .nt_res$li; cvm <- .nt_res$cvm
                sf <- .nt_res$sf; pt <- .nt_res$pt
                if (!is.null(ad))
                    add_norm("Anderson-Darling", unname(ad$statistic), ad$p.value)
                else
                    add_norm("Anderson-Darling", NA_real_, NA_real_, reason = .al_norm_reason_text(.nt_res$reasons$ad, .))

                if (!is.null(li))
                    add_norm(.("Lilliefors (corrected K-S)"), unname(li$statistic), li$p.value)
                else
                    add_norm(.("Lilliefors (corrected K-S)"), NA_real_, NA_real_, reason = .al_norm_reason_text(.nt_res$reasons$li, .))

                if (!is.null(cvm))
                    add_norm("Cram\u00e9r-von Mises", unname(cvm$statistic), cvm$p.value)
                else
                    add_norm("Cram\u00e9r-von Mises", NA_real_, NA_real_, reason = .al_norm_reason_text(.nt_res$reasons$cvm, .))

                if (!is.null(sf))
                    add_norm("Shapiro-Francia", unname(sf$statistic), sf$p.value)
                else
                    add_norm("Shapiro-Francia", NA_real_, NA_real_, reason = .al_norm_reason_text(.nt_res$reasons$sf, .))

                if (!is.null(pt))
                    add_norm(.("Pearson chi-square"), unname(pt$statistic), pt$p.value)
                else
                    add_norm(.("Pearson chi-square"), NA_real_, NA_real_, reason = .al_norm_reason_text(.nt_res$reasons$pt, .))

                jb <- .nc_res$jb
                if (!is.null(jb))
                    add_norm("Jarque-Bera", jb$value, jb$p)
                else
                    add_norm("Jarque-Bera", NA_real_, NA_real_, reason = .al_norm_reason_text(.nc_res$reasons$jb, .))

                skew_test <- .nc_res$skew
                if (!is.null(skew_test))
                    add_norm(.("Skewness test"), skew_test$value, skew_test$p)
                else
                    add_norm(.("Skewness test"), NA_real_, NA_real_, reason = .al_norm_reason_text(.nc_res$reasons$skew, .))

                kurt_test <- .nc_res$kurt
                if (!is.null(kurt_test))
                    add_norm(.("Kurtosis test"), kurt_test$value, kurt_test$p)
                else
                    add_norm(.("Kurtosis test"), NA_real_, NA_real_, reason = .al_norm_reason_text(.nc_res$reasons$kurt, .))
            }

            nCases <- nrow(data)
            depNormLines <- vapply(names(fits), function(d) {
                fail <- normFailByDep[[d]]; total <- normTotalByDep[[d]]
                if (fail == 0) {
                    jmvcore::format(.("{d}: residuals are compatible with normality (0 of {total} tests significant)."), d = d, total = sprintf("%d", total))
                } else {
                    testsTxt <- paste(normFailedTestsByDep[[d]], collapse = ", ")
                    jmvcore::format(.("{d}: residuals depart from normality in {fail} of {total} tests ({testsTxt}). Because this equation has {nCases} complete cases, {nCases2}"), d = d, fail = sprintf("%d", fail), total = sprintf("%d", total), testsTxt = testsTxt, nCases = sprintf("%d", nCases), nCases2 = if (nCases >= 100) .("the sample is large enough that the significance tests on this equation's path coefficients should still be reasonably robust to this departure, but it is worth inspecting the \"Residual Diagnostics by Equation\" chart for the specific shape of the deviation (skew, heavy tails, a few extreme cases).") else .("with a moderate-to-small sample this departure is more likely to distort the significance tests on this equation's path coefficients; consider bootstrap standard errors or inspecting the \"Residual Diagnostics by Equation\" chart for a specific cause (e.g. remaining outliers, a skewed dependent variable)."))
                }
            }, character(1))

            set_html_safe("normalityInterpretation", html_block(
                .("Applied Interpretation"),
                c(jmvcore::format(.("{nNormalityFail} of {nNormalityTotal} test-equation combination(s) show non-normal residuals (p < .05)."), nNormalityFail = sprintf("%d", nNormalityFail), nNormalityTotal = sprintf("%d", nNormalityTotal)),
                  depNormLines)
            ))

            list(nNormalityFail = nNormalityFail, nNormalityTotal = nNormalityTotal)
        },

        .checkHomoscedasticity = function(., html_block, html_guide, set_html_safe, p_sig_stars, fits) {
            # -----------------------------------------------------------------------------
            # Homoscedasticity per equation.
            # ES: Homoscedasticidad por ecuación.
            # -----------------------------------------------------------------------------
            set_html_safe("homoscedasticityGuide", html_guide(.("Homoscedasticity"), "path", "homoscedasticityGuide"))
            homoTable <- self$results$homoscedasticity
            homoTable$deleteRows()

            nHomoFail <- 0
            nHomoTotal <- 0
            homoFailByDep <- list()
            homoFailedTestsByDep <- list()

            for (d in names(fits)) {
                fit <- fits[[d]]$fit
                preds_d <- fits[[d]]$preds
                res <- stats::residuals(fit)
                fitted_vals <- stats::fitted(fit)
                homoFailByDep[[d]] <- 0
                homoFailedTestsByDep[[d]] <- character(0)

                add_homo <- function(testName, statistic, value, df, p, reason = NULL) {
                    key <- paste(d, testName, sep = "|")
                    .al_add_row(homoTable, key, values = list(
                        dep = d, test = testName, statistic = statistic,
                        value = value, df = df, p = p, pSig = p_sig_stars(p)
                    ))
                    if (!is.null(reason) && is.na(p))
                        tryCatch(
                            homoTable$addFootnote(col = "p", note = reason, rowKey = key),
                            error = function(e) invisible(NULL)
                        )
                    nHomoTotal <<- nHomoTotal + 1
                    if (!is.na(p) && p < .05) {
                        nHomoFail <<- nHomoFail + 1
                        homoFailByDep[[d]] <<- homoFailByDep[[d]] + 1
                        homoFailedTestsByDep[[d]] <<- c(homoFailedTestsByDep[[d]], testName)
                    }
                }

                bp <- .al_bptest(fit)
                if (!is.null(bp))
                    add_homo("Breusch-Pagan (lmtest)", "LM", unname(bp$statistic), as.character(unname(bp$parameter)), bp$p.value)
                else
                    add_homo("Breusch-Pagan (lmtest)", "LM", NA_real_, NA_character_, NA_real_, reason = .("Could not be computed - the auxiliary regression of squared residuals on the predictors is likely singular (too few residual degrees of freedom, or near-perfect collinearity among predictors)."))

                gq <- tryCatch(lmtest::gqtest(fit), error = function(e) NULL)
                if (!is.null(gq))
                    add_homo("Goldfeld-Quandt (lmtest)", "F", unname(gq$statistic),
                             paste(unname(gq$parameter), collapse = ", "), gq$p.value)
                else
                    add_homo("Goldfeld-Quandt (lmtest)", "F", NA_real_, NA_character_, NA_real_, reason = .("Could not be computed - Goldfeld-Quandt splits this equation's cases in two (ordered by fitted values) and fits a separate regression to each half; there are likely too few cases, relative to the number of predictors, for both halves to be estimable."))

                white <- tryCatch({
                    e2 <- res^2
                    k <- length(preds_d)
                    if (k >= 1) {
                        terms <- .al_qname(preds_d)
                        sq_terms <- paste0("I(", .al_qname(preds_d), "^2)")
                        int_terms <- character(0)
                        if (k >= 2) {
                            combos <- utils::combn(preds_d, 2, simplify = FALSE)
                            int_terms <- vapply(combos, function(pr) paste0(.al_qname(pr[1]), ":", .al_qname(pr[2])), character(1))
                        }
                        rhs <- paste(c(terms, sq_terms, int_terms), collapse = " + ")
                        auxForm <- stats::as.formula(paste("e2 ~", rhs))
                        auxData <- fits[[d]]$data
                        auxData$e2 <- e2
                        auxFit <- stats::lm(auxForm, data = auxData)
                        lm_val <- length(e2) * summary(auxFit)$r.squared
                        dfW <- length(stats::coef(auxFit)) - 1
                        p <- stats::pchisq(lm_val, df = dfW, lower.tail = FALSE)
                        list(value = lm_val, df = dfW, p = p)
                    } else NULL
                }, error = function(e) NULL)
                if (!is.null(white))
                    add_homo(.("White (general)"), "LM", white$value, as.character(white$df), white$p)
                else
                    add_homo(.("White (general)"), "LM", NA_real_, NA_character_, NA_real_, reason = .("Could not be computed - White's auxiliary regression adds every predictor's square and cross-product, so it needs more residual degrees of freedom than Breusch-Pagan; there are likely too many predictors relative to the number of cases in this equation."))

                sp <- tryCatch(stats::cor.test(abs(res), fitted_vals, method = "spearman"), error = function(e) NULL)
                if (!is.null(sp))
                    add_homo(.("Spearman |residuals| vs fitted"),
                             "\u03C1", unname(sp$estimate), NA_character_, sp$p.value)
                else
                    add_homo(.("Spearman |residuals| vs fitted"),
                             "\u03C1", NA_real_, NA_character_, NA_real_, reason = .("Could not be computed - fewer than 2 complete cases, or the residuals/fitted values do not vary, in this equation."))
            }

            depHomoLines <- vapply(names(fits), function(d) {
                fail <- homoFailByDep[[d]]
                if (fail == 0) {
                    jmvcore::format(.("{d}: no test detects heteroscedasticity in this equation's residuals."), d = d)
                } else {
                    testsTxt <- paste(homoFailedTestsByDep[[d]], collapse = ", ")
                    jmvcore::format(.("{d}: {testsTxt} detect(s) heteroscedasticity. This does not bias the path coefficients themselves, but it can bias their standard errors and therefore the p-values in the \"Path Coefficients\" table; consider re-checking the affected coefficients with heteroscedasticity-consistent (HC/robust) standard errors before drawing firm conclusions about their significance."), d = d, testsTxt = testsTxt)
                }
            }, character(1))

            set_html_safe("homoscedasticityInterpretation", html_block(
                .("Applied Interpretation"),
                c(jmvcore::format(.("{nHomoFail} of {nHomoTotal} test-equation combination(s) show evidence of heteroscedasticity (p < .05)."), nHomoFail = sprintf("%d", nHomoFail), nHomoTotal = sprintf("%d", nHomoTotal)),
                  depHomoLines)
            ))

            list(nHomoFail = nHomoFail, nHomoTotal = nHomoTotal)
        },

        .checkMulticollinearity = function(., html_block, html_guide, set_html_safe, fits) {
            # -----------------------------------------------------------------------------
            # Multicollinearity (VIF, tolerance, eigenvalue, condition index, det(R)).
            # ES: Multicolinealidad (VIF, tolerancia, eigenvalue, índice de condición, det(R)).
            # -----------------------------------------------------------------------------
            set_html_safe("multicollinearityGuide", html_guide(.("Multicollinearity"), "path", "multicollinearityGuide"))
            vifTable <- self$results$multicollinearity
            vifTable$deleteRows()

            maxVif <- NA_real_
            maxVifLabel <- ""
            maxCi <- NA_real_
            maxCiLabel <- ""
            vifByDep <- list()
            multiRowKey <- 0

            add_multi_row <- function(d, diagnostic, item, statistic, value, reason = NULL) {
                multiRowKey <<- multiRowKey + 1
                key <- paste0("multi_", multiRowKey)
                .al_add_row(vifTable, key, values = list(
                    dep = d, diagnostic = diagnostic, item = item, statistic = statistic,
                    value = if (is.na(value)) NA_real_ else value
                ))
                if (!is.null(reason) && is.na(value))
                    tryCatch(
                        vifTable$addFootnote(col = "value", note = reason, rowKey = key),
                        error = function(e) invisible(NULL)
                    )
            }

            for (d in names(fits)) {
                preds_d <- fits[[d]]$preds
                if (length(preds_d) < 2) next()

                X <- tryCatch(stats::model.matrix(fits[[d]]$fit), error = function(e) NULL)
                X_no_intercept <- if (!is.null(X)) X[, colnames(X) != "(Intercept)", drop = FALSE] else NULL

                if (is.null(X_no_intercept) || ncol(X_no_intercept) < 2) next()

                depVifs <- numeric(0)

                for (j in seq_len(ncol(X_no_intercept))) {
                    target <- X_no_intercept[, j]
                    others <- X_no_intercept[, -j, drop = FALSE]

                    vif <- tryCatch({
                        auxiliaryVifModel <- stats::lm(target ~ others)
                        1 / (1 - summary(auxiliaryVifModel)$r.squared)
                    }, error = function(e) NA_real_)

                    tol <- if (is.na(vif)) NA_real_ else 1 / vif
                    pClean <- gsub("^`|`$", "", colnames(X_no_intercept)[j])

                    vif_reason <- if (is.na(vif)) .("Could not be computed - regressing this predictor on the others is likely singular (more predictors than complete cases, or an exact linear dependency among predictors).") else NULL
                    add_multi_row(d, "VIF", pClean, "VIF", vif, reason = vif_reason)
                    add_multi_row(d, .("Tolerance"), pClean, "1/VIF", tol, reason = vif_reason)

                    if (!is.na(vif)) {
                        depVifs[pClean] <- vif
                        if (is.na(maxVif) || vif > maxVif) {
                            maxVif <- vif
                            maxVifLabel <- paste0(pClean, " -> ", d)
                        }
                    }
                }

                vifByDep[[d]] <- depVifs

                eig <- tryCatch({
                    R <- stats::cor(scale(X_no_intercept), use = "pairwise.complete.obs")
                    eigen(R, symmetric = TRUE)$values
                }, error = function(e) NULL)

                if (is.null(eig)) {
                    eig_reason <- .("Could not be computed - the predictors' correlation matrix could not be decomposed (likely too few complete cases relative to the number of predictors) in this equation.")
                    add_multi_row(d, .("Minimum eigenvalue"), .("Design matrix"), .("minimum λ"), NA_real_, reason = eig_reason)
                    add_multi_row(d, .("Condition index"), .("Design matrix"), "CI", NA_real_, reason = eig_reason)
                    add_multi_row(d, .("Determinant"), .("Correlation matrix"), "det(R)", NA_real_, reason = eig_reason)
                }

                if (!is.null(eig)) {
                    min_eig <- max(min(eig, na.rm = TRUE), .Machine$double.eps)
                    max_eig <- max(eig, na.rm = TRUE)
                    ci <- sqrt(max_eig / min_eig)

                    det_r <- tryCatch(
                        det(stats::cor(scale(X_no_intercept), use = "pairwise.complete.obs")),
                        error = function(e) NA_real_
                    )

                    add_multi_row(d, .("Minimum eigenvalue"), .("Design matrix"), .("minimum λ"), min_eig)
                    add_multi_row(d, .("Condition index"), .("Design matrix"), "CI", ci)
                    add_multi_row(d, .("Determinant"), .("Correlation matrix"), "det(R)", det_r)

                    if (is.na(maxCi) || ci > maxCi) {
                        maxCi <- ci
                        maxCiLabel <- d
                    }
                }
            }

            depVifLines <- if (length(vifByDep) == 0) character(0) else vapply(names(vifByDep), function(d) {
                depVifs <- vifByDep[[d]]
                if (length(depVifs) == 0) return("")
                worst <- names(depVifs)[which.max(depVifs)]
                worstVal <- max(depVifs)
                sevWord <- if (worstVal > 10)
                    .("a severe multicollinearity problem")
                else if (worstVal > 5)
                    .("a moderate multicollinearity concern")
                else
                    .("no meaningful multicollinearity")
                jmvcore::format(.("{d}: highest VIF is {worstVal} ({worst}), indicating {sevWord} among its predictors."), d = d, worstVal = sprintf("%.2f", worstVal), worst = worst, sevWord = sevWord)
            }, character(1))
            depVifLines <- depVifLines[nzchar(depVifLines)]

            set_html_safe("multicollinearityInterpretation", html_block(
                .("Applied Interpretation"),
                if (is.na(maxVif))
                    .("No equation has two or more predictors, so multicollinearity is not applicable.")
                else
                    c(jmvcore::format(.("Maximum VIF across the whole model: {maxVif} ({maxVifLabel}). Values between 5 and 10 raise a moderate concern, and above 10 are considered a severe problem (Marquardt, 1970; see references)."), maxVif = sprintf("%.2f", maxVif), maxVifLabel = maxVifLabel),
                      if (!is.na(maxCi))
                          jmvcore::format(.("Maximum condition index across equations: {maxCi} ({maxCiLabel}). Values above 15 raise a moderate concern and above 30 a severe one, complementing VIF by diagnosing collinearity across the whole design matrix at once."), maxCi = sprintf("%.2f", maxCi), maxCiLabel = maxCiLabel)
                      else "",
                      depVifLines)
            ))

            list(maxVif = maxVif, maxVifLabel = maxVifLabel)
        },

        .checkMardia = function(., html_block, html_guide, set_html_safe, p_sig_stars, format_p, covData) {
            mardiaFail <- NULL

            # -----------------------------------------------------------------------------
            # Mardia multivariate normality.
            # ES: Normalidad multivariada de Mardia.
            # -----------------------------------------------------------------------------
            set_html_safe("mardiaGuide", html_guide(.("Multivariate Normality (Mardia)"),
                                                       "path", "multivariateNormalityGuide"))
            mardiaTable <- self$results$mardiaTable
            mardiaTable$deleteRows()

            mardiaRes <- tryCatch({
                X <- as.matrix(covData)
                n <- nrow(X); p <- ncol(X)
                Xc <- scale(X, center = TRUE, scale = FALSE)
                Sigma <- (t(Xc) %*% Xc) / n
                Sinv  <- solve(Sigma)
                D <- Xc %*% Sinv %*% t(Xc)

                b1p <- sum(D^3) / n^2
                b2p <- sum(diag(D)^2) / n

                skewDf   <- p * (p + 1) * (p + 2) / 6
                skewStat <- n * b1p / 6
                skewP    <- stats::pchisq(skewStat, df = skewDf, lower.tail = FALSE)

                kurtMean <- p * (p + 2)
                kurtVar  <- 8 * p * (p + 2) / n
                kurtZ    <- (b2p - kurtMean) / sqrt(kurtVar)
                kurtP    <- 2 * stats::pnorm(-abs(kurtZ))

                list(b1p = b1p, skewStat = skewStat, skewDf = skewDf, skewP = skewP,
                     b2p = b2p, kurtZ = kurtZ, kurtP = kurtP)
            }, error = function(e) NULL)

            if (!is.null(mardiaRes)) {
                .al_add_row(mardiaTable, "skew", values = list(
                    measure   = .("Mardia's skewness"),
                    value     = mardiaRes$b1p,
                    statistic = mardiaRes$skewStat,
                    df        = mardiaRes$skewDf,
                    p         = mardiaRes$skewP,
                    pSig      = p_sig_stars(mardiaRes$skewP)
                ))
                .al_add_row(mardiaTable, "kurt", values = list(
                    measure   = .("Mardia's kurtosis"),
                    value     = mardiaRes$b2p,
                    statistic = mardiaRes$kurtZ,
                    df        = "",
                    p         = mardiaRes$kurtP,
                    pSig      = p_sig_stars(mardiaRes$kurtP)
                ))
                skewSig <- !is.na(mardiaRes$skewP) && mardiaRes$skewP < .05
                kurtSig <- !is.na(mardiaRes$kurtP) && mardiaRes$kurtP < .05
                mardiaFail <- skewSig || kurtSig
                set_html_safe("mardiaInterpretation", html_block(
                    .("Applied Interpretation"),
                    c(
                      jmvcore::format(.("Multivariate skewness: {skewSig} (b1p = {b1p}, χ²({skewDf}) = {skewStat}, p {skewP})."), skewSig = if (skewSig) .("statistically significant departure from multivariate normality") else .("compatible with multivariate normality"), b1p = sprintf("%.3f", mardiaRes$b1p), skewDf = sprintf("%.1f", mardiaRes$skewDf), skewStat = sprintf("%.2f", mardiaRes$skewStat), skewP = format_p(mardiaRes$skewP)),
                      jmvcore::format(.("Multivariate kurtosis: {kurtSig} (b2p = {b2p}, z = {kurtZ}, p {kurtP})."), kurtSig = if (kurtSig) .("statistically significant departure from multivariate normality") else .("compatible with multivariate normality"), b2p = sprintf("%.3f", mardiaRes$b2p), kurtZ = sprintf("%.2f", mardiaRes$kurtZ), kurtP = format_p(mardiaRes$kurtP)),
                      if (mardiaFail) .("Because this OLS-based path analysis estimates each equation separately, multivariate normality is not required for the coefficients or their significance tests to be valid; this diagnostic mainly matters if the same model is later re-specified as an SEM estimated by maximum likelihood, where it can affect standard errors and fit indices.") else .("The set of model variables is compatible with multivariate normality; this is a favorable (though not required) condition if the same model is later re-specified as an SEM estimated by maximum likelihood.")
                    )
                ))
            } else {
                set_html_safe("mardiaInterpretation", html_block(NULL,
                    .("Mardia's test could not be computed (singular covariance matrix or insufficient cases)."),
                    paragraphs = FALSE))
            }

            mardiaFail
        },

        .fillCorrelations = function(lang, ., html_block, html_guide, set_html_safe, p_sig_stars, vars, edges, covData) {
            nCeSig <- NULL
            nCeTotal <- NULL
            connectedSigPairs <- NULL
            flaggedPairs <- NULL
            flaggedCeSig <- NULL

            # -----------------------------------------------------------------------------
            # Correlation matrices (Pearson and dCor, separate, APA 7 format).
            # ES: Matrices de correlaciones (Pearson y dCor, separadas, formato APA 7).
            # -----------------------------------------------------------------------------
            set_html_safe("correlationMatrixGuide", html_guide(.("Correlation Matrix"),
                                                                  "path", "correlationMatrixGuide"))
            pearsonTable <- self$results$pearsonMatrixTable
            pearsonTable$deleteRows()
            dcorTable <- self$results$dcorMatrixTable
            dcorTable$deleteRows()

            # Delegates to the shared .al_fmt_r() / .al_apa_cell()
            # (shared-helpers.R) instead of reimplementing them locally —
            # both were byte-identical to the shared versions.
            # ES: Delega en las funciones compartidas .al_fmt_r() /
            # .al_apa_cell() (shared-helpers.R) en vez de reimplementarlas
            # localmente — ambas eran idénticas, byte a byte, a las
            # versiones compartidas.
            .fmtR <- .al_fmt_r
            .apaCell <- .al_apa_cell

            # Cómputo único por par (Pearson, dCor, entropía copular) para evitar
            # repetir la prueba de permutación de dCor/CE varias veces; el
            # resultado se reutiliza en las matrices APA, en el análisis de
            # discordancia y en la tabla de entropía copular.
            k <- length(vars)

            B_perm <- tryCatch(as.integer(self$options$permutations), error = function(e) NA_integer_)
            if (is.na(B_perm) || B_perm < 199) B_perm <- 999
            seed_perm <- tryCatch(as.integer(self$options$permutationSeed), error = function(e) NA_integer_)
            if (is.na(seed_perm)) seed_perm <- 2026
            floor_p <- 1 / (B_perm + 1)
            floor_p_str <- sub("^0", "", sprintf("%.3f", floor_p))
            .al_local_seed(seed_perm)

            pairResults <- list()
            for (i in seq_len(k)) {
                for (j in seq_len(k)) {
                    if (j >= i) next()
                    # Let jamovi stop the permutation tests when an option changes.
                    # ES: Permite que jamovi detenga las permutaciones si cambia una opción.
                    private$.checkpoint(flush = FALSE)
                    v1 <- vars[i]; v2 <- vars[j]
                    x <- covData[[v1]]; y <- covData[[v2]]
                    ct <- tryCatch(stats::cor.test(x, y, method = "pearson"), error = function(e) NULL)
                    dRes <- tryCatch(private$.dCorTest(x, y, B = B_perm), error = function(e) NULL)
                    ceRes <- tryCatch(private$.copentTest(x, y, B = B_perm, seed = seed_perm), error = function(e) NULL)
                    isConnected <- any(vapply(edges, function(e)
                        (identical(e$pred, v1) && identical(e$dep, v2)) ||
                        (identical(e$pred, v2) && identical(e$dep, v1)), logical(1)))
                    pairResults[[paste(v1, v2, sep = "|")]] <- list(
                        v1 = v1, v2 = v2,
                        pearsonR = if (!is.null(ct)) unname(ct$estimate) else NA_real_,
                        pearsonP = if (!is.null(ct)) ct$p.value else NA_real_,
                        dcor     = if (!is.null(dRes)) dRes$dcor else NA_real_,
                        dcorP    = if (!is.null(dRes)) dRes$p else NA_real_,
                        ce       = if (!is.null(ceRes)) ceRes$ce else NA_real_,
                        ceP      = if (!is.null(ceRes)) ceRes$p else NA_real_,
                        connected = isConnected
                    )
                }
            }

            for (i in seq_len(k)) {
                rowVar <- vars[i]
                pearsonVals <- list(var = sprintf("%d. %s", i, rowVar))
                pearsonSyms <- list(); dcorSyms <- list()
                dcorVals    <- list(var = sprintf("%d. %s", i, rowVar))
                for (j in seq_len(k)) {
                    colName <- paste0("c", j)
                    if (j > i) {
                        pearsonVals[[colName]] <- ""
                        dcorVals[[colName]]    <- ""
                    } else if (j == i) {
                        pearsonVals[[colName]] <- "\u2014"
                        dcorVals[[colName]]    <- "\u2014"
                    } else {
                        pr <- pairResults[[paste(rowVar, vars[j], sep = "|")]]
                        pearsonVals[[colName]] <- if (!is.null(pr) && !is.na(pr$pearsonR)) pr$pearsonR else ""
                        pearsonSyms[[colName]] <- if (!is.null(pr)) .al_p_sig(pr$pearsonP) else ""
                        dcorVals[[colName]] <- if (!is.null(pr) && !is.na(pr$dcor)) pr$dcor else ""
                        dcorSyms[[colName]] <- if (!is.null(pr)) .al_p_sig(pr$dcorP) else ""
                    }
                }
                .al_add_row(pearsonTable, rowVar, values = pearsonVals)
                for (cn in names(pearsonSyms)) if (nzchar(pearsonSyms[[cn]])) pearsonTable$addSymbol(rowNo = pearsonTable$rowCount, cn, pearsonSyms[[cn]])
                .al_add_row(dcorTable, rowVar, values = dcorVals)
                for (cn in names(dcorSyms)) if (nzchar(dcorSyms[[cn]])) dcorTable$addSymbol(rowNo = dcorTable$rowCount, cn, dcorSyms[[cn]])
            }

            set_html_safe("correlationMatrixNote", html_block(NULL,
                c(
                    paste0(sprintf("N = %d.", nrow(covData)), " ", .al_text(lang, "common", "sigCodes")),
                    .al_dcor_na_note(lang)
                ),
                paragraphs = FALSE
            ))

            # -----------------------------------------------------------------------------
            # Pearson / dCor / Copula Entropy discordance analysis.
            # ES: Análisis de discordancia Pearson / dCor / Entropía Copular.
            # -----------------------------------------------------------------------------
            set_html_safe("correlationComparisonGuide", html_block(
                .("Pearson / dCor / Copula Entropy Discordance Analysis"),
                .al_html_list(c(.("Because Pearson's r only captures linear association while dCor captures both linear and non-linear association, a pair whose dCor is notably larger than its Pearson |r| is a signal (not proof) of a non-linear relationship that a linear path model may be missing."), .("Pairs are flagged in the \"Pairs with a Notable Difference between Pearson and dCor\" table when the gap (dCor minus |Pearson r|) is greater than .10."), .("The copula entropy (CE, copent()) result for the same pair is shown alongside as a second, distribution-free line of evidence: when CE is also significant for a flagged pair, this reinforces the suspicion of an unmodeled non-linear dependency; when CE is not significant, the gap should be treated with more caution, since it may simply reflect sampling noise in the dCor permutation test."), .("This threshold is a heuristic, not a formal test; always inspect a scatterplot of any flagged pair before concluding the relationship is non-linear."), jmvcore::format(.("Method: dCor and CE p-values are obtained by permutation (B = {BPerm} permutations, seed = {seedPerm}). The minimum achievable p at this resolution is {floorPStr}; a p equal to this value should be read as p ≤ {floorPStr} (Monte Carlo), not as an exact value. Increase the number of permutations for higher resolution in a final report."), BPerm = sprintf("%d", B_perm), seedPerm = sprintf("%d", seed_perm), floorPStr = floor_p_str))),
                raw = TRUE
            ))

            compTable <- self$results$correlationComparisonTable
            compTable$deleteRows()
            gapThreshold <- 0.10
            flaggedPairs <- character(0)
            flaggedCeSig <- 0

            for (key in names(pairResults)) {
                pr <- pairResults[[key]]
                if (is.na(pr$pearsonR) || is.na(pr$dcor)) next()
                gap <- pr$dcor - abs(pr$pearsonR)
                if (gap <= gapThreshold) next()
                flaggedPairs <- c(flaggedPairs, sprintf("%s-%s", pr$v1, pr$v2))
                if (!is.na(pr$ceP) && pr$ceP < .05) flaggedCeSig <- flaggedCeSig + 1
                .al_add_row(compTable, key, values = list(
                    var1  = pr$v1,
                    var2  = pr$v2,
                    pearson = pr$pearsonR, pearsonSig = .al_p_sig(pr$pearsonP),
                    dcor    = pr$dcor, dcorSig = .al_p_sig(pr$dcorP),
                    gap   = gap,
                    ce    = pr$ce,
                    ceP   = pr$ceP,
                    ceSig = p_sig_stars(pr$ceP),
                    flag  = .("Yes")
                ))
            }

            if (length(flaggedPairs) == 0) {
                set_html_safe("correlationComparisonInterpretation", html_block(
                    .("Applied Interpretation"),
                    jmvcore::format(.("No pair shows a Pearson/dCor gap greater than {gapThreshold}; there is no indication of unmodeled non-linear association among the model's variables."), gapThreshold = sprintf("%.2f", gapThreshold)),
                    paragraphs = FALSE
                ))
            } else {
                set_html_safe("correlationComparisonInterpretation", html_block(
                    .("Applied Interpretation"),
                    jmvcore::format(.("{flaggedPairs} pair(s) show a Pearson/dCor gap greater than {gapThreshold}: {flaggedPairs2}. Of these, {flaggedCeSig} also show significant dependence by copula entropy (p < .05), which reinforces the suspicion of a non-linear relationship for that pair; for the rest, the gap should be treated with more caution and checked against a scatterplot."), flaggedPairs = sprintf("%d", length(flaggedPairs)), gapThreshold = sprintf("%.2f", gapThreshold), flaggedPairs2 = paste(flaggedPairs, collapse = ", "), flaggedCeSig = sprintf("%d", flaggedCeSig)),
                    paragraphs = FALSE
                ))
            }

            # -----------------------------------------------------------------------------
            # Independence by copula entropy.
            # ES: Independencia por entropía copular.
            # -----------------------------------------------------------------------------
            set_html_safe("crossEntropyGuide", html_guide(.("Copula Entropy Independence Test"),
                                                             "path", "crossEntropyGuide"))
            ceTable <- self$results$crossEntropyTable
            ceTable$deleteRows()

            nCeSig <- 0
            nCeTotal <- 0
            connectedSigPairs <- character(0)
            for (key in names(pairResults)) {
                pr <- pairResults[[key]]
                if (is.na(pr$ce)) next()
                .al_add_row(ceTable, key, values = list(
                    var1      = pr$v1,
                    var2      = pr$v2,
                    connected = if (pr$connected) .("Yes") else .("No"),
                    ce        = pr$ce,
                    p         = pr$ceP,
                    pSig      = p_sig_stars(pr$ceP)
                ))
                nCeTotal <- nCeTotal + 1
                if (!is.na(pr$ceP) && pr$ceP < .05) {
                    nCeSig <- nCeSig + 1
                    if (!pr$connected) connectedSigPairs <- c(connectedSigPairs, sprintf("%s-%s", pr$v1, pr$v2))
                }
            }
            unconnNote <- if (length(connectedSigPairs) > 0)
                paste0(" ", jmvcore::format(.("Notably, {connectedSigPairs} show significant dependence despite not being directly connected in the model, which may indicate an omitted path or a common cause not currently included."), connectedSigPairs = paste(connectedSigPairs, collapse = ", ")))
            else ""
            methodNote <- paste0(" ", jmvcore::format(.("Method: p-values by permutation (B = {BPerm}, seed = {seedPerm}); minimum achievable p = {floorPStr} (read as p ≤ {floorPStr}, Monte Carlo)."), BPerm = sprintf("%d", B_perm), seedPerm = sprintf("%d", seed_perm), floorPStr = floor_p_str))
            set_html_safe("crossEntropyInterpretation", html_block(
                .("Applied Interpretation"),
                paste0(jmvcore::format(.("{nCeSig} of {nCeTotal} variable pair(s) show statistically significant dependence by copula entropy (p < .05)."), nCeSig = sprintf("%d", nCeSig), nCeTotal = sprintf("%d", nCeTotal)), unconnNote, methodNote),
                paragraphs = FALSE
            ))
        

            list(nCeSig = nCeSig, nCeTotal = nCeTotal, connectedSigPairs = connectedSigPairs,
                 flaggedPairs = flaggedPairs, flaggedCeSig = flaggedCeSig)
        },

        .fillEffects = function(., html_block, html_guide, set_html_safe, p_sig_stars, format_p, edges, edgeStats) {
            # -----------------------------------------------------------------------------
            # Direct, indirect, and total effects (simple mediation).
            # ES: Efectos directos, indirectos y totales (mediación simple).
            # -----------------------------------------------------------------------------
            set_html_safe("indirectEffectsGuide", html_guide(.("Direct, Indirect and Total Effects"),
                                                                "path", "indirectEffectsGuide"))
            medTable <- self$results$indirectEffectsTable
            medTable$deleteRows()

            mediationRows <- list()
            for (edge in edges) {
                X <- edge$pred; Y <- edge$dep
                candidateMediators <- unique(vapply(
                    Filter(function(e) identical(e$pred, X), edges), function(e) e$dep, character(1)))
                for (M in candidateMediators) {
                    if (identical(M, Y)) next()
                    hasMY <- any(vapply(edges, function(e) identical(e$pred, M) && identical(e$dep, Y), logical(1)))
                    if (!hasMY) next()
                    aStats <- edgeStats[[paste(X, M, sep = "->")]]
                    bStats <- edgeStats[[paste(M, Y, sep = "->")]]
                    if (is.null(aStats) || is.null(bStats)) next()
                    dStats <- edgeStats[[paste(X, Y, sep = "->")]]

                    indirectBeta <- aStats$beta * bStats$beta
                    indirectEst  <- aStats$est * bStats$est
                    sobelSE <- sqrt(bStats$est^2 * aStats$se^2 + aStats$est^2 * bStats$se^2)
                    sobelZ  <- if (sobelSE > 0) indirectEst / sobelSE else NA_real_
                    sobelP  <- if (!is.na(sobelZ)) 2 * stats::pnorm(-abs(sobelZ)) else NA_real_

                    directBeta <- if (!is.null(dStats)) dStats$beta else NA_real_
                    totalBeta  <- if (!is.na(directBeta)) directBeta + indirectBeta else indirectBeta

                    mediationRows[[length(mediationRows) + 1]] <- list(
                        x = X, m = M, y = Y,
                        directBeta = directBeta, indirectBeta = indirectBeta, totalBeta = totalBeta,
                        sobelZ = sobelZ, sobelP = sobelP
                    )
                }
            }

            for (mr in mediationRows) {
                .al_add_row(medTable, paste(mr$x, mr$m, mr$y, sep = "|"), values = list(
                    x = mr$x, m = mr$m, y = mr$y,
                    directBeta = mr$directBeta, indirectBeta = mr$indirectBeta, totalBeta = mr$totalBeta,
                    sobelZ = mr$sobelZ, sobelP = mr$sobelP, sobelPSig = p_sig_stars(mr$sobelP)
                ))
            }

            if (length(mediationRows) == 0) {
                set_html_safe("indirectEffectsInterpretation", html_block(
                    .("Applied Interpretation"),
                    .("No variable in this model both receives a path from a predictor and sends a path to that same predictor's other outcome, so there is no simple single-mediator chain to decompose."),
                    paragraphs = FALSE
                ))
            } else {
                medLines <- vapply(mediationRows, function(mr) {
                    sigWord <- if (!is.na(mr$sobelP) && mr$sobelP < .05)
                        .("statistically significant")
                    else
                        .("not statistically significant")
                    pattern <- if (is.na(mr$directBeta))
                        .("there is no direct path from {x} to {y}, so the entire effect is indirect through {m}")
                    else if (sign(mr$directBeta) == sign(mr$indirectBeta))
                        .("the direct and indirect effects point in the same direction, so {m} partially explains the effect of {x} on {y} alongside the direct path")
                    else
                        .("the direct and indirect effects point in opposite directions (a suppression / inconsistent-mediation pattern), so the total effect of {x} on {y} is smaller than either path alone would suggest")
                    patternTxt <- jmvcore::format(pattern, x = mr$x, y = mr$y, m = mr$m)
                    jmvcore::format(.("{x} -> {m} -> {y}: indirect effect β = {indirectBeta} (Sobel z = {sobelZ}, p {sobelP}, {sigWord}); total effect β = {totalBeta}. In this chain, {patternTxt}."), x = mr$x, m = mr$m, y = mr$y, indirectBeta = sprintf("%.3f", mr$indirectBeta), sobelZ = sprintf("%.2f", mr$sobelZ), sobelP = format_p(mr$sobelP), sigWord = sigWord, totalBeta = sprintf("%.3f", mr$totalBeta), patternTxt = patternTxt)
                }, character(1))

                set_html_safe("indirectEffectsInterpretation", html_block(
                    .("Applied Interpretation"),
                    c(medLines,
                      .("This decomposition only covers single-mediator chains (X -> M -> Y); longer mediating chains are not yet computed. The Sobel test assumes the indirect effect's sampling distribution is approximately normal, which can be inaccurate in small samples; a bootstrap confidence interval for the indirect effect is preferable when in doubt."))
                ))
            }

            mediationRows
        },

        .checkSampleSize = function(., html_block, set_html_safe, edges, fits, covData) {
            # -----------------------------------------------------------------------------
            # Sample-size assessment by model complexity.
            # ES: Valoración del tamaño de muestra según la complejidad del modelo.
            # -----------------------------------------------------------------------------
            set_html_safe("sampleSizeGuide", html_block(
                .("Sample Size Adequacy"),
                c(.("There is no single agreed-upon rule for how large a sample a path model needs; the literature offers several complementary heuristics that weigh model complexity differently."), .("Because this module estimates each equation separately by OLS rather than jointly by maximum likelihood, the regression-based rules (Green, 1991; see references) are the most directly applicable, one per equation; the ratio-based rules developed for the broader structural-equation-model family (Bentler & Chou, 1987; Jackson, 2003; Kline, 2023; see references) are shown as additional, more conservative benchmarks, because this path model has the same structural complexity (the same number of estimated paths) as an equivalent SEM."), .("Wolf et al. (2013) show via simulation that the sample size actually needed depends heavily on effect size, indicator reliability, and the specific model, and can range from under 30 to several hundred cases for models of similar size; treat every rule in the \"Sample-Size Assessment by Model Complexity\" table as a heuristic floor, not a guarantee of adequate statistical power."))
            ))

            N <- nrow(covData)
            nRel <- length(edges)
            maxPreds <- if (length(fits) > 0)
                max(vapply(fits, function(f) length(f$preds), integer(1)))
            else 0L

            sizeStatus <- function(required) {
                if (is.na(required)) return("\u2014")
                if (N >= required) .("Meets")
                else if (N >= 0.9 * required) .("Marginal")
                else .("Does not meet")
            }

            sizeCriteria <- list(
                list(criterion = .("Green (1991) — overall R² test"),
                     rule = .("N ≥ 50 + 8m (m = predictors in the largest equation)"),
                     required = 50 + 8 * maxPreds),
                list(criterion = .("Green (1991) — individual coefficients test"),
                     rule = .("N ≥ 104 + m"),
                     required = 104 + maxPreds),
                list(criterion = .("Bentler & Chou (1987) — minimum cases:parameters ratio"),
                     rule = .("N ≥ 5 × (number of estimated paths)"),
                     required = 5 * nRel),
                list(criterion = .("Jackson (2003) — recommended N:q ratio"),
                     rule = .("N ≥ 10 × (number of estimated paths); ideally closer to 20×"),
                     required = 10 * nRel),
                list(criterion = .("Kline (2023) — general absolute minimum"),
                     rule = .("N ≥ 200 as a general floor for models of this structural complexity"),
                     required = 200)
            )

            szTable <- self$results$sampleSizeTable
            szTable$deleteRows()
            nMet <- 0
            for (i in seq_along(sizeCriteria)) {
                sc <- sizeCriteria[[i]]
                st <- sizeStatus(sc$required)
                if (identical(st, .("Meets"))) nMet <- nMet + 1
                .al_add_row(szTable, i, values = list(
                    criterion = sc$criterion, rule = sc$rule,
                    required = sc$required, actual = N, status = st
                ))
            }

            set_html_safe("sampleSizeInterpretation", html_block(
                .("Applied Interpretation"),
                jmvcore::format(.("With N = {N} complete cases, {nRel} estimated path(s) across {fits} equation(s) (largest equation has {maxPreds} predictor(s)), the model meets {nMet} of {sizeCriteria} sample-size criteria in the \"Sample-Size Assessment by Model Complexity\" table."), N = sprintf("%d", N), nRel = sprintf("%d", nRel), fits = sprintf("%d", length(fits)), maxPreds = sprintf("%d", maxPreds), nMet = sprintf("%d", nMet), sizeCriteria = sprintf("%d", length(sizeCriteria))),
                paragraphs = FALSE
            ))

            list(sizeCriteria = sizeCriteria, nMet = nMet)
        },

        .fillConclusion = function(., html_block, set_html_safe, mahaResult, nNormalityFail, nNormalityTotal, nHomoFail, nHomoTotal, maxVif, maxVifLabel, mediationRows, sizeCriteria, nMet, nFlaggedD2, mardiaFail, nCeSig, nCeTotal, connectedSigPairs, flaggedPairs, flaggedCeSig) {
            # -----------------------------------------------------------------------------
            # Model diagnostic conclusion.
            # ES: Conclusión diagnóstica del modelo.
            # -----------------------------------------------------------------------------
            set_html_safe("modelDiagnosticConclusionGuide", html_block(
                .("Diagnostic Conclusion"),
                .("This final section brings together every check run above into a single scorecard, so the overall methodological soundness of the estimated model can be judged at a glance instead of having to hold every individual result in mind."),
                paragraphs = FALSE
            ))

            get0safe <- function(name, default) {
                val <- tryCatch(get(name, inherits = TRUE), error = function(e) NULL)
                if (is.null(val)) default else val
            }

            outlierN     <- if (!is.null(mahaResult)) length(mahaResult$d2) else NA_integer_
            outlierFlag  <- get0safe("nFlaggedD2", NA_integer_)
            mardiaOk     <- !isTRUE(get0safe("mardiaFail", FALSE))
            ceSigN       <- get0safe("nCeSig", NA_integer_)
            ceTotalN     <- get0safe("nCeTotal", NA_integer_)
            unconnCe     <- get0safe("connectedSigPairs", character(0))
            gapFlaggedN  <- length(get0safe("flaggedPairs", character(0)))
            gapCeReinf   <- get0safe("flaggedCeSig", 0)
            medSigChains <- if (length(mediationRows) > 0)
                sum(vapply(mediationRows, function(mr) !is.na(mr$sobelP) && mr$sobelP < .05, logical(1)))
            else 0

            concTable <- self$results$modelDiagnosticConclusionTable
            concTable$deleteRows()

            addConc <- function(area, status, detail) {
                .al_add_row(concTable, area, values = list(area = area, status = status, detail = detail))
            }

            addConc(.("Sample size"),
                    if (nMet == length(sizeCriteria)) .("No issues")
                    else if (nMet >= length(sizeCriteria) / 2) .("Attention")
                    else .("Problem"),
                    jmvcore::format(.("Meets {nMet} of {sizeCriteria} criteria (see section above)."), nMet = sprintf("%d", nMet), sizeCriteria = sprintf("%d", length(sizeCriteria))))

            addConc(.("Multivariate outliers"),
                    if (is.na(outlierFlag)) .("Could not be computed")
                    else if (outlierFlag == 0) .("No issues")
                    else .("Attention"),
                    if (is.na(outlierFlag) || is.na(outlierN)) .("Could not be computed.")
                    else jmvcore::format(.("{outlierFlag} of {outlierN} cases exceed the Mahalanobis D² threshold."), outlierFlag = sprintf("%d", outlierFlag), outlierN = sprintf("%d", outlierN)))

            addConc(.("Residual normality"),
                    if (nNormalityFail == 0) .("No issues") else .("Attention"),
                    jmvcore::format(.("{nNormalityFail} of {nNormalityTotal} test-equation combinations show non-normal residuals."), nNormalityFail = sprintf("%d", nNormalityFail), nNormalityTotal = sprintf("%d", nNormalityTotal)))

            addConc(.("Homoscedasticity"),
                    if (nHomoFail == 0) .("No issues") else .("Attention"),
                    jmvcore::format(.("{nHomoFail} of {nHomoTotal} test-equation combinations show evidence of heteroscedasticity."), nHomoFail = sprintf("%d", nHomoFail), nHomoTotal = sprintf("%d", nHomoTotal)))

            addConc(.("Multicollinearity"),
                    if (is.na(maxVif)) .("Not applicable")
                    else if (maxVif > 10) .("Problem")
                    else if (maxVif > 5) .("Attention")
                    else .("No issues"),
                    if (is.na(maxVif)) .("No equation has two or more predictors.")
                    else jmvcore::format(.("Maximum VIF = {maxVif} ({maxVifLabel})."), maxVif = sprintf("%.2f", maxVif), maxVifLabel = maxVifLabel))

            addConc(.("Multivariate normality (Mardia)"),
                    if (mardiaOk) .("No issues") else .("Attention"),
                    .("Only relevant if this model is later re-estimated as an ML-based SEM."))

            addConc(.("Pearson/dCor discordance"),
                    if (gapFlaggedN == 0) .("No issues") else .("Attention"),
                    if (gapFlaggedN == 0) .("No pair shows a notable linear/non-linear gap.")
                    else jmvcore::format(.("{gapFlaggedN} pair(s) flagged, {gapCeReinf} reinforced by a significant copula entropy test."), gapFlaggedN = sprintf("%d", gapFlaggedN), gapCeReinf = sprintf("%d", gapCeReinf)))

            addConc(.("Copula entropy independence"),
                    if (is.na(ceSigN)) .("Not computed (copent unavailable)")
                    else if (length(unconnCe) > 0) .("Attention")
                    else .("No issues"),
                    if (is.na(ceSigN)) .("Install the 'copent' package to enable this check.")
                    else jmvcore::format(.("{ceSigN} of {ceTotalN} pairs significant; {unconnCe} involve variables not directly connected in the model."), ceSigN = sprintf("%d", ceSigN), ceTotalN = sprintf("%d", ceTotalN), unconnCe = sprintf("%d", length(unconnCe))))

            addConc(.("Mediation (indirect effects)"),
                    if (length(mediationRows) == 0) .("Not applicable")
                    else if (medSigChains > 0) .("Notable")
                    else .("No issues"),
                    if (length(mediationRows) == 0) .("No single-mediator chain exists in this model.")
                    else jmvcore::format(.("{medSigChains} of {mediationRows} mediation chain(s) show a statistically significant indirect effect (Sobel)."), medSigChains = sprintf("%d", medSigChains), mediationRows = sprintf("%d", length(mediationRows))))

            areaLabels <- c(
                sampleSize        = .("sample size"),
                outliers          = .("multivariate outliers"),
                normality         = .("residual normality"),
                homoscedasticity  = .("homoscedasticity"),
                multicollinearity = .("multicollinearity"),
                mardia            = .("multivariate normality (Mardia)"),
                pearsonDcorGap    = .("Pearson/dCor discordance"),
                crossEntropy      = .("copula entropy independence")
                # "mediation" queda fuera adrede: un efecto indirecto significativo es un
                # hallazgo sustantivo, no un problema metodológico, y no debe contarse
                # como "área que requiere atención" junto a multicolinealidad/heterocedasticidad.
            )
            areaFlags <- c(
                sampleSize        = nMet < length(sizeCriteria),
                outliers          = !is.na(outlierFlag) && outlierFlag > 0,
                normality         = nNormalityFail > 0,
                homoscedasticity  = nHomoFail > 0,
                multicollinearity = !is.na(maxVif) && maxVif > 5,
                mardia            = !mardiaOk,
                pearsonDcorGap    = gapFlaggedN > 0,
                crossEntropy      = !is.na(ceSigN) && length(unconnCe) > 0
            )
            nFlaggedAreas <- sum(areaFlags, na.rm = TRUE)
            totalAreas <- length(areaFlags)
            flaggedAreaLabels <- unname(areaLabels[areaFlags])

            overallVerdict <- if (nFlaggedAreas == 0)
                .("Every diagnostic check above is clean: the model shows no notable outliers, its residuals are compatible with normality and homoscedasticity, there is no relevant multicollinearity, the sample size meets the benchmarks reviewed, and no unexplained non-linear or omitted-path signal was detected. This is a well-behaved OLS-based path model given the checks implemented so far.")
            else
                jmvcore::format(.("{nFlaggedAreas} of {totalAreas} diagnostic areas need attention: {flaggedAreaLabels}. None of these individually invalidates the model, but taken together they indicate where interpretation should be most cautious; address these flagged areas (particularly any severe multicollinearity or heteroscedasticity, since those directly affect the reliability of the path coefficients' significance tests) before treating the model's conclusions as final."), nFlaggedAreas = sprintf("%d", nFlaggedAreas), totalAreas = sprintf("%d", totalAreas), flaggedAreaLabels = paste(flaggedAreaLabels, collapse = ", "))

            set_html_safe("modelDiagnosticConclusionInterpretation", html_block(
                .("Overall Verdict"),
                overallVerdict,
                paragraphs = FALSE
            ))

            invisible(NULL)
        },

        # Calcula posiciones (x,y) en [0,1] para cada variable según el diseño elegido.
        .pathLabelSeq = function(n) {
            letters26 <- letters
            out <- character(n)
            for (i in seq_len(n)) {
                cyc <- (i - 1) %/% 26
                idx <- (i - 1) %% 26 + 1
                out[i] <- if (cyc == 0) letters26[idx] else paste0(letters26[idx], cyc + 1)
            }
            out
        },

        .layoutNodes = function(vars, edges, layout, rotate = "exogLeft") {
            n <- length(vars)
            if (n == 0) return(list(x = stats::setNames(numeric(0), character(0)),
                                     y = stats::setNames(numeric(0), character(0))))

            if (identical(layout, "circular")) {
                theta <- seq(0, 2 * pi, length.out = n + 1)[seq_len(n)]
                x <- stats::setNames(0.5 + 0.36 * cos(theta), vars)
                y <- stats::setNames(0.5 + 0.36 * sin(theta), vars)
                return(list(x = x, y = y))
            }

            if (identical(layout, "spring")) {
                if (n == 1) return(list(x = stats::setNames(0.5, vars), y = stats::setNames(0.5, vars)))
                .al_local_seed(42)
                pos <- matrix(stats::runif(n * 2, 0.25, 0.75), ncol = 2)
                rownames(pos) <- vars
                edgeIdx <- Filter(function(ix) !any(is.na(ix)),
                                   lapply(edges, function(e) c(match(e$pred, vars), match(e$dep, vars))))
                k <- 1 / sqrt(n)
                for (iter in 1:150) {
                    disp <- matrix(0, n, 2)
                    for (i in seq_len(n)) {
                        deltas <- pos[i, , drop = FALSE][rep(1, n), ] - pos
                        dist <- pmax(sqrt(rowSums(deltas^2)), 1e-3)
                        force <- (k^2) / dist
                        contrib <- (deltas / dist) * force
                        contrib[i, ] <- 0
                        disp[i, ] <- colSums(contrib)
                    }
                    for (ix in edgeIdx) {
                        delta <- pos[ix[1], ] - pos[ix[2], ]
                        dist <- max(sqrt(sum(delta^2)), 1e-3)
                        force <- (dist^2) / k
                        disp[ix[1], ] <- disp[ix[1], ] - (delta / dist) * force * 0.5
                        disp[ix[2], ] <- disp[ix[2], ] + (delta / dist) * force * 0.5
                    }
                    temp <- 0.08 * (1 - iter / 150)
                    for (i in seq_len(n)) {
                        dlen <- max(sqrt(sum(disp[i, ]^2)), 1e-4)
                        pos[i, ] <- pos[i, ] + (disp[i, ] / dlen) * min(dlen, temp)
                    }
                }
                normalize <- function(v) {
                    r <- range(v)
                    if (diff(r) < 1e-6) return(rep(0.5, length(v)))
                    0.15 + 0.7 * (v - r[1]) / diff(r)
                }
                x <- stats::setNames(normalize(pos[, 1]), vars)
                y <- stats::setNames(normalize(pos[, 2]), vars)
                return(list(x = x, y = y))
            }

            # Jerárquico (por defecto): exógenas y endógenas en extremos opuestos,
            # con la orientación controlada por `rotate` (Izquierda/Arriba/Derecha/Abajo)
            deps <- unique(vapply(edges, function(e) e$dep, character(1)))
            exo  <- setdiff(vars, deps)
            endo <- deps
            firstVars  <- if (length(exo)  > 0) exo  else vars
            secondVars <- if (length(endo) > 0) endo else character(0)
            firstVars  <- union(firstVars, setdiff(vars, union(exo, endo)))

            posAlong <- function(items) {
                m <- length(items)
                if (m == 0) return(numeric(0))
                stats::setNames(seq(0.85, 0.15, length.out = max(m, 1))[seq_len(m)], items)
            }

            if (identical(rotate, "exogTop")) {
                y <- c(stats::setNames(rep(0.85, length(firstVars)), firstVars),
                       stats::setNames(rep(0.15, length(secondVars)), secondVars))
                x <- c(posAlong(firstVars), posAlong(secondVars))
            } else if (identical(rotate, "exogRight")) {
                x <- c(stats::setNames(rep(0.85, length(firstVars)), firstVars),
                       stats::setNames(rep(0.15, length(secondVars)), secondVars))
                y <- c(posAlong(firstVars), posAlong(secondVars))
            } else if (identical(rotate, "exogBottom")) {
                y <- c(stats::setNames(rep(0.15, length(firstVars)), firstVars),
                       stats::setNames(rep(0.85, length(secondVars)), secondVars))
                x <- c(posAlong(firstVars), posAlong(secondVars))
            } else {
                # exogLeft (por defecto)
                x <- c(stats::setNames(rep(0.15, length(firstVars)), firstVars),
                       stats::setNames(rep(0.85, length(secondVars)), secondVars))
                y <- c(posAlong(firstVars), posAlong(secondVars))
            }
            list(x = x, y = y)
        },

        # Contorno poligonal de un nodo (elipse, círculo o rectángulo) para dibujarlo con geom_polygon.
        .nodeShapeDf = function(cx, cy, label, shape, rx = 0.095, ry = 0.05) {
            if (identical(shape, "rectangle")) {
                return(data.frame(
                    x = c(cx - rx, cx + rx, cx + rx, cx - rx),
                    y = c(cy - ry, cy - ry, cy + ry, cy + ry),
                    id = label, stringsAsFactors = FALSE
                ))
            }
            if (identical(shape, "circle")) ry <- rx
            t <- seq(0, 2 * pi, length.out = 41)
            data.frame(x = cx + rx * cos(t), y = cy + ry * sin(t), id = label, stringsAsFactors = FALSE)
        },

        # -----------------------------------------------------------------------------
        # Path diagram (ggplot2, with style/layout/shape parametrization).
        # ES: Diagrama de ruta (ggplot2, con parametrización de estilo, diseño y forma).
        # -----------------------------------------------------------------------------

        .plotPathDiagram = function(image, theme, ...) {
            . <- .al_lang(self$options)$tr
            vars <- self$options$vars
            if (length(vars) == 0) return(FALSE)

            result <- tryCatch({
            pal <- private$.plotColors(theme)
            edges <- private$.buildEdges(self$options$relations)
            shape <- self$options$diagramShape
            edgeLabelMode <- self$options$diagramEdgeLabel
            showErrors <- isTRUE(self$options$diagramShowErrors)
            offsetLabels <- isTRUE(self$options$diagramOffsetLabels)
            rotate <- self$options$diagramRotate
            if (is.null(rotate) || !nzchar(rotate)) rotate <- "exogLeft"

            nodeSizeOpt <- self$options$diagramNodeSize
            if (is.null(nodeSizeOpt) || !nzchar(nodeSizeOpt)) nodeSizeOpt <- "medium"
            sizeMult <- switch(nodeSizeOpt, small = 0.72, large = 1.32, 1)
            fontSize <- 10 * sizeMult
            ggSize <- fontSize / 2.845276

            abbrevOpt <- self$options$diagramAbbreviate
            if (is.null(abbrevOpt) || !nzchar(abbrevOpt)) abbrevOpt <- "none"
            abbrevLabel <- function(v) {
                if (identical(abbrevOpt, "abbrev4")) return(substr(v, 1, 4))
                if (identical(abbrevOpt, "abbrev8")) return(substr(v, 1, 8))
                v
            }

            layout <- private$.layoutNodes(vars, edges, self$options$diagramLayout, rotate)
            posX <- layout$x
            posY <- layout$y
            allItems <- vars
            rx <- 0.095 * sizeMult; ry <- 0.05 * sizeMult
            if (identical(shape, "circle")) ry <- rx

            # Read from image$state (set in .run() via setState()), not from a
            # private$ field: export/print re-renders this function from a fresh
            # instance where private$ is empty (see the export-context comment in
            # .run()). fits legitimately stays NULL while the model is not yet
            # finalized - the diagram must still draw its nodes/edges in that case.
            # ES: se lee desde image$state (fijado en .run() vía setState()), no
            # desde un campo private$: la exportación/impresión vuelve a renderizar
            # esta función desde una instancia nueva donde private$ está vacío (ver
            # el comentario de contexto de exportación en .run()). fits
            # legítimamente permanece NULL mientras el modelo no está finalizado -
            # el diagrama debe seguir dibujando sus nodos/aristas en ese caso.
            plotState <- image$state
            fits <- if (!is.null(plotState) && is.list(plotState)) plotState$fits else NULL
            deps <- unique(vapply(edges, function(e) e$dep, character(1)))

            # Etiquetas de ruta secuenciales (a, b, c, ...) para el modo "labels"
            pathLetters <- if (length(edges) > 0) {
                stats::setNames(private$.pathLabelSeq(length(edges)), vapply(edges, function(e) paste(e$pred, e$dep, sep = "->"), character(1)))
            } else {
                character(0)
            }

            edgeRows <- NULL
            if (length(edges) > 0) {
                edgeRows <- do.call(rbind, lapply(edges, function(e) {
                    if (!(e$pred %in% names(posX)) || !(e$dep %in% names(posX))) return(NULL)
                    label <- NA_character_
                    sig <- FALSE
                    if (identical(edgeLabelMode, "labels")) {
                        label <- pathLetters[[paste(e$pred, e$dep, sep = "->")]]
                    } else if (!identical(edgeLabelMode, "none") && !is.null(fits) && !is.null(fits[[e$dep]])) {
                        co <- fits[[e$dep]]$coefficients
                        rn <- e$pred
                        if (rn %in% rownames(co)) {
                            pval <- co[rn, "Pr(>|t|)"]
                            stars <- .al_p_sig(pval)
                            if (identical(edgeLabelMode, "coef")) {
                                label <- sprintf("%.3f%s", co[rn, "Estimate"], stars)
                            } else {
                                # sds is stored with the state; $data only in
                                # states saved before 1.8.1.
                                # ES: sds se guarda en el state; $data solo en
                                # los guardados antes de la 1.8.1.
                                sds <- fits[[e$dep]]$sds
                                d <- fits[[e$dep]]$data
                                sdY <- if (!is.null(sds) && e$dep %in% names(sds)) sds[[e$dep]] else if (!is.null(d)) stats::sd(d[[e$dep]]) else NA_real_
                                sdX <- if (!is.null(sds) && e$pred %in% names(sds)) sds[[e$pred]] else if (!is.null(d)) stats::sd(d[[e$pred]]) else NA_real_
                                beta <- co[rn, "Estimate"] * (sdX / sdY)
                                label <- sprintf("%.3f%s", beta, stars)
                            }
                            sig <- !is.na(pval) && pval < .05
                        }
                    }
                    x0 <- posX[e$pred]; y0 <- posY[e$pred]
                    depNodeX <- posX[e$dep]
                    depNodeY <- posY[e$dep]
                    dx <- depNodeX - x0; dy <- depNodeY - y0
                    dist <- max(sqrt(dx^2 + dy^2), 1e-4)
                    ux <- dx / dist; uy <- dy / dist
                    margin <- mean(c(rx, ry)) * 1.05
                    data.frame(
                        x = x0 + ux * margin, y = y0 + uy * margin,
                        xend = depNodeX - ux * margin, yend = depNodeY - uy * margin,
                        label = label, sig = sig,
                        perpX = -uy, perpY = ux,
                        stringsAsFactors = FALSE
                    )
                }))
            }

            nodePolys <- do.call(rbind, lapply(allItems, function(v) {
                private$.nodeShapeDf(posX[v], posY[v], v, shape, rx, ry)
            }))
            nodesDf <- data.frame(x = posX[allItems], y = posY[allItems],
                                   label = vapply(allItems, abbrevLabel, character(1)),
                                   stringsAsFactors = FALSE)

            plot <- ggplot2::ggplot() + ggplot2::xlim(-0.05, 1.05) + ggplot2::ylim(-0.05, 1.05)

            if (!is.null(edgeRows) && nrow(edgeRows) > 0) {
                edgeRows$edgeColor <- ifelse(is.na(edgeRows$label), pal$line,
                                             ifelse(edgeRows$sig, pal$edgeSig, pal$edgeNs))
                plot <- plot +
                    ggplot2::geom_segment(
                        data = edgeRows,
                        ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
                        color = edgeRows$edgeColor, linewidth = 0.9,
                        arrow = ggplot2::arrow(length = ggplot2::unit(0.3, "cm"), type = "closed", angle = 22)
                    )
                if (!identical(edgeLabelMode, "none")) {
                    labeled <- edgeRows[!is.na(edgeRows$label), , drop = FALSE]
                    if (nrow(labeled) > 0) {
                        labeled$mx <- (labeled$x + labeled$xend) / 2
                        labeled$my <- (labeled$y + labeled$yend) / 2
                        if (offsetLabels) {
                            labeled$mx <- labeled$mx + labeled$perpX * 0.045
                            labeled$my <- labeled$my + labeled$perpY * 0.045
                        }
                        plot <- plot +
                            ggplot2::geom_label(
                                data = labeled,
                                ggplot2::aes(x = mx, y = my, label = label),
                                size = ggSize * 0.85, label.size = 0.2, color = pal$text,
                                fill = "white", label.padding = ggplot2::unit(0.12, "lines")
                            )
                    }
                }
            }

            if (showErrors && length(deps) > 0 && !is.null(fits)) {
                errRows <- do.call(rbind, lapply(deps, function(d) {
                    if (!(d %in% names(posX)) || is.null(fits[[d]])) return(NULL)
                    r2 <- fits[[d]]$r2
                    data.frame(
                        x = posX[d] + rx * 1.9, y = posY[d] + ry * 2.1,
                        xend = posX[d], yend = posY[d],
                        label = sprintf("e (%.2f)", sqrt(max(1 - r2, 0))),
                        stringsAsFactors = FALSE
                    )
                }))
                if (!is.null(errRows) && nrow(errRows) > 0) {
                    plot <- plot +
                        ggplot2::geom_segment(
                            data = errRows,
                            ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
                            color = pal$line, linewidth = 0.5, linetype = "dashed",
                            arrow = ggplot2::arrow(length = ggplot2::unit(0.2, "cm"), type = "closed")
                        ) +
                        ggplot2::geom_text(
                            data = errRows,
                            ggplot2::aes(x = x, y = y, label = label),
                            color = pal$text, size = ggSize * 0.7
                        )
                }
            }

            plot <- plot +
                ggplot2::geom_polygon(data = nodePolys,
                                       ggplot2::aes(x = x, y = y, group = id),
                                       fill = pal$nodeFill, color = pal$nodeLine, linewidth = 1) +
                ggplot2::geom_text(data = nodesDf, ggplot2::aes(x = x, y = y, label = label),
                                    color = pal$text, size = ggSize, fontface = "bold") +
                ggplot2::coord_fixed() +
                ggplot2::theme_void() +
                ggplot2::theme(legend.position = "none")

            print(plot)
            TRUE
            }, error = function(e) {
                image$setError(paste0(
                    "No se pudo dibujar el diagrama de ruta: ", conditionMessage(e)
                ))
                FALSE
            })

            result
        },

        .plotResidualHistograms = function(image, ggtheme, theme, ...) {
            . <- .al_lang(self$options)$tr
            # Read from image$state instead of private$.pathFits: see the
            # export-context comment on the equivalent guard in
            # .plotPathDiagram()/at the setState() call site in .run().
            # ES: se lee desde image$state en vez de private$.pathFits: ver el
            # comentario de contexto de exportación en el guard equivalente de
            # .plotPathDiagram()/en el punto de llamada a setState() en .run().
            plotState <- image$state
            fits <- if (!is.null(plotState) && is.list(plotState)) plotState$fits else NULL
            if (is.null(fits) || length(fits) == 0) return(FALSE)

            pal <- private$.plotColors(theme)
            deps <- names(fits)
            cat_cols <- private$.plotSeriesColors()
            if (!is.null(cat_cols)) {
                cat_cols <- rep_len(cat_cols, length(deps))
                names(cat_cols) <- deps
            }

            d <- do.call(rbind, lapply(deps, function(dep) {
                res <- fits[[dep]]$residuals
                data.frame(dep = dep, stdResidual = scale(res)[, 1], stringsAsFactors = FALSE)
            }))
            d <- d[is.finite(d$stdResidual), , drop = FALSE]
            d$isExtreme <- abs(d$stdResidual) > 2.5

            bin_method <- tryCatch(self$options$residBinMethod, error = function(e) "sturges")
            if (is.null(bin_method) || !nzchar(bin_method)) bin_method <- "sturges"
            n_bins <- tryCatch({
                if (identical(bin_method, "scott")) grDevices::nclass.scott(d$stdResidual)
                else if (identical(bin_method, "fd")) grDevices::nclass.FD(d$stdResidual)
                else grDevices::nclass.Sturges(d$stdResidual)
            }, error = function(e) 20)
            if (!is.finite(n_bins) || n_bins < 4) n_bins <- 20

            plot <- ggplot2::ggplot(d, ggplot2::aes(x = stdResidual, fill = dep, color = dep)) +
                ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(density)),
                                          bins = n_bins, alpha = 0.75) +
                ggplot2::geom_density(linewidth = 0.8, fill = NA) +
                ggplot2::facet_wrap(~dep, nrow = 1) +
                ggplot2::labs(
                    x = .("Standardized residuals"),
                    y = .("Density")
                ) +
                ggtheme + private$.plotThemeExtra() +
                # The facet strip already names each dependent variable, so
                # the fill/colour legend is redundant either way - hide it
                # unconditionally (previously done via guide = "none" on
                # each scale_*_manual() call, which only fired when a
                # manual scale was actually applied; ggtheme's own default
                # discrete scale needs its own guides() to suppress the
                # same legend on the default "jamovi" palette path).
                # ES: la franja de faceta ya nombra cada variable
                # dependiente, así que la leyenda de relleno/color es
                # redundante en cualquier caso - se oculta de forma
                # incondicional (antes se hacía vía guide = "none" en cada
                # scale_*_manual(), que solo se activaba cuando de verdad
                # se aplicaba una escala manual; la escala discreta por
                # defecto de ggtheme necesita su propio guides() para
                # suprimir esa misma leyenda en el camino de paleta
                # "jamovi" por defecto).
                ggplot2::guides(fill = "none", color = "none")

            # scale_fill_manual/scale_color_manual must be added AFTER
            # ggtheme - ggtheme carries its own discrete fill/colour
            # scales, and whichever scale is added last wins for a given
            # aesthetic (see logcheck.b.R's .plotLinearity for the same
            # ordering, and the fix commit that caught this ordering
            # mistake elsewhere in the suite).
            # ES: scale_fill_manual/scale_color_manual deben agregarse
            # DESPUÉS de ggtheme - ggtheme trae sus propias escalas
            # discretas de relleno/color, y para una misma estética gana
            # la escala agregada al final (ver .plotLinearity en
            # logcheck.b.R para el mismo orden, y el commit de corrección
            # que detectó este error de orden en otra parte de la suite).
            if (!is.null(cat_cols)) {
                plot <- plot +
                    ggplot2::scale_fill_manual(values = cat_cols) +
                    ggplot2::scale_color_manual(values = cat_cols)
            }

            if (isTRUE(self$options$residShowNormalCurve)) {
                plot <- plot + ggplot2::stat_function(
                    fun = stats::dnorm, linetype = "dashed", linewidth = 0.7,
                    color = pal$edgeSig, inherit.aes = FALSE)
            }

            if (isTRUE(self$options$residFlagOutliers) && any(d$isExtreme)) {
                plot <- plot + ggplot2::geom_rug(
                    data = d[d$isExtreme, , drop = FALSE],
                    ggplot2::aes(x = stdResidual),
                    inherit.aes = FALSE, color = pal$edgeSig, linewidth = 0.8, sides = "b")
            }

            print(plot)
            TRUE
        }
    )
)
