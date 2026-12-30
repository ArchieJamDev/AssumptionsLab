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
# Related Groups.
# ES: Grupos Relacionados.
#
# This file implements relatedCheck: an assumption-diagnostic module for
# comparing two or more related (repeated/paired) measurements of the same
# subjects. It reports the assumption diagnostics that decide whether a
# paired t-test/Wilcoxon (two measurements) or repeated-measures ANOVA/
# Friedman (more than two) comparison is trustworthy (normality and
# symmetry of the paired differences, sphericity for more than two
# measurements, and outlier screening on the differences), and recommends
# a specific test given the observed pattern.
#
# ES: Este archivo implementa relatedCheck: un módulo de diagnóstico de
# supuestos para comparar dos o más mediciones relacionadas (repetidas/
# pareadas) de los mismos sujetos. Reporta los diagnósticos de supuestos
# que deciden si una comparación por t pareada/Wilcoxon (dos mediciones) o
# ANOVA de medidas repetidas/Friedman (más de dos) es confiable
# (normalidad y simetría de las diferencias pareadas, esfericidad para más
# de dos mediciones, y cribado de atípicos en las diferencias), y
# recomienda una prueba específica según el patrón observado.
#
# Responsibilities
# 1. Compute descriptive statistics per measurement and per pairwise
#    difference.
# 2. Compute and report the normality and symmetry battery for the paired
#    differences, and the sphericity battery when there are more than two
#    measurements.
# 3. Screen for outliers among the paired differences.
# 4. Render the diagnostic plots (profile, paired-difference distribution,
#    Q-Q, observed-vs-normal density).
# 5. Assemble the applied-interpretation text for every diagnostic area
#    and a dynamic test recommendation, in the user's selected report
#    language.
#
# ES: Responsabilidades
# 1. Calcular estadísticos descriptivos por medición y por diferencia
#    pareada.
# 2. Calcular y reportar la batería de normalidad y simetría de las
#    diferencias pareadas, y la batería de esfericidad cuando hay más de
#    dos mediciones.
# 3. Cribar atípicos entre las diferencias pareadas.
# 4. Renderizar los gráficos diagnósticos (perfil, distribución de
#    diferencias pareadas, Q-Q, densidad observada vs normal).
# 5. Ensamblar el texto de interpretación aplicada para cada área
#    diagnóstica y una recomendación de prueba dinámica, en el idioma de
#    informe seleccionado por el usuario.
#
# Workflow
# 1. Describe: compute per-measurement and per-pairwise-difference
#    descriptives.
# 2. Test assumptions: run the normality/symmetry battery on the paired
#    differences, and the sphericity battery when applicable.
# 3. Screen: flag outlying differences.
# 4. Plot: render the profile, difference-distribution, and normality
#    plots.
# 5. Interpret: build the applied-interpretation text for every
#    diagnostic area.
# 6. Recommend: assemble a dynamic recommendation (which test fits the
#    observed assumption pattern) into the notes section.
#
# ES: Flujo de trabajo
# 1. Describir: calcular descriptivos por medición y por diferencia
#    pareada.
# 2. Probar supuestos: correr la batería de normalidad/simetría sobre las
#    diferencias pareadas, y la batería de esfericidad cuando aplique.
# 3. Cribar: marcar diferencias atípicas.
# 4. Graficar: renderizar los gráficos de perfil, distribución de
#    diferencias y normalidad.
# 5. Interpretar: construir el texto de interpretación aplicada para cada
#    área diagnóstica.
# 6. Recomendar: ensamblar una recomendación dinámica (qué prueba se
#    ajusta al patrón de supuestos observado) en la sección de notas.
# -----------------------------------------------------------------------------

relatedCheckClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "relatedCheckClass",
    inherit = relatedCheckBase,
    private = list(
        .profilePlotData = NULL,

        .init = function() {
            private$.initCorrelationMatrix()

            # Rows whose keys are known from the options alone, with their
            # labels; .run() fills them with setRow() (via .al_add_row()).
            # ES: Filas cuyas claves se conocen solo con las opciones, con sus
            # etiquetas; .run() las rellena con setRow() (vía .al_add_row()).
            . <- .al_lang(self$options)$tr
            ds_items <- list(.("Selected measurements"), .("Number of measurements"),
                             .("Total cases"), .("Complete cases used"),
                             .("Cases excluded because of missing data"), .("Suggested analysis type"))
            .al_init_rows(self$results$designSummary, paste0("ds_", seq_along(ds_items)),
                          lapply(ds_items, function(x) list(item = x)))
        },

        .initCorrelationMatrix = function() {
            measures <- self$options$measures
            for (tableName in c("pearsonMatrixTable", "dcorMatrixTable")) {
                table <- tryCatch(self$results[[tableName]], error = function(e) NULL)
                if (is.null(table)) next()
                for (i in seq_along(measures)) {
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

        # -----------------------------------------------------------------------------
        # Main analysis entry point.
        # ES: Punto de entrada principal del análisis.
        #
        # Computes descriptives, paired differences, normality/symmetry/sphericity
        # diagnostics, outlier screening, and the dynamic test recommendation for
        # every pair of related measurements; then renders every guide,
        # interpretation, and table title in jamovi's language.
        #
        # ES: Calcula descriptivos, diferencias pareadas, diagnósticos de
        # normalidad/simetría/esfericidad, cribado de atípicos y la recomendación
        # de prueba dinámica para cada par de mediciones relacionadas; luego
        # renderiza cada guía, interpretación y título de tabla en el idioma de
        # informe seleccionado por el usuario.
        # -----------------------------------------------------------------------------
        .run = function() {

        lang <- .al_lang(self$options)
        . <- lang$tr


        clean_num <- function(x) {
                if (length(x) == 0)
                    return(NA_real_)
                x <- suppressWarnings(as.numeric(x[1]))
                if (is.na(x) || is.nan(x) || is.infinite(x))
                    return(NA_real_)
                x
            }

            sig_code <- function(p_value) {
                if (!is.finite(p_value))
                    return("")
                if (p_value < .001)
                    return("***")
                if (p_value < .01)
                    return("**")
                if (p_value < .05)
                    return("*")
                ""
            }

            # p_sig(): identical logic (via clean_num) in every module,
            # consolidated in shared-helpers.R (.al_p_sig).
            # ES: idéntica (vía clean_num) en todos los módulos,
            # consolidada en shared-helpers.R.
            p_sig <- .al_p_sig

            format_p <- function(p) {
                p <- clean_num(p)
                if (is.na(p))
                    return(.("not calculated"))
                if (p < .001)
                    return("< .001")
                sub("^0", "", sprintf("%.3f", p))
            }

            interpret_normality <- function(test, p_value, n, scope) {
                p_value <- clean_num(p_value)

                if (is.na(p_value))
                    return(jmvcore::format(.("{test}: not calculated."), test = test))

                if (p_value < .05)
                    return(jmvcore::format(.("{test}: p = {pValue}, n = {value}. Significant deviation from normality."), test = test, pValue = format_p(p_value), value = n))

                jmvcore::format(.("{test}: p = {pValue}, n = {value}. Compatible with approximate normality."), test = test, pValue = format_p(p_value), value = n)
            }

            interpret_symmetry <- function(comparison, p_value, n) {
                p_value <- clean_num(p_value)

                if (is.na(p_value))
                    return(jmvcore::format(.("{comparison}: symmetry not calculated."), comparison = comparison))

                if (p_value < .05)
                    return(jmvcore::format(.("{comparison}: p = {pValue}. Suggests significant asymmetry in the differences."), comparison = comparison, pValue = format_p(p_value)))

                jmvcore::format(.("{comparison}: p = {pValue}. Compatible with approximate symmetry."), comparison = comparison, pValue = format_p(p_value))
            }

            interpret_sphericity <- function(p_value, n, k) {
                p_value <- clean_num(p_value)

                if (k < 3)
                    return(.("Not applicable: sphericity requires three or more measurements."))

                if (is.na(p_value))
                    return(.("Mauchly: not computable (the covariance matrix of the measurements needs more complete cases than measurements)."))

                if (p_value < .05)
                    return(jmvcore::format(.("Mauchly: p = {pValue}, n = {value}. Significant deviation from sphericity."), pValue = format_p(p_value), value = n))

                jmvcore::format(.("Mauchly: p = {pValue}, n = {value}. Compatible with approximate sphericity."), pValue = format_p(p_value), value = n)
            }

            add_table_row <- function(table, key, values) {
                .al_add_row(table, key, values = values)
            }

            wrap_text <- function(..., width = 96) {
                txt <- paste(..., collapse = "")
                # Convert literal \\n text inherited from previous patches into real line breaks.
                # ES: Convertir texto literal \\n heredado de parches previos a saltos reales.
                txt <- gsub("\\\\n", "\n", txt)
                txt <- gsub("\\\\t", " ", txt)
                txt <- gsub("[ \t\r]+", " ", txt)
                txt <- trimws(txt)

                if (is.na(txt) || txt == "")
                    return("")

                paste(strwrap(txt, width = width), collapse = "\n")
            }

            block96 <- function(...) {
            txt <- paste(..., sep = "\n")
            txt <- gsub("\\n", "\n", txt)
            txt <- gsub("\\t", " ", txt)
            txt <- gsub("[ \t]+\n", "\n", txt)
            txt <- gsub("\n[ \t]+", "\n", txt)

            lines <- unlist(strsplit(txt, "\n", fixed = TRUE))
            lines <- trimws(lines)
            lines <- lines[nzchar(lines)]

            lines <- vapply(lines, function(z) {
                z <- gsub("[ \t\r]+", " ", z)
                trimws(z)
            }, character(1))

            paste(lines, collapse = "\n")
        }

        html_escape <- .al_html_escape

        html_block <- .al_html_block

        wrap_paragraphs <- function(x, width = 96) {
            x <- paste(x, collapse = "\n")
            x <- gsub("\\n", "\n", x)
            x <- gsub("\\t", " ", x)

            lines <- unlist(strsplit(x, "\n", fixed = TRUE))
            lines <- trimws(lines)
            lines <- lines[nzchar(lines)]

            lines <- vapply(lines, function(z) {
                z <- gsub("[ \t\r]+", " ", z)
                trimws(z)
            }, character(1))

            paste(lines, collapse = "\n")
        }

        measures <- self$options$measures
            k <- length(measures)



            # Not configured yet (nothing selected): return quietly and leave the
            # empty results skeleton in place; reject() is kept for real
            # problems the user can fix.
            # ES: Aún sin configurar (nada seleccionado): volver en silencio y
            # dejar el esqueleto vacío; reject() queda para errores reales.
            if (length(measures) < 2) {
                return()
            }

            dat <- self$data[, measures, drop = FALSE]
            complete <- stats::complete.cases(dat)
            dat2 <- dat[complete, , drop = FALSE]

            n_total <- nrow(dat)
            n_used <- nrow(dat2)
            n_excluded <- n_total - n_used

            if (n_used < 3) {
                jmvcore::reject(.("There are not enough complete cases to evaluate related groups."))
            }

            normality_problem <- FALSE
            symmetry_problem <- FALSE
            sphericity_problem <- FALSE
            outlier_problem <- FALSE

            recommendation <- .("Interpret the results considering design, assumptions, and sample size.")


            symmetry_texts <- character()
            sphericity_text <- ""
            all_diffs <- list()

            private$.fillDesign(., add_table_row, html_escape, html_block, measures, k, n_total, n_used, n_excluded)

            step <- private$.fillDifferences(., clean_num, add_table_row, html_block, measures, dat, all_diffs)
            all_diffs <- step$all_diffs
            d <- step$d

            normality_problem <- private$.checkNormality(., clean_num, sig_code, format_p, add_table_row, block96, html_block, all_diffs, normality_problem)

            private$.checkSymmetry(., clean_num, p_sig, interpret_symmetry, add_table_row, block96, html_block, symmetry_texts, all_diffs, d, symmetry_problem)

            sphericity_problem <- private$.checkSphericity(., clean_num, p_sig, interpret_sphericity, add_table_row, block96, html_block, measures, k, dat2, n_used, sphericity_problem)

            private$.fillCorrelations(lang, ., p_sig, block96, html_block, measures, dat2, n_used)

            outlier_problem <- private$.checkOutliers(., clean_num, add_table_row, block96, html_block, complete, all_diffs, outlier_problem)

            private$.fillMethods(., add_table_row, block96, html_block, k, normality_problem, sphericity_problem, outlier_problem)
        },

        .fillDesign = function(., add_table_row, html_escape, html_block, measures, k, n_total, n_used, n_excluded) {
            self$results$intro$setContent(paste0(
            "<div style=\"line-height:1.25; margin:0.05em 0 0.35em 0;\">",
            "<p style=\"font-weight:700; margin:0 0 0.10em 0;\">AssumptionsLab</p>",
            paste0("<p style=\"margin:0 0 0.20em 0;\">", .("Assumption check for related groups"), "</p>"),
            "<p style=\"margin:0 0 0.20em 0;\">\u00A0</p>",
            paste0("<p style=\"margin:0 0 0.20em 0;\">", .("Use this analysis when you want to review whether a comparison between related groups has defensible methodological assumptions. The goal is not only to compute tests, but to help justify the statistical decision with evidence obtained from your own data."), "</p>"),
            "<p style=\"margin:0 0 0.20em 0;\">\u00A0</p>",
            paste0("<p style=\"margin:0 0 0.08em 0;\">", "<b>", .("Number of related measurements:"), "</b>", " ", k, "</p>"),
            paste0("<p style=\"margin:0 0 0.08em 0;\">", paste0("<b>", .("Measurements:"), "</b> "), html_escape(paste(measures, collapse = ", ")), "</p>"),
            paste0("<p style=\"margin:0 0 0.08em 0;\">", "<b>", .("Design type:"), "</b>", " "),
                html_escape(ifelse(k == 2, .("two paired measurements"), .("Three or more repeated measurements"))),
            "</p>",
            "</div>"
        ))

            ds_i <- 1
            add_ds <- function(item, value) {
                add_table_row(
                    self$results$designSummary,
                    paste0("ds_", ds_i),
                    list(item = item, value = value)
                )
                ds_i <<- ds_i + 1
            }

            add_ds(.("Selected measurements"), paste(measures, collapse = ", "))
            add_ds(.("Number of measurements"), as.character(k))
            add_ds(.("Total cases"), as.character(n_total))
            add_ds(.("Complete cases used"), as.character(n_used))
            add_ds(.("Cases excluded because of missing data"), as.character(n_excluded))
            add_ds(
                .("Suggested analysis type"),
                ifelse(k == 2, .("Paired comparison"), .("Repeated measures"))
            )

            self$results$designGuide$setContent(html_block(
            .("Brief guide"),
            .al_html_list(c(
                .("Use this option when the same units are measured two or more times."),
                .("Each row should represent one person, unit, or related pair."),
                .("With two measurements, paired differences are analyzed."),
                .("With three or more measurements, repeated-measures assumptions are reviewed.")
            )),
            raw = TRUE
        ))

            invisible(NULL)
        },

        .fillDifferences = function(., clean_num, add_table_row, html_block, measures, dat, all_diffs) {
            d <- NULL

            # Fill descriptive summary table.
            # ES: Llenar la tabla de resumen descriptivo.
            for (v in measures) {
                x_all <- suppressWarnings(as.numeric(dat[[v]]))
                x_valid <- x_all[is.finite(x_all)]

                # One row per measurement is laid out from `rows: (measures)`
                # in the .r.yaml; here it is only filled.
                # ES: Las filas (una por medición) vienen de `rows:
                # (measures)` en el .r.yaml; aquí solo se rellenan.
                self$results$descriptiveSummary$setRow(
                    rowKey = v,
                    values = list(
                        n = as.integer(length(x_valid)),
                        mean = clean_num(if (length(x_valid) > 0) mean(x_valid) else NA_real_),
                        sd = clean_num(if (length(x_valid) > 1) stats::sd(x_valid) else NA_real_),
                        median = clean_num(if (length(x_valid) > 0) stats::median(x_valid) else NA_real_),
                        min = clean_num(if (length(x_valid) > 0) min(x_valid) else NA_real_),
                        max = clean_num(if (length(x_valid) > 0) max(x_valid) else NA_real_),
                        missing = as.integer(sum(!is.finite(x_all)))
                    )
                )
            }

            # Fill paired difference summary table.
            # ES: Llenar la tabla de resumen de diferencias pareadas.
            if (length(measures) >= 2) {
                diff_id <- 1

                for (i in seq_len(length(measures) - 1)) {
                    for (j in seq.int(i + 1, length(measures))) {
                        v1 <- measures[[i]]
                        v2 <- measures[[j]]

                        measure1Values <- suppressWarnings(as.numeric(dat[[v1]]))
                        measure2Values <- suppressWarnings(as.numeric(dat[[v2]]))
                        ok_pair <- is.finite(measure1Values) & is.finite(measure2Values)
                        d_pair <- measure2Values[ok_pair] - measure1Values[ok_pair]
                        d_pair <- d_pair[is.finite(d_pair)]

                        comp <- paste0(v2, " - ", v1)
                        all_diffs[[comp]] <- d_pair

                        add_table_row(
                            self$results$differenceSummary,
                            paste0("diff_", diff_id),
                            list(
                                comparison = comp,
                                n = as.integer(length(d_pair)),
                                meanDiff = clean_num(if (length(d_pair) > 0) mean(d_pair) else NA_real_),
                                sdDiff = clean_num(if (length(d_pair) > 1) stats::sd(d_pair) else NA_real_),
                                medianDiff = clean_num(if (length(d_pair) > 0) stats::median(d_pair) else NA_real_),
                                minDiff = clean_num(if (length(d_pair) > 0) min(d_pair) else NA_real_),
                                maxDiff = clean_num(if (length(d_pair) > 0) max(d_pair) else NA_real_)
                            )
                        )

                        diff_id <- diff_id + 1
                    }
                }
            }

            if (isTRUE(self$options$showDifferencePlots)) {
                diff_state_rows <- list()
                diff_state_id <- 1L

                for (nm in names(all_diffs)) {
                    d <- all_diffs[[nm]]
                    d <- d[is.finite(d)]

                    if (length(d) > 0) {
                        n_d <- length(d)
                        m_d <- mean(d)
                        sd_d <- if (n_d > 1) stats::sd(d) else NA_real_
                        mdn_d <- stats::median(d)
                        q1_d <- stats::quantile(d, .25, na.rm = TRUE, names = FALSE)
                        q3_d <- stats::quantile(d, .75, na.rm = TRUE, names = FALSE)
                        min_d <- min(d)
                        max_d <- max(d)

                        fmt <- function(z) {
                            if (is.finite(z))
                                sprintf("%.2f", z)
                            else
                                "NA"
                        }

                        summary_label <- paste0(
                            "M = ", fmt(m_d), "\n",
                            "SD = ", fmt(sd_d), "\n",
                            "Mdn = ", fmt(mdn_d), "\n",
                            "n = ", n_d
                        )

                        obs_rows <- data.frame(
                            rowType = "observation",
                            comparison = nm,
                            case = seq_len(n_d),
                            difference = as.numeric(d),
                            n = NA_integer_,
                            mean = NA_real_,
                            sd = NA_real_,
                            median = NA_real_,
                            q1 = NA_real_,
                            q3 = NA_real_,
                            min = NA_real_,
                            max = NA_real_,
                            label = NA_character_,
                            stringsAsFactors = FALSE
                        )

                        summary_row <- data.frame(
                            rowType = "summary",
                            comparison = nm,
                            case = NA_integer_,
                            difference = NA_real_,
                            n = n_d,
                            mean = m_d,
                            sd = sd_d,
                            median = mdn_d,
                            q1 = q1_d,
                            q3 = q3_d,
                            min = min_d,
                            max = max_d,
                            label = summary_label,
                            stringsAsFactors = FALSE
                        )

                        diff_state_rows[[diff_state_id]] <- obs_rows
                        diff_state_id <- diff_state_id + 1L
                        diff_state_rows[[diff_state_id]] <- summary_row
                        diff_state_id <- diff_state_id + 1L
                    }
                }

                if (length(diff_state_rows) > 0)
                    self$results$differencePlot$setState(do.call(rbind, diff_state_rows))
                else
                    self$results$differencePlot$setState(data.frame())
            }

            if (isTRUE(self$options$showProfilePlot)) {
                dat_profile <- dat[stats::complete.cases(dat), , drop = FALSE]

                if (nrow(dat_profile) == 0) {
                    self$results$profilePlot$setState(data.frame())
                } else {
                    case_id <- .al_case_ids(dat_profile)

                    obs_rows <- lapply(seq_along(measures), function(i) {
                        data.frame(
                            rowType = "observation",
                            case = case_id,
                            measure = measures[i],
                            value = suppressWarnings(as.numeric(dat_profile[[i]])),
                            n = NA_integer_,
                            mean = NA_real_,
                            sd = NA_real_,
                            median = NA_real_,
                            ci_low = NA_real_,
                            ci_high = NA_real_,
                            label = NA_character_,
                            stringsAsFactors = FALSE
                        )
                    })

                    summary_rows <- lapply(seq_along(measures), function(i) {
                        nm <- measures[i]
                        x <- suppressWarnings(as.numeric(dat_profile[[i]]))
                        x <- x[is.finite(x)]
                        n_v <- length(x)
                        m_v <- if (n_v > 0) mean(x) else NA_real_
                        sd_v <- if (n_v > 1) stats::sd(x) else NA_real_
                        mdn_v <- if (n_v > 0) stats::median(x) else NA_real_
                        se_v <- if (n_v > 1 && is.finite(sd_v)) sd_v / sqrt(n_v) else NA_real_
                        tcrit <- if (n_v > 1) stats::qt(.975, df = n_v - 1) else NA_real_
                        ci_v <- if (is.finite(se_v) && is.finite(tcrit)) tcrit * se_v else NA_real_

                        fmt <- function(z) {
                            if (is.finite(z))
                                sprintf("%.2f", z)
                            else
                                "NA"
                        }

                        data.frame(
                            rowType = "summary",
                            case = NA_integer_,
                            measure = nm,
                            value = NA_real_,
                            n = n_v,
                            mean = m_v,
                            sd = sd_v,
                            median = mdn_v,
                            ci_low = if (is.finite(ci_v)) m_v - ci_v else NA_real_,
                            ci_high = if (is.finite(ci_v)) m_v + ci_v else NA_real_,
                            label = paste0(
                                "M = ", fmt(m_v), "\n",
                                "SD = ", fmt(sd_v), "\n",
                                "Mdn = ", fmt(mdn_v), "\n",
                                "n = ", n_v
                            ),
                            stringsAsFactors = FALSE
                        )
                    })

                    profile_state <- rbind(
                        do.call(rbind, obs_rows),
                        do.call(rbind, summary_rows)
                    )

                    self$results$profilePlot$setState(profile_state)
                }
            }

            self$results$differenceGuide$setContent(html_block(
            .("Brief guide"),
            .al_html_list(c(
                .("In related groups, changes within the same unit are analyzed."),
                .("With two measurements, the key variable is the paired difference."),
                .("A positive mean indicates an increase; a negative mean indicates a decrease."),
                .("Review normality, symmetry, and outliers in the differences.")
            )),
            raw = TRUE
        ))

            list(all_diffs = all_diffs, d = d)
        },

        # Brief guide, applied interpretation and recommendation of the normality
        # block of Related Groups.
        # ES: guía breve, interpretación aplicada y recomendación del bloque de
        # normalidad de Grupos relacionados.
        .fillNormalityGuide = function(., add_table_row, block96, html_block, normality_records) {
            self$results$normalityGuide$setContent(html_block(
                .("Brief guide"),
                .al_html_list(c(
                    .("With two measurements, normality is evaluated in the paired differences."),
                    .("With three or more measurements, paired differences and within-subject residuals are reviewed."),
                    .("Shapiro-Wilk is sensitive in small and moderate samples."),
                    .("KS and Anderson-Darling compare the empirical shape with a theoretical normal distribution."),
                    .("Jarque-Bera, skewness, and kurtosis help identify the type of deviation."),
                    .("p >= .05 is compatible with approximate normality."),
                    .("p < .05 suggests a significant deviation from normality.")
                )),
                raw = TRUE
            ))

            normality_summary_texts <- character()

            if (NROW(normality_records) > 0) {
                norm_sum_i <- 1L

                for (nm in unique(normality_records$scope)) {
                    rr <- normality_records[normality_records$scope == nm, , drop = FALSE]
                    total <- NROW(rr)
                    significant <- sum(rr$significant, na.rm = TRUE)

                    if (total == 0) {
                        interpretation <- .("Not calculated")
                        norm_recommendation <- .("Review valid data and variability before deciding.")
                    } else if (significant == 0) {
                        interpretation <- .("Compatible with approximate normality")
                        norm_recommendation <- .("The overall evidence does not suggest significant deviation.")
                    } else {
                        interpretation <- jmvcore::format(.("{significant} of {total} tests suggest significant deviation"), significant = significant, total = total)
                        norm_recommendation <- .("Review the Q-Q plot, outliers, and robustness of the decision.")
                    }

                    add_table_row(
                        self$results$normalitySummary,
                        paste0("normsum_", norm_sum_i),
                        list(
                            comparison = nm,
                            tests = as.integer(total),
                            significant = as.integer(significant),
                            interpretation = interpretation
                        )
                    )

                    normality_summary_texts <- c(
                        normality_summary_texts,
                        paste0(nm, ": ", interpretation, ". ", norm_recommendation)
                    )

                    norm_sum_i <- norm_sum_i + 1L
                }
            }

            self$results$normalityInterpretation$setContent(html_block(
                .("Applied Interpretation"),
                block96(
                    .("The previous table summarizes the normality battery by comparison."),
                    .("Use the detailed table to identify which specific test activated the signal."),
                    .("Use Q-Q plots and outlier review before changing the methodological decision."),
                    .("This battery treats Shapiro-Wilk as the most trustworthy test in the group: it retains the highest statistical power among common normality tests across nearly the full range of sample sizes (Razali & Wah, 2011; see references). A widespread recommendation to prefer Kolmogorov-Smirnov once n grows is a leftover from old software limitations, not a statistical reason."),
                    .("Common error: treating a single significant test out of nine as proof that the differences are not usable. A better reading is: how many of the nine tests agree, and does the Q-Q plot show a mild or severe departure.")
                )
            ))

        if (length(normality_summary_texts) > 0) {
            self$results$normalityRecommendation$setContent(html_block(
                .("Recommendation"),
                paste(normality_summary_texts, collapse = "
")
            ))
        } else {
            self$results$normalityRecommendation$setContent("")
        }

            invisible(NULL)
        },

        # State of the normality plots (Q-Q and normal curve): one row per paired
        # difference.
        # ES: state de los gráficos de normalidad (Q-Q y curva normal).
        .setNormalityPlotState = function(all_diffs) {
            if (isTRUE(self$options$showNormalityPlots)) {
            normality_plot_state_rows <- list()
            normality_plot_state_id <- 1L

            for (nm in names(all_diffs)) {
                d_plot <- all_diffs[[nm]]
                d_plot <- d_plot[is.finite(d_plot)]
                n_plot <- length(d_plot)
                sd_plot <- if (n_plot > 1) stats::sd(d_plot) else NA_real_

                if (n_plot >= 3 && is.finite(sd_plot) && sd_plot > 0) {
                    normality_plot_state_rows[[normality_plot_state_id]] <- data.frame(
                        comparison = nm,
                        value = as.numeric(d_plot),
                        n = as.integer(n_plot),
                        mean = as.numeric(mean(d_plot, na.rm = TRUE)),
                        sd = as.numeric(sd_plot),
                        stringsAsFactors = FALSE
                    )
                    normality_plot_state_id <- normality_plot_state_id + 1L
                }
            }

            if (length(normality_plot_state_rows) > 0) {
                normality_plot_state <- do.call(rbind, normality_plot_state_rows)
            } else {
                normality_plot_state <- data.frame(
                    comparison = character(),
                    value = numeric(),
                    n = integer(),
                    mean = numeric(),
                    sd = numeric(),
                    stringsAsFactors = FALSE
                )
            }

            self$results$normalityPlot$setState(normality_plot_state)
            self$results$normalCurvePlot$setState(normality_plot_state)
        }

            invisible(NULL)
        },

        .checkNormality = function(., clean_num, sig_code, format_p, add_table_row, block96, html_block, all_diffs, normality_problem) {
            # Fill normality table for paired differences.
            # ES: Llenar la tabla de normalidad de diferencias pareadas.
            private$.setNormalityPlotState(all_diffs)

        normality_texts <- character()
        normality_records <- data.frame(scope = character(), significant = logical(), n = integer(), stringsAsFactors = FALSE)

            normality_result_text <- function(scope, test, p_value, n) {
                p_value <- clean_num(p_value)

                if (is.na(p_value)) {
                    return(paste0(
                        scope, " | ", test, ": no calculado."
                    ))
                }

                if (p_value < 0.05) {
                    return(jmvcore::format(.("{scope} | {test}: p = {pValue}, n = {value}. Significant deviation from normality."), scope = scope, test = test, pValue = format_p(p_value), value = n))
                }

                jmvcore::format(.("{scope} | {test}: p = {pValue}, n = {value}. Compatible with approximate normality."), scope = scope, test = test, pValue = format_p(p_value), value = n)
            }


        add_norm_row <- function(scope, test, statistic, value, p_value, n, reason = NULL) {
            if (is.finite(p_value)) {
                normality_records <<- rbind(
                    normality_records,
                    data.frame(
                        scope = scope,
                        significant = p_value < 0.05,
                        n = as.integer(n),
                        stringsAsFactors = FALSE
                    )
                )

                if (p_value < 0.05)
                    normality_problem <<- TRUE
            }

            key <- paste0("norm_", norm_id)
            add_table_row(
                self$results$normality,
                key,
                list(
                    scope = scope,
                    test = test,
                    statistic = statistic,
                    value = clean_num(value),
                    p = clean_num(p_value),
                    pSig = sig_code(p_value)
                )
            )
            if (!is.null(reason) && !is.finite(clean_num(p_value)))
                tryCatch(
                    self$results$normality$addFootnote(col = "p", note = reason, rowKey = key),
                    error = function(e) invisible(NULL)
                )

            norm_id <<- norm_id + 1
        }

            if (length(all_diffs) > 0) {
                norm_id <- 1

                for (nm in names(all_diffs)) {
                    d_norm <- all_diffs[[nm]]
                    d_norm <- d_norm[is.finite(d_norm)]
                    n_norm <- length(d_norm)
                    sd_norm <- if (n_norm > 1) stats::sd(d_norm) else NA_real_

                    if (n_norm < 3 || !is.finite(sd_norm) || sd_norm <= 0) {
                        add_norm_row(
                            nm,
                            .("Normality"),
                            .("Not calculated"),
                            NA_real_,
                            NA_real_,
                            n_norm
                        )

                        normality_texts <- c(
                            normality_texts,
                            jmvcore::format(.("{nm}: tests not computed; at least 3 valid differences with non-zero variability are required."), nm = nm)
                        )

                        next
                    }

                    # Shapiro-Wilk / Jarque-Bera / skewness / kurtosis: guard
                    # unified suite-wide (n>=3,<=5000 & sd>0 for SW; n>=8 &
                    # sd>0 for JB/skewness; n>=20 & sd>0 for kurtosis
                    # specifically) per Archie's decision, Aug 2026 - see
                    # .al_norm_core_battery(). relatedCheck's own
                    # jb_test_approx()/skew_test_approx()/kurt_test_approx()
                    # already used exactly this guard split; this just
                    # routes the same math through the shared function.
                    # ES: guarda unificada - relatedCheck ya usaba este
                    # mismo corte de umbrales; esto solo enruta la misma
                    # matemática por la función compartida.
                    .nc_d <- .al_norm_core_battery(d_norm)
                    sw <- .nc_d$sw

                    if (!is.null(sw)) {
                        add_norm_row(
                            nm,
                            "Shapiro-Wilk",
                            "W",
                            unname(sw$statistic),
                            sw$p.value,
                            n_norm
                        )
                    } else {
                        add_norm_row(nm, "Shapiro-Wilk", "W", NA_real_, NA_real_, n_norm, reason = .al_norm_reason_text(.nc_d$reasons$sw, .))
                    }

                    # Lilliefors / Anderson-Darling / Cramér-von Mises / Shapiro-Francia /
                    # Pearson chi-square: identical tryCatch calls in every module,
                    # consolidated in shared-helpers.R (.al_nortest_battery).
                    # ES: idénticas en todos los módulos, consolidadas en shared-helpers.R.
                    .nt_d <- .al_nortest_battery(d_norm)
                    li <- .nt_d$li; ad <- .nt_d$ad; cvm <- .nt_d$cvm; sf <- .nt_d$sf; pt <- .nt_d$pt

                    if (!is.null(li)) {
                        add_norm_row(
                            nm,
                            .("Lilliefors (corrected K-S)"),
                            "D",
                            unname(li$statistic),
                            li$p.value,
                            n_norm
                        )
                    } else {
                        add_norm_row(nm, .("Lilliefors (corrected K-S)"), "D", NA_real_, NA_real_, n_norm, reason = .al_norm_reason_text(.nt_d$reasons$li, .))
                    }

                    if (!is.null(ad)) {
                        add_norm_row(
                            nm,
                            "Anderson-Darling",
                            "A²",
                            unname(ad$statistic),
                            ad$p.value,
                            n_norm
                        )
                    } else {
                        add_norm_row(nm, "Anderson-Darling", "A²", NA_real_, NA_real_, n_norm, reason = .al_norm_reason_text(.nt_d$reasons$ad, .))
                    }

                    if (!is.null(cvm)) {
                        add_norm_row(
                            nm,
                            "Cram\u00e9r-von Mises",
                            "W²",
                            unname(cvm$statistic),
                            cvm$p.value,
                            n_norm
                        )
                    } else {
                        add_norm_row(nm, "Cram\u00e9r-von Mises", "W²", NA_real_, NA_real_, n_norm, reason = .al_norm_reason_text(.nt_d$reasons$cvm, .))
                    }

                    if (!is.null(sf)) {
                        add_norm_row(
                            nm,
                            "Shapiro-Francia",
                            "W'",
                            unname(sf$statistic),
                            sf$p.value,
                            n_norm
                        )
                    } else {
                        add_norm_row(nm, "Shapiro-Francia", "W'", NA_real_, NA_real_, n_norm, reason = .al_norm_reason_text(.nt_d$reasons$sf, .))
                    }

                    if (!is.null(pt)) {
                        add_norm_row(
                            nm,
                            .("Pearson chi-square"),
                            "P",
                            unname(pt$statistic),
                            pt$p.value,
                            n_norm
                        )
                    } else {
                        add_norm_row(nm, .("Pearson chi-square"), "P", NA_real_, NA_real_, n_norm, reason = .al_norm_reason_text(.nt_d$reasons$pt, .))
                    }

                    jb <- .nc_d$jb

                    if (!is.null(jb)) {
                        add_norm_row(
                            nm,
                            "Jarque-Bera",
                            "JB",
                            jb$value,
                            jb$p,
                            n_norm
                        )
                    } else {
                        add_norm_row(nm, "Jarque-Bera", "JB", NA_real_, NA_real_, n_norm, reason = .al_norm_reason_text(.nc_d$reasons$jb, .))
                    }

                    sk <- .nc_d$skew

                    if (!is.null(sk)) {
                        add_norm_row(
                            nm,
                            .("Skewness test"),
                            "z",
                            sk$value,
                            sk$p,
                            n_norm
                        )
                    } else {
                        add_norm_row(nm, .("Skewness test"), "z", NA_real_, NA_real_, n_norm, reason = .al_norm_reason_text(.nc_d$reasons$skew, .))
                    }

                    ku <- .nc_d$kurt

                    if (!is.null(ku)) {
                        add_norm_row(
                            nm,
                            .("Kurtosis test"),
                            "z",
                            ku$value,
                            ku$p,
                            n_norm
                        )
                    } else {
                        add_norm_row(nm, .("Kurtosis test"), "z", NA_real_, NA_real_, n_norm, reason = .al_norm_reason_text(.nc_d$reasons$kurt, .))
                    }
                }
            }

            private$.fillNormalityGuide(., add_table_row, block96, html_block, normality_records)
            normality_problem
        },

        .checkSymmetry = function(., clean_num, p_sig, interpret_symmetry, add_table_row, block96, html_block, symmetry_texts, all_diffs, d, symmetry_problem) {
        sym_i <- 1

            add_sym <- function(comparison, statistic, value, p_value, reason = NULL) {
                if (!is.na(clean_num(p_value)) && clean_num(p_value) < .05)
                    symmetry_problem <<- TRUE

                key <- paste0("sym_", sym_i)
                add_table_row(
                    self$results$symmetry,
                    key,
                    list(
                        comparison = comparison,
                        statistic = statistic,
                        value = clean_num(value),
                        p = clean_num(p_value),
                        pSig = p_sig(p_value)
                    )
                )
                if (!is.null(reason) && is.na(clean_num(p_value)))
                    tryCatch(
                        self$results$symmetry$addFootnote(col = "p", note = reason, rowKey = key),
                        error = function(e) invisible(NULL)
                    )

                symmetry_texts <<- c(
                    symmetry_texts,
                    interpret_symmetry(comparison, p_value, length(d))
                )

                sym_i <<- sym_i + 1
            }

            for (nm in names(all_diffs)) {
                d <- all_diffs[[nm]]
                d <- d[!is.na(d)]

                # The manual skewness arithmetic below does not throw on a
                # degenerate input - too few differences or a zero standard
                # deviation just propagate to a NaN/NA z and p (0/0), not an
                # error - so a result is only accepted when p is actually
                # finite, matching the same non-throwing "soft failure"
                # gotcha found in timeCheck's tseries calls.
                # ES: la aritmética manual de asimetría de abajo no lanza
                # error ante una entrada degenerada - muy pocas diferencias o
                # una desviación estándar cero simplemente se propagan a un z
                # y p NaN/NA (0/0), no un error - así que un resultado solo
                # se acepta cuando p es realmente finito, el mismo "fallo
                # blando" sin lanzar error encontrado en las llamadas a
                # tseries de timeCheck.
                sk <- tryCatch({
                    m <- mean(d)
                    ss <- stats::sd(d)
                    skew <- mean((d - m)^3) / ss^3
                    z <- skew / sqrt(6 / length(d))
                    p <- 2 * stats::pnorm(abs(z), lower.tail = FALSE)
                    list(value = z, p = p)
                }, error = function(e) NULL)

                if (!is.null(sk) && is.finite(sk$p)) {
                    add_sym(nm, .("Skewness z"), sk$value, sk$p)
                } else {
                    sk_reason <- if (length(d) < 2) .("Could not be computed - fewer than 2 valid differences.") else .("Could not be computed - the differences have no variation (they are constant).")
                    add_sym(nm, .("Skewness z"), NA_real_, NA_real_, reason = sk_reason)
                }
            }

            self$results$symmetryGuide$setContent(html_block(
            .("Brief guide"),
            .al_html_list(c(
                .("Symmetry of differences is important for the Wilcoxon signed-rank test."),
                .("p >= .05 is compatible with approximate symmetry."),
                .("p < .05 suggests significant asymmetry in the differences."),
                .("If there is strong asymmetry, consider the sign test.")
            )),
            raw = TRUE
        ))

            self$results$symmetryInterpretation$setContent(html_block(
            .("Applied Interpretation"),
            block96(paste(
                paste(symmetry_texts, collapse = "\n"),
                .("Why it matters: symmetry of the differences is the key requirement behind the Wilcoxon signed-rank test, which assumes the distribution of differences is symmetric around the (unknown) median. If that assumption fails, the test can still run, but what it is really testing shifts from \"are medians different\" to a vaguer statement about distributions, making the result harder to interpret in plain terms."),
                .("Common error: treating symmetry and normality as the same thing. This test only checks whether skewness is close to zero; a distribution can be symmetric and still not normal (e.g., too flat or too peaked), or slightly asymmetric yet close enough to normal for practical purposes."),
                .("Sample-size caveat: skewness-based tests have limited power with small samples (they may miss real asymmetry) and can flag trivial asymmetry as significant with very large samples."),
                .("If asymmetry is strong, prefer the sign test over Wilcoxon signed-rank, since the sign test does not require symmetry of the differences."),
                sep = "\n\n"
            ))
        ))

            invisible(NULL)
        },

        .checkSphericity = function(., clean_num, p_sig, interpret_sphericity, add_table_row, block96, html_block, measures, k, dat2, n_used, sphericity_problem) {
            sp_i <- 1
            mauchly_p_value <- NA_real_

            add_spher <- function(diagnostic, statistic, value, df, p_value, reason = NULL) {
                if (!is.na(clean_num(p_value)) && clean_num(p_value) < .05)
                    sphericity_problem <<- TRUE

                key <- paste0("sph_", sp_i)
                add_table_row(
                    self$results$sphericity,
                    key,
                    list(
                        diagnostic = diagnostic,
                        statistic = statistic,
                        value = clean_num(value),
                        df = ifelse(is.na(clean_num(df)), NA_integer_, as.integer(df)),
                        p = if (is.na(clean_num(p_value))) "" else clean_num(p_value),
                        pSig = p_sig(p_value)
                    )
                )
                if (!is.null(reason) && is.na(clean_num(value)))
                    tryCatch(
                        self$results$sphericity$addFootnote(col = "value", note = reason, rowKey = key),
                        error = function(e) invisible(NULL)
                    )

                sp_i <<- sp_i + 1
            }

            if (k < 3) {
                add_spher(.("Not applicable"), .("Two measurements"), NA_real_, NA_integer_, NA_real_)
            } else {
                sph <- tryCatch({
                    Y <- as.matrix(dat2[, measures, drop = FALSE])
                    S <- stats::cov(Y, use = "complete.obs")

                    # Mauchly's test needs orthonormal contrasts: the Helmert
                    # columns are orthogonal but have different lengths, which
                    # made W about 0.75 for k = 3 even under perfect sphericity.
                    # ES: La prueba de Mauchly necesita contrastes ortonormales:
                    # las columnas de Helmert son ortogonales pero de distinta
                    # longitud, lo que daba W de 0.75 para k = 3 aun con
                    # esfericidad perfecta.
                    H <- stats::contr.helmert(k)
                    H <- sweep(H, 2, sqrt(colSums(H^2)), "/")
                    C <- t(H)
                    S_c <- C %*% S %*% t(C)

                    p_dim <- k - 1
                    eig <- eigen(S_c, symmetric = TRUE)$values
                    eig <- pmax(eig, .Machine$double.eps)

                    W <- prod(eig) / ((mean(eig))^p_dim)

                    df <- (p_dim * (p_dim + 1) / 2) - 1
                    # Bartlett-type correction, as in stats::mauchly.test().
                    # ES: Corrección tipo Bartlett, como en stats::mauchly.test().
                    rho <- 1 - (2 * p_dim^2 + p_dim + 2) / (6 * p_dim * (n_used - 1))
                    chi <- -(n_used - 1) * rho * log(W)
                    p <- stats::pchisq(chi, df = df, lower.tail = FALSE)

                    gg <- (sum(eig)^2) / (p_dim * sum(eig^2))
                    hf <- ((n_used * p_dim * gg) - 2) /
                        (p_dim * (n_used - 1 - p_dim * gg))
                    hf <- min(1, max(gg, hf))
                    lb <- 1 / p_dim

                    list(W = W, chi = chi, df = df, p = p,
                         gg = gg, hf = hf, lb = lb)
                }, error = function(e) NULL)

                if (!is.null(sph)) {
                    mauchly_p_value <- sph$p
                    add_spher(.("Approximate Mauchly"), "W", sph$W, sph$df, sph$p)
                    add_spher("Greenhouse-Geisser epsilon", "epsilon",
                              sph$gg, NA_integer_, NA_real_)
                    add_spher("Huynh-Feldt epsilon", "epsilon",
                              sph$hf, NA_integer_, NA_real_)
                    add_spher("Lower-bound epsilon", "epsilon",
                              sph$lb, NA_integer_, NA_real_)
                } else {
                    sph_reason <- if (n_used <= k) jmvcore::format(.("Could not be computed - the covariance matrix of the {k} measurements needs more than {k} complete cases (there are {nUsed})."), k = k, nUsed = n_used) else .("Could not be computed for these measurements.")
                    add_spher(.("Approximate Mauchly"), "W", NA_real_, NA_integer_, NA_real_, reason = sph_reason)
                    add_spher("Greenhouse-Geisser epsilon", "epsilon",
                              NA_real_, NA_integer_, NA_real_, reason = sph_reason)
                    add_spher("Huynh-Feldt epsilon", "epsilon",
                              NA_real_, NA_integer_, NA_real_, reason = sph_reason)
                    add_spher("Lower-bound epsilon", "epsilon",
                              NA_real_, NA_integer_, NA_real_, reason = sph_reason)
                }
            }

            sphericity_text <- interpret_sphericity(mauchly_p_value, n_used, k)

            self$results$sphericityGuide$setContent(html_block(
            .("Brief guide"),
            .al_html_list(c(
                .("Sphericity applies only with three or more related measurements."),
                .("p >= .05 is compatible with approximate sphericity."),
                .("p < .05 suggests a significant deviation from sphericity."),
                .("If it fails, consider GG/HF corrections, Friedman, or mixed models.")
            )),
            raw = TRUE
        ))

            self$results$sphericityInterpretation$setContent(html_block(
            .("Applied Interpretation"),
            block96(paste(
                sphericity_text,
                .("Why it matters: repeated-measures ANOVA assumes the variances of the differences between every pair of measurements are equal (sphericity). When this fails, the F-test's degrees of freedom are effectively smaller than assumed, so the uncorrected test rejects the null hypothesis more often than it should, even when there is no real effect."),
                .("Common error: assuming that a significant Mauchly test means repeated-measures ANOVA cannot be used at all. In practice, it means the uncorrected F-test is likely too liberal; Greenhouse-Geisser or Huynh-Feldt corrections adjust the degrees of freedom precisely to compensate for this."),
                .("Sample-size caveat: Mauchly's test is sensitive to non-normality and can be unreliable with small samples; with very large samples it may flag small, practically unimportant violations of sphericity as significant."),
                .("If sphericity is doubtful, use the Greenhouse-Geisser or Huynh-Feldt corrected p-values in the \"Sphericity and Corrections\" table, switch to Friedman's non-parametric test, or use a mixed model that does not require this assumption."),
                sep = "\n\n"
            ))
        ))

            sphericity_problem
        },

        .fillCorrelations = function(lang, ., p_sig, block96, html_block, measures, dat2, n_used) {
            # Correlation matrices (Pearson and dCor, APA 7 format) + copent discordance.
            # ES: Matrices de correlación (Pearson y dCor, formato APA 7) + discordancia con copent.

            self$results$correlationMatrixGuide$setContent(html_block(
                .("Quick guide"),
                block96(paste(
                    .("These two tables show the intercorrelation structure of the measured variables, each in APA 7 format (lower triangle, numbered variables). This is directly relevant to a related-samples design: strong or weak correlations among the measures affect the power and interpretation of within-subject comparisons."),
                    .("The first reports conventional Pearson correlation (linear association only); the second reports distance correlation (dCor, Szekely et al., 2007), which detects linear and non-linear association alike."),
                    sep = "\n\n"
                ))
            ))

            {
                # dcor_stat()/dcor_pvalue(): equivalent to every other
                # module's version (regCheck/anovaCheck/logCheck),
                # consolidated in shared-helpers.R (.al_dcor_stat/
                # .al_dcor_test), same pattern already used for copentTest
                # below. Fixed B=199/seed=20260704 preserved unchanged. The
                # shared version's denom guard (!is.finite(denom)) is
                # marginally more defensive than this module's previous
                # is.na(denom) check (also catches an infinite
                # denominator, not just NaN) - no change for any realistic
                # finite input.
                # ES: equivalentes a la versión de los demás módulos
                # (regCheck/anovaCheck/logCheck), consolidadas en
                # shared-helpers.R (.al_dcor_stat/.al_dcor_test), mismo
                # patrón ya usado para copentTest más abajo. B=199/
                # semilla=20260704 fijos, preservados sin cambio. La
                # guarda de denominador compartida (!is.finite(denom)) es
                # marginalmente más defensiva que la anterior is.na(denom)
                # de este módulo (también detecta un denominador
                # infinito, no solo NaN) - sin cambio para ninguna entrada
                # finita realista.
                dcor_stat <- .al_dcor_stat
                dcor_pvalue <- function(x, y) .al_dcor_test(x, y)$p

                # copentTest(): byte-identical in every module that has it,
                # consolidated in shared-helpers.R (.al_copent_test).
                # ES: idéntica en todos los módulos que la usan, consolidada
                # en shared-helpers.R.
                copentTest <- .al_copent_test

                # fmtR()/apaCell(): identical in every module that has them,
                # consolidated in shared-helpers.R (.al_fmt_r/.al_apa_cell).
                # ES: idénticas en todos los módulos que las usan,
                # consolidadas en shared-helpers.R.
                fmtR <- .al_fmt_r
                apaCell <- .al_apa_cell

                pearsonTable <- self$results$pearsonMatrixTable
                pearsonTable$deleteRows()
                dcorTable <- self$results$dcorMatrixTable
                dcorTable$deleteRows()

                matVars <- measures
                k <- length(matVars)
                pairResults <- list()

                if (k >= 2) {
                    for (i in seq_len(k)) {
                        for (j in seq_len(k)) {
                            if (j >= i) next()
                            # Let jamovi stop the permutation tests when an option changes.
                            # ES: Permite que jamovi detenga las permutaciones si cambia una opción.
                            private$.checkpoint(flush = FALSE)
                            v1 <- matVars[i]; v2 <- matVars[j]
                            x <- dat2[[v1]]; y <- dat2[[v2]]
                            ct <- tryCatch(stats::cor.test(x, y, method = "pearson"), error = function(e) NULL)
                            dcv <- tryCatch(dcor_stat(x, y), error = function(e) NA_real_)
                            dcp <- tryCatch(dcor_pvalue(x, y), error = function(e) NA_real_)
                            ceRes <- tryCatch(copentTest(x, y), error = function(e) NULL)

                            pairResults[[paste(v1, v2, sep = "|")]] <- list(
                                v1 = v1, v2 = v2,
                                pearsonR = if (!is.null(ct)) unname(ct$estimate) else NA_real_,
                                pearsonP = if (!is.null(ct)) ct$p.value else NA_real_,
                                dcor = dcv, dcorP = dcp,
                                ce = if (!is.null(ceRes)) ceRes$ce else NA_real_,
                                ceP = if (!is.null(ceRes)) ceRes$p else NA_real_
                            )
                        }
                    }

                    for (i in seq_len(k)) {
                        rowVar <- matVars[i]
                        pearsonVals <- list(var = sprintf("%d. %s", i, rowVar))
                        pearsonSyms <- list(); dcorSyms <- list()
                        dcorVals <- list(var = sprintf("%d. %s", i, rowVar))
                        for (j in seq_len(k)) {
                            colName <- paste0("c", j)
                            if (j > i) {
                                pearsonVals[[colName]] <- ""
                                dcorVals[[colName]] <- ""
                            } else if (j == i) {
                                pearsonVals[[colName]] <- "\u2014"
                                dcorVals[[colName]] <- "\u2014"
                            } else {
                                pr <- pairResults[[paste(rowVar, matVars[j], sep = "|")]]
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

                    self$results$correlationMatrixNote$setContent(html_block(NULL,
                        c(
                            jmvcore::format(.("{nUsed} * p < .05, ** p < .01, *** p < .001"), nUsed = sprintf("N = %d.", n_used)),
                            .al_dcor_na_note(lang)
                        ),
                        paragraphs = FALSE
                    ))
                } else {
                    self$results$correlationMatrixNote$setContent(html_block(NULL,
                        .("Not applicable: fewer than two measured variables."),
                        paragraphs = FALSE
                    ))
                }

                self$results$correlationComparisonGuide$setContent(html_block(
                    .("Pearson / dCor / Copula Entropy Discordance Analysis"),
                    block96(paste(
                        .("Because Pearson's r only captures linear association while dCor captures both linear and non-linear association, a pair whose dCor is notably larger than its Pearson |r| is a signal (not proof) of a non-linear relationship."),
                        .("Pairs are flagged in the \"Pairs with a Notable Difference between Pearson and dCor\" table when the gap (dCor minus |Pearson r|) is greater than .10. The copula entropy (CE, copent()) result for the same pair is shown alongside as a second, distribution-free line of evidence."),
                        .al_permutation_note(lang, 199, 20260704),
                        sep = "\n\n"
                    ))
                ))

                compTable <- self$results$correlationComparisonTable
                compTable$deleteRows()
                gapThreshold <- 0.10
                flaggedPairs <- character(0)

                for (key in names(pairResults)) {
                    pr <- pairResults[[key]]
                    if (is.na(pr$pearsonR) || is.na(pr$dcor)) next()
                    gap <- pr$dcor - abs(pr$pearsonR)
                    if (gap <= gapThreshold) next()
                    flaggedPairs <- c(flaggedPairs, sprintf("%s-%s", pr$v1, pr$v2))
                    .al_add_row(compTable, key, values = list(
                        var1 = pr$v1, var2 = pr$v2,
                        pearson = pr$pearsonR, pearsonSig = .al_p_sig(pr$pearsonP),
                        dcor = pr$dcor, dcorSig = .al_p_sig(pr$dcorP),
                        gap = gap, ce = pr$ce, ceP = pr$ceP,
                        ceSig = p_sig(pr$ceP),
                        flag = .("Yes")
                    ))
                }

                if (length(flaggedPairs) == 0) {
                    self$results$correlationComparisonInterpretation$setContent(html_block(
                        .("Applied Interpretation"),
                        if (k < 2)
                            .("Not applicable: fewer than two measured variables.")
                        else
                            jmvcore::format(.("No pair shows a Pearson/dCor gap greater than {gapThreshold}; there is no indication of unmodeled non-linear association among the measured variables."), gapThreshold = sprintf("%.2f", gapThreshold)),
                        paragraphs = FALSE
                    ))
                } else {
                    self$results$correlationComparisonInterpretation$setContent(html_block(
                        .("Applied Interpretation"),
                        jmvcore::format(.("{flaggedPairs} pair(s) show a Pearson/dCor gap greater than {gapThreshold}: {flaggedPairs2}. Inspect a scatterplot of each flagged pair; when copula entropy is also significant for a pair, this reinforces the suspicion of an unmodeled non-linear dependency."), flaggedPairs = sprintf("%d", length(flaggedPairs)), gapThreshold = sprintf("%.2f", gapThreshold), flaggedPairs2 = paste(flaggedPairs, collapse = ", ")),
                        paragraphs = FALSE
                    ))
                }
            }

            invisible(NULL)
        },

        .checkOutliers = function(., clean_num, add_table_row, block96, html_block, complete, all_diffs, outlier_problem) {
            out_i <- 1
            outlier_counts_by_comparison <- c()

            for (nm in names(all_diffs)) {
                d <- all_diffs[[nm]]
                q1 <- stats::quantile(d, .25, na.rm = TRUE)
                q3 <- stats::quantile(d, .75, na.rm = TRUE)
                iqr <- q3 - q1
                low <- q1 - 1.5 * iqr
                high <- q3 + 1.5 * iqr

                idx <- which(!is.na(d) & (d < low | d > high))
                outlier_counts_by_comparison[nm] <- length(idx)

                if (length(idx) > 0)
                    outlier_problem <- TRUE

                for (ii in idx) {
                    add_table_row(
                        self$results$outliers,
                        paste0("out_", out_i),
                        list(
                            case = .al_case_ids(self$data, complete)[ii],
                            comparison = nm,
                            difference = clean_num(d[ii]),
                            criterion = jmvcore::format(.("Outside {round}"), round = sprintf("[%s, %s]", round(low, 4), round(high, 4)))
                        )
                    )

                    out_i <- out_i + 1
                }
            }

            if (out_i == 1) {
                add_table_row(
                    self$results$outliers,
                    "out_none",
                    list(
                        case = NA_integer_,
                        comparison = .("No flagged cases"),
                        difference = NA_real_,
                        criterion = .("No differences outside 1.5*IQR were detected")
                    )
                )
            }

            self$results$outliersGuide$setContent(html_block(
            .("Brief guide"),
            .al_html_list(c(
                .("Outliers are reviewed on paired differences."),
                .("The IQR rule is used: outside Q1 - 1.5*IQR or Q3 + 1.5*IQR."),
                .("A flagged case should not be removed automatically."),
                .("Review the value and justify any decision.")
            )),
            raw = TRUE
        ))

            n_comparisons_total <- length(all_diffs)
            n_outliers_total <- sum(outlier_counts_by_comparison, na.rm = TRUE)
            comparisons_with_outliers <- names(outlier_counts_by_comparison)[outlier_counts_by_comparison > 0]
            n_comparisons_with_outliers <- length(comparisons_with_outliers)

            outliers_finding_text <- if (n_outliers_total == 0) {
                jmvcore::format(.("Across {nComparisonsTotal} paired comparison(s), the IQR rule flagged no outlier differences."), nComparisonsTotal = n_comparisons_total)
            } else {
                comparisons_desc <- paste0(
                    comparisons_with_outliers, " (", outlier_counts_by_comparison[comparisons_with_outliers], ")",
                    collapse = ", "
                )
                jmvcore::format(.("Across {nComparisonsTotal} paired comparison(s), the IQR rule flagged {nOutliersTotal} difference value(s) as outliers, concentrated in {nComparisonsWithOutliers} comparison(s): {comparisonsDesc}."), nComparisonsTotal = n_comparisons_total, nOutliersTotal = n_outliers_total, nComparisonsWithOutliers = n_comparisons_with_outliers, comparisonsDesc = comparisons_desc)
            }

            self$results$outliersInterpretation$setContent(html_block(
                .("Applied Interpretation"),
                block96(paste(
                    outliers_finding_text,
                    .("Why it matters: in a paired design, a case with an unusually large or small difference pulls the mean difference and can inflate its standard deviation, weakening a paired t-test. It also contributes disproportionately to the rank sum in Wilcoxon signed-rank, so its influence does not disappear simply by switching to a non-parametric test."),
                    .("Common error: automatically removing every flagged pair. First check whether the value reflects a data entry error, a genuine and substantively meaningful change for that person, or measurement noise, and compare the conclusion with and without the flagged case(s) before deciding."),
                    .("Sample-size nuance: with a small number of pairs, the IQR rule's Q1/Q3 estimates are themselves imprecise, so a case can be flagged mainly because the quartiles are unstable rather than because the difference is truly extreme."),
                    sep = "\n\n"
                ))
            ))

            outlier_problem
        },

        .fillMethods = function(., add_table_row, block96, html_block, k, normality_problem, sphericity_problem, outlier_problem) {
            self$results$methodGuide$setContent(html_block(
            .("Brief guide"),
            .al_html_list(c(
                .("The suggested test depends on the number of measurements and assumptions."),
                .("Two measurements: paired t-test, Wilcoxon signed-rank, or sign test."),
                .("Three or more measurements: RM-ANOVA, corrections, Friedman, or mixed model."),
                .("The decision should combine evidence, design, and research question.")
            )),
            raw = TRUE
        ))

            method_i <- 1
        method_when_texts <- character()

            add_method <- function(design, evidence, suggestion, when) {
                add_table_row(
                    self$results$methodOptions,
                    paste0("meth_", method_i),
                    list(
                        design = design,
                        evidence = evidence,
                        suggestion = suggestion
                    )
                )
                            method_when_texts <<- c(method_when_texts, paste0(suggestion, ": ", when))
method_i <<- method_i + 1
            }

            recommendation_parts <- character()

            if (k == 2) {

                if (!normality_problem && !outlier_problem) {
                    add_method(
                        .("Two paired measurements"),
                        .("Approximately normal differences and no severe outliers."),
                        .("Paired t-test"),
                        .("Use when the mean of the differences is the central parameter.")
                    )

                    recommendation_parts <- c(
                        recommendation_parts,
                        .("For two related measurements, the available evidence is compatible with a parametric paired comparison if the question focuses on the mean of the differences.")
                    )
                } else {
                    recommendation_parts <- c(
                        recommendation_parts,
                        .("For two related measurements, review the robustness of the comparison because there are signs of doubtful normality or outliers in the differences.")
                    )
                }

                add_method(
                    .("Two paired measurements"),
                    .("Doubtful normality, small sample, or ordinal differences."),
                    "Wilcoxon signed-rank",
                    .("Use if the distribution of differences is approximately symmetric.")
                )

                add_method(
                    .("Two paired measurements"),
                    .("Marked asymmetry or presence of relevant outliers."),
                    .("Sign test"),
                    .("Use if you only want to evaluate the direction of change.")
                )

                if (normality_problem) {
                    recommendation_parts <- c(
                        recommendation_parts,
                        .("The normality of the differences showed at least one significant signal; review the Q-Q plot and observed distribution before deciding.")
                    )
                }

                if (outlier_problem) {
                    recommendation_parts <- c(
                        recommendation_parts,
                        .("Outliers were detected in the differences; they should not be removed automatically, but they should be reviewed and documented.")
                    )
                }

            } else {

                if (!normality_problem && !sphericity_problem && !outlier_problem) {
                    add_method(
                        .("Three or more measurements"),
                        .("Acceptable normality/residuals, compatible sphericity, and no relevant outliers."),
                        .("Repeated-measures ANOVA"),
                        .("Use when the design is complete and the measurements are comparable.")
                    )

                    recommendation_parts <- c(
                        recommendation_parts,
                        .("For three or more related measurements, the overall evidence is compatible with repeated-measures ANOVA without special correction.")
                    )
                }

                if (sphericity_problem) {
                    add_method(
                        .("Three or more measurements"),
                        .("Mauchly significant or doubtful sphericity."),
                        .("RM-ANOVA with GG/HF correction"),
                        .("Use Greenhouse-Geisser or Huynh-Feldt corrections if the parametric approach is retained.")
                    )

                    recommendation_parts <- c(
                        recommendation_parts,
                        .("The sphericity test was significant; interpreting repeated-measures ANOVA without correction is not recommended.")
                    )
                } else {
                    add_method(
                        .("Three or more measurements"),
                        .("Compatible sphericity according to the available diagnostic evidence."),
                        .("Repeated-measures ANOVA"),
                        .("Use if normality, outliers, and the substantive design are also acceptable.")
                    )
                }

                if (normality_problem || outlier_problem) {
                    add_method(
                        .("Three or more measurements"),
                        .("Doubtful normality, ordinal scale, outliers, or concern about robustness."),
                        "Friedman",
                        .("Use as a nonparametric alternative if robustness of assumptions is a central concern.")
                    )
                } else {
                    add_method(
                        .("Three or more measurements"),
                        .("Main assumptions are reasonable, but a robust nonparametric alternative is desired."),
                        "Friedman",
                        .("Use if the scale, distribution, or substantive question favors ranks over means.")
                    )
                }

                add_method(
                    .("Three or more measurements"),
                    .("Missing data, complex structure, covariates, or interest in random effects."),
                    .("Mixed model"),
                    .("Use when you need flexibility for incomplete cases, covariates, or complex longitudinal structure.")
                )

                if (normality_problem) {
                    recommendation_parts <- c(
                        recommendation_parts,
                        .("Normality showed at least one significant signal; use Q-Q plots, the observed curve, and outliers to evaluate robustness.")
                    )
                }

                if (outlier_problem) {
                    recommendation_parts <- c(
                        recommendation_parts,
                        .("Outliers were detected in the differences; review those cases before supporting a definitive decision.")
                    )
                }

                if (!normality_problem && !sphericity_problem && !outlier_problem) {
                    recommendation_parts <- c(
                        recommendation_parts,
                        .("No relevant signals for normality, sphericity, or outliers were detected according to the applied criteria.")
                    )
                }
            }

            if (length(recommendation_parts) == 0) {
                recommendation <- .("Interpret the results considering design, assumptions, sample size, and research question.")
            } else {
                recommendation <- paste(recommendation_parts, collapse = " ")
            }

        if (length(method_when_texts) > 0) {
            self$results$methodWhen$setContent(html_block(
                NULL,
                .al_html_list(method_when_texts),
                raw = TRUE
            ))
        } else {
            self$results$methodWhen$setContent("")
        }

self$results$notes$setContent(html_block(
            .("Notes and recommendation"),
            block96(
                jmvcore::format(.("Suggested decision: {recommendation}"), recommendation = recommendation),
                .("Significance codes: * p < .05, ** p < .01, *** p < .001.")
            )
        ))

            invisible(NULL)
        },

        .emptyRelatedPlot = function(message) {
            graphics::plot.new()
            graphics::par(mar = c(1, 1, 1, 1))
            graphics::text(
                x = 0.5,
                y = 0.55,
                labels = message,
                cex = 0.95
            )
            graphics::text(
                x = 0.5,
                y = 0.40,
                labels = "AssumptionsLab",
                cex = 0.80
            )
        },


        # Plot theme/palette migrated to jamovi's native ggtheme/theme
        # mechanism - see logcheck.b.R's .plotColors()/.plotSeriesColors()
        # (the pilot for this change, 2026-09-17) for the full rationale.
        # .plotColors(theme) derives base/accent colors from jamovi's own
        # theme (its plain $color/$fill list) instead of a local plotStyle
        # option that duplicated jamovi's Theme setting. .plotSeriesColors()
        # returns NULL for the default "follow jamovi's theme" choice (the
        # profile/difference plots then apply no manual scale_fill_manual,
        # letting ggtheme's own embedded discrete fill scale color the
        # measurements/comparisons), and the Okabe-Ito/viridis set
        # otherwise - still via the shared .al_plot_series_palette()
        # (shared-helpers.R), the same function every other migrated module
        # uses for this override.
        # ES: Tema/paleta de gráficos migrado al mecanismo nativo
        # ggtheme/theme de jamovi - ver .plotColors()/.plotSeriesColors()
        # de logcheck.b.R (el piloto de este cambio, 2026-09-17) para el
        # razonamiento completo. .plotColors(theme) deriva colores
        # base/acento del propio tema de jamovi (su lista simple
        # $color/$fill) en vez de una opción local plotStyle que duplicaba
        # el ajuste de Tema de jamovi. .plotSeriesColors() devuelve NULL
        # para la opción por defecto "seguir el tema de jamovi" (los
        # gráficos de perfil/diferencias entonces no aplican ningún
        # scale_fill_manual manual, dejando que la escala discreta de
        # relleno embebida en ggtheme coloree las mediciones/comparaciones),
        # y el conjunto Okabe-Ito/viridis en caso contrario - todavía vía
        # la función compartida .al_plot_series_palette() (shared-
        # helpers.R), la misma que usa cada otro módulo migrado para esta
        # opción.
        .plotColors = function(theme) {
            base_color <- if (!is.null(theme$color) && length(theme$color) >= 1) theme$color[1] else "#333333"
            accent_color <- if (!is.null(theme$color) && length(theme$color) >= 2) theme$color[2] else "#2C7FB8"
            accent_fill <- if (!is.null(theme$fill) && length(theme$fill) >= 2) theme$fill[2] else "#A6CEE3"

            list(
                point = base_color, line = base_color, ref = "gray50",
                alert = accent_color, smooth = accent_color, fill = accent_fill,
                grid = "grey90"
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

        .plotProfile = function(image, ggtheme, theme, ...) {
            . <- .al_lang(self$options)$tr
            if (!isTRUE(self$options$showProfilePlot))
                return()

            st <- image$state


            if (is.null(st) || NROW(st) == 0) {
                private$.emptyRelatedPlot(
                    paste(
                        .("No complete cases are available for the selected measurements."),
                        .("The profile plot cannot be built."),
                        sep = "\n"
                    )
                )
                return()
            }

            needed <- c(
                "rowType", "case", "measure", "value", "n", "mean",
                "sd", "median", "ci_low", "ci_high", "label"
            )

            if (!all(needed %in% names(st))) {
                private$.emptyRelatedPlot(
                    paste(
                        .("The plot internal state does not contain the expected columns."),
                        .("Run the analysis again or check the Image result definition."),
                        sep = "\n"
                    )
                )
                return()
            }

            st$rowType <- as.character(st$rowType)
            st$measure <- as.character(st$measure)

            measures <- unique(st$measure[st$rowType == "summary"])

            if (length(measures) < 2)
                measures <- unique(st$measure)

            if (length(measures) < 2) {
                private$.emptyRelatedPlot(
                    paste(
                        .("Select at least two related measurements."),
                        .("The plot summarizes central tendency, dispersion, and change."),
                        sep = "\n"
                    )
                )
                return()
            }

            long_df <- st[st$rowType == "observation", , drop = FALSE]
            stats_df <- st[st$rowType == "summary", , drop = FALSE]

            num_cols <- c("case", "value", "n", "mean", "sd", "median", "ci_low", "ci_high")
            for (cc in intersect(num_cols, names(long_df)))
                long_df[[cc]] <- suppressWarnings(as.numeric(long_df[[cc]]))
            for (cc in intersect(num_cols, names(stats_df)))
                stats_df[[cc]] <- suppressWarnings(as.numeric(stats_df[[cc]]))

            long_df <- long_df[is.finite(long_df$value), , drop = FALSE]
            stats_df <- stats_df[is.finite(stats_df$mean), , drop = FALSE]

            long_df$measure <- factor(long_df$measure, levels = measures)
            stats_df$measure <- factor(stats_df$measure, levels = measures)

            if (NROW(long_df) == 0 || NROW(stats_df) == 0) {
                private$.emptyRelatedPlot(
                    paste(
                        .("No finite values were obtained to build the plot."),
                        .("Review the selected measurements."),
                        sep = "\n"
                    )
                )
                return()
            }

            pal <- private$.plotColors(theme)
            cat_pal <- private$.plotSeriesColors()
            if (!is.null(cat_pal)) {
                cat_pal <- rep_len(cat_pal, length(measures))
                names(cat_pal) <- as.character(measures)
            }

            case_id <- unique(long_df$case[is.finite(long_df$case)])
            n_cases <- length(case_id)

            max_cases_to_draw <- 120
            if (n_cases > max_cases_to_draw) {
                .al_local_seed(1234)
                keep_cases <- sort(sample(case_id, max_cases_to_draw))
                traj_note <- jmvcore::format(.("Showing {maxCasesToDraw} individual trajectories from {nCases} cases to preserve readability."), maxCasesToDraw = max_cases_to_draw, nCases = n_cases)
            } else {
                keep_cases <- case_id
                traj_note <- jmvcore::format(.("Individual trajectories are shown for the {nCases} complete cases."), nCases = n_cases)
            }

            long_draw <- long_df[long_df$case %in% keep_cases, , drop = FALSE]

            ranges <- vapply(measures, function(mm) {
                x <- long_df$value[as.character(long_df$measure) == mm]
                x <- x[is.finite(x)]
                if (length(x) == 0)
                    return(NA_real_)
                diff(range(x))
            }, numeric(1))

            finite_ranges <- ranges[is.finite(ranges) & ranges > 0]
            scale_note <- ""

            if (length(finite_ranges) >= 2) {
                ratio_ranges <- max(finite_ranges) / min(finite_ranges)
                if (is.finite(ratio_ranges) && ratio_ranges >= 4) {
                    scale_note <- .("Warning: the measurements appear to be on very different scales or ranges; compare the profile on the original scale with caution.")
                }
            }

            caption_parts <- c(
                .("Large points = mean; bars = 95% CI; diamond = median."),
                traj_note
            )

            if (nzchar(scale_note))
                caption_parts <- c(caption_parts, scale_note)

            caption_text <- paste(caption_parts, collapse = "\n")

            y_all <- c(
                long_df$value,
                stats_df$ci_low,
                stats_df$ci_high,
                stats_df$mean,
                stats_df$median
            )
            y_all <- y_all[is.finite(y_all)]

            if (length(y_all) == 0) {
                private$.emptyRelatedPlot(
                    paste(
                        .("No finite values were obtained to build the plot."),
                        .("Review the selected measurements."),
                        sep = "\n"
                    )
                )
                return()
            }

            y_span <- diff(range(y_all))
            if (!is.finite(y_span) || y_span <= 0)
                y_span <- max(abs(y_all), na.rm = TRUE) * 0.15 + 1

            stats_df$label_y <- ifelse(
                is.finite(stats_df$ci_high),
                stats_df$ci_high + 0.06 * y_span,
                stats_df$mean + 0.06 * y_span
            )

            p <- ggplot2::ggplot() +
                ggplot2::geom_line(
                    data = long_draw,
                    mapping = ggplot2::aes(x = measure, y = value, group = case),
                    color = pal$ref,
                    alpha = 0.12,
                    linewidth = 0.35
                ) +
                ggplot2::geom_point(
                    data = long_draw,
                    mapping = ggplot2::aes(x = measure, y = value),
                    color = pal$ref,
                    alpha = 0.12,
                    size = 1.1
                ) +
                ggplot2::geom_errorbar(
                    data = stats_df,
                    mapping = ggplot2::aes(x = measure, ymin = ci_low, ymax = ci_high),
                    width = 0.08,
                    linewidth = 0.75,
                    color = pal$line,
                    na.rm = TRUE
                ) +
                ggplot2::geom_line(
                    data = stats_df,
                    mapping = ggplot2::aes(x = measure, y = mean, group = 1),
                    color = pal$line,
                    linewidth = 1.05
                ) +
                ggplot2::geom_point(
                    data = stats_df,
                    mapping = ggplot2::aes(x = measure, y = mean, fill = measure),
                    shape = 21,
                    size = 3.8,
                    stroke = 1.0,
                    color = pal$line,
                    show.legend = FALSE
                ) +
                ggplot2::geom_point(
                    data = stats_df,
                    mapping = ggplot2::aes(x = measure, y = median),
                    shape = 23,
                    size = 2.8,
                    stroke = 0.9,
                    fill = "#FFFFFF",
                    color = pal$point
                ) +
                ggplot2::geom_label(
                    data = stats_df,
                    mapping = ggplot2::aes(x = measure, y = label_y, label = label),
                    vjust = 0,
                    size = 2.9,
                    lineheight = 1.00,
                    label.size = 0.20,
                    fill = "#FFFFFF",
                    color = pal$point
                ) +
                ggplot2::labs(
                    title = .("Profile of related measurements"),
                    subtitle = .("Pedagogical summary of central tendency, dispersion, and change across measurements"),
                    x = .("Measurement"),
                    y = .("Observed value"),
                    caption = caption_text
                ) +
                ggplot2::scale_y_continuous(
                    expand = ggplot2::expansion(mult = c(0.06, 0.40))
                ) +
                ggplot2::coord_cartesian(clip = "off") +
                ggtheme +
                ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", hjust = 0),
                    plot.subtitle = ggplot2::element_text(size = 10),
                    axis.title.x = ggplot2::element_text(face = "bold"),
                    axis.title.y = ggplot2::element_text(face = "bold"),
                    axis.text.x = ggplot2::element_text(face = "bold"),
                    panel.grid.minor = ggplot2::element_blank(),
                    panel.grid.major.x = ggplot2::element_blank(),
                    panel.grid.major.y = ggplot2::element_line(color = pal$grid),
                    plot.caption = ggplot2::element_text(hjust = 0, size = 9),
                    plot.margin = ggplot2::margin(12, 30, 16, 12)
                )

            # scale_fill_manual must be added AFTER ggtheme - ggtheme
            # carries its own discrete fill scale, and whichever scale is
            # added last wins for a given aesthetic (see logcheck.b.R's
            # .plotLinearity for the same ordering, and the fix commit that
            # caught this ordering mistake elsewhere in the suite).
            # ES: scale_fill_manual debe agregarse DESPUÉS de ggtheme -
            # ggtheme trae su propia escala discreta de relleno, y para una
            # misma estética gana la escala agregada al final (ver
            # .plotLinearity en logcheck.b.R para el mismo orden, y el
            # commit de corrección que detectó este error de orden en otra
            # parte de la suite).
            if (!is.null(cat_pal))
                p <- p + ggplot2::scale_fill_manual(values = cat_pal)

            print(p)
        },

        .plotDifferences = function(image, ggtheme, theme, ...) {
            . <- .al_lang(self$options)$tr
            if (!isTRUE(self$options$showDifferencePlots))
                return()

            st <- image$state


            if (is.null(st) || NROW(st) == 0) {
                private$.emptyRelatedPlot(
                    paste(
                        .("No valid paired differences are available to plot."),
                        .("Check that at least two numeric measurements with valid data exist."),
                        sep = "\n"
                    )
                )
                return()
            }

            needed <- c(
                "rowType", "comparison", "case", "difference", "n",
                "mean", "sd", "median", "q1", "q3", "min", "max", "label"
            )

            if (!all(needed %in% names(st))) {
                private$.emptyRelatedPlot(
                    paste(
                        .("The internal state of the difference plot does not contain the expected columns."),
                        .("Run the analysis again or check the Image result definition."),
                        sep = "\n"
                    )
                )
                return()
            }

            st$rowType <- as.character(st$rowType)
            st$comparison <- as.character(st$comparison)

            obs_df <- st[st$rowType == "observation", , drop = FALSE]
            stats_df <- st[st$rowType == "summary", , drop = FALSE]

            num_cols <- c("case", "difference", "n", "mean", "sd", "median", "q1", "q3", "min", "max")
            for (cc in intersect(num_cols, names(obs_df)))
                obs_df[[cc]] <- suppressWarnings(as.numeric(obs_df[[cc]]))
            for (cc in intersect(num_cols, names(stats_df)))
                stats_df[[cc]] <- suppressWarnings(as.numeric(stats_df[[cc]]))

            obs_df <- obs_df[is.finite(obs_df$difference), , drop = FALSE]
            stats_df <- stats_df[is.finite(stats_df$mean), , drop = FALSE]

            comparisons <- unique(stats_df$comparison)
            if (length(comparisons) == 0)
                comparisons <- unique(obs_df$comparison)

            if (length(comparisons) == 0 || NROW(obs_df) == 0) {
                private$.emptyRelatedPlot(
                    paste(
                        .("No finite differences were obtained to build the plot."),
                        .("Review the selected measurements."),
                        sep = "\n"
                    )
                )
                return()
            }

            obs_df$comparison <- factor(obs_df$comparison, levels = comparisons)
            stats_df$comparison <- factor(stats_df$comparison, levels = comparisons)

            pal <- private$.plotColors(theme)
            cat_pal <- private$.plotSeriesColors()
            if (!is.null(cat_pal)) {
                cat_pal <- rep_len(cat_pal, length(comparisons))
                names(cat_pal) <- as.character(comparisons)
            }

            y_all <- c(obs_df$difference, stats_df$min, stats_df$max, stats_df$mean, stats_df$median)
            y_all <- y_all[is.finite(y_all)]
            y_span <- diff(range(y_all))
            if (!is.finite(y_span) || y_span <= 0)
                y_span <- max(abs(y_all), na.rm = TRUE) * 0.15 + 1

            stats_df$label_y <- pmax(stats_df$mean, stats_df$median, stats_df$max, na.rm = TRUE) +
                0.05 * y_span

            caption_text <- paste(
                .("Each point represents one individual paired difference."),
                .("The horizontal line at 0 indicates no change."),
                .("Box = IQR; central line = median; large point = mean."),
                sep = "\n"
            )

            p <- ggplot2::ggplot(obs_df, ggplot2::aes(x = comparison, y = difference)) +
                ggplot2::geom_hline(
                    yintercept = 0,
                    linetype = "dashed",
                    linewidth = 0.55,
                    color = pal$ref
                ) +
                ggplot2::geom_boxplot(
                    mapping = ggplot2::aes(fill = comparison),
                    width = 0.38,
                    outlier.shape = NA,
                    color = pal$line,
                    linewidth = 0.65,
                    alpha = 0.75,
                    show.legend = FALSE
                ) +
                ggplot2::geom_jitter(
                    width = 0.10,
                    height = 0,
                    alpha = 0.28,
                    size = 1.3,
                    color = pal$ref
                ) +
                ggplot2::geom_point(
                    data = stats_df,
                    mapping = ggplot2::aes(x = comparison, y = mean),
                    inherit.aes = FALSE,
                    shape = 21,
                    size = 3.7,
                    stroke = 1.0,
                    fill = pal$fill,
                    color = pal$line
                ) +
                ggplot2::geom_point(
                    data = stats_df,
                    mapping = ggplot2::aes(x = comparison, y = median),
                    inherit.aes = FALSE,
                    shape = 23,
                    size = 2.8,
                    stroke = 0.9,
                    fill = "#FFFFFF",
                    color = pal$point
                ) +
                ggplot2::geom_label(
                    data = stats_df,
                    mapping = ggplot2::aes(x = comparison, y = label_y, label = label),
                    inherit.aes = FALSE,
                    vjust = 0,
                    size = 2.9,
                    lineheight = 1.00,
                    label.size = 0.20,
                    fill = "#FFFFFF",
                    color = pal$point
                ) +
                ggplot2::labs(
                    title = .("Distribution of paired differences"),
                    subtitle = .("Visual diagnostic of change within the same units"),
                    x = .("Comparison"),
                    y = .("Paired difference"),
                    caption = caption_text
                ) +
                ggplot2::scale_y_continuous(
                    expand = ggplot2::expansion(mult = c(0.08, 0.34))
                ) +
                ggplot2::coord_cartesian(clip = "off") +
                ggtheme +
                ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", hjust = 0),
                    plot.subtitle = ggplot2::element_text(size = 10),
                    axis.title.x = ggplot2::element_text(face = "bold"),
                    axis.title.y = ggplot2::element_text(face = "bold"),
                    axis.text.x = ggplot2::element_text(face = "bold", angle = 20, hjust = 1),
                    panel.grid.minor = ggplot2::element_blank(),
                    panel.grid.major.x = ggplot2::element_blank(),
                    panel.grid.major.y = ggplot2::element_line(color = pal$grid),
                    plot.caption = ggplot2::element_text(hjust = 0, size = 9),
                    plot.margin = ggplot2::margin(12, 30, 18, 12)
                )

            # scale_fill_manual must be added AFTER ggtheme - see the same
            # note in .plotProfile above.
            # ES: scale_fill_manual debe agregarse DESPUÉS de ggtheme - ver
            # la misma nota en .plotProfile arriba.
            if (!is.null(cat_pal))
                p <- p + ggplot2::scale_fill_manual(values = cat_pal)

            print(p)
        },

        .plotNormality = function(image, ggtheme, theme, ...) {
            . <- .al_lang(self$options)$tr
            if (!isTRUE(self$options$showNormalityPlots))
                return()

            st <- image$state


            if (is.null(st) || NROW(st) == 0) {
                private$.emptyRelatedPlot(paste(
                    .("No valid paired differences are available for the Q-Q plot."),
                    .("At least 3 valid differences and variability greater than zero are required."),
                    sep = "\n"
                ))
                return()
            }

            needed <- c("comparison", "value", "n", "mean", "sd")

            if (!all(needed %in% names(st))) {
                private$.emptyRelatedPlot(paste(
                    .("The Q-Q plot internal state does not contain the expected columns."),
                    .("Run the analysis again or check the Image result definition."),
                    sep = "\n"
                ))
                return()
            }

            st$comparison <- as.character(st$comparison)
            st$value <- suppressWarnings(as.numeric(st$value))
            st <- st[is.finite(st$value) & nzchar(st$comparison), , drop = FALSE]

            if (NROW(st) == 0) {
                private$.emptyRelatedPlot(.("No finite values are available to plot the Q-Q plot."))
                return()
            }

            ok <- vapply(
                split(st$value, st$comparison),
                function(x) length(x[is.finite(x)]) >= 3 && stats::sd(x[is.finite(x)]) > 0,
                logical(1)
            )

            keep <- names(ok)[ok]

            if (length(keep) == 0) {
                private$.emptyRelatedPlot(paste(
                    .("No plottable comparisons are available."),
                    .("Each comparison requires at least 3 valid differences and variance greater than zero."),
                    sep = "\n"
                ))
                return()
            }

            st <- st[st$comparison %in% keep, , drop = FALSE]
            st$comparison <- factor(st$comparison, levels = keep)

            pal <- private$.plotColors(theme)

            caption_text <- paste(
                .("Points close to the line suggest approximate normality."),
                .("Interpret the plot together with numerical tests, sample size, and outliers."),
                sep = "\n"
            )

            p <- ggplot2::ggplot(st, ggplot2::aes(sample = value)) +
                ggplot2::stat_qq(
                    color = pal$point,
                    alpha = 0.65,
                    size = 1.15
                ) +
                ggplot2::stat_qq_line(
                    color = pal$line,
                    linewidth = 0.75,
                    linetype = "dashed"
                ) +
                ggplot2::facet_wrap(
                    ggplot2::vars(comparison),
                    scales = "free",
                    ncol = if (length(keep) <= 2) 1 else 2
                ) +
                ggplot2::labs(
                    title = .("Q-Q plots of paired differences"),
                    subtitle = .("Visual diagnostic of normality by comparison"),
                    x = .("Theoretical normal quantiles"),
                    y = .("Observed quantiles"),
                    caption = caption_text
                ) +
                ggtheme +
                ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", hjust = 0),
                    plot.subtitle = ggplot2::element_text(size = 9.5),
                    strip.text = ggplot2::element_text(face = "bold", size = 8.6),
                    axis.title.x = ggplot2::element_text(face = "bold"),
                    axis.title.y = ggplot2::element_text(face = "bold"),
                    panel.grid.minor = ggplot2::element_blank(),
                    panel.grid.major = ggplot2::element_line(color = pal$grid),
                    plot.caption = ggplot2::element_text(hjust = 0, size = 8.5),
                    plot.margin = ggplot2::margin(10, 18, 14, 10)
                )

            print(p)
        },

        .plotNormalCurve = function(image, ggtheme, theme, ...) {
            . <- .al_lang(self$options)$tr
            if (!isTRUE(self$options$showNormalityPlots))
                return()

            st <- image$state


            if (is.null(st) || NROW(st) == 0) {
                private$.emptyRelatedPlot(paste(
                    .("No valid paired differences are available to compare with the theoretical normal curve."),
                    .("At least 3 valid differences and variability greater than zero are required."),
                    sep = "\n"
                ))
                return()
            }

            needed <- c("comparison", "value", "n", "mean", "sd")

            if (!all(needed %in% names(st))) {
                private$.emptyRelatedPlot(paste(
                    .("The normal-curve plot internal state does not contain the expected columns."),
                    .("Run the analysis again or check the Image result definition."),
                    sep = "\n"
                ))
                return()
            }

            st$comparison <- as.character(st$comparison)
            st$value <- suppressWarnings(as.numeric(st$value))
            st <- st[is.finite(st$value) & nzchar(st$comparison), , drop = FALSE]

            if (NROW(st) == 0) {
                private$.emptyRelatedPlot(.("No finite values are available to plot the distribution."))
                return()
            }

            split_values <- split(st$value, st$comparison)

            keep <- names(split_values)[vapply(
                split_values,
                function(x) length(x[is.finite(x)]) >= 3 && stats::sd(x[is.finite(x)]) > 0,
                logical(1)
            )]

            if (length(keep) == 0) {
                private$.emptyRelatedPlot(paste(
                    .("No plottable comparisons are available."),
                    .("Each comparison requires at least 3 valid differences and variance greater than zero."),
                    sep = "\n"
                ))
                return()
            }

            curve_rows <- list()
            row_id <- 1L

            for (nm in keep) {
                x <- split_values[[nm]]
                x <- x[is.finite(x)]

                den <- tryCatch(stats::density(x, na.rm = TRUE), error = function(e) NULL)

                if (!is.null(den)) {
                    curve_rows[[row_id]] <- data.frame(
                        comparison = nm,
                        x = as.numeric(den$x),
                        y = as.numeric(den$y),
                        curve = .("Observed density"),
                        stringsAsFactors = FALSE
                    )
                    row_id <- row_id + 1L
                }

                x_grid <- seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = 200)

                curve_rows[[row_id]] <- data.frame(
                    comparison = nm,
                    x = as.numeric(x_grid),
                    y = as.numeric(stats::dnorm(
                        x_grid,
                        mean = mean(x, na.rm = TRUE),
                        sd = stats::sd(x, na.rm = TRUE)
                    )),
                    curve = .("Theoretical normal"),
                    stringsAsFactors = FALSE
                )
                row_id <- row_id + 1L
            }

            if (length(curve_rows) == 0) {
                private$.emptyRelatedPlot(.("It was not possible to compute densities for plotting."))
                return()
            }

            curve_df <- do.call(rbind, curve_rows)
            curve_df$comparison <- factor(curve_df$comparison, levels = keep)
            curve_df$curve <- factor(curve_df$curve, levels = c(.("Observed density"), .("Theoretical normal")))

            pal <- private$.plotColors(theme)

            caption_text <- paste(
                .("The solid line shows the observed density."),
                .("The dashed line shows a theoretical normal curve with the same mean and SD."),
                .("Use this plot together with the Q-Q plot, numerical tests, and outliers."),
                sep = "\n"
            )

            p <- ggplot2::ggplot(
                curve_df,
                ggplot2::aes(x = x, y = y, linetype = curve)
            ) +
                ggplot2::geom_line(
                    color = pal$line,
                    linewidth = 0.85
                ) +
                ggplot2::facet_wrap(
                    ggplot2::vars(comparison),
                    scales = "free",
                    ncol = if (length(keep) <= 2) 1 else 2
                ) +
                ggplot2::scale_linetype_manual(
                    values = c("solid", "dashed")
                ) +
                ggplot2::labs(
                    title = .("Observed distribution vs theoretical normal curve"),
                    subtitle = .("Distribution-shape comparison by paired difference"),
                    x = .("Paired difference"),
                    y = .("Density"),
                    linetype = "",
                    caption = caption_text
                ) +
                ggtheme +
                ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", hjust = 0),
                    plot.subtitle = ggplot2::element_text(size = 9.5),
                    strip.text = ggplot2::element_text(face = "bold", size = 8.6),
                    axis.title.x = ggplot2::element_text(face = "bold"),
                    axis.title.y = ggplot2::element_text(face = "bold"),
                    legend.position = "bottom",
                    panel.grid.minor = ggplot2::element_blank(),
                    panel.grid.major = ggplot2::element_line(color = pal$grid),
                    plot.caption = ggplot2::element_text(hjust = 0, size = 8.5),
                    plot.margin = ggplot2::margin(10, 18, 14, 10)
                )

            print(p)
        }
    )
)
