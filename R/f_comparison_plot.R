## |
## |  rpact: Confirmatory Adaptive Clinical Trial Design and Analysis
## |  This file is part of the rpact R package.
## |
## |  RPACT - Statistical Tools for Drug Development
## |
## |  Authors: Gernot Wassmer, PhD, and Friedrich Pahlke, PhD
## |  SPDX-FileCopyrightText: RPACT GmbH, Germany <info@rpact.com>
## |  SPDX-License-Identifier: LGPL-3.0-only
## |
## |  Licensed under the GNU Lesser General Public License, version 3.
## |  License text: https://www.gnu.org/licenses/lgpl-3.0.html
## |
## |  Package documentation: https://www.rpact.org
## |  Resources and customer portal: https://connect.rpact.app
## |  Consulting and services: https://www.rpact.com
## |  Contact: info@rpact.com
## |

.getComparisonPlotInput <- function(data, objects = NULL) {
    harmonizeColumnNames <- TRUE
    if (inherits(data, "TrialComparisonSummary")) {
        harmonizeColumnNames <- .getComparisonSummaryHarmonization(data)
        data <- data$object
    }
    isComparison <- inherits(data, "TrialComparison")
    if (isComparison) {
        objects <- data$getObjects()
        data <- as.data.frame(data, harmonizeColumnNames = harmonizeColumnNames)
    }
    return(list(data = data, objects = objects, isComparison = isComparison,
        harmonizeColumnNames = harmonizeColumnNames))
}

.getComparisonPlotIntermediateData <- function(input, xAxis, yAxis, grouping) {
    objects <- input$objects
    data <- input$data
    x <- data[[xAxis]]
    if (!input$isComparison || length(objects) != 2L ||
            !all(vapply(objects, inherits, logical(1), "TrialDesignPlan")) ||
            !is.numeric(x) || !all(is.finite(x)) ||
            xAxis %in% c("groups", "maxNumberOfSubjects", "maxNumberOfEvents") ||
            length(unique(x)) != 2L || "component" %in% names(data)) {
        return("Two comparable plans with distinct values of one continuous input are required.")
    }
    coordinates <- .getComparisonCoordinateNames(data)
    if (!all(grouping %in% setdiff(coordinates, c(xAxis, yAxis)))) {
        return("The selected category or group is not a shared curve coordinate.")
    }

    generatorName <- .getGeneratorFunctionName(objects[[1L]])
    if (!identical(generatorName, .getGeneratorFunctionName(objects[[2L]]))) {
        return("The plans use different planning functions.")
    }
    generator <- get(generatorName, envir = asNamespace("rpact"), inherits = FALSE)
    parameters <- .getComparisonPlanParameters(generator, generatorName)
    if (!xAxis %in% parameters) {
        return("The x-axis column is not an input of the planning function.")
    }
    endpointValues <- vapply(objects, function(object) {
        value <- object[[xAxis]]
        if (!is.numeric(value) || length(value) != 1L ||
                !(object$isUserDefinedParameter(xAxis) || object$isDefaultParameter(xAxis))) {
            return(NA_real_)
        }
        return(as.double(value))
    }, numeric(1))
    if (anyNA(endpointValues) || !setequal(endpointValues, x) ||
            !setequal(data$objectNumber, seq_along(objects)) ||
            !all(x == endpointValues[data$objectNumber])) {
        return("Each plan must provide exactly one distinct x-axis input value.")
    }

    # Compare constructor inputs and design settings before attempting any fits.
    inputs <- lapply(objects, function(object) {
        arguments <- .getComparisonPlanInputs(object, parameters)
        arguments[xAxis] <- NULL
        return(arguments[sort(names(arguments))])
    })
    designs <- lapply(objects, function(object) {
        design <- object$.design
        fields <- sort(design$.getInputParameters())
        return(list(class = class(design), inputs = stats::setNames(lapply(fields, function(field) {
            return(design[[field]])
        }), fields)))
    })
    if (!isTRUE(all.equal(inputs[[1L]], inputs[[2L]], tolerance = 0)) ||
            !isTRUE(all.equal(designs[[1L]], designs[[2L]], tolerance = 0))) {
        return("The plans differ in their design or in inputs other than the x-axis parameter.")
    }

    endpoints <- .recalculateComparisonPlans(objects[1L], stats::setNames(list(endpointValues), xAxis),
        "plot.TrialComparison", includeMaster = FALSE)
    names(endpoints) <- names(objects)
    endpointData <- as.data.frame(getComparison(objects = endpoints),
        harmonizeColumnNames = input$harmonizeColumnNames)
    columns <- unique(c(coordinates, xAxis, yAxis))
    if (!all(columns %in% names(endpointData))) {
        return("Recalculating the original plans did not reproduce the selected columns.")
    }
    endpointData <- endpointData[columns]
    originalData <- data[columns]
    rownames(endpointData) <- rownames(originalData) <- NULL
    if (!isTRUE(all.equal(endpointData, originalData))) {
        return("Recalculating the original plans did not reproduce their plotted values.")
    }

    grid <- .getVariedParameterVector(sort(endpointValues), xAxis)
    interior <- grid[grid > min(endpointValues) & grid < max(endpointValues)]
    if (length(unique(interior)) != C_VARIED_PARAMETER_SEQUENCE_LENGTH_DEFAULT - 1L) {
        return("The interval cannot represent the requested grid of distinct values.")
    }
    intermediatePlans <- .recalculateComparisonPlans(objects[1L], stats::setNames(list(interior), xAxis),
        "plot.TrialComparison", includeMaster = FALSE)
    calculated <- as.data.frame(getComparison(objects = c(endpoints, intermediatePlans)),
        harmonizeColumnNames = input$harmonizeColumnNames)
    values <- c(endpointValues, interior)
    if (!all(names(data) %in% names(calculated)) ||
            !identical(coordinates, .getComparisonCoordinateNames(calculated)) ||
            !setequal(calculated$objectNumber, seq_along(values))) {
        return("The intermediate plans did not reproduce the original curve coordinates and columns.")
    }

    # Each grid value must provide the same uniquely identified curves.
    curves <- split(calculated, calculated$objectNumber)
    reference <- curves[[1L]][coordinates]
    rownames(reference) <- NULL
    sameCurves <- vapply(seq_along(values), function(i) {
        rows <- curves[[i]]
        keys <- rows[coordinates]
        rownames(keys) <- NULL
        uniqueKeys <- if (length(coordinates)) {
            !anyDuplicated(keys)
        } else {
            nrow(rows) == 1L
        }
        return(uniqueKeys && identical(keys, reference) && all(rows[[xAxis]] == values[i]) &&
            all(vapply(rows[yAxis], function(column) {
                return(is.numeric(column) && all(is.finite(column)))
            }, logical(1))))
    }, logical(1))
    if (!all(sameCurves)) {
        return("The intermediate plans did not provide matching curves with finite results at every grid value.")
    }
    return(rbind(data, calculated[calculated$objectNumber > 2L, names(data), drop = FALSE]))
}

.comparisonPlotColumnArgument <- function(expression, environment) {
    if (is.symbol(expression) && !exists(as.character(expression), envir = environment, inherits = TRUE)) {
        return(as.character(expression))
    }
    if (is.call(expression) && identical(expression[[1L]], quote(c))) {
        values <- lapply(as.list(expression)[-1L], .comparisonPlotColumnArgument, environment = environment)
        return(do.call(c, values))
    }
    return(eval(expression, envir = environment))
}

.resolveComparisonPlotColumn <- function(value, data, objects) {
    columns <- names(data)
    if (value %in% columns) {
        return(value)
    }
    value <- trimws(value)
    if (value %in% columns) {
        return(value)
    }
    candidates <- getDictionaryKeyByValue(C_PARAMETER_NAMES, value)
    for (object in objects) {
        name <- getParameterName(object, value)
        candidates <- c(candidates, sub("^.*\\$", "", name[!is.na(name)]))
    }
    # Compare captions only for columns that are actually present in this export.
    for (column in columns) {
        captions <- c(.comparisonCaption(column), vapply(objects, function(object) {
            return(.comparisonCaption(column, object))
        }, character(1)))
        if (value %in% captions) {
            candidates <- c(candidates, column)
        }
    }
    present <- intersect(candidates, columns)
    if (length(present)) {
        return(present)
    }
    # Resolve absent source/target names through the existing harmonization map.
    # Exact existing columns always take precedence, including raw summary exports.
    candidates <- unique(c(value, candidates))
    for (object in objects) {
        mapping <- .getComparisonColumnMapping(object, hasInterimAnalyses = TRUE)
        targets <- unname(mapping[names(mapping) %in% candidates])
        sources <- names(mapping)[mapping %in% candidates]
        present <- c(present, intersect(c(targets, sources), columns))
    }
    return(unique(present))
}

.canConnectComparisonObjects <- function(data, objects, xAxis, xAxisExplicit = FALSE) {
    if (length(objects) < 2L || is.null(xAxis) ||
            !"objectNumber" %in% names(data) || !is.numeric(data[[xAxis]]) ||
            (!xAxisExplicit && .comparisonRole(objects, xAxis) != "Inputs and design settings")) {
        return(FALSE)
    }
    
    # Each object must contribute exactly one point at a distinct finite x.
    if (anyNA(data$objectNumber) || anyDuplicated(data$objectNumber) ||
            any(!is.finite(data[[xAxis]])) || anyDuplicated(data[[xAxis]])) {
        return(FALSE)
    }
    scope <- intersect(.comparisonScope, names(data))
    if (any(vapply(data[scope], function(values) {
        return(anyNA(values) || length(unique(values)) != 1L)
    }, logical(1)))) {
        return(FALSE)
    }
    if (xAxisExplicit) {
        return(TRUE)
    }
    
    varying <- getComparisonParameterNames(data,
        exclude = c("objectNumber", "objectName", "designNumber", xAxis)
    )
    roles <- vapply(varying, function(parameter) {
        return(.comparisonRole(objects, parameter))
    }, character(1))
    return(all(roles == "Results and derived parameters"))
}

.wrapComparisonPlotMessage <- function(text, width, prefix = "", continuation = prefix) {
    lines <- strwrap(text, width = max(1L, width - nchar(continuation)))
    if (!length(lines)) {
        return(character())
    }
    prefixes <- c(prefix, rep(continuation, length(lines) - 1L))
    return(paste0(prefixes, lines))
}

.formatComparisonPlotMessage <- function(issues, candidates) {
    if (!length(issues)) {
        return(NULL)
    }
    
    width <- max(40L, min(100L, getOption("width", 80L)))
    axisIssues <- vapply(issues, function(issue) {
        return(identical(issue$diagnosticId, "comparison.plot_axis_ambiguous"))
    }, logical(1))
    groupingIssues <- vapply(issues, function(issue) {
        return(issue$parameter %in% c("category", "group"))
    }, logical(1))
    groupingOptions <- function(limit) {
        if (!any(axisIssues) && !any(groupingIssues)) {
            return(character())
        }
        return(unlist(lapply(c("category", "group"), function(parameter) {
            available <- candidates[[parameter]]
            heading <- c("", paste0("Available for ", parameter, ":"))
            if (!length(available)) {
                return(c(heading, .wrapComparisonPlotMessage(
                    "No eligible columns with multiple levels are available.", width, "  ")))
            }
            columns <- utils::head(available, limit)
            remaining <- length(available) - length(columns)
            if (remaining > 0L) {
                columns <- c(columns, paste0("... and ", remaining, " more"))
            }
            return(c(heading,
                .wrapComparisonPlotMessage(paste(columns, collapse = ", "), width, "  ")))
        }), use.names = FALSE))
    }
    if (!any(axisIssues)) {
        paragraphs <- lapply(issues, function(issue) {
            return(.wrapComparisonPlotMessage(issue$message, width))
        })
        return(paste(c(unlist(paragraphs), groupingOptions(5L)), collapse = "\n"))
    }
    axes <- issues[axisIssues]
    parameters <- vapply(axes, `[[`, character(1), "parameter")
    buildMessage <- function(limit) {
        candidatesOmitted <- any(lengths(candidates[c("category", "group")]) > limit)
        lines <- c(.wrapComparisonPlotMessage("Cannot select plot axes unambiguously.", width),
            .wrapComparisonPlotMessage(paste0("Please specify ",
                paste(parameters, collapse = " and "), " explicitly."), width))
        for (issue in axes) {
            axisCandidates <- issue$context$candidates
            lines <- c(lines, "", paste0("Available for ", issue$parameter, ":"))
            if (!length(axisCandidates)) {
                lines <- c(lines, .wrapComparisonPlotMessage(
                    "No varying numeric columns are available.", width, "  "))
            }
            for (i in seq_len(min(length(axisCandidates), limit))) {
                caption <- issue$context$captions[i]
                label <- axisCandidates[i]
                if (!is.na(caption) && nzchar(caption) && caption != label) {
                    label <- paste0(label, ": ", .comparisonText(caption, 70L))
                }
                lines <- c(lines, .wrapComparisonPlotMessage(label, width, "  - ", "    "))
            }
            remaining <- length(axisCandidates) - limit
            if (remaining > 0L) {
                candidatesOmitted <- TRUE
                lines <- c(lines, paste0("  ... and ", remaining, " more."))
            }
        }

        otherIssues <- issues[!axisIssues]
        if (length(otherIssues)) {
            lines <- c(lines, "", "Other selection problems:")
            for (issue in utils::head(otherIssues, 5L)) {
                lines <- c(lines, .wrapComparisonPlotMessage(issue$message, width, "  - ", "    "))
            }
        }
        lines <- c(lines, groupingOptions(limit))
        if (candidatesOmitted) {
            lines <- c(lines, "", .wrapComparisonPlotMessage(
                "Use getComparisonPlotParameters(x) to see all candidates.", width))
        }
        example <- axes[[1L]]$context$example
        if (length(example) && nzchar(example) && !grepl("\n", example, fixed = TRUE)) {
            lines <- c(lines, "", .wrapComparisonPlotMessage(example, width))
        } else if (length(example) && nzchar(example)) {
            code <- paste0("  ", strsplit(example, "\n", fixed = TRUE)[[1L]])
            for (i in rev(seq_along(code))) {
                if (nchar(code[i]) > width && grepl(" = ", code[i], fixed = TRUE)) {
                    parts <- strsplit(code[i], " = ", fixed = TRUE)[[1L]]
                    code <- append(code[-i], c(paste0(parts[1L], " ="),
                        paste0("        ", paste(parts[-1L], collapse = " = "))), after = i - 1L)
                }
            }
            lines <- c(lines, "", "Example:", code)
        }

        return(paste(lines, collapse = "\n"))
    }
    
    # Leave room for the central error prefix and the default R error buffer.
    message <- buildMessage(5L)
    for (limit in 4:1) {
        if (nchar(message, type = "bytes") <= 850L) {
            break
        }
        message <- buildMessage(limit)
    }
    return(message)
}

.finishComparisonPlotParameters <- function(result, issues) {
    result$issues <- issues
    result["message"] <- list(.formatComparisonPlotMessage(issues, result$candidates))
    return(result)
}

.comparisonYAxisSettings <- function(data, parameters, yAxisSide = "auto") {
    issue <- function(message, parameter, value, diagnosticId, constraint, type = "argument", context = list()) {
        return(list(
            message = message, parameter = parameter, value = value,
            diagnosticId = diagnosticId, constraint = constraint, type = type, context = context
        ))
    }
    result <- list(side = NULL, transformation = NULL, ranges = NULL, issue = NULL)
    if (is.null(yAxisSide)) {
        yAxisSide <- "auto"
    }
    valid <- is.character(yAxisSide) && is.null(dim(yAxisSide)) && length(yAxisSide) > 0L && !anyNA(yAxisSide) &&
        all(yAxisSide %in% c("auto", "left", "right"))
    sideNames <- names(yAxisSide)
    if (valid && !is.null(sideNames)) {
        valid <- !anyNA(sideNames) && all(nzchar(sideNames)) && !anyDuplicated(sideNames) &&
            all(sideNames %in% parameters)
    } else if (valid) {
        valid <- length(yAxisSide) %in% c(1L, length(parameters))
    }
    if (!valid) {
        result$issue <- issue("'yAxisSide' must assign auto, left, or right to the selected y parameters",
            "yAxisSide", yAxisSide, "comparison.plot_y_axis_side_invalid",
            "one side for all parameters, one per parameter in order, or a named subset of selected y parameters",
            context = list(yAxis = parameters, allowedValues = c("auto", "left", "right"))
        )
        return(result)
    }
    requested <- stats::setNames(rep("auto", length(parameters)), parameters)
    if (is.null(sideNames)) {
        requested[] <- rep(yAxisSide, length.out = length(parameters))
    } else {
        requested[sideNames] <- yAxisSide
    }
    magnitudes <- vapply(data[parameters], function(values) {
        finite <- values[is.finite(values)]
        if (!length(finite)) {
            return(0)
        }
        return(max(abs(finite)))
    }, numeric(1))
    suggested <- stats::setNames(rep("left", length(parameters)), parameters)
    positive <- sort(unique(magnitudes[magnitudes > 0]))
    if (length(positive) > 1L) {
        gaps <- diff(log10(positive))
        split <- which.max(gaps)
        # A one-order-of-magnitude gap separates scale groups. Keep the larger
        # scale on the left by default; close scales share a single axis.
        if (gaps[split] >= 1 - sqrt(.Machine$double.eps)) {
            suggested[magnitudes <= positive[split]] <- "right"
        }
    }
    specified <- requested != "auto"
    if (length(unique(suggested)) > 1L && any(specified) &&
            all(requested[specified] != suggested[specified])) {
        # An unambiguous explicit reversal also reverses the automatic group.
        suggested <- ifelse(suggested == "left", "right", "left")
    }
    suggested[specified] <- requested[specified]
    result$side <- suggested
    axisValues <- lapply(c("left", "right"), function(side) {
        values <- unlist(data[parameters[suggested == side]], use.names = FALSE)
        return(values[is.finite(values)])
    })
    names(axisValues) <- c("left", "right")
    ranges <- lapply(axisValues, function(values) {
        bounds <- range(c(0, values))
        if (!length(values) || diff(bounds) == 0) {
            return(c(0, 1))
        }
        return(bounds)
    })
    hasLeft <- any(suggested == "left")
    hasRight <- any(suggested == "right")
    for (side in names(axisValues)) {
        values <- axisValues[[side]]
        if (length(values) && all(values >= -sqrt(.Machine$double.eps) &
                values <= 1 + sqrt(.Machine$double.eps)) && max(values) >= 0.1) {
            ranges[[side]] <- c(0, 1)
        }
    }
    transformation <- list(scale = 1, offset = 0)
    if (hasLeft && hasRight) {
        transformation$scale <- diff(ranges$left) / diff(ranges$right)
        transformation$offset <- ranges$left[1L] - transformation$scale * ranges$right[1L]
        if (!is.finite(transformation$scale) || transformation$scale <= 0 || !is.finite(transformation$offset)) {
            result$issue <- issue("Cannot construct a finite invertible transformation between the y axes",
                "data", data[parameters], "comparison.plot_y_scaling_invalid",
                "finite axis ranges allowing a positive finite scale and finite offset",
                type = "data",
                context = list(yAxis = parameters, yAxisSide = suggested, ranges = ranges)
            )
            return(result)
        }
    }
    result$transformation <- transformation
    result$ranges <- list(left = if (hasLeft) {
        ranges$left
    } else {
        NULL
    }, right = if (hasRight) {
        ranges$right
    } else {
        NULL
    })
    return(result)
}

.comparisonYCaptions <- function(parameters, objects) {
    return(vapply(parameters, function(parameter) {
        captions <- vapply(objects, function(object) {
            .comparisonCaption(parameter, object, tableOutputEnabled = FALSE)
        }, character(1))
        .comparisonCaptionLabel(parameter, captions)
    }, character(1)))
}

.comparisonPlotYData <- function(data, parameters, captions, sides, transformation) {
    if (length(parameters) == 1L) {
        return(list(data = data, yColumn = parameters, parameterColumn = NULL, labels = NULL))
    }
    columns <- tail(make.unique(c(
        names(data), ".comparisonYParameter", ".comparisonYValue",
        ".comparisonYPlot", ".comparisonYAxis"
    )), 4L)
    names(columns) <- c("parameter", "value", "plot", "side")
    twoAxes <- length(unique(sides)) > 1L
    labels <- if (twoAxes) {
        paste0(captions, " (", sides, ")")
    } else {
        captions
    }
    labels <- make.unique(labels)
    frames <- lapply(seq_along(parameters), function(i) {
        frame <- data
        frame[[columns[["parameter"]]]] <- factor(rep(parameters[i], nrow(data)),
            levels = parameters, labels = labels
        )
        frame[[columns[["value"]]]] <- data[[parameters[i]]]
        frame[[columns[["plot"]]]] <- if (twoAxes && sides[i] == "right") {
            data[[parameters[i]]] * transformation$scale + transformation$offset
        } else {
            data[[parameters[i]]]
        }
        frame[[columns[["side"]]]] <- rep(sides[i], nrow(data))
        return(frame)
    })
    combined <- do.call(rbind, frames)
    rownames(combined) <- NULL
    return(list(
        data = combined, yColumn = columns[["plot"]],
        parameterColumn = columns[["parameter"]], labels = labels
    ))
}

#'
#' @title
#' Select Parameters for a Comparison Plot
#'
#' @description
#' Proposes axes and an object category without creating a plot. Selection
#' problems are returned as text so applications can display them before plotting.
#' The four column selectors accept technical names, dictionary captions, and
#' object-specific captions, as in [fetch()]. Unbound names may be supplied
#' without quotes; defined variables and expressions are evaluated normally.
#'
#' @param data A comparison data frame, a `TrialComparison`, or its summary.
#' @param xAxis,yAxis Optional explicit axis names or captions. `yAxis`
#'   may be a vector of distinct numeric columns. Automatic
#'   axes must be varying numeric columns. Every y column must be numeric;
#'   an explicitly selected x-axis may also be categorical.
#' @param ... Further arguments. Currently unused.
#' @param category Optional character vector of category column names.
#'   All selected columns jointly define the categories. NULL selects `objectName`,
#'   `objectNumber`, or `designNumber`, in that order, when it identifies multiple
#'   objects and is not selected as an axis or group. NA_character_ disables
#'   automatic categories, as does character(0). No category is needed for a single object.
#' @param group Optional explicit grouping column.
#' @param objects Optional original objects for role-aware selection when `data`
#'   is a data frame. A `TrialComparison` supplies its own objects automatically.
#' @param yAxisSide Axis assignment: "auto" (default), "left", or "right".
#'   Supply one value for all y parameters, a vector in their order, or a named
#'   vector assigning individual parameters. Unspecified named entries remain
#'   automatic. The same argument is accepted by [plot.TrialComparison()].
#'
#' @return A list containing `xAxis`, `yAxis`, `category`,
#'   `group`, `connectAcrossObjects`, `yAxisSide`, `yAxisTransformation`,
#'   `yAxisRanges`, `message`,
#'   `candidates`, and `issues`. `yAxisSide` is named by the selected parameters;
#'   the right-axis plotting transformation is `value * scale + offset` from
#'   `yAxisTransformation`. `yAxisRanges` contains the reference ranges used
#'   for scaling, not ggplot's expanded panel limits. Unresolved selections
#'   are NULL. `message` is NULL on success, otherwise summarizes selection
#'   problems. `candidates` lists eligible columns for each selection; `issues`
#'   contains diagnostic metadata used by [plot.TrialComparison()].
#'
#' @details
#' With original objects available, comparisons in which each object contributes
#' one point at a distinct finite numeric x value are connected across objects
#' when only that input varies and the object scope is shared. Automatic object
#' categories are omitted in this case and `connectAcrossObjects` is TRUE.
#' Explicit categories or groups retain their separate curves.
#' With an explicitly selected x axis, other inputs may also vary, provided
#' each object contributes one distinct finite x value and the object scope
#' (object type, endpoint and calculation target) is shared. These lines connect
#' planning situations rather than representing variation of only one input.
#'
#' Axis-selection messages use a short problem statement, separate candidate
#' lists with names and captions, and one example using eligible axes. Text wraps
#' to the console width (up to 100 characters). Candidate lists show at most five
#' entries per axis and may be shortened further to keep the message compact.
#' Full candidates and parameter descriptions remain available in `issues`.
#'
#' Explicit selections prevail. When original objects are available, inputs and
#' design settings are preferred for x and results for y, as in the comparison
#' plot method. Without original objects, only varying numeric columns determine
#' automatic axes. Identifiers are excluded, but stages remain eligible.
#' An omitted axis is selected only when exactly one eligible candidate remains.
#' Ambiguity, invalid column selections, and unsupported data structures are
#' returned without raising a selection error. A category may remain NULL without
#' an error when no object category is available or required. The data and the
#' original objects are not changed, and no ggplot2 installation is required.
#'
#' Automatic y-axis assignment uses the largest gap between finite nonzero
#' parameter magnitudes (maximum absolute values). A gap of at least a factor
#' of ten separates the smaller scale onto the right axis. Otherwise all
#' parameters share the left axis. Consistent explicit reversals also reverse
#' automatic assignments; explicit assignments always prevail. There are at
#' most two shared scales, with no separate normalization within either side.
#' Dual-axis reference ranges include zero. Probability-like ranges within
#' numerical tolerance of `[0, 1]`, with maximum at least 0.1, use `[0, 1]`. Smaller
#' magnitudes retain their observed range. Constant zero or entirely missing
#' ranges use `[0, 1]` to avoid a degenerate transformation.
#'
#' @examples
#' comparison <- getComparison(
#'     first = getDesignFixed(alpha = 0.025),
#'     second = getDesignFixed(alpha = 0.05)
#' )
#' selection <- getComparisonPlotParameters(comparison, yAxis = "criticalValues")
#' selection[c("xAxis", "yAxis", "category", "message")]
#'
#' @export
#'
getComparisonPlotParameters <- function(
        data,
        xAxis = NULL,
        yAxis = NULL,
        ...,
        category = NULL,
        group = NULL,
        objects = NULL,
        yAxisSide = "auto") {
    xAxis <- .comparisonPlotColumnArgument(substitute(xAxis), parent.frame())
    xAxisExplicit <- !is.null(xAxis)
    yAxis <- .comparisonPlotColumnArgument(substitute(yAxis), parent.frame())
    category <- .comparisonPlotColumnArgument(substitute(category), parent.frame())
    group <- .comparisonPlotColumnArgument(substitute(group), parent.frame())
    .warnInCaseOfUnknownArguments(functionName = "getComparisonPlotParameters", ...)
    input <- .getComparisonPlotInput(data, objects)
    data <- input$data
    objects <- input$objects
    result <- list(
        xAxis = xAxis, yAxis = yAxis,
        category = category, group = group,
        connectAcrossObjects = FALSE, yAxisSide = NULL, yAxisTransformation = NULL, yAxisRanges = NULL,
        message = NULL, candidates = list(
            xAxis = character(), yAxis = character(),
            category = character(), group = character()
        ), issues = list()
    )
    issues <- list()
    addIssue <- function(
            message,
            parameter,
            value = NULL,
            constraint,
            diagnosticId,
            context = list(),
            type = "argument",
            relatedParameter = NULL,
            relatedValue = NULL) {
        issues[[length(issues) + 1L]] <<- list(
            message = message, 
            parameter = parameter,
            value = value, 
            constraint = constraint, 
            diagnosticId = diagnosticId,
            context = context, 
            type = type, 
            relatedParameter = relatedParameter, 
            relatedValue = relatedValue
        )
    }
    if (!is.data.frame(data) || !nrow(data) || anyNA(names(data)) ||
            any(!nzchar(names(data))) || anyDuplicated(names(data))) {
        addIssue("Cannot select plot parameters: 'data' must be a non-empty data.frame with unique column names",
            parameter = "data",
            value = data,
            constraint = "a data.frame with at least one row and unique non-empty column names",
            diagnosticId = "comparison.plot_data_invalid",
            type = "data"
        )
        return(.finishComparisonPlotParameters(result, issues))
    }
    supported <- vapply(data, function(column) {
        is.atomic(column) && is.null(dim(column))
    }, logical(1))
    if (!all(supported)) {
        addIssue("Comparison columns must be one-dimensional atomic vectors",
            parameter = "data",
            value = data[!supported],
            "one-dimensional atomic columns",
            diagnosticId = "comparison.parameter_column_unsupported",
            context = list(columns = names(data)[!supported]), type = "data"
        )
        return(.finishComparisonPlotParameters(result, issues))
    }
    if (!is.null(objects) && (!is.list(objects) || is.data.frame(objects) ||
            !all(vapply(objects, .isComparisonObject, logical(1))))) {
        addIssue("'objects' must be a list of original comparison objects",
            parameter = "objects",
            objects,
            "a list of designs, design characteristics, plans, or simulation results",
            diagnosticId = "comparison.plot_objects_invalid"
        )
        return(.finishComparisonPlotParameters(result, issues))
    }
    invalid <- stats::setNames(rep(FALSE, 4L), c("xAxis", "yAxis", "category", "group"))
    categoryDisabled <- is.character(category) &&
        (length(category) == 0L || (length(category) == 1L && is.na(category)))
    if (categoryDisabled) {
        result["category"] <- list(NULL)
    }
    for (parameter in names(invalid)) {
        value <- result[[parameter]]
        if (is.null(value)) {
            next
        }

        originalValue <- value
        if (is.character(value) && is.null(dim(value)) && length(value) && !anyNA(value) && all(nzchar(value))) {
            resolved <- lapply(value, .resolveComparisonPlotColumn, data = data, objects = objects)
            ambiguous <- lengths(resolved) > 1L
            if (any(ambiguous)) {
                matches <- vapply(which(ambiguous), function(i) {
                    return(paste0("'", value[i], "' matches ", paste(resolved[[i]], collapse = ", ")))
                }, character(1))
                addIssue(paste0("Ambiguous column selection for '", parameter, "': ",
                    paste(matches, collapse = "; ")),
                    parameter = parameter, value = originalValue,
                    constraint = "each parameter name or caption must identify exactly one available column",
                    diagnosticId = "comparison.plot_column_ambiguous",
                    context = list(matchingColumns = stats::setNames(resolved[ambiguous], value[ambiguous]),
                        availableColumns = names(data)))
                result[parameter] <- list(NULL)
                invalid[parameter] <- TRUE
                next
            }
            for (i in seq_along(value)) {
                if (length(resolved[[i]]) == 1L) {
                    value[i] <- resolved[[i]]
                }
            }
            result[[parameter]] <- value
        }
        multipleAllowed <- parameter %in% c("category", "yAxis")
        valid <- is.character(value) && is.null(dim(value)) && length(value) > 0L && !anyNA(value) &&
            all(nzchar(value)) && all(value %in% names(data)) &&
            (multipleAllowed || length(value) == 1L)
        if (valid && multipleAllowed) {
            valid <- !anyDuplicated(value)
        }
        if (!valid) {
            constraint <- if (multipleAllowed) {
                "one or more distinct non-missing column names from data"
            } else {
                "one non-missing column name from data"
            }
            addIssue(paste0("Invalid column selection for '", parameter, "' (", .arrayToString(value, maxLength = 5), ")"),
                parameter = parameter,
                value = originalValue,
                constraint = constraint,
                diagnosticId = "comparison.plot_column_invalid",
                context = list(availableColumns = names(data), invalidColumns = if (is.character(value)) {
                    setdiff(value, names(data))
                } else {
                    character()
                })
            )
            result[parameter] <- list(NULL)
            invalid[parameter] <- TRUE
        }
    }
    if (!is.null(result$yAxis)) {
        nonNumeric <- result$yAxis[!vapply(data[result$yAxis], is.numeric, logical(1))]
        for (parameter in nonNumeric) {
            addIssue("The y-axis column must be numeric",
                parameter = parameter,
                value = data[[parameter]],
                constraint = "every selected y-axis column must be numeric",
                diagnosticId = "comparison.plot_y_column_not_numeric",
                type = "data",
                relatedParameter = "yAxis",
                relatedValue = parameter
            )
        }
        if (length(nonNumeric)) {
            result["yAxis"] <- list(NULL)
            invalid["yAxis"] <- TRUE
        }
    }
    available <- getComparisonParameterNames(data,
        type = "continuous",
        exclude = c("objectNumber", "designNumber", "situation", "componentIndex",
            grep("^componentDimension[0-9]+$", names(data), value = TRUE))
    )
    available <- available[vapply(data[available], is.numeric, logical(1))]
    roles <- stats::setNames(rep("", length(available)), available)
    if (length(objects)) {
        roles <- vapply(available, function(parameter) {
            .comparisonRole(objects, parameter)
        }, character(1))
    }
    for (parameter in c("xAxis", "yAxis")) {
        other <- if (parameter == "xAxis") {
            result$yAxis
        } else {
            result$xAxis
        }
        candidates <- setdiff(available, other)
        preferredRole <- if (parameter == "xAxis") {
            "Inputs and design settings"
        } else {
            "Results and derived parameters"
        }
        preferred <- candidates[roles[candidates] == preferredRole]
        if (length(preferred)) {
            candidates <- preferred
        }
        if (parameter == "xAxis" && length(candidates) > 1L && "objectNumber" %in% names(data)) {
            withinObject <- vapply(candidates, function(name) {
                return(any(vapply(split(data[[name]], data$objectNumber), function(values) {
                    return(length(unique(values[!is.na(values)])) > 1L)
                }, logical(1))))
            }, logical(1))
            if (any(withinObject)) {
                candidates <- candidates[withinObject]
            }
        }
        result$candidates[[parameter]] <- candidates
        if (!is.null(result[[parameter]]) || invalid[parameter]) {
            next
        }
        if (length(candidates) == 1L) {
            result[parameter] <- list(candidates[[1L]])
            next
        }
        info <- .getComparisonParameterInfo(data[candidates])
        descriptions <- getComparisonParameterDescriptions(info)
        addIssue(
            paste0(
                "Cannot select '", parameter, "' unambiguously. Candidates: ",
                paste(utils::head(.comparisonText(descriptions, 85L), 8L), collapse = "; "),
                if (length(candidates) > 8L) {
                    "; ..."
                } else {
                    ""
                }, "."
            ),
            parameter = parameter,
            constraint = "supply an axis name when there is not exactly one candidate",
            type = "missingArgument",
            diagnosticId = "comparison.plot_axis_ambiguous",
            context = list(candidates = candidates, descriptions = descriptions,
                captions = vapply(candidates, function(candidate) {
                    return(.comparisonCaptionLabel(candidate, vapply(objects, function(object) {
                        return(.comparisonCaption(candidate, object))
                    }, character(1))))
                }, character(1)))
        )
    }
    exampleX <- if (!is.null(result$xAxis)) {
        result$xAxis
    } else {
        utils::head(setdiff(result$candidates$xAxis, result$yAxis), 1L)
    }
    exampleY <- if (!is.null(result$yAxis)) {
        result$yAxis
    } else {
        utils::head(setdiff(result$candidates$yAxis, exampleX), 1L)
    }
    example <- if (length(exampleX) == 1L && length(exampleY) >= 1L) {
        yCode <- if (length(exampleY) == 1L) {
            encodeString(exampleY, quote = '"')
        } else {
            paste0("c(\n        ", paste(encodeString(exampleY, quote = '"'), collapse = ",\n        "), "\n    )")
        }
        paste0(
            if (input$isComparison) {
                "plot(x"
            } else {
                "getComparisonPlotParameters(data"
            }, ",\n    xAxis = ", encodeString(exampleX, quote = '"'),
            ",\n    yAxis = ", yCode, ")"
        )
    } else {
        "Choose numeric axis columns from the comparison data."
    }
    for (i in seq_along(issues)) {
        if (issues[[i]]$diagnosticId == "comparison.plot_axis_ambiguous") {
            issues[[i]]$context$example <- example
        }
    }
    identities <- setdiff(
        intersect(c("objectName", "objectNumber", "designNumber"), names(data)),
        c(result$xAxis, result$yAxis, result$group)
    )
    categories <- identities[vapply(data[identities], function(column) {
        !anyNA(column) && all(nzchar(trimws(as.character(column)))) && length(unique(column)) > 1L
    }, logical(1))]
    # Names must identify the same objects as the numeric identifier; otherwise
    # distinct objects could be merged into a single curve by repeated labels.
    objectIds <- intersect(c("objectNumber", "designNumber"), names(data))
    if ("objectName" %in% categories && length(objectIds)) {
        id <- objectIds[[1L]]
        pairs <- unique(data[c("objectName", id)])
        if (anyNA(pairs[[id]]) || anyDuplicated(pairs$objectName) || anyDuplicated(pairs[[id]])) {
            categories <- setdiff(categories, "objectName")
        }
    }
    groupColumns <- setdiff(names(data), c(result$xAxis, result$yAxis))
    categoryColumns <- setdiff(groupColumns, result$group)
    factorColumns <- categoryColumns[vapply(data[categoryColumns], function(column) {
        return(is.factor(column) || is.character(column) || is.logical(column))
    }, logical(1))]
    identityColumns <- intersect(names(data), c("objectName", "objectNumber", "designNumber"))
    categoryColumns <- unique(c(identityColumns, factorColumns))
    result$candidates$category <- categoryColumns[vapply(data[categoryColumns], function(column) {
        observed <- as.character(column[!is.na(column)])
        return(length(unique(observed[nzchar(trimws(observed))])) > 1L)
    }, logical(1))]
    if (input$isComparison) {
        groupColumns <- intersect(groupColumns, .getNonConstantComparisonColumns(data, objects))
    }
    result$candidates$group <- groupColumns[vapply(data[groupColumns], function(column) {
        return(length(unique(column)) > 1L)
    }, logical(1))]
    if (is.null(category) && !categoryDisabled && !invalid["category"] && length(categories)) {
        if (is.null(group) && !invalid["xAxis"] &&
                .canConnectComparisonObjects(data, objects, result$xAxis, xAxisExplicit)) {
            result$connectAcrossObjects <- TRUE
        } else {
            result["category"] <- list(categories[[1L]])
        }
    }
    if (!is.null(result$yAxis)) {
        axes <- .comparisonYAxisSettings(data, result$yAxis, yAxisSide)
        result["yAxisSide"] <- list(axes$side)
        result["yAxisTransformation"] <- list(axes$transformation)
        result["yAxisRanges"] <- list(axes$ranges)
        if (!is.null(axes$issue)) {
            issue <- axes$issue
            addIssue(issue$message,
                parameter = issue$parameter,
                value = issue$value,
                constraint = issue$constraint,
                diagnosticId = issue$diagnosticId,
                context = issue$context,
                type = issue$type
            )
        }
    }
    return(.finishComparisonPlotParameters(result, issues))
}

.stopComparisonPlotSelection <- function(selection, functionName) {
    issue <- selection$issues[[1L]]
    context <- issue$context
    context$selectionIssues <- selection$issues
    errorHelper <- if (identical(issue$type, "data")) {
        stopIllegalDataInput
    } else if (identical(issue$type, "missingArgument")) {
        stopMissingArgument
    } else {
        stopIllegalArgument
    }
    errorHelper(selection$message,
        functionName = functionName, parameter = issue$parameter,
        value = issue$value, constraint = issue$constraint, diagnosticId = issue$diagnosticId,
        relatedParameter = issue$relatedParameter, relatedValue = issue$relatedValue, context = context
    )
}

.comparisonInteraction <- function(data, columns, labelsEnabled = FALSE) {
    factors <- lapply(data[columns], function(column) {
        factor(column, exclude = NULL)
    })
    # Integer factor codes avoid collisions when category values contain the
    # separator. Missing values are explicit levels, so no rows lose their group.
    codes <- lapply(factors, as.integer)
    result <- do.call(interaction, c(unname(codes), list(drop = TRUE, lex.order = TRUE)))
    if (labelsEnabled) {
        positions <- match(levels(result), as.character(result))
        labels <- vapply(positions, function(position) {
            values <- vapply(factors, function(column) {
                as.character(column)[position]
            }, character(1))
            values[is.na(values)] <- "NA"
            paste(values, collapse = " / ")
        }, character(1))
        levels(result) <- make.unique(labels)
    }
    return(result)
}

#'
#' @title
#' Plot Comparison Data
#'
#' @description
#' Produces a ggplot object from unrounded comparison data.
#'
#' @param data A non-empty comparison data frame, a `TrialComparison`, or its summary.
#' @param xAxis,yAxis Optional axis columns, selected by
#'   [getComparisonPlotParameters()] when omitted. `yAxis` may be a vector
#'   of distinct numeric columns.
#' @param ... Reserved for future extensions.
#' @param group Optional grouping column, mapped to colour when categories
#'   are also present.
#' @param category Optional character vector of category columns. Multiple
#'   columns define their joint combinations. NULL selects categories automatically;
#'   NA_character_ or character(0) disables categories.
#' @param main Plot title. When omitted, generated from the original objects
#'   using the same title as print and summary. Supply NULL or NA to hide it.
#' @param xlab,ylab Axis labels. NA uses automatic parameter captions; NULL hides
#'   the label. `ylab` overrides the primary y-axis label, including a single
#'   right-positioned axis. A secondary y axis retains its automatic caption.
#' @param legendTitle Category/group legend title. When omitted, object identifiers
#'   use Design, Calculation, Simulation, or a combination derived from the original
#'   objects or comparison metadata. Other categories use their parameter captions.
#'   With multiple y parameters and no categories, the title is Parameter.
#'   Explicit titles, including NULL to hide titles, take precedence.
#' @param plotLineEnabled,plotPointsEnabled Whether to show lines and points.
#' @param intermediateValues Whether to recalculate 29 points between two input
#'   values. `NA` (default) does so when eligible, `FALSE` uses only the
#'   original points, and `TRUE` requires eligible curves.
#' @param pointBorder Point border style, as used by rpact plots.
#' @param discreteXAxis Whether numeric x ticks should use the observed values only.
#' @param mirrorModeEnabled Whether to use fill categories without a legend.
#' @param legendPosition Shared legend position. "auto" (default) uses the
#'   adaptive placement described below. Alternatively use rpact positions 1 (top left),
#'   2 (center left), 3 (bottom left), 4 (top right), 5 (center right),
#'   6 (bottom right), -1 (hidden), 0 (default position with square aspect),
#'   or a ggplot position name (none, left, right, bottom, top).
#' @param categoryLegendPosition,parameterLegendPosition Optional separate positions
#'   for category/group and y-parameter legends, using the same values as
#'   `legendPosition`. NULL inherits the shared setting. With both guides present,
#'   shared automatic positioning uses the adaptive layout described below.
#'   Explicit positions override this layout; two explicit inside positions may
#'   place the guides independently. A shared hidden legend remains hidden.
#' @param shinyOptimization Whether to use compact sizing for Shiny displays.
#' @param objects Optional original objects for role-aware selection with a data
#'   frame, as in [getComparisonPlotParameters()].
#' @inheritParams getComparisonPlotParameters
#'
#' @return A ggplot object, which can be customized with ggplot2 layers.
#'
#' @details
#' Selection is delegated to [getComparisonPlotParameters()]. If its `message`
#' is non-NULL, plotting raises an error using that text. Applications can call
#' the selector first to display choices and messages without creating a plot.
#' Multiple category columns are combined into a discrete colour (or fill when
#' an explicit group is present or mirror mode is enabled). Legend labels show
#' category values in the supplied column order, separated by ' / '. Every
#' observed combination remains distinct, including missing values and values
#' containing separators. Category columns must be distinct valid column names.
#' More than nine colour groups use a hue palette instead of the limited Set1
#' palette, so every combination receives a colour.
#' Categories and groups jointly identify lines. Without either,
#'   objectNumber (or designNumber) identifies separate objects, except for the
#'   single-point parameter series detected by [getComparisonPlotParameters()].
#'   With automatic x selection, those series connect objects that differ only
#'   in the x input. An explicit x axis also permits other varying inputs within
#'   the same object scope. Stages are
#'   separated unless used as an axis. Select categories explicitly to compare
#'   results across objects along a parameter axis.
#'
#' Multiple y parameters are drawn as separate series, identified by line type
#' and point shape. These styles cycle for larger selections and can be replaced
#' with ggplot2 scales. Categories and groups remain independent of the parameter
#' identity. All axis labels and parameter legends use the rpact parameter captions
#' with the original object context when available, falling back to technical
#' names for unknown parameters. This also applies to a single y parameter. With two
#' y axes, right-axis values are transformed onto the left plotting scale and
#' the right axis displays the exact inverse transformation, retaining original
#' units. Raw values and original columns remain in the long plot data; the
#' caller's data are not modified. Explicitly placing all parameters on the
#' right uses one primary axis on the right. Parameters assigned to the same
#' side always share that scale.
#'
#' Category/group guides with only one observed level are hidden without changing
#' the grouping of the lines. This applies to automatic and manual legend positions;
#' unused factor levels do not count, while a displayed missing-value level does.
#' Legends identifying multiple y parameters remain available independently.
#' Constant categories and groups do not occupy colour or fill aesthetics, so
#' multiple y parameters retain the colours used without a category or group.
#'
#' For multiple y parameters with informative category/group legends, `legendPosition = "auto"`
#' prefers horizontal category entries below the x-axis and a separate vertical
#' parameter legend automatically placed inside. Category entries wrap into rows
#' according to measured guide and panel dimensions. If the parameter legend
#' takes too much inside space or covers more data, the alternative layout places
#' it vertically below the panel and positions the category legend inside. Layout changes and label
#' wrapping precede font reductions, which are limited to ten percent. If neither
#' inside layout fits, both guides are placed below the panel. Very large legends
#' still require a larger graphics device or an explicit layout.
#' Explicit shared positions, such as "bottom", continue to apply to both guides
#' unless a separate position is supplied. With only one guide, the common rpact
#' positioning rules apply. Automatic inside placement scores points and line
#' segments in panel coordinates, including secondary-axis scaling. This is a
#' heuristic using the current device (seven inches square if none is open);
#' resizing or exporting to another size may require recreating the plot.
#'
#' Interactive converters must preserve the secondary-axis transformation.
#' A plain `plotly::ggplotly()` conversion may omit the right axis and display
#' transformed hover values. [getComparisonPlotParameters()] exposes the side
#' assignments and transformation for application-specific adapters.
#'
#' @examples
#' \dontrun{
#' data <- .getComparisonData(list(getDesignFixed(), getDesignGroupSequential()))
#' .plotComparison(data, "stages", "criticalValues", plotLineEnabled = FALSE)
#' .plotComparison(data, "stages", "criticalValues",
#'     category = c("objectType", "sided"), plotLineEnabled = FALSE
#' )
#' performance <- as.data.frame(getPowerAndAverageSampleNumber(
#'     getDesignGroupSequential(kMax = 3),
#'     nMax = 100
#' ))
#' .plotComparison(performance, "theta",
#'     c("averageSampleNumber", "overallEarlyStop", "calculatedPower"),
#'     yAxisSide = c(
#'         averageSampleNumber = "left",
#'         overallEarlyStop = "right", calculatedPower = "right"
#'     ),
#'     plotPointsEnabled = FALSE
#' )
#' .plotComparison(data, "stages", c("criticalValues", "stageLevels"),
#'     categoryLegendPosition = "auto", parameterLegendPosition = "bottom"
#' )
#' }
#'
#' @noRd
#'
.plotComparison <- function(
        data,
        xAxis = NULL,
        yAxis = NULL,
        ...,
        group = NULL,
        category = NULL,
        main = NULL,
        xlab = NA_character_,
        ylab = NA_character_,
        legendTitle = NULL,
        plotLineEnabled = TRUE,
        plotPointsEnabled = TRUE,
        pointBorder = 4,
        discreteXAxis = FALSE,
        mirrorModeEnabled = FALSE,
        legendPosition = "auto",
        shinyOptimization = FALSE,
        objects = NULL,
        yAxisSide = "auto",
        categoryLegendPosition = NULL,
        parameterLegendPosition = NULL,
        intermediateValues = NA) {
    xAxis <- .comparisonPlotColumnArgument(substitute(xAxis), parent.frame())
    yAxis <- .comparisonPlotColumnArgument(substitute(yAxis), parent.frame())
    category <- .comparisonPlotColumnArgument(substitute(category), parent.frame())
    group <- .comparisonPlotColumnArgument(substitute(group), parent.frame())
    .warnInCaseOfUnknownArguments(functionName = ".plotComparison", ...)
    .assertGgplotIsInstalled()
    for (parameter in c("main", "xlab", "ylab")) {
        value <- get(parameter)
        if (!is.null(value) && !identical(value, NA)) {
            .assertIsSingleCharacter(value, parameter, naAllowed = TRUE)
        }
    }
    .assertComparisonLegendPosition(categoryLegendPosition, "categoryLegendPosition")
    .assertComparisonLegendPosition(parameterLegendPosition, "parameterLegendPosition")
    .assertIsSingleLogical(intermediateValues, "intermediateValues", naAllowed = TRUE)
    categoryLegendPosition <- unname(categoryLegendPosition)
    parameterLegendPosition <- unname(parameterLegendPosition)
    for (name in c("plotLineEnabled", "plotPointsEnabled", "discreteXAxis", "shinyOptimization", "mirrorModeEnabled")) {
        .assertIsSingleLogical(get(name), name)
    }
    selection <- getComparisonPlotParameters(data, xAxis, yAxis,
        category = category, group = group, objects = objects,
        yAxisSide = yAxisSide
    )
    if (!is.null(selection$message)) {
        functionName <- if (inherits(data, c("TrialComparison", "TrialComparisonSummary"))) {
            "plot.TrialComparison"
        } else {
            ".plotComparison"
        }
        .stopComparisonPlotSelection(selection, functionName)
    }
    input <- .getComparisonPlotInput(data, objects)
    if (missing(main)) {
        main <- .toCapitalizedSingleCharacter(.getTrialComparisonTitle(input$objects))
    }
    data <- input$data
    xAxis <- selection$xAxis
    yAxis <- selection$yAxis
    pointX <- NULL
    intermediateWarnings <- character()
    if (is.na(intermediateValues) || intermediateValues) {
        explicitCategory <- !is.null(category)
        selectedCategory <- if (explicitCategory) {
            selection$category
        } else {
            NULL
        }
        expanded <- if (plotLineEnabled && !discreteXAxis) {
            tryCatch(withCallingHandlers(
                .getComparisonPlotIntermediateData(input, xAxis, yAxis, c(selectedCategory, selection$group)),
                rpact_numerical_issue_warning = function(condition) {
                    intermediateWarnings <<- unique(c(intermediateWarnings, conditionMessage(condition)))
                    invokeRestart("muffleWarning")
                }),
                error = conditionMessage, warning = conditionMessage)
        } else {
            "Intermediate values require lines and a continuous x axis."
        }
        if (is.data.frame(expanded)) {
            axes <- .comparisonYAxisSettings(expanded, yAxis, yAxisSide)
            if (is.null(axes$issue)) {
                pointX <- unique(data[[xAxis]])
                data <- expanded
                if (!explicitCategory) {
                    coordinates <- setdiff(.getComparisonCoordinateNames(data), c(xAxis, yAxis, selection$group))
                    selectedCategory <- coordinates[vapply(data[coordinates], function(column) {
                        return(length(unique(column[!is.na(column)])) > 1L)
                    }, logical(1))]
                }
                selection$category <- selectedCategory
                selection$connectAcrossObjects <- TRUE
                selection$yAxisTransformation <- axes$transformation
                selection$yAxisSide <- axes$side
            } else {
                expanded <- axes$issue$message
            }
        }
        if (isTRUE(intermediateValues) && !is.data.frame(expanded)) {
            stopIllegalArgument("Cannot calculate intermediate values. ", expanded,
                functionName = "plot.TrialComparison", parameter = "intermediateValues", value = intermediateValues,
                constraint = "a continuous comparison with two reproducible endpoints and matching curves",
                diagnosticId = "comparison.plot_intermediate_values_unavailable",
                context = list(reason = expanded, warnings = intermediateWarnings, xAxis = xAxis, yAxis = yAxis,
                    category = selectedCategory, group = selection$group)
            )
        }
        if (is.data.frame(expanded)) {
            intermediateWarnings <- character()
        }
    }
    category <- selection$category
    group <- selection$group
    if ("component" %in% names(data)) {
        components <- unique(stats::na.omit(data$component))
        selectedComponents <- intersect(components, vapply(c(xAxis, yAxis, category, group),
            .comparisonComponentDomain, character(1), columns = components))
        componentCoordinates <- c("component", "componentIndex",
            grep("^componentDimension[0-9]+$", names(data), value = TRUE))
        if (length(selectedComponents)) {
            data <- data[is.na(data$component) | data$component %in% selectedComponents, , drop = FALSE]
        } else {
            componentColumns <- names(data)[vapply(names(data), function(parameter) {
                return(.comparisonComponentDomain(parameter, components) %in% components)
            }, logical(1))]
            data <- unique(data[setdiff(names(data), c(componentColumns, componentCoordinates))])
        }
    }
    captions <- .comparisonYCaptions(yAxis, input$objects)
    sides <- selection$yAxisSide
    transformation <- selection$yAxisTransformation
    multipleY <- length(yAxis) > 1L
    twoAxes <- length(unique(sides)) > 1L
    plotSettings <- PlotSettings$new()

    if (shinyOptimization) {
        plotSettings$.pointBorderEnabled <- FALSE
        plotSettings$pointSize <- 2.2
        plotSettings$scalingFactor <- 0.85
    }

    categoryEnabled <- length(category) > 0L
    groupEnabled <- !is.null(group) && length(group) == 1 && !is.na(group)
    categoryColumn <- category
    if (length(category) > 1L) {
        categoryColumn <- tail(make.unique(c(names(data), ".comparisonCategory")), 1L)
        data[[categoryColumn]] <- .comparisonInteraction(data, category, labelsEnabled = TRUE)
    }
    # Constant categories still identify curves, but do not occupy colour or fill.
    categoryEnabled <- categoryEnabled && length(unique(data[[categoryColumn]])) > 1L
    groupEnabled <- groupEnabled && length(unique(data[[group]])) > 1L
    colourParameters <- if (groupEnabled) {
        group
    } else if (categoryEnabled) {
        category
    } else {
        NULL
    }
    if (missing(legendTitle)) {
        legendTitle <- .comparisonLegendTitle(data, input$objects, colourParameters)
    }
    fillLegendTitle <- .comparisonLegendTitle(data, input$objects, category)

    prepared <- .comparisonPlotYData(data, yAxis, captions, sides, transformation)
    data <- prepared$data
    yColumn <- prepared$yColumn
    parameterColumn <- prepared$parameterColumn
    groups <- c(category, group)
    if (!length(groups) && !isTRUE(selection$connectAcrossObjects)) {
        groups <- intersect(c("objectNumber", "designNumber"), names(data))[1L]
    }
    groups <- groups[!is.na(groups)]
    stages <- setdiff(.getComparisonCoordinateNames(data), c(xAxis, yAxis))
    groups <- unique(c(groups, stages, parameterColumn))
    if (length(groups)) {
        groupColumn <- tail(make.unique(c(names(data), ".comparisonGroup")), 1L)
        data[[groupColumn]] <- .comparisonInteraction(data, groups)
    }
    omittedLines <- 0L
    if (plotLineEnabled) {
        observed <- !is.na(data[[xAxis]]) & !is.na(data[[yColumn]])
        plotLineEnabled <- if (length(groups)) {
            anyDuplicated(data[[groupColumn]][observed]) > 0L
        } else {
            sum(observed) > 1L
        }
        if (!plotLineEnabled) {
            curveGroups <- if (length(groups)) {
                data[[groupColumn]]
            } else {
                rep.int(1L, length(observed))
            }
            omittedLines <- .countComparisonIncompleteLines(observed, curveGroups)
        }
    }

    if (categoryEnabled && groupEnabled) {
        p <- ggplot2::ggplot(
            data = data,
            mapping = ggplot2::aes(
                x = !!ggplot2::sym(xAxis),
                y = !!ggplot2::sym(yColumn),
                colour = factor(!!ggplot2::sym(group)),
                fill = factor(!!ggplot2::sym(categoryColumn))
            )
        )
    } else if (groupEnabled && !categoryEnabled) {
        p <- ggplot2::ggplot(data, ggplot2::aes(
            x = !!ggplot2::sym(xAxis), y = !!ggplot2::sym(yColumn),
            colour = factor(!!ggplot2::sym(group))
        ))
    } else if (categoryEnabled && mirrorModeEnabled) {
        p <- ggplot2::ggplot(
            data = data,
            mapping = ggplot2::aes(
                x = !!ggplot2::sym(xAxis),
                y = !!ggplot2::sym(yColumn),
                fill = factor(!!ggplot2::sym(categoryColumn))
            )
        )
    } else if (categoryEnabled) {
        p <- ggplot2::ggplot(
            data = data,
            mapping = ggplot2::aes(
                x = !!ggplot2::sym(xAxis),
                y = !!ggplot2::sym(yColumn),
                colour = factor(!!ggplot2::sym(categoryColumn))
            )
        )
    } else {
        p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = !!ggplot2::sym(xAxis), y = !!ggplot2::sym(yColumn)))
    }

    if (multipleY) {
        if (plotLineEnabled) {
            p <- p + ggplot2::aes(linetype = !!ggplot2::sym(parameterColumn))
        }
        if (plotPointsEnabled) {
            p <- p + ggplot2::aes(shape = !!ggplot2::sym(parameterColumn))
        }
        if (!categoryEnabled && !groupEnabled) {
            p <- p + ggplot2::aes(colour = !!ggplot2::sym(parameterColumn))
        }
        parameterLegendTitle <- if (categoryEnabled || groupEnabled) {
            "Parameter"
        } else {
            legendTitle
        }
        if (plotLineEnabled) {
            p <- p + ggplot2::scale_linetype_manual(
                name = parameterLegendTitle,
                values = stats::setNames(rep(c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash"),
                    length.out = length(prepared$labels)
                ), prepared$labels)
            )
        }
        if (plotPointsEnabled) {
            p <- p + ggplot2::scale_shape_manual(
                name = parameterLegendTitle,
                values = stats::setNames(rep(c(21, 22, 24, 23, 25), length.out = length(prepared$labels)), prepared$labels)
            )
        }
    }

    if (is.numeric(data[[xAxis]]) && grepl("situation|stage|objectNumber|kMax|sided", xAxis, ignore.case = TRUE)) {
        breaks <- sort(unique(round(na.omit(data[[xAxis]]))))
        p <- p + ggplot2::scale_x_continuous(breaks = breaks)
    }

    if (length(groups)) {
        p <- p + ggplot2::aes(group = !!ggplot2::sym(groupColumn))
    } else if (isTRUE(plotLineEnabled)) {
        p <- p + ggplot2::aes(group = 1L)
    }
    p <- plotSettings$setTheme(p)
    p <- plotSettings$hideGridLines(p)

    if (discreteXAxis && is.numeric(data[[xAxis]])) {
        p <- p + ggplot2::scale_x_continuous(breaks = sort(unique(data[[xAxis]])))
    }

    # set main title
    if (!is.null(main) && length(main) == 1 && !is.na(main)) {
        p <- plotSettings$setMainTitle(p, main)
    } else {
        p <- p + ggplot2::theme(plot.title = ggplot2::element_blank())
    }

    # set legend
    automaticLegend <- identical(legendPosition, "auto")
    if ((!categoryEnabled && !groupEnabled && !multipleY) || mirrorModeEnabled || (!is.na(legendPosition) && legendPosition == -1)) {
        p <- p + ggplot2::theme(legend.position = "none")
    } else {
        if (automaticLegend || is.numeric(legendPosition)) {
            p <- plotSettings$setLegendPosition(p, legendPosition, finalize = FALSE)
        } else {
            if (!legendPosition %in% c("none", "left", "right", "bottom", "top")) {
                stopIllegalArgument("Invalid legend position",
                    functionName = ".plotComparison", parameter = "legendPosition", value = legendPosition,
                    constraint = "one of none, left, right, bottom, top for a character legend position",
                    diagnosticId = "comparison.plot_legend_position_invalid",
                    context = list(allowedValues = c("none", "left", "right", "bottom", "top"))
                )
            }
            p <- p + ggplot2::theme(legend.position = legendPosition)
        }
        p <- plotSettings$setLegendBorder(p)
        p <- plotSettings$setLegendTitle(p, legendTitle)
        p <- plotSettings$setLegendLabelSize(p)
        if (categoryEnabled && groupEnabled) {
            p <- p + ggplot2::labs(fill = fillLegendTitle)
        }
    }

    pointData <- NULL
    if (!is.null(pointX)) {
        pointData <- data[data[[xAxis]] %in% pointX, , drop = FALSE]
    }
    p <- plotSettings$plotValues(p,
        plotLineEnabled = isTRUE(plotLineEnabled),
        plotPointsEnabled = isTRUE(plotPointsEnabled) && !multipleY,
        pointBorder = pointBorder,
        showPointLegend = !plotLineEnabled && (categoryEnabled || groupEnabled),
        pointData = pointData
    )
    if (multipleY && plotPointsEnabled) {
        if (pointBorder > 0 && plotSettings$.pointBorderEnabled) {
            p <- p + ggplot2::geom_point(
                data = pointData,
                colour = "white", fill = "white",
                size = plotSettings$scaleSize(plotSettings$pointSize, TRUE),
                stroke = pointBorder / 2.25, show.legend = FALSE
            )
        }
        if ((categoryEnabled && groupEnabled) || (categoryEnabled && mirrorModeEnabled)) {
            p <- p + ggplot2::geom_point(data = pointData,
                size = plotSettings$scaleSize(plotSettings$pointSize, TRUE), alpha = 1)
        } else {
            p <- p + ggplot2::geom_point(
                data = pointData,
                size = plotSettings$scaleSize(plotSettings$pointSize, TRUE),
                fill = "white", alpha = 1
            )
        }
    }

    # The render diagnostic counts missing values once for both point layers.
    # Retain the data so line gaps and values censored by scales can be detected.
    for (layer in p$layers) {
        layer$geom_params$na.rm <- TRUE
    }

    p <- plotSettings$setAxesAppearance(p)
    colourValues <- if (groupEnabled) {
        data[[group]]
    } else if (categoryEnabled && !mirrorModeEnabled) {
        data[[categoryColumn]]
    } else if (multipleY && !mirrorModeEnabled) {
        data[[parameterColumn]]
    } else {
        NULL
    }
    # Set1 supports at most nine colours; joint categories can exceed that limit.
    palette <- if (length(unique(stats::na.omit(colourValues))) > 9L) {
        NULL
    } else {
        "Set1"
    }
    p <- plotSettings$setColorPalette(p, palette)
    p <- plotSettings$enlargeAxisTicks(p)
    xLabel <- if (!is.null(xlab) && is.na(xlab)) {
        unname(.comparisonYCaptions(xAxis, input$objects))
    } else {
        xlab
    }
    yLabel <- if (!is.null(ylab) && is.na(ylab)) {
        paste(captions, collapse = " / ")
    } else {
        ylab
    }
    p <- p + ggplot2::labs(x = xLabel, y = yLabel)
    if (twoAxes) {
        scale <- transformation$scale
        offset <- transformation$offset
        axisRange <- selection$yAxisRanges$left
        p <- p + ggplot2::scale_y_continuous(
            name = if (!is.null(ylab) && is.na(ylab)) {
                paste(captions[sides == "left"], collapse = " / ")
            } else {
                ylab
            },
            limits = function(limits) {
                range(c(limits, axisRange))
            },
            sec.axis = ggplot2::sec_axis(~ (. - offset) / scale,
                name = paste(captions[sides == "right"], collapse = " / ")
            )
        )
    } else if (any(sides == "right")) {
        p <- p + ggplot2::scale_y_continuous(name = yLabel, position = "right")
    }
    p <- .preparePlotLegend(p)
    categoryColumns <- if (groupEnabled && categoryEnabled) {
        c(colour = group, fill = categoryColumn)
    } else if (groupEnabled || categoryEnabled) {
        if (groupEnabled) {
            c(colour = group)
        } else if (mirrorModeEnabled) {
            c(fill = categoryColumn)
        } else {
            c(colour = categoryColumn)
        }
    } else {
        character()
    }
    informative <- vapply(categoryColumns, function(column) {
        return(length(unique(data[[column]])) > 1L)
    }, logical(1))
    hidden <- names(categoryColumns)[!informative]
    if (length(hidden)) {
        p <- p + do.call(ggplot2::guides, stats::setNames(rep(list("none"), length(hidden)), hidden))
    }
    categoryAesthetics <- names(categoryColumns)[informative]
    parameterAesthetics <- if (multipleY) {
        c(if (plotLineEnabled) {
            "linetype"
        }, if (plotPointsEnabled) {
            "shape"
        }, if (!categoryEnabled && !groupEnabled) {
            "colour"
        })
    } else {
        character()
    }
    p <- .layoutComparisonLegends(
        p, plotSettings, legendPosition,
        categoryAesthetics, parameterAesthetics, categoryLegendPosition, parameterLegendPosition
    )
    attr(p, "rpactComparisonDiagnostics") <- list(yAxis = yAxis, omittedLines = omittedLines,
        intermediateWarnings = intermediateWarnings)
    class(p) <- c("rpactComparisonPlot", class(p))
    return(p)
}

.countComparisonIncompleteLines <- function(observed, groups) {
    return(sum(vapply(split(observed, groups), function(curve) {
        return(length(curve) > 1L && any(!curve))
    }, logical(1))))
}

.comparisonRemovedRowsGeom <- function(message) {
    if (!grepl("^Removed [0-9]+ rows? containing missing values", message)) {
        return(character())
    }
    geoms <- c("geom_point()", "geom_line()")
    return(geoms[vapply(geoms, function(geom) {
        return(grepl(geom, message, fixed = TRUE))
    }, logical(1))])
}

#' @exportS3Method ggplot2::ggplot_build
ggplot_build.rpactComparisonPlot <- function(plot, ...) {
    warnings <- character()
    built <- withCallingHandlers(NextMethod(), warning = function(condition) {
        message <- conditionMessage(condition)
        if (length(.comparisonRemovedRowsGeom(message))) {
            warnings <<- unique(c(warnings, message))
            invokeRestart("muffleWarning")
        }
    })
    attr(built, "rpactComparisonDiagnostics") <- attr(plot, "rpactComparisonDiagnostics")
    attr(built, "rpactComparisonWarnings") <- warnings
    class(built) <- c("rpactComparisonPlotBuilt", class(built))
    return(built)
}

#' @exportS3Method ggplot2::ggplot_gtable
ggplot_gtable.rpactComparisonPlotBuilt <- function(data) {
    diagnostics <- attr(data, "rpactComparisonDiagnostics")
    warnings <- attr(data, "rpactComparisonWarnings")
    table <- withCallingHandlers(NextMethod(), warning = function(condition) {
        message <- conditionMessage(condition)
        if (length(.comparisonRemovedRowsGeom(message))) {
            warnings <<- unique(c(warnings, message))
            invokeRestart("muffleWarning")
        }
    })
    geoms <- unique(unlist(lapply(warnings, .comparisonRemovedRowsGeom), use.names = FALSE))
    pointCounts <- integer()
    lineCount <- diagnostics$omittedLines
    for (i in seq_along(data$plot$layers)) {
        geom <- data$plot$layers[[i]]$geom
        rows <- data$data[[i]]
        observed <- !is.na(rows$x) & !is.na(rows$y)
        if (inherits(geom, "GeomPoint")) {
            pointCounts <- c(pointCounts, sum(!observed))
        } else if (inherits(geom, "GeomLine")) {
            lineCount <- lineCount + .countComparisonIncompleteLines(observed, interaction(rows$PANEL, rows$group))
        }
    }
    pointCounts <- unique(pointCounts[pointCounts > 0L])
    affected <- character()
    if (length(pointCounts) == 1L) {
        pointLabel <- if (pointCounts == 1L) {
            "original point"
        } else {
            "original points"
        }
        affected <- paste(pointCounts, pointLabel)
    } else if (length(pointCounts) || "geom_point()" %in% geoms) {
        affected <- "one or more points"
    }
    if (lineCount > 0L || "geom_line()" %in% geoms) {
        affected <- c(affected, "one or more lines")
    }
    details <- character()
    if (length(affected)) {
        details <- paste0(paste(affected, collapse = " and "),
            " could not be drawn in full because axis values are missing or outside the scale range.")
        details <- paste0(toupper(substr(details, 1L, 1L)), substring(details, 2L))
        if (length(diagnostics$yAxis) == 1L) {
            details <- paste0(details, " The selected y-axis parameter is '", diagnostics$yAxis, "'.")
        }
    }
    if (length(diagnostics$intermediateWarnings)) {
        details <- c(details, "Intermediate values could not be drawn reliably.")
    }
    if (length(details)) {
        warnResultUnavailable(paste(details, collapse = " "),
            functionName = "plot.TrialComparison", parameter = diagnostics$yAxis,
            diagnosticId = "comparison.plot_values_unavailable",
            context = list(pointCounts = pointCounts, incompleteLines = lineCount,
                renderingWarnings = warnings, intermediateWarnings = diagnostics$intermediateWarnings)
        )
    }
    return(table)
}

.comparisonLegendTitle <- function(data, objects, parameters) {
    if (!length(parameters)) {
        return("Parameter")
    }

    title <- vapply(parameters, function(parameter) {
        if (!parameter %in% c("objectNumber", "objectName", "designNumber")) {
            return(.comparisonYCaptions(parameter, objects))
        }

        types <- .comparisonLegendObjectTypes(data, objects)
        if (length(objects) == 0 && !any(c("objectType", "calculationTarget") %in% names(data)) &&
                parameter == "designNumber") {
            types <- "Design"
        }

        types[is.na(types)] <- "Object"
        types <- intersect(c("Design", "Calculation", "Simulation", "Object"), unique(types))
        if (length(types) == 0) {
            return("Object")
        }

        if (length(types) == 1) {
            return(types)
        }

        if (!"Object" %in% types) {
            return("Design plan")
        }

        if (length(types) > 2L) {
            return("Object")
        }

        return(paste(types, collapse = " / "))
    }, character(1))
    return(paste(unique(title), collapse = " / "))
}

.comparisonLegendObjectTypes <- function(data, objects) {
    if (length(objects)) {
        return(vapply(objects, function(object) {
            if (inherits(object, c("TrialDesign", "TrialDesignCharacteristics"))) {
                return("Design")
            }
            if (inherits(object, "SimulationResults")) {
                return("Simulation")
            }
            if (inherits(object, "TrialDesignPlan")) {
                return("Calculation")
            }
            return("Object")
        }, character(1)))
    }
    types <- rep("Object", nrow(data))
    if ("objectType" %in% names(data)) {
        classes <- as.character(data$objectType)
        types[grepl("^TrialDesign", classes)] <- "Design"
        types[grepl("^TrialDesignPlan", classes)] <- "Calculation"
        types[grepl("^SimulationResults", classes)] <- "Simulation"
    }
    if ("calculationTarget" %in% names(data)) {
        targets <- as.character(data$calculationTarget)
        unknown <- types == "Object"
        types[unknown & targets %in% "Design"] <- "Design"
        types[unknown & targets %in% c("Sample size", "Power")] <- "Calculation"
        types[unknown & grepl("simulation", targets, ignore.case = TRUE)] <- "Simulation"
    }
    return(types)
}

.assertComparisonLegendPosition <- function(value, parameter) {
    if (is.null(value)) {
        return(invisible())
    }
    valid <- length(value) == 1L && is.null(dim(value)) && !anyNA(value)
    if (valid && is.numeric(value)) {
        valid <- !is.complex(value) && is.finite(value) && value == trunc(value) && value >= -1 && value <= 6
    } else if (valid) {
        valid <- is.character(value) && value %in% c("auto", "none", "left", "right", "bottom", "top")
    }
    if (!valid) {
        stopIllegalArgument("Invalid legend position for '", parameter, "'",
            functionName = ".plotComparison", parameter = parameter, value = value,
            constraint = "NULL, auto, none, left, right, bottom, top, or an integer from -1 to 6",
            diagnosticId = "comparison.legend_position_invalid"
        )
    }
}

.comparisonWrapLegendLabels <- function(labels) {
    if (is.expression(labels) || is.list(labels)) {
        return(labels)
    }
    result <- vapply(as.character(labels), function(label) {
        lines <- strwrap(label, width = 34L)
        # Also break long identifiers without whitespace; display wrapping must
        # not change the factor levels or the original category values.
        lines <- unlist(lapply(lines, function(line) {
            starts <- seq.int(1L, max(1L, nchar(line)), by = 34L)
            return(substring(line, starts, starts + 33L))
        }), use.names = FALSE)
        return(paste(lines, collapse = "\n"))
    }, character(1), USE.NAMES = FALSE)
    names(result) <- names(labels)
    return(result)
}

.comparisonLegendGuide <- function(
        p,
        aesthetics,
        position,
        plotSettings,
        horizontal = FALSE,
        columns = 1L,
        fontFactor = 1) {
    if (!length(aesthetics)) {
        return(p)
    }
    if (identical(position, "none") || identical(position, -1) || identical(position, -1L)) {
        guides <- stats::setNames(rep(list("none"), length(aesthetics)), aesthetics)
        return(p + do.call(ggplot2::guides, guides))
    }
    positionTheme <- ggplot2::theme()
    if (is.numeric(position) && position > 0) {
        positions <- list(
            c(0.05, 0.98), c(0.05, 0.5), c(0.05, 0.02),
            c(0.95, 0.98), c(0.95, 0.5), c(0.95, 0.02)
        )
        justifications <- list(c(0, 1), c(0, 0.5), c(0, 0), c(1, 1), c(1, 0.5), c(1, 0))
        positionTheme <- ggplot2::theme(
            legend.position.inside = positions[[position]],
            legend.justification.inside = justifications[[position]]
        )
        position <- "inside"
    } else if (identical(position, "auto")) {
        position <- "inside"
    } else if (is.numeric(position)) {
        p <- p + ggplot2::theme(aspect.ratio = 1)
        position <- "right"
    }
    guideTheme <- positionTheme + ggplot2::theme(
        legend.byrow = TRUE,
        legend.title.position = if (horizontal) {
            "left"
        } else {
            "top"
        },
        legend.text = ggplot2::element_text(size = plotSettings$scaleSize(plotSettings$legendFontSize) * fontFactor),
        legend.title = if (inherits(p$theme$legend.title, "element_blank")) {
            ggplot2::element_blank()
        } else {
            ggplot2::element_text(size = plotSettings$scaleSize(plotSettings$legendFontSize + 1) * fontFactor)
        }
    )
    guides <- stats::setNames(lapply(aesthetics, function(aesthetic) {
        return(ggplot2::guide_legend(position = position, direction = if (horizontal) {
            "horizontal"
        } else {
            "vertical"
        }, ncol = if (horizontal) {
            columns
        } else {
            1L
        }, theme = guideTheme, order = if (aesthetic %in% c("linetype", "shape")) {
            2L
        } else {
            1L
        }))
    }), aesthetics)
    return(p + do.call(ggplot2::guides, guides))
}

.measureComparisonLegends <- function(p) {
    built <- ggplot2::ggplot_build(p)
    table <- suppressMessages(suppressWarnings(ggplot2::ggplot_gtable(built)))
    boxes <- which(grepl("^guide-box", table$layout$name))
    boxes <- boxes[!vapply(table$grobs[boxes], inherits, logical(1), "zeroGrob")]
    sizes <- lapply(boxes, function(index) {
        box <- table$grobs[[index]]
        return(c(
            width = grid::convertWidth(grid::grobWidth(box), "in", valueOnly = TRUE),
            height = grid::convertHeight(grid::grobHeight(box), "in", valueOnly = TRUE)
        ))
    })
    names(sizes) <- sub("guide-box-", "", table$layout$name[boxes], fixed = TRUE)
    return(list(
        built = built, sizes = sizes,
        panelWidth = grDevices::dev.size("in")[1L] - grid::convertWidth(sum(table$widths), "in", valueOnly = TRUE),
        panelHeight = grDevices::dev.size("in")[2L] - grid::convertHeight(sum(table$heights), "in", valueOnly = TRUE),
        deviceHeight = grDevices::dev.size("in")[2L]
    ))
}

.fitComparisonBottomLegend <- function(p, aesthetics, plotSettings, fontFactor) {
    initial <- .measureComparisonLegends(p)
    count <- max(1L, vapply(aesthetics, function(aesthetic) {
        scale <- initial$built$plot$scales$get_scales(aesthetic)
        if (is.null(scale)) {
            return(0L)
        }
        return(length(scale$get_breaks()))
    }, integer(1)))
    lower <- 1L
    upper <- min(count, 12L)
    best <- list(plot = p, measurement = initial)
    while (lower <= upper) {
        columns <- floor((lower + upper) / 2)
        candidate <- .comparisonLegendGuide(p, aesthetics, "bottom", plotSettings,
            horizontal = TRUE, columns = columns, fontFactor = fontFactor
        )
        measurement <- .measureComparisonLegends(candidate)
        if (is.null(measurement$sizes$bottom) ||
                measurement$sizes$bottom[["width"]] <= measurement$panelWidth * 0.98) {
            best <- list(plot = candidate, measurement = measurement)
            lower <- columns + 1L
        } else {
            upper <- columns - 1L
        }
    }
    return(best)
}

.comparisonSplitLegendFits <- function(measurement) {
    inside <- measurement$sizes$inside
    bottom <- measurement$sizes$bottom
    if (is.null(inside) || is.null(bottom)) {
        return(FALSE)
    }
    # Reserve useful space for the panel rather than accepting any guide that
    # technically fits. Layout choices remain a device-dependent heuristic.
    return(measurement$panelWidth > 0 && measurement$panelHeight >= measurement$deviceHeight * 0.35 &&
        inside[["width"]] <= measurement$panelWidth * 0.75 &&
        inside[["height"]] <= measurement$panelHeight * 0.55 &&
        bottom[["width"]] <= measurement$panelWidth * 0.98 &&
        bottom[["height"]] <= measurement$deviceHeight * 0.45)
}

.layoutComparisonLegends <- function(
        p,
        plotSettings,
        legendPosition,
        categoryAesthetics,
        parameterAesthetics,
        categoryPosition,
        parameterPosition) {
    if (identical(p$theme$legend.position, "none")) {
        return(p)
    }
    separate <- length(categoryAesthetics) && length(parameterAesthetics)
    adaptive <- separate && identical(legendPosition, "auto") &&
        (is.null(categoryPosition) || identical(categoryPosition, "auto")) &&
        (is.null(parameterPosition) || identical(parameterPosition, "auto"))
    if (!adaptive && is.null(categoryPosition) && is.null(parameterPosition)) {
        return(.finalizePlotLegend(p, legendPosition, plotSettings))
    }
    if (grDevices::dev.cur() == 1L) {
        grDevices::pdf(file = NULL, width = 7, height = 7)
        on.exit(grDevices::dev.off(), add = TRUE)
    }
    for (legendScale in p$scales$scales) {
        if (legendScale$is_discrete() && any(legendScale$aesthetics %in% c("colour", "fill", "linetype", "shape"))) {
            legendScale$labels <- .comparisonWrapLegendLabels
        }
    }
    p <- p + ggplot2::theme(legend.position = "inside", legend.justification.bottom = "center")
    if (adaptive) {
        for (fontFactor in c(1, 0.95, 0.9)) {
            first <- .comparisonLegendGuide(p, parameterAesthetics, "inside", plotSettings, fontFactor = fontFactor)
            first <- .comparisonLegendGuide(first, categoryAesthetics, "bottom", plotSettings,
                horizontal = TRUE, fontFactor = fontFactor
            )
            first <- .fitComparisonBottomLegend(first, categoryAesthetics, plotSettings, fontFactor)
            firstFits <- .comparisonSplitLegendFits(first$measurement)
            if (firstFits) {
                first$plot <- .positionPlotLegend(first$plot, plotSettings)
                firstScore <- .comparisonInsideLegendScore(first$plot, first$measurement)
                if (firstScore <= sqrt(.Machine$double.eps)) {
                    return(first$plot)
                }
            }
            second <- .comparisonLegendGuide(p, categoryAesthetics, "inside", plotSettings, fontFactor = fontFactor)
            second <- .comparisonLegendGuide(second, parameterAesthetics, "bottom", plotSettings, fontFactor = fontFactor)
            secondMeasurement <- .measureComparisonLegends(second)
            if (.comparisonSplitLegendFits(secondMeasurement)) {
                second <- .positionPlotLegend(second, plotSettings)
                if (!firstFits || .comparisonInsideLegendScore(second, secondMeasurement) + sqrt(.Machine$double.eps) < firstScore) {
                    return(second)
                }
            }
            if (firstFits) {
                return(first$plot)
            }
        }
        # Neither inside layout fits: retain readable text and move both guides
        # outside. Extremely large legends still require a larger graphics device.
        fallback <- .comparisonLegendGuide(first$plot, parameterAesthetics, "bottom", plotSettings, fontFactor = 0.9)
        return(.fitComparisonBottomLegend(fallback, categoryAesthetics, plotSettings, 0.9)$plot)
    }
    inheritedPosition <- if (is.na(legendPosition)) {
        "auto"
    } else {
        legendPosition
    }
    if (is.null(categoryPosition)) {
        categoryPosition <- inheritedPosition
    }
    if (is.null(parameterPosition)) {
        parameterPosition <- inheritedPosition
    }
    isInside <- function(position) {
        return(is.numeric(position) && !is.na(position) && position > 0)
    }
    automaticInside <- FALSE
    if (identical(categoryPosition, "auto")) {
        categoryPosition <- if (isInside(parameterPosition) || identical(parameterPosition, "auto")) {
            "bottom"
        } else {
            automaticInside <- TRUE
            "inside"
        }
    }
    if (identical(parameterPosition, "auto")) {
        parameterPosition <- if (isInside(categoryPosition)) {
            "bottom"
        } else {
            automaticInside <- TRUE
            "inside"
        }
    }
    p <- .comparisonLegendGuide(p, categoryAesthetics, categoryPosition, plotSettings,
        horizontal = identical(categoryPosition, "bottom")
    )
    p <- .comparisonLegendGuide(p, parameterAesthetics, parameterPosition, plotSettings)
    if (identical(categoryPosition, "bottom")) {
        p <- .fitComparisonBottomLegend(p, categoryAesthetics, plotSettings, 1)$plot
    }
    if (automaticInside) {
        return(.positionPlotLegend(p, plotSettings))
    }
    return(p)
}

.comparisonInsideLegendScore <- function(p, measurement) {
    width <- measurement$sizes$inside[["width"]] / measurement$panelWidth
    height <- measurement$sizes$inside[["height"]] / measurement$panelHeight
    lower <- p$theme$legend.position.inside - c(width, height) * p$theme$legend.justification
    rectangle <- c(
        lower[1L] - 0.01, lower[1L] + width + 0.01,
        lower[2L] - 0.01, lower[2L] + height + 0.01
    )
    built <- measurement$built
    score <- 0
    for (layer in seq_along(built$data)) {
        if (!nrow(built$data[[layer]])) {
            next
        }
        data <- built$layout$coord$transform(built$data[[layer]], built$layout$panel_params[[1L]])
        score <- score + .plotLegendLayerOverlap(data, p$layers[[layer]]$geom, rectangle)
    }
    return(score)
}
