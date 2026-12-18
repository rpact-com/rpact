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

#' @include f_core_constants.R
#' @include f_logger.R
NULL

.getAgrumentSpecificFormattedValue <- function(value) {
    if (is.character(value)) {
        value <- paste0("\"", value, "\"")
        value[value == "\"NA\""] <- NA_character_
        value[is.na(value)] <- "\"NA\""
        return(value)
    } else if (is.integer(value)) {
        value[is.na(value)] <- "NA_integer_"
    } else if (is.numeric(value)) {
        value[!is.na(value)] <- format(value[!is.na(value)], digits = 8)
        value[is.na(value)] <- "NA_real_"
    } else if (is.complex(value)) {
        value[is.na(value)] <- "NA_complex_"
    }

    return(value)
}

.getNumericVectorRCode <- function(x) {
    n <- length(x)
    if (x[1L] != x[n]) {
        sequences <- list(call("seq", x[1L], x[n], length.out = n))
        step <- x[2L] - as.double(x[1L])
        if (is.finite(step) && step != 0) {
            sequences[[2L]] <- call("seq", x[1L], by = step, length.out = n)
        }
        for (sequence in sequences) {
            code <- deparse1(sequence)
            # A rounded endpoint near the double limit can even parse as Inf.
            reconstructed <- tryCatch(eval(str2lang(code), envir = baseenv()), error = function(e) {
                return(NULL)
            })
            if (identical(reconstructed, x)) {
                return(code)
            }
        }
    }

    # Check the emitted literals: decimal formatting can lose a bit even
    # when the vector looks evenly spaced at display precision.
    for (controls in list("keepInteger", c("keepInteger", "digits17"))) {
        code <- deparse1(x, control = controls)
        if (identical(eval(str2lang(code), envir = baseenv()), x)) {
            return(code)
        }
    }
    return(deparse1(x, control = c("keepInteger", "hexNumeric")))
}

.getArgumentValueRCode <- function(x, name) {
    if (inherits(x, "PiecewiseSurvivalTimeMultiGroup")) {
        return(paste(getObjectRCode(x, pipeOperator = "none", output = "internal",
            stringWrapParagraphWidth = NULL), collapse = "\n"))
    }
    if (is.null(x)) {
        return("NULL")
    }

    if (length(x) == 0) {
        if (is.list(x)) {
            return("list()")
        } else if (is.character(x)) {
            return("character()")
        } else if (is.integer(x)) {
            return("integer(0)")
        } else if (is.numeric(x)) {
            return("numeric(0)")
        } else if (is.complex(x)) {
            return("complex(0)")
        }
    }

    if (is.function(x) || .isResultObjectBaseClass(x)) {
        return("NULL")
    }

    if (length(x) == 1 && is.na(x)) {
        if (is.character(x)) {
            return("NA_character_")
        } else if (is.integer(x)) {
            return("NA_integer_")
        } else if (is.numeric(x)) {
            return("NA_real_")
        } else if (is.complex(x)) {
            return("NA_complex_")
        }
        return("NA")
    }

    if (is.list(x)) {
        params <- c()
        for (paramName in names(x)) {
            paramValue <- x[[paramName]]
            if (name != "effectList" || paramName != "piControls" || (!is.null(paramValue) && length(paramValue) > 0)) {
                params <- c(params, paste0(paramName, " = ", .getArgumentValueRCode(x = paramValue, name = paramName)))
            }
        }
        return(paste0("list(", paste0(params, collapse = ", "), ")"))
    }

    leadingZeroAdded <- FALSE
    expectedResult <- ""
    if (name == "accrualTime" && length(x) > 0 && !is.na(x[1]) && x[1] != 0) {
        expectedResult <- "0"
        leadingZeroAdded <- TRUE
    } else if (name == "followUpTime" && length(x) == 1 && !is.na(x)) {
        x <- round(x, 3)
    } else if (name == "maxNumberOfSubjects" && length(x) == 1 && !is.na(x)) {
        x <- floor(x * 100) / 100
    } else if (is.numeric(x) && !is.matrix(x) && length(x) > 3L && all(is.finite(x))) {
        return(.getNumericVectorRCode(as.vector(x)))
    }

    if (is.matrix(x) && name == "effectMatrix") {
        x <- t(x)
    }

    for (i in seq_len(length(x))) {
        if (nchar(expectedResult) > 0) {
            expectedResult <- paste0(expectedResult, ", ")
        }
        expectedResult <- paste0(expectedResult, .getAgrumentSpecificFormattedValue(x[i]))
    }
    if (leadingZeroAdded || length(x) > 1) {
        expectedResult <- paste0("c(", expectedResult, ")")
    }
    if (is.matrix(x) && grepl("effectMatrix|effects|piTreatments|hazardRatios", name)) {
        expectedResult <- paste0("matrix(", expectedResult, ", ncol = ", ncol(x), ")")
    }

    return(expectedResult)
}

.getGeneratorFunctionName <- function(obj) {
    if ("TrialDesignPlanMeans" == .getClassName(obj)) {
        if (obj$.isSampleSizeObject()) {
            return("getSampleSizeMeans")
        }

        return("getPowerMeans")
    }

    if ("TrialDesignPlanRates" == .getClassName(obj)) {
        if (obj$.isSampleSizeObject()) {
            return("getSampleSizeRates")
        }

        return("getPowerRates")
    }

    if ("TrialDesignPlanSurvival" == .getClassName(obj)) {
        if (obj$.isSampleSizeObject()) {
            return("getSampleSizeSurvival")
        }

        return("getPowerSurvival")
    }

    if ("TrialDesignPlanCountData" == .getClassName(obj)) {
        if (obj$.isSampleSizeObject()) {
            return("getSampleSizeCounts")
        }

        return("getPowerCounts")
    }

    if (inherits(obj, "TrialDesign")) {
        return(paste0("get", sub("^Trial", "", .getClassName(obj))))
    }

    if (inherits(obj, "Dataset")) {
        return("getDataset")
    }

    if (inherits(obj, "AnalysisResults")) {
        return("getAnalysisResults")
    }

    if ("TrialDesignSet" == .getClassName(obj)) {
        return("getDesignSet")
    }

    if ("TrialDesignCharacteristics" == .getClassName(obj)) {
        return("getDesignCharacteristics")
    }

    if (inherits(obj, "SimulationResultsMeans")) {
        return("getSimulationMeans")
    }

    if (inherits(obj, "SimulationResultsRates")) {
        return("getSimulationRates")
    }

    if (inherits(obj, "SimulationResultsSurvival")) {
        return("getSimulationSurvival")
    }

    if (inherits(obj, "SimulationResultsCountData")) {
        return("getSimulationCounts")
    }

    if (inherits(obj, "SimulationResultsMultiArmMeans")) {
        return("getSimulationMultiArmMeans")
    }

    if (inherits(obj, "SimulationResultsMultiArmRates")) {
        return("getSimulationMultiArmRates")
    }

    if (inherits(obj, "SimulationResultsMultiArmSurvival")) {
        return("getSimulationMultiArmSurvival")
    }

    if (inherits(obj, "SimulationResultsEnrichmentMeans")) {
        return("getSimulationEnrichmentMeans")
    }

    if (inherits(obj, "SimulationResultsEnrichmentRates")) {
        return("getSimulationEnrichmentRates")
    }

    if (inherits(obj, "SimulationResultsEnrichmentSurvival")) {
        return("getSimulationEnrichmentSurvival")
    }

    if (inherits(obj, "PiecewiseSurvivalTimeMultiArm")) {
        return("getPiecewiseSurvivalTimeMultiArm")
    }

    if (inherits(obj, "PiecewiseSurvivalTimeEnrichment")) {
        return("getPiecewiseSurvivalTimeEnrichment")
    }

    if (inherits(obj, "PiecewiseSurvivalTime")) {
        return("getPiecewiseSurvivalTime")
    }

    if (inherits(obj, "AccrualTime")) {
        return("getAccrualTime")
    }

    if (inherits(obj, "StageResults")) {
        return("getStageResults")
    }

    if (inherits(obj, "ConditionalPowerResults")) {
        return("getConditionalPower")
    }

    if (inherits(obj, "PowerAndAverageSampleNumberResult")) {
        return("getPowerAndAverageSampleNumber")
    }

    if (inherits(obj, "EventProbabilities")) {
        return("getEventProbabilities")
    }

    if (inherits(obj, "NumberOfSubjects")) {
        return("getNumberOfSubjects")
    }

    if (inherits(obj, "PerformanceScore")) {
        return("getPerformanceScore")
    }

    if (inherits(obj, "SummaryFactory") || "SummaryFactory" == .getClassName(obj)) {
        return(.getGeneratorFunctionName(obj$object))
    }

    stopRuntimeIssue("function '.getGeneratorFunctionName' is not implemented for class ", .getClassName(obj),
        functionName = ".getGeneratorFunctionName",
        parameter = ".getGeneratorFunctionName"
    )
}

#' @rdname getObjectRCode
#' @export
rcmd <- function(
        obj,
        ...,
        leadingArguments = NULL,
        includeDefaultParameters = FALSE,
        stringWrapParagraphWidth = 90,
        prefix = "",
        postfix = "",
        stringWrapPrefix = "",
        newArgumentValues = list(),
        tolerance = 1e-07,
        pipeOperator = c("auto", "none", "magrittr", "R"),
        output = c("vector", "cat", "test", "markdown", "internal"),
        explicitPrint = FALSE,
        showVersus = FALSE) {
    if (missing(showVersus)) {
        showVersus <- .getEnvironmentVariable("RPACT_R_CODE_SHOW_VERSUS",
            "rpact.r.code.show.versus", default = FALSE, type = "logical")
    }
    getObjectRCode(
        obj = obj,
        leadingArguments = leadingArguments,
        includeDefaultParameters = includeDefaultParameters,
        stringWrapParagraphWidth = stringWrapParagraphWidth,
        prefix = prefix,
        postfix = postfix,
        stringWrapPrefix = stringWrapPrefix,
        newArgumentValues = newArgumentValues,
        tolerance = tolerance,
        pipeOperator = pipeOperator,
        output = output,
        explicitPrint = explicitPrint,
        showVersus = showVersus
    )
}

.getPreconditionDesignRCode <- function(
        design,
        pipeOperator,
        pipeOperatorPostfix,
        includeDefaultParameters,
        stringWrapParagraphWidth,
        stringWrapPrefix,
        newArgumentValues,
        leadingArguments) {
    preconditionDesign <- getObjectRCode(
        design,
        prefix = ifelse(pipeOperator == "none", "design <- ", ""),
        postfix = pipeOperatorPostfix,
        includeDefaultParameters = includeDefaultParameters,
        stringWrapParagraphWidth = stringWrapParagraphWidth,
        stringWrapPrefix = stringWrapPrefix,
        newArgumentValues = newArgumentValues,
        pipeOperator = pipeOperator,
        output = "internal"
    )
    precondition <- character()
    if (!grepl(
            "getDesign(GroupSequential|InverseNormal)\\(kMax = 1\\)",
            paste0(preconditionDesign, collapse = " ")
        )) {
        precondition <- c(precondition, preconditionDesign)
        if (pipeOperator == "none") {
            leadingArguments <- c(leadingArguments, "design = design")
        }
    }
    return(list(
        precondition = precondition,
        leadingArguments = leadingArguments
    ))
}

.getObjectRCodeFutilityBounds <- function(
        obj,
        ...,
        precondition,
        leadingArguments,
        includeDefaultParameters,
        stringWrapParagraphWidth,
        prefix,
        postfix,
        stringWrapPrefix,
        newArgumentValues,
        pipeOperator,
        pipeOperatorPostfix,
        output,
        explicitPrint = FALSE) {
    args <- character()
    for (paramName in c("sourceValue", "sourceScale", "targetScale", "theta", "information", "design")) {
        if (identical(attr(obj, paramName)$type, C_PARAM_USER_DEFINED)) {
            paramValue <- attr(obj, paramName)$value
            if (.isTrialDesign(paramValue)) {
                preconditionDesign <- .getPreconditionDesignRCode(
                    paramValue, pipeOperator, pipeOperatorPostfix, includeDefaultParameters,
                    stringWrapParagraphWidth, stringWrapPrefix, newArgumentValues,
                    leadingArguments
                )
                precondition <- c(precondition, preconditionDesign$precondition)
                leadingArguments <- c(leadingArguments, preconditionDesign$leadingArguments)
            } else {
                paramValue <- .getArgumentValueRCode(paramValue, paramName)
                args <- c(args, paste0(paramName, " = ", paramValue))
            }
        }
    }
    args <- unique(c(leadingArguments, args))
    rCode <- paste0(prefix, "getFutilityBounds(", paste0(args, collapse = ", "), ")")
    rCode <- .formatRCode(
        rCode = rCode,
        precondition = precondition,
        stringWrapParagraphWidth = stringWrapParagraphWidth,
        postfix = postfix,
        stringWrapPrefix = stringWrapPrefix,
        pipeOperator = pipeOperator,
        pipeOperatorPostfix = pipeOperatorPostfix,
        output = output,
        explicitPrint = explicitPrint
    )
    if (output %in% c("vector", "internal", "markdown")) {
        return(rCode)
    }

    return(invisible(rCode))
}

.isFunctionPreconditionRequired <- function(obj, functionName, leadingArguments) {
    if (is.null(obj[[functionName]]) || any(grepl(functionName, leadingArguments, fixed = TRUE))) {
        return(FALSE)
    }

    if (functionName %in% c("selectArmsFunction", "selectPopulationsFunction")) {
        return(identical(obj[["typeOfSelection"]], "userDefined"))
    }

    return(obj$isUserDefinedParameter(functionName))
}

.getUniquePreconditionRCode <- function(precondition) {
    if (length(precondition) == 0) {
        return(precondition)
    }

    # Complete a possible trailing pipe only for parsing. Split outer pipe chains
    # into steps, but keep expressions inside function bodies in the same block.
    expressions <- tryCatch(
        parse(text = c(precondition, "identity()"), keep.source = TRUE),
        error = function(e) NULL
    )
    if (is.null(expressions)) {
        return(precondition)
    }

    parseData <- utils::getParseData(expressions)
    getPipeEnds <- function(id) {
        children <- parseData[parseData$parent == id, ]
        pipe <- children[children$terminal & children$text %in% c("|>", "%>%"), ]
        if (nrow(pipe) != 1) {
            return(integer())
        }
        left <- children[children$token == "expr" & (
            children$line2 < pipe$line1 |
                (children$line2 == pipe$line1 & children$col2 < pipe$col1)
        ), ]
        if (nrow(left) != 1) {
            return(integer())
        }
        return(c(getPipeEnds(left$id), pipe$line2))
    }
    roots <- parseData[parseData$parent == 0 & parseData$token == "expr", ]
    blockLines <- unlist(lapply(seq_len(nrow(roots)), function(i) {
        start <- roots$line1[i]
        end <- min(roots$line2[i], length(precondition))
        if (start > end) {
            return(list())
        }
        ends <- unique(c(getPipeEnds(roots$id[i]), end))
        ends <- ends[ends <= end]
        starts <- c(start, utils::head(ends, -1) + 1L)
        return(Map(seq.int, starts, ends))
    }), recursive = FALSE)
    # Do not remove a line shared by multiple top-level expressions.
    if (anyDuplicated(unlist(blockLines))) {
        return(precondition)
    }
    blocks <- lapply(blockLines, function(lines) precondition[lines])
    duplicateLines <- unlist(blockLines[duplicated(blocks)], use.names = FALSE)
    return(precondition[!(seq_along(precondition) %in% duplicateLines)])
}

#'
#' @title
#' Get Object R Code
#'
#' @description
#' Returns the R source command of a result object.
#'
#' @param obj The result object, including a `TrialComparison` or its summary.
#'   Comparison reconstruction inlines each object's preconditions. Argument
#'   overrides are unsupported for comparisons, and their code is not word-wrapped
#'   so object names and callback bodies remain intact.
#' @param leadingArguments A character vector with arguments that shall be inserted at the beginning of the function command,
#'        e.g., \code{design = x}. Be careful with this option because the created R command may no longer be valid if used.
#' @param includeDefaultParameters If \code{TRUE}, default parameters will be included in all \code{rpact} commands;
#'        default is \code{FALSE}.
#' @param stringWrapParagraphWidth An integer value defining the number of characters after which a line break shall be inserted;
#'        set to \code{NULL} to insert no line breaks.
#' @param prefix A character string that shall be added to the beginning of the R command.
#' @param postfix A character string that shall be added to the end of the R command.
#' @param stringWrapPrefix A prefix character string that shall be added to each new line, typically some spaces.
#' @param newArgumentValues A named list with arguments that shall be renewed in the R command, e.g.,
#'        \code{newArgumentValues = list(informationRates = c(0.5, 1))}.
#' @param tolerance The tolerance for defining a value as default.
#' @param pipeOperator The pipe operator to use in the R code, default is "none".
#' @param output The output format, default is a character "vector".
#' @param explicitPrint Show an explicit \code{print} command, default is \code{FALSE}.
#' @param showVersus If `TRUE`, reconstruct a `TrialComparisonSummary` as a
#'   chain using `%vs%`. Default is `FALSE`. A `summary()` call is appended only
#'   for non-default display settings or when `includeDefaultParameters = TRUE`.
#'   If omitted, use option `rpact.r.code.show.versus` or environment variable
#'   `RPACT_R_CODE_SHOW_VERSUS` (the environment variable takes precedence).
#'   Explicit arguments override both settings. Other object classes are unaffected.
#'   `includeDefaultParameters` also controls the contained objects.
#' @inheritParams param_three_dots
#'
#' @details
#' \code{\link[=getObjectRCode]{getObjectRCode()}} (short: \code{\link[=rcmd]{rcmd()}}) recreates
#' the R commands that result in the specified object \code{obj}.
#' \code{obj} must be an instance of class \code{ParameterSet}.
#' Stage-aligned planned sample sizes and cumulative or stage-wise standard errors are reconstructed
#' using their future-look entries, omitting the observed-look NA placeholders.
#'
#' @return A \code{\link[base]{character}} value or vector will be returned.
#'
#' @export
#'
getObjectRCode <- function(
        obj,
        ...,
        leadingArguments = NULL,
        includeDefaultParameters = FALSE,
        stringWrapParagraphWidth = 90,
        prefix = "",
        postfix = "",
        stringWrapPrefix = "",
        newArgumentValues = list(),
        tolerance = 1e-07,
        pipeOperator = c("auto", "none", "magrittr", "R"),
        output = c("vector", "cat", "test", "markdown", "internal"),
        explicitPrint = FALSE,
        showVersus = FALSE) {
    functionName <- deparse(substitute(obj))
    functionName <- sub("\\(.*\\)$", "", functionName)

    output <- match.arg(output)

    if (missing(showVersus)) {
        showVersus <- .getEnvironmentVariable("RPACT_R_CODE_SHOW_VERSUS",
            "rpact.r.code.show.versus", default = FALSE, type = "logical")
    }
    
    .assertIsSingleLogical(showVersus, "showVersus")
    .assertIsSingleLogical(includeDefaultParameters, "includeDefaultParameters")
    .assertIsSingleLogical(explicitPrint, "explicitPrint")
    if (!is.null(stringWrapParagraphWidth)) {
        .assertIsSingleInteger(stringWrapParagraphWidth, "stringWrapParagraphWidth", validateType = FALSE)
        .assertIsInClosedInterval(stringWrapParagraphWidth, "stringWrapParagraphWidth", lower = 10, upper = 50000)
    }
    .assertIsSingleCharacter(prefix, "prefix")
    .assertIsCharacter(postfix, "postfix")
    .assertIsSingleCharacter(stringWrapPrefix, "stringWrapPrefix")
    .assertIsSingleNumber(tolerance, "tolerance")
    .assertIsInClosedInterval(tolerance, "tolerance", lower = 1e-15, upper = 1e-03)

    if (output == "test") {
        stringWrapParagraphWidth <- NULL
    } else if (output %in% c("cat", "markdown")) {
        if (stringWrapPrefix == "") {
            stringWrapPrefix <- "    "
        }
    }

    pipeOperator <- match.arg(pipeOperator)
    if (pipeOperator == "auto") {
        rVersion <- R.Version()
        if (rVersion$major >= 4 && rVersion$minor >= 1) {
            pipeOperator <- "R"
        } else if (.isPackageInstalled("magrittr")) {
            pipeOperator <- "magrittr"
        } else {
            pipeOperator <- "none"
        }
    }
    pipeOperatorPostfix <- ""
    if (pipeOperator == "magrittr") {
        pipeOperatorPostfix <- " %>% "
    } else if (pipeOperator == "R") {
        pipeOperatorPostfix <- " |> "
    }

    if (!is.null(obj) && is.function(obj)) {
        lines <- .getFunctionAsString(obj, stringWrapPrefix = stringWrapPrefix, funArgName = "obj")
        if (length(lines) == 0) {
            return("")
        }

        lines[1] <- paste0(prefix, lines[1])
        if (any(postfix != "")) {
            if (grepl("(\\|>)|(%>%)", postfix[1])) {
                lines[length(lines)] <- paste0(lines[length(lines)], postfix[1])
                if (length(postfix) > 1) {
                    lines <- c(lines, paste0(postfix[2:length(postfix)], collapse = ""))
                }
            } else {
                lines <- c(lines, paste0(postfix, collapse = ""))
            }
        }
        
        return(lines)
    }

    precondition <- character()
    if (is.null(leadingArguments)) {
        leadingArguments <- character()
    }

    if (!is.null(obj) && is(obj, "FutilityBounds")) {
        return(.getObjectRCodeFutilityBounds(
            obj = obj,
            precondition = precondition,
            leadingArguments = leadingArguments,
            includeDefaultParameters = includeDefaultParameters,
            stringWrapParagraphWidth = stringWrapParagraphWidth,
            prefix = prefix,
            postfix = postfix,
            stringWrapPrefix = stringWrapPrefix,
            newArgumentValues = newArgumentValues,
            pipeOperator = pipeOperator,
            pipeOperatorPostfix = pipeOperatorPostfix,
            output = output,
            explicitPrint = explicitPrint
        ))
    }

    .assertIsParameterSetClass(obj, "ParameterSet")
    if (inherits(obj, "PiecewiseSurvivalTimeMultiGroup")) {
        return(.getPiecewiseSurvivalRCode(obj, leadingArguments, newArgumentValues,
            prefix, postfix, stringWrapPrefix, pipeOperator, pipeOperatorPostfix, output, explicitPrint))
    }
    if (inherits(obj[["piecewiseSurvivalTime"]], "PiecewiseSurvivalTimeMultiGroup")) {
        stringWrapParagraphWidth <- NULL
    }
    if (inherits(obj, c("FisherInformation", "TrialDesignOptimalConditionalErrorCharacteristics",
            "ClosedCombinationTestResults"))) {
        return(.getComparisonSpecialRCode(obj, leadingArguments, includeDefaultParameters,
            prefix, postfix, stringWrapPrefix, newArgumentValues, tolerance,
            pipeOperator, pipeOperatorPostfix, output, explicitPrint))
    }
    if (inherits(obj, "TrialComparison")) {
        return(.getTrialComparisonRCode(obj,
            leadingArguments = leadingArguments, includeDefaultParameters = includeDefaultParameters,
            prefix = prefix, postfix = postfix, stringWrapPrefix = stringWrapPrefix,
            newArgumentValues = newArgumentValues, tolerance = tolerance, pipeOperator = pipeOperator,
            pipeOperatorPostfix = pipeOperatorPostfix, output = output, explicitPrint = explicitPrint))
    }

    if (inherits(obj, "TrialComparisonSummary")) {
        if (includeDefaultParameters) {
            objNames <- obj$.getInputParameters()
        } else {
            objNames <- obj$.getUserDefinedParameters()
        }
        summaryArguments <- lapply(objNames, function(name) {
            return(obj[[name]])
        })
        names(summaryArguments) <- objNames
        arguments <- paste(vapply(names(summaryArguments), function(name) {
            return(paste0(name, " = ", paste(deparse(summaryArguments[[name]]), collapse = "")))
        }, ""), collapse = ", ")
        if (!showVersus || length(summaryArguments)) {
            if (pipeOperator == "none") {
                prefix <- paste0(prefix, "summary(")
                if (nzchar(arguments)) {
                    postfix <- c(paste0(", ", arguments, ")"), postfix)
                } else {
                    postfix <- c(")", postfix)
                }
            } else {
                postfix <- c(pipeOperatorPostfix, paste0("summary(", arguments, ")"), postfix)
            }
        }
        if (showVersus) {
            return(.getTrialComparisonRCode(obj$object,
                leadingArguments = leadingArguments, includeDefaultParameters = includeDefaultParameters,
                prefix = prefix, postfix = postfix, stringWrapPrefix = stringWrapPrefix,
                newArgumentValues = newArgumentValues, tolerance = tolerance, pipeOperator = pipeOperator,
                pipeOperatorPostfix = pipeOperatorPostfix, output = output,
                explicitPrint = explicitPrint, showVersus = TRUE))
        }
        return(getObjectRCode(obj$object, includeDefaultParameters = includeDefaultParameters,
            leadingArguments = leadingArguments, newArgumentValues = newArgumentValues,
            stringWrapParagraphWidth = NULL, pipeOperator = pipeOperator, tolerance = tolerance,
            prefix = prefix, postfix = postfix, stringWrapPrefix = stringWrapPrefix,
            output = output, explicitPrint = explicitPrint))
    }
    if (!is.list(newArgumentValues)) {
        stopIllegalArgument("'newArgumentValues' must be a named list ",
            "(is ", .getClassName(newArgumentValues), ")",
            functionName = "getObjectRCode",
            parameter = "newArgumentValues", value = newArgumentValues
        )
    }

    if (!inherits(obj, "ConditionalPowerResults") &&
            !is.null(obj[[".design"]]) &&
            (is.null(leadingArguments) || !any(grepl("design", leadingArguments)))
        ) {
        designArgumentValues <- newArgumentValues
        if (inherits(obj[["piecewiseSurvivalTime"]], "PiecewiseSurvivalTimeMultiGroup")) {
            designArgumentValues <- newArgumentValues[intersect(names(newArgumentValues), names(obj$.design))]
        }
        preconditionDesign <- .getPreconditionDesignRCode(
            obj[[".design"]], pipeOperator, pipeOperatorPostfix, includeDefaultParameters,
            stringWrapParagraphWidth, stringWrapPrefix, designArgumentValues,
            leadingArguments
        )
        precondition <- c(precondition, preconditionDesign$precondition)
        leadingArguments <- c(leadingArguments, preconditionDesign$leadingArguments)
    }
    if (inherits(obj, "PerformanceScore")) {
        preconditionSimulationResults <- getObjectRCode(
            obj$.simulationResults,
            prefix = ifelse(pipeOperator == "none", "simulationResults <- ", ""),
            postfix = pipeOperatorPostfix,
            includeDefaultParameters = includeDefaultParameters,
            stringWrapParagraphWidth = stringWrapParagraphWidth,
            stringWrapPrefix = stringWrapPrefix,
            newArgumentValues = newArgumentValues,
            pipeOperator = pipeOperator,
            output = "internal"
        )
        precondition <- c(precondition, preconditionSimulationResults)
        if (pipeOperator == "none") {
            leadingArguments <- c(leadingArguments, "simulationResult = simulationResults")
        }
    }
    if (!is.null(obj[[".dataInput"]]) && (is.null(leadingArguments) || !any(grepl("data", leadingArguments)))) {
        precondition <- c(
            precondition,
            getObjectRCode(
                obj$.dataInput,
                prefix = ifelse(pipeOperator == "none", "data <- ", ""),
                postfix = pipeOperatorPostfix,
                includeDefaultParameters = includeDefaultParameters,
                stringWrapParagraphWidth = stringWrapParagraphWidth,
                stringWrapPrefix = stringWrapPrefix,
                newArgumentValues = newArgumentValues,
                pipeOperator = pipeOperator,
                output = "internal"
            )
        )
        if (pipeOperator == "none") {
            leadingArguments <- c(leadingArguments, "dataInput = data")
        }
    }
    for (functionName in c(
        "calcSubjectsFunction", "calcEventsFunction", "selectArmsFunction", "selectPopulationsFunction"
    )) {
        if (!.isFunctionPreconditionRequired(obj, functionName, leadingArguments)) {
            next
        }
        precond <- getObjectRCode(
            obj[[functionName]],
            prefix = paste0(functionName, " <- "),
            includeDefaultParameters = includeDefaultParameters,
            stringWrapParagraphWidth = stringWrapParagraphWidth,
            stringWrapPrefix = stringWrapPrefix,
            newArgumentValues = newArgumentValues,
            pipeOperator = pipeOperator,
            output = "internal"
        )
        if (pipeOperator == "none") {
            precondition <- c(precondition, precond)
        } else {
            precondition <- c(precond, precondition)
        }
        if (functionName %in% c("selectArmsFunction", "selectPopulationsFunction")) {
            leadingArguments <- c(leadingArguments, paste0(functionName, " = ", functionName))
        }
    }
    if (
        inherits(obj, "ConditionalPowerResults") &&
            !is.null(obj[[".stageResults"]]) &&
            (is.null(leadingArguments) || !any(grepl("stageResults", leadingArguments)))
        ) {
        precond <- getObjectRCode(
            obj$.stageResults,
            prefix = ifelse(pipeOperator == "none", "stageResults <- ", ""),
            postfix = pipeOperatorPostfix,
            includeDefaultParameters = includeDefaultParameters,
            stringWrapParagraphWidth = stringWrapParagraphWidth,
            stringWrapPrefix = stringWrapPrefix,
            newArgumentValues = newArgumentValues,
            pipeOperator = pipeOperator,
            output = "internal"
        )
        if (pipeOperator == "none") {
            precondition <- c(precondition, precond)
        } else {
            precondition <- c(precond, precondition)
        }
        leadingArguments <- c(leadingArguments, "stageResults = stageResults")
    }

    if (grepl("SimulationResultsEnrichment(Means|Rates|Survival)", .getClassName(obj))) {
        effectList <- obj$effectList
        if (inherits(obj[["piecewiseSurvivalTime"]], "PiecewiseSurvivalTimeMultiGroup")) {
            effectList[c("piControls", "piTreatments", "hazardRatios")] <- NULL
            if ("piecewiseSurvivalTime" %in% names(newArgumentValues)) {
                effectList$piecewiseSurvivalTime <- newArgumentValues$piecewiseSurvivalTime
                newArgumentValues["piecewiseSurvivalTime"] <- NULL
            } else {
                effectList$piecewiseSurvivalTime <- obj$piecewiseSurvivalTime
            }
        }
        precond <- paste0(
            "effectList <- ",
            .getArgumentValueRCode(effectList, "effectList")
        )
        if (pipeOperator == "none") {
            precondition <- c(precondition, precond)
        } else {
            precondition <- c(precond, precondition)
        }
    }
    
    if (inherits(obj, "SummaryFactory") || "SummaryFactory" == .getClassName(obj)) {
        return(getObjectRCode(
            obj$object,
            prefix = ifelse(pipeOperator == "none", "summary(", ""),
            postfix = {
                if (pipeOperator == "none") ")" else c(pipeOperatorPostfix, "summary()")
            },
            includeDefaultParameters = includeDefaultParameters,
            stringWrapParagraphWidth = stringWrapParagraphWidth,
            stringWrapPrefix = stringWrapPrefix,
            newArgumentValues = newArgumentValues,
            pipeOperator = pipeOperator,
            output = output,
            explicitPrint = explicitPrint
        ))
    } else {
        functionName <- .getGeneratorFunctionName(obj)
    }

    # Reconstruct the selected analysis scenario without requiring its planning object.
    if (.isTrialDesign(obj) && isTRUE(obj$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES) &&
            obj$isDerivedParameter("futilityBoundsZValue")) {
        obj <- obj$clone(deep = TRUE)
        obj$futilityBounds <- obj$futilityBoundsZValue
        obj$futilityBoundsScale <- "zValue"
        obj$.setParameterType("futilityBounds", C_PARAM_USER_DEFINED)
        obj$.setParameterType("futilityBoundsScale", C_PARAM_DEFAULT_VALUE)
        obj$.setParameterType("directionUpper", C_PARAM_USER_DEFINED)
    }
    objNames <- names(obj)

    objNames <- objNames[objNames != "effectList"]

    if (inherits(obj, "ParameterSet")) {
        if (includeDefaultParameters) {
            objNames <- obj$.getInputParameters()
        } else {
            objNames <- obj$.getUserDefinedParameters()
        }
        objNames <- objNames[objNames != "stages"]
    }

    if (inherits(obj, "SimulationResultsEnrichmentSurvival") &&
            inherits(obj[["piecewiseSurvivalTime"]], "PiecewiseSurvivalTimeMultiGroup")) {
        objNames <- setdiff(objNames, c("piecewiseSurvivalTime", "effectList"))
        if (!"effectList" %in% names(newArgumentValues)) {
            leadingArguments <- c(leadingArguments, "effectList = effectList")
        }
    }
    if (inherits(obj[["piecewiseSurvivalTime"]], "PiecewiseSurvivalTimeMultiGroup")) {
        for (argumentName in names(obj$.piecewiseSurvivalArguments)) {
            if (!argumentName %in% names(newArgumentValues)) {
                leadingArguments <- c(leadingArguments, paste0(argumentName, " = ",
                    .getArgumentValueRCode(obj$.piecewiseSurvivalArguments[[argumentName]], argumentName)))
            }
        }
        objNames <- setdiff(objNames, names(obj$.piecewiseSurvivalArguments))
    }

    isSurvivalObject <-
        inherits(obj, "TrialDesignPlanSurvival") ||
        inherits(obj, "SimulationResultsBaseSurvival") ||
        (inherits(obj, "AnalysisResults") && obj$getDataInput()$isDatasetSurvival())
    if (isSurvivalObject && obj[[".design"]]$sided == 1 && "directionUpper" %in% names(obj)) {
        objNames <- union(objNames, "directionUpper")
    }

    if (
        inherits(obj, "TrialDesign") &&
            !inherits(obj, "TrialDesignFixed") &&
            !inherits(obj, "TrialDesignConditionalDunnett") &&
            !("informationRates" %in% objNames) &&
            !("kMax" %in% objNames) &&
            obj$kMax != 3
        ) {
        objNames <- c("kMax", objNames)
    }

    thetaH0 <- NA_real_
    if (
        inherits(obj, "SimulationResultsSurvival") &&
            obj$isGeneratedParameter("thetaH1")
        ) {
        objNames <- c(objNames, "thetaH1")
        thetaH0 <- obj[["thetaH0"]]
    }

    if (inherits(obj, "SimulationResultsSurvival")) {
        objNames <- objNames[objNames != "allocationRatioPlanned"] # allocation1 and allocation2 are used instead
    }

    if (inherits(obj, "AnalysisResults") && grepl("Fisher", .getClassName(obj))) {
        if (!is.null(obj[["seed"]]) && length(obj$seed) == 1 && !is.na(obj$seed)) {
            if (!("iterations" %in% objNames)) {
                objNames <- c(objNames, "iterations")
            }
            if (!("seed" %in% objNames)) {
                objNames <- c(objNames, "seed")
            }
        } else if (
            !is.null(obj[[".conditionalPowerResults"]]) &&
                !is.null(obj$.conditionalPowerResults[["seed"]]) &&
                length(obj$.conditionalPowerResults$seed) == 1 &&
                !is.na(obj$.conditionalPowerResults$seed)
            ) {
            if (!("iterations" %in% objNames)) {
                objNames <- c(
                    objNames,
                    ".conditionalPowerResults$iterations"
                )
            }
            if (!("seed" %in% objNames)) {
                objNames <- c(
                    objNames,
                    ".conditionalPowerResults$seed"
                )
            }
        }
    }

    if (
        !("accrualTime" %in% objNames) &&
            !is.null(obj[[".accrualTime"]]) &&
            obj$isGeneratedOrDerivedParameter("accrualTime") &&
            obj$.accrualTime$isUserDefinedParameter("accrualTimeOriginal")
        ) {
        objNames <- c(objNames, "accrualTime")
    }

    if (
        !("accrualIntensity" %in% objNames) &&
            !is.null(obj[[".accrualTime"]]) &&
            !obj$.accrualTime$absoluteAccrualIntensityEnabled &&
            obj$isUserDefinedParameter("accrualIntensity") &&
            !all(is.na(obj$accrualIntensity))
        ) {
        objNames <- c(objNames, "accrualIntensity")
        objNames <- objNames[objNames != "accrualIntensityRelative"]
    }

    newArgumentValueNames <- character()
    if (length(newArgumentValues) > 0) {
        newArgumentValueNames <- names(newArgumentValues)
        illegalArgumentValueNames <- newArgumentValueNames[which(!(newArgumentValueNames %in% names(obj)))]
        if (length(illegalArgumentValueNames) > 0) {
            stopIllegalArgument(.pQuote(illegalArgumentValueNames), " is not a valid ", functionName, "() argument",
                functionName = "getObjectRCode",
                parameter = "illegalArgumentValueNames", value = illegalArgumentValueNames,
                relatedParameter = "functionName",
                relatedValue = functionName,
                diagnosticId = "validation.unknown_argument"
            )
        }

        defaultParams <- newArgumentValueNames[!(newArgumentValueNames %in% objNames)]
        objNames <- c(objNames, defaultParams)
    }

    if (
        inherits(obj, "TrialDesign") &&
            "informationRates" %in% objNames &&
            !("informationRates" %in% newArgumentValueNames)
        ) {
        informationRates <- obj[["informationRates"]]
        if (!is.null(informationRates) && length(informationRates) > 0) {
            kMax <- obj[["kMax"]]
            if (equals(
                    .getInformationRatesDefault(kMax),
                    informationRates,
                    tolerance = tolerance)) {
                objNames <- objNames[objNames != "informationRates"]
                if (!("kMax" %in% objNames) && kMax != 3) {
                    objNames <- c("kMax", objNames)
                }
            }
        }
    }

    if (inherits(obj, "Dataset")) {
        lines <- .getDatasetArgumentsRCodeLines(obj, complete = FALSE, digits = NA_integer_)
        argumentsRCode <- paste0(lines, collapse = ", ")
    } else {
        argumentsRCode <- ""
        arguments <- c()
        if (length(objNames) > 0) {
            for (objName in objNames) {
                if (grepl("^\\.conditionalPowerResults\\$", objName)) {
                    objName <- sub("^\\.conditionalPowerResults\\$", "", objName)
                    value <- obj$.conditionalPowerResults[[objName]]
                } else {
                    value <- obj[[objName]]
                }

                if (
                    objName == "accrualTime" &&
                        inherits(obj, "AccrualTime") &&
                        !isTRUE(obj$endOfAccrualIsUserDefined) &&
                        isTRUE(length(obj$accrualIntensity) < length(value))
                    ) {
                    value <- value[1:(length(value) - 1)]
                }
                if (
                    objName == "accrualTime" &&
                        !is.null(obj[[".accrualTime"]]) &&
                        obj$isGeneratedOrDerivedParameter("accrualTime") &&
                        obj$.accrualTime$isUserDefinedParameter("accrualTimeOriginal")
                    ) {
                    value <- obj$.accrualTime$accrualTimeOriginal
                }
                if (objName == "accrualTimeOriginal") {
                    objName <- "accrualTime"
                }

                if (objName == "accrualIntensityRelative") {
                    objName <- "accrualIntensity"
                }
                if (
                    objName == "accrualIntensity" &&
                        !is.null(obj[[".accrualTime"]]) &&
                        !obj$.accrualTime$absoluteAccrualIntensityEnabled
                    ) {
                    value <- obj$.accrualTime$accrualIntensityRelative
                }

                futilityBoundsScale <- NULL
                if (objName == "futilityBounds" && is(value, "FutilityBounds")) {
                    sourceScale <- attr(value, "sourceScale")$value
                    if (!is.null(sourceScale) && sourceScale %in% c("conditionalPower", "effectEstimate")) {
                        precondition <- c(
                            precondition,
                            getObjectRCode(
                                value,
                                prefix = ifelse(pipeOperator == "none", "futilityBounds <- ", ""),
                                postfix = pipeOperatorPostfix,
                                includeDefaultParameters = includeDefaultParameters,
                                stringWrapParagraphWidth = stringWrapParagraphWidth,
                                stringWrapPrefix = stringWrapPrefix,
                                newArgumentValues = newArgumentValues,
                                pipeOperator = pipeOperator,
                                output = "internal"
                            )
                        )
                        if (pipeOperator == "none") {
                            leadingArguments <- c(leadingArguments, "futilityBounds = futilityBounds")
                        }
                        next
                    } else {
                        futilityBoundsScale <- attr(value, "sourceScale")$value
                        if (!is.null(futilityBoundsScale) && !identical(futilityBoundsScale, "zValue")) {
                            value <- attr(value, "sourceValue")$value
                        } else {
                            futilityBoundsScale <- NULL
                        }
                    }
                }

                alpha0Scale <- NULL
                if (objName == "alpha0Vec" && is(value, "FutilityBounds")) {
                    sourceScale <- attr(value, "sourceScale")$value
                    if (!is.null(sourceScale) && sourceScale %in% c("conditionalPower", "effectEstimate")) {
                        precondition <- c(
                            precondition,
                            getObjectRCode(
                                value,
                                prefix = ifelse(pipeOperator == "none", "alpha0Vec <- ", ""),
                                postfix = pipeOperatorPostfix,
                                includeDefaultParameters = includeDefaultParameters,
                                stringWrapParagraphWidth = stringWrapParagraphWidth,
                                stringWrapPrefix = stringWrapPrefix,
                                newArgumentValues = newArgumentValues,
                                pipeOperator = pipeOperator,
                                output = "internal"
                            )
                        )
                        if (pipeOperator == "none") {
                            leadingArguments <- c(leadingArguments, "alpha0Vec = alpha0Vec")
                        }
                        next
                    } else {
                        alpha0Scale <- attr(value, "sourceScale")$value
                        if (!is.null(alpha0Scale) && !identical(alpha0Scale, "pValue")) {
                            value <- attr(value, "sourceValue")$value
                        } else {
                            alpha0Scale <- NULL
                        }
                    }
                }

                originalValue <- value
                newValue <- newArgumentValues[[objName]]
                if (!is.null(newValue)) {
                    originalValue <- newValue
                }

                value <- .getArgumentValueRCode(originalValue, objName)

                if (objName == "allocationRatioPlanned") {
                    optimumAllocationRatio <- obj[["optimumAllocationRatio"]]
                    if (!is.null(optimumAllocationRatio) && isTRUE(optimumAllocationRatio)) {
                        value <- 0
                    } else if (inherits(obj, "ParameterSet")) {
                        if (obj$isGeneratedParameter("allocationRatioPlanned")) {
                            value <- 0
                        }
                    }
                } else if (objName == "optimumAllocationRatio") {
                    objName <- "allocationRatioPlanned"
                    value <- 0
                } else if (objName == "maxNumberOfSubjects") {
                    value <- .getArgumentValueRCode(originalValue[1], objName)
                } else if (objName == "thetaH1" && length(thetaH0) == 1 && !is.na(thetaH0) && value != 1) {
                    value <- .getArgumentValueRCode(originalValue * thetaH0, objName)
                } else if (objName %in% c("nPlanned", "plannedCumSe", "plannedSe")) {
                    if (!all(is.na(originalValue))) {
                        value <- .getArgumentValueRCode(na.omit(originalValue), objName)
                    }
                }

                if (
                    objName == "calcSubjectsFunction" &&
                        obj$isUserDefinedParameter("calcSubjectsFunction") &&
                        !is.null(obj[["calcSubjectsFunction"]])
                    ) {
                    value <- "calcSubjectsFunction"
                } else if (
                    objName == "calcEventsFunction" &&
                        obj$isUserDefinedParameter("calcEventsFunction") &&
                        !is.null(obj[["calcEventsFunction"]])
                    ) {
                    value <- "calcEventsFunction"
                }

                if ((objName == "twoSidedPower" && isFALSE(originalValue)) || objName == "accrualIntensityRelative") {
                    # do not add
                    # arguments <- c(arguments, paste0(name, "_DoNotAdd"))
                } else {
                    argument <- NULL
                    if (length(value) > 0 && nchar(as.character(value)) > 0) {
                        if (!all(is.na(value)) && !all(grepl("^NA(_(real|integer|character)_)?$", as.character(value)))) {
                            argument <- paste0(objName, " = ", value)
                        }
                    } else {
                        argument <- objName
                    }
                    if (!is.null(argument) && !(argument %in% leadingArguments)) {
                        arguments <- c(arguments, argument)
                    }

                    if (!is.null(futilityBoundsScale)) {
                        arguments <- c(arguments, paste0('futilityBoundsScale = "', futilityBoundsScale, '"'))
                    }
                    if (!is.null(alpha0Scale)) {
                        arguments <- c(arguments, paste0('alpha0Scale = "', alpha0Scale, '"'))
                    }
                }
            }
        }

        if (inherits(obj, "TrialDesignPlanSurvival") || inherits(obj, "SimulationResultsSurvival")) {
            if (
                !("accrualTime" %in% objNames) &&
                    obj$isGeneratedOrDerivedParameter("accrualTime") &&
                    !all(is.na(obj$accrualTime))
                ) {
                # case 2: follow-up time and absolute intensity given
                accrualType2 <- (length(obj$accrualIntensity) == 1 &&
                    obj$accrualIntensity >= 1 &&
                    obj$isUserDefinedParameter("accrualIntensity") &&
                    obj$isUserDefinedParameter("followUpTime") &&
                    obj$isGeneratedParameter("maxNumberOfSubjects"))

                if (!accrualType2) {
                    accrualTime <- .getArgumentValueRCode(obj$accrualTime, "accrualTime")
                    if (
                        length(obj$accrualTime) > 1 &&
                            length(obj$accrualTime) == length(obj$accrualIntensity) &&
                            (obj$isUserDefinedParameter("maxNumberOfSubjects") ||
                                obj$isUserDefinedParameter("followUpTime"))
                        ) {
                        accrualTime <- .getArgumentValueRCode(
                            obj$accrualTime[1:(length(obj$accrualTime) - 1)],
                            "accrualTime"
                        )
                    }

                    if (
                        !identical(accrualTime, c(0, 12)) &&
                            !identical(accrualTime, c(0L, 12L)) &&
                            getParameterType(obj$.accrualTime, "accrualTime") != C_PARAM_GENERATED
                        ) {
                        accrualTimeArg <- paste0("accrualTime = ", accrualTime)

                        index <- which(grepl("^accrualIntensity", arguments))
                        if (length(index) == 1 && index > 1) {
                            arguments <- c(arguments[1:(index - 1)], accrualTimeArg, arguments[index:length(arguments)])
                        } else {
                            arguments <- c(arguments, accrualTimeArg)
                        }
                    }
                } else if (obj$isUserDefinedParameter("followUpTime")) {
                    arguments <- c(arguments, "accrualTime = 0")
                }
            }

            accrualIntensityRelative <- obj$.accrualTime$accrualIntensityRelative
            if (
                !("accrualIntensity" %in% objNames) &&
                    !all(is.na(accrualIntensityRelative)) &&
                    obj$.accrualTime$isUserDefinedParameter("accrualIntensityRelative")
                ) {
                arguments <- c(
                    arguments,
                    paste0(
                        "accrualIntensity = ",
                        .getArgumentValueRCode(accrualIntensityRelative, "accrualIntensity")
                    )
                )
            }

            if (
                !("maxNumberOfSubjects" %in% objNames) &&
                    obj$.accrualTime$isUserDefinedParameter("maxNumberOfSubjects") &&
                    !(obj$.getParameterType("followUpTime") %in% c(C_PARAM_USER_DEFINED, C_PARAM_DEFAULT_VALUE))
                ) {
                arguments <- c(
                    arguments,
                    paste0(
                        "maxNumberOfSubjects = ",
                        .getArgumentValueRCode(obj$maxNumberOfSubjects[1], "maxNumberOfSubjects")
                    )
                )
            }
        } else if (inherits(obj, "AnalysisResults")) {
            arguments <- c(arguments, paste0("stage = ", obj$.stageResults$stage))
        } else if (inherits(obj, "StageResults")) {
            arguments <- c(arguments, paste0("stage = ", obj$stage))
        }

        if (length(arguments) > 0) {
            argumentsRCode <- paste0(argumentsRCode, arguments, collapse = ", ")
        }
    }

    if (!is.null(leadingArguments) && length(leadingArguments) > 0) {
        leadingArguments <- unique(leadingArguments)
        leadingArguments <- paste0(leadingArguments, collapse = ", ")
        if (nchar(argumentsRCode) > 0) {
            argumentsRCode <- paste0(leadingArguments, ", ", argumentsRCode)
        } else {
            argumentsRCode <- leadingArguments
        }
    }

    rCode <- paste0(prefix, functionName, "(", argumentsRCode, ")")
    .formatRCode(
        rCode = rCode,
        precondition = precondition,
        stringWrapParagraphWidth = stringWrapParagraphWidth,
        postfix = postfix,
        stringWrapPrefix = stringWrapPrefix,
        pipeOperator = pipeOperator,
        pipeOperatorPostfix = pipeOperatorPostfix,
        output = output,
        explicitPrint = explicitPrint
    )
}

.formatRCode <- function(
        rCode,
        precondition,
        stringWrapParagraphWidth,
        postfix,
        stringWrapPrefix,
        pipeOperator,
        pipeOperatorPostfix,
        output,
        explicitPrint) {
    if (any(postfix != "")) {
        if (length(postfix) > 1 && grepl("(\\|>)|(%>%)", postfix[1])) {
            if (!grepl("(\\|>|%>%) *$", rCode[length(rCode)])) {
                rCode <- paste0(rCode, postfix[1])
            }
            if (length(postfix) > 1) {
                rCode <- c(rCode, paste0(postfix[2:length(postfix)], collapse = ""))
            }
        } else {
            rCode <- paste0(rCode, paste0(postfix, collapse = ""))
        }
    }
    
    if (output != "internal" && explicitPrint) {
        if (pipeOperator == "none") {
            rCode <- paste0("print(", rCode, ")")
        } else {
            rCode[length(rCode)] <- paste0(rCode[length(rCode)], pipeOperatorPostfix)
            rCode <- c(rCode, "print()")
        }
    }

    rCode <- c(.getUniquePreconditionRCode(precondition), rCode)

    if (
        !is.null(stringWrapParagraphWidth) &&
            length(stringWrapParagraphWidth) == 1 &&
            !is.na(stringWrapParagraphWidth) &&
            is.numeric(stringWrapParagraphWidth) &&
            stringWrapParagraphWidth >= 10 &&
            !is.null(stringWrapPrefix) &&
            length(stringWrapPrefix) == 1 &&
            !is.na(stringWrapPrefix) &&
            is.character(stringWrapPrefix)
        ) {
        rCodeNew <- character()
        for (rCodeLine in rCode) {
            for (i in 12:2) {
                rCodeLine <- gsub(
                    pattern = paste(rep(" ", i), collapse = ""),
                    replacement = paste(rep("_", i), collapse = ""),
                    x = rCodeLine
                )
            }
            if (!grepl("^__", rCodeLine)) {
                rCodeLine <- gsub(" = ", "_=_", rCodeLine)
                rCodeLines <- strwrap(rCodeLine, width = stringWrapParagraphWidth - 2)
                rCodeLines <- gsub("_=_", " = ", rCodeLines)
            } else {
                rCodeLines <- rCodeLine
            }
            if (length(rCodeLines) > 1) {
                for (i in 2:length(rCodeLines)) {
                    if (grepl("^ *(\\|>|%>%) *", rCodeLines[i])) {
                        rCodeLines[i - 1] <- paste0(rCodeLines[i - 1], pipeOperatorPostfix)
                        rCodeLines[i] <- sub("^ *(\\|>|%>%) *", "", rCodeLines[i])
                    } else if (!grepl("^ *([a-zA-Z0-9]+ *<-)|(^ *get[a-zA-Z]+\\()|summary\\(", rCodeLines[i])) {
                        rCodeLines[i] <- paste0(stringWrapPrefix, rCodeLines[i])
                    }
                }
            }
            for (i in 12:2) {
                rCodeLines <- gsub(
                    pattern = paste(rep("_", i), collapse = ""),
                    replacement = paste(rep(" ", i), collapse = ""),
                    x = rCodeLines
                )
            }
            rCodeLines <- rCodeLines[nchar(trimws(rCodeLines)) > 0]
            rCodeNew <- c(rCodeNew, rCodeLines)
        }
        rCode <- rCodeNew
    }

    if (output %in% c("vector", "internal")) {
        return(rCode)
    }

    if (output == "cat") {
        collapse <- "\n"
        if (pipeOperator != "none") {
            collapse <- paste0("\n", stringWrapPrefix)
        }
        cat(paste0(rCode, collapse = collapse), "\n")
        return(invisible(rCode))
    }

    if (output == "markdown") {
        collapse <- "\n"
        if (pipeOperator != "none") {
            collapse <- paste0("\n", stringWrapPrefix)
            if (explicitPrint) {
                rCode <- gsub("print\\(\\)", "print(markdown = TRUE)", rCode)
            }
        }

        return(paste0(rCode, collapse = collapse))
    }

    if (output == "test") {
        .rpactMessage("Evaluate and parse the following code:")
        cat(rCode, "\n")
        x <- eval(parse(text = rCode))
        return(invisible(x))
    }

    return(invisible(rCode))
}
