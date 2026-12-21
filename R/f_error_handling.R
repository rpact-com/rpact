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
NULL

.getErrorMessage <- function(...) {
    return(paste0(unlist(list(...)), collapse = ""))
}

.getErrorCall <- function(call = NULL, asCharacter = TRUE) {
    if (isTRUE(asCharacter)) {
        return(sys.calls()[[1]])
    }

    if (!is.null(call)) {
        return(call)
    }

    if (sys.nframe() > 3L) {
        return(sys.call(-3L))
    }

    return(sys.call())
}

.stripErrorExceptionType <- function(message, exceptionType) {
    if (startsWith(message, exceptionType)) {
        return(substring(message, nchar(exceptionType) + 1L))
    }

    return(message)
}

.formatConsoleConditionMessage <- function(message, prefixWidth, exceptionType = "") {
    fullMessage <- paste0(exceptionType, message)
    width <- getOption("width")
    firstLineWidth <- max(1L, width - prefixWidth)
    if (grepl("[\r\n]", message) || nchar(fullMessage, type = "width") <= firstLineWidth ||
            !nzchar(trimws(message))) {
        return(fullMessage)
    }

    lines <- character()
    if (nzchar(exceptionType)) {
        lines <- strwrap(trimws(exceptionType), width = firstLineWidth + 1L)
    }
    tokenPattern <- r"{(?:[[:alnum:]_.:]+\([^()]*\)|"[^"]*"|'[^']*'|`[^`]*`)[[:punct:]]*|\S+}"
    tokens <- regmatches(message, gregexpr(tokenPattern, message, perl = TRUE))[[1L]]
    line <- ""
    previous <- ""
    for (token in tokens) {
        lineWidth <- if (length(lines)) {
            width
        } else {
            firstLineWidth
        }
        sentenceStart <- grepl("[[:alpha:]]{3}[.!?]$", previous) && grepl("^[[:upper:]][[:lower:]]", token)
        if (!nzchar(line)) {
            line <- token
        } else if (sentenceStart || nchar(line, type = "width") + 1L + nchar(token, type = "width") > lineWidth) {
            lines <- c(lines, line)
            line <- token
        } else {
            line <- paste(line, token)
        }
        previous <- token
    }
    return(paste(c(lines, line), collapse = "\n"))
}

#'
#' @title
#' Configure Console Formatting for a Condition
#'
#' @description
#' Retains the condition's own message and classes while configuring its
#' console display.
#'
#' @param condition The condition to format.
#' @param prefixWidth Width reserved for the base R console prefix.
#' @param exceptionType Exception prefix, if present in the condition message.
#' @param defaultCondition Whether this is an rpact-created default condition.
#'
#' @return The condition with console-formatting metadata.
#'
#' @noRd
#'
.setConsoleConditionFormatting <- function(condition, prefixWidth, exceptionType = "", defaultCondition = FALSE) {
    message <- conditionMessage(condition)
    if (!startsWith(message, exceptionType)) {
        exceptionType <- ""
    }
    consoleMessage <- .stripErrorExceptionType(message, exceptionType)
    if (is.list(condition)) {
        condition$consoleMessage <- consoleMessage
        condition$consoleExceptionType <- exceptionType
        condition$consolePrefixWidth <- prefixWidth
    } else {
        attr(condition, "rpact.consoleMessage") <- consoleMessage
        attr(condition, "rpact.consoleExceptionType") <- exceptionType
        attr(condition, "rpact.consolePrefixWidth") <- prefixWidth
    }
    conditionClasses <- class(condition)
    if (defaultCondition) {
        baseClass <- if (inherits(condition, "simpleError")) {
            "simpleError"
        } else {
            "simpleWarning"
        }
        class(condition) <- append(conditionClasses, "rpact_console_condition",
            after = match(baseClass, conditionClasses) - 1L)
    } else {
        class(condition) <- unique(c("rpact_console_condition", conditionClasses))
    }
    return(condition)
}

#'
#' @title
#' Format Conditions for Console Signalling
#'
#' @description
#' Preserves the condition message for handlers while formatting the message
#' passed by base R's condition signalling functions to its console handlers.
#'
#' @param c An rpact condition using the console formatter.
#'
#' @return The condition message, formatted for console signalling when needed.
#'
#' @export
#'
#' @noRd
#'
conditionMessage.rpact_console_condition <- function(c) {
    # Base stop() and warning() obtain their display text before signalling the condition.
    # Later calls by handlers must receive the original message instead.
    signallingFrame <- sys.nframe() - 2L
    if (signallingFrame > 0L) {
        signallingFunction <- sys.function(signallingFrame)
        if (identical(signallingFunction, base::warning) && isTRUE(getOption("warn", 0) >= 2)) {
            return(NextMethod())
        }
        if (identical(signallingFunction, base::stop) || identical(signallingFunction, base::warning)) {
            if (is.list(c)) {
                return(.formatConsoleConditionMessage(c$consoleMessage,
                    prefixWidth = c$consolePrefixWidth, exceptionType = c$consoleExceptionType))
            }
            return(.formatConsoleConditionMessage(attr(c, "rpact.consoleMessage"),
                prefixWidth = attr(c, "rpact.consolePrefixWidth"),
                exceptionType = attr(c, "rpact.consoleExceptionType")))
        }
    }
    return(NextMethod())
}

#'
#' @title
#' Create an Error Condition
#'
#' @description
#' Uses a configured condition factory or constructs the default error condition.
#'
#' @param message The message supplied to the condition factory.
#' @param ... Structured diagnostic fields passed to the factory.
#' @param factoryKey Option identifying the specific condition factory.
#' @param code,category,class Error classification values.
#' @param call The originating call.
#' @param diagnosticId Stable identifier for the diagnostic rule.
#' @param context Additional diagnostic information.
#' @param fallbackMessage Message used by the default error condition.
#'
#' @return An error condition.
#'
#' @noRd
#'
.createCondition <- function(
        message,
        ...,
        factoryKey,
        code = NULL,
        category = NULL,
        class = NULL,
        call = NULL,
        diagnosticId = NULL,
        context = NULL,
        fallbackMessage = message) {
    factory <- getOption(factoryKey)
    if (!is.function(factory)) {
        factory <- getOption("rpact.error.factory.condition")
    }

    if (is.function(factory)) {
        condition <- tryCatch(
            {
                # Omit absent optional fields for compatibility with existing factories.
                # Quote language-valued arguments so diagnostic calls are not evaluated.
                factoryArguments <- list(
                    message = message, 
                    ..., 
                    code = code, 
                    category = category,
                    call = call, 
                    class = class
                )
                if (!is.null(diagnosticId)) {
                    factoryArguments$diagnosticId <- diagnosticId
                }
                if (!is.null(context)) {
                    factoryArguments$context <- context
                }
                do.call(factory, factoryArguments, quote = TRUE)
            },
            error = function(e) {
                .rpactMessage("Error in condition factory: ", e$message)
                return(NULL)
            }
        )
        if (inherits(condition, "condition")) {
            return(condition)
        }
    }

    condition <- simpleError(fallbackMessage, call = NULL)
    class(condition) <- unique(c(class, class(condition)))
    attr(condition, "rpact.default.condition") <- TRUE
    return(condition)
}

#'
#' @title
#' Signal an rpact Error
#'
#' @description
#' Creates and signals an error, preserving the raw message for condition handlers.
#'
#' @param message The error message without its exception prefix.
#' @param ... Structured diagnostic fields passed to the condition factory.
#' @param exceptionType The exception prefix.
#' @param factoryKey Option identifying the specific condition factory.
#' @param code,category,class Error classification values.
#' @param call The originating call.
#' @param diagnosticId Stable identifier for the diagnostic rule.
#' @param context Additional diagnostic information.
#'
#' @noRd
#'
.stopWithError <- function(
        message,
        ...,
        exceptionType,
        factoryKey,
        code,
        category,
        class,
        call = NULL,
        diagnosticId = NULL,
        context = NULL) {
    message <- .stripErrorExceptionType(message, exceptionType)
    condition <- .createCondition(
        message = paste0(exceptionType, message),
        ...,
        factoryKey = factoryKey,
        code = code,
        category = category,
        class = class,
        call = call,
        diagnosticId = diagnosticId,
        context = context,
        fallbackMessage = paste0(exceptionType, message)
    )
    defaultCondition <- isTRUE(attr(condition, "rpact.default.condition"))
    if (defaultCondition) {
        attr(condition, "rpact.default.condition") <- NULL
    }
    # Base stop() handles non-list conditions differently; preserve that behavior.
    if (is.list(condition)) {
        condition <- .setConsoleConditionFormatting(condition, prefixWidth = 8L,
            exceptionType = exceptionType, defaultCondition = defaultCondition)
    }
    stop(condition)
}

#'
#' @examples
#' stopRuntimeIssue("An error occurred")
#'
#' @noRd
#'
stopRuntimeIssue <- function(
        ...,
        parameter = NULL,
        value = NULL,
        constraint = NULL,
        functionName = NULL,
        relatedParameter = NULL,
        relatedValue = NULL,
        call = NULL,
        diagnosticId = NULL,
        context = NULL) {
    call <- .getErrorCall(call = call)
    message <- .getErrorMessage(...)
    .stopWithError(
        message,
        functionName = functionName,
        parameter = parameter,
        value = value,
        constraint = constraint,
        relatedParameter = relatedParameter,
        relatedValue = relatedValue,
        diagnosticId = diagnosticId,
        context = context,
        exceptionType = C_EXCEPTION_TYPE_RUNTIME_ISSUE,
        factoryKey = "rpact.error.factory.runtime.issue.condition",
        code = "RUNTIME_ISSUE",
        category = "runtime_issue",
        class = c("rpact_runtime_issue_error", "rpact_error"),
        call = call
    )
}

#'
#' @examples
#' stopIllegalArgument("An error occurred")
#'
#' @noRd
#'
stopIllegalArgument <- function(
        ...,
        parameter = NULL,
        value = NULL,
        constraint = NULL,
        functionName = NULL,
        relatedParameter = NULL,
        relatedValue = NULL,
        call = NULL,
        diagnosticId = NULL,
        context = NULL) {
    call <- .getErrorCall(call = call)
    message <- .getErrorMessage(...)
    .stopWithError(
        message,
        functionName = functionName,
        parameter = parameter,
        value = value,
        constraint = constraint,
        relatedParameter = relatedParameter,
        relatedValue = relatedValue,
        diagnosticId = diagnosticId,
        context = context,
        exceptionType = C_EXCEPTION_TYPE_ILLEGAL_ARGUMENT,
        factoryKey = "rpact.error.factory.illegal.argument.condition",
        code = "ILLEGAL_ARGUMENT",
        category = "invalid_user_input",
        class = c("rpact_illegal_argument_error", "rpact_input_error"),
        call = call
    )
}

stopIllegalDataInput <- function(
        ...,
        parameter = NULL,
        value = NULL,
        constraint = NULL,
        functionName = NULL,
        relatedParameter = NULL,
        relatedValue = NULL,
        call = NULL,
        diagnosticId = NULL,
        context = NULL) {
    call <- .getErrorCall(call = call)
    message <- .getErrorMessage(...)
    .stopWithError(
        message,
        functionName = functionName,
        parameter = parameter,
        value = value,
        constraint = constraint,
        relatedParameter = relatedParameter,
        relatedValue = relatedValue,
        diagnosticId = diagnosticId,
        context = context,
        exceptionType = C_EXCEPTION_TYPE_ILLEGAL_DATA_INPUT,
        factoryKey = "rpact.error.factory.illegal.data.input.condition",
        code = "ILLEGAL_DATA_INPUT",
        category = "invalid_data_input",
        class = c("rpact_illegal_data_input_error", "rpact_input_error"),
        call = call
    )
}

stopConflictingArguments <- function(
        ...,
        parameter = NULL,
        value = NULL,
        constraint = NULL,
        functionName = NULL,
        relatedParameter = NULL,
        relatedValue = NULL,
        call = NULL,
        diagnosticId = NULL,
        context = NULL) {
    call <- .getErrorCall(call = call)
    message <- .getErrorMessage(...)
    .stopWithError(
        message,
        functionName = functionName,
        parameter = parameter,
        value = value,
        constraint = constraint,
        relatedParameter = relatedParameter,
        relatedValue = relatedValue,
        diagnosticId = diagnosticId,
        context = context,
        exceptionType = C_EXCEPTION_TYPE_CONFLICTING_ARGUMENTS,
        factoryKey = "rpact.error.factory.conflicting.arguments.condition",
        code = "CONFLICTING_ARGUMENTS",
        category = "invalid_user_input",
        class = c("rpact_conflicting_arguments_error", "rpact_input_error"),
        call = call
    )
}

stopArgumentOutOfRange <- function(
        ...,
        parameter = NULL,
        value = NULL,
        constraint = NULL,
        functionName = NULL,
        relatedParameter = NULL,
        relatedValue = NULL,
        lowerBound = NULL,
        upperBound = NULL,
        call = NULL,
        diagnosticId = NULL,
        context = NULL) {
    call <- .getErrorCall(call = call)
    message <- .getErrorMessage(...)
    .stopWithError(
        message,
        functionName = functionName,
        parameter = parameter,
        value = value,
        constraint = constraint,
        relatedParameter = relatedParameter,
        relatedValue = relatedValue,
        diagnosticId = diagnosticId,
        context = context,
        lowerBound = lowerBound,
        upperBound = upperBound,
        exceptionType = C_EXCEPTION_TYPE_ARGUMENT_OUT_OF_RANGE,
        factoryKey = "rpact.error.factory.argument.out.of.range.condition",
        code = "ARGUMENT_OUT_OF_RANGE",
        category = "invalid_user_input",
        class = c("rpact_argument_out_of_range_error", "rpact_input_error"),
        call = call
    )
}

stopArgumentLengthOutOfBounds <- function(
        ...,
        parameter = NULL,
        value = NULL,
        constraint = NULL,
        functionName = NULL,
        relatedParameter = NULL,
        relatedValue = NULL,
        lowerBound = NULL,
        upperBound = NULL,
        expectedLength = NULL,
        actualLength = NULL,
        call = NULL,
        diagnosticId = NULL,
        context = NULL) {
    call <- .getErrorCall(call = call)
    message <- .getErrorMessage(...)
    .stopWithError(
        message,
        functionName = functionName,
        parameter = parameter,
        value = value,
        constraint = constraint,
        relatedParameter = relatedParameter,
        relatedValue = relatedValue,
        diagnosticId = diagnosticId,
        context = context,
        lowerBound = lowerBound,
        upperBound = upperBound,
        expectedLength = expectedLength,
        actualLength = actualLength,
        exceptionType = C_EXCEPTION_TYPE_ARGUMENT_LENGTH_OUT_OF_RANGE,
        factoryKey = "rpact.error.factory.argument.length.out.of.range.condition",
        code = "ARGUMENT_LENGTH_OUT_OF_RANGE",
        category = "invalid_user_input",
        class = c("rpact_argument_length_out_of_range_error", "rpact_input_error"),
        call = call
    )
}

stopIndexOutOfBounds <- function(
        ...,
        parameter = NULL,
        value = NULL,
        constraint = NULL,
        functionName = NULL,
        relatedParameter = NULL,
        relatedValue = NULL,
        lowerBound = NULL,
        upperBound = NULL,
        index = NULL,
        call = NULL,
        diagnosticId = NULL,
        context = NULL) {
    call <- .getErrorCall(call = call)
    message <- .getErrorMessage(...)
    .stopWithError(
        message,
        functionName = functionName,
        parameter = parameter,
        value = value,
        constraint = constraint,
        relatedParameter = relatedParameter,
        relatedValue = relatedValue,
        diagnosticId = diagnosticId,
        context = context,
        lowerBound = lowerBound,
        upperBound = upperBound,
        index = index,
        exceptionType = C_EXCEPTION_TYPE_INDEX_OUT_OF_BOUNDS,
        factoryKey = "rpact.error.factory.index.out.of.bounds.condition",
        code = "INDEX_OUT_OF_BOUNDS",
        category = "invalid_user_input",
        class = c("rpact_index_out_of_bounds_error", "rpact_input_error"),
        call = call
    )
}

stopMissingArgument <- function(
        ...,
        parameter = NULL,
        value = NULL,
        constraint = NULL,
        functionName = NULL,
        relatedParameter = NULL,
        relatedValue = NULL,
        call = NULL,
        diagnosticId = NULL,
        context = NULL) {
    call <- .getErrorCall(call = call)
    message <- .getErrorMessage(...)
    .stopWithError(
        message,
        functionName = functionName,
        parameter = parameter,
        value = value,
        constraint = constraint,
        relatedParameter = relatedParameter,
        relatedValue = relatedValue,
        diagnosticId = diagnosticId,
        context = context,
        exceptionType = C_EXCEPTION_TYPE_MISSING_ARGUMENT,
        factoryKey = "rpact.error.factory.missing.argument.condition",
        code = "MISSING_ARGUMENT",
        category = "invalid_user_input",
        class = c("rpact_missing_argument_error", "rpact_input_error"),
        call = call
    )
}

stopArgumentUnknown <- function(
        ...,
        parameter = NULL,
        value = NULL,
        constraint = NULL,
        functionName = NULL,
        relatedParameter = NULL,
        relatedValue = NULL,
        call = NULL,
        diagnosticId = NULL,
        context = NULL) {
    call <- .getErrorCall(call = call)
    message <- .getErrorMessage(...)
    .stopWithError(
        message,
        functionName = functionName,
        parameter = parameter,
        value = value,
        constraint = constraint,
        relatedParameter = relatedParameter,
        relatedValue = relatedValue,
        diagnosticId = diagnosticId,
        context = context,
        exceptionType = C_EXCEPTION_TYPE_UNKNOWN_ARGUMENT,
        factoryKey = "rpact.error.factory.unknown.argument.condition",
        code = "UNKNOWN_ARGUMENT",
        category = "invalid_user_input",
        class = c("rpact_unknown_argument_error", "rpact_input_error"),
        call = call
    )
}

stopIncompleteArguments <- function(
        ...,
        parameter = NULL,
        value = NULL,
        constraint = NULL,
        functionName = NULL,
        relatedParameter = NULL,
        relatedValue = NULL,
        missingParameters = NULL,
        definedParameters = NULL,
        call = NULL,
        diagnosticId = NULL,
        context = NULL) {
    call <- .getErrorCall(call = call)
    message <- .getErrorMessage(...)
    .stopWithError(
        message,
        functionName = functionName,
        parameter = parameter,
        value = value,
        constraint = constraint,
        relatedParameter = relatedParameter,
        relatedValue = relatedValue,
        diagnosticId = diagnosticId,
        context = context,
        missingParameters = missingParameters,
        definedParameters = definedParameters,
        exceptionType = C_EXCEPTION_TYPE_INCOMPLETE_ARGUMENTS,
        factoryKey = "rpact.error.factory.incomplete.arguments.condition",
        code = "INCOMPLETE_ARGUMENTS",
        category = "invalid_user_input",
        class = c("rpact_incomplete_arguments_error", "rpact_input_error"),
        call = call
    )
}
