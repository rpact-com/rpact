## |
## |  rpact: Confirmatory Adaptive Clinical Trial Design and Analysis
## |  This file is part of the rpact R package.
## |
## |  RPACT — Statistical Tools for Drug Development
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

#'
#' @title
#' Fisher Information
#'
#' @description
#' An R6 result class containing Fisher information calculated by
#' \code{\link[=getFisherInformation]{getFisherInformation()}} together with
#' its analysis stages, information type, and planning situations.
#'
#' @details
#' Objects of this class cannot be created directly. Use
#' \code{\link[=getFisherInformation]{getFisherInformation()}} instead.
#'
#' The public fields \code{information}, \code{type}, \code{stage}, and
#' \code{situations} describe the calculated values. The originating design
#' plan is retained privately so that the complete object can be piped into
#' \code{\link[=getFutilityBounds]{getFutilityBounds()}} without exposing or
#' duplicating that potentially large object in the printed result.
#'
#' Use \code{as.numeric()} to obtain the information values as a plain numeric
#' vector (column by column, i.e., all stages within each situation),
#' \code{as.matrix()} to obtain a stage-by-situation matrix, and
#' \code{as.data.frame()} to obtain a long-format data frame;
#' \code{is.finite()}, \code{is.infinite()}, \code{is.nan()}, and \code{is.na()}
#' to check the information values for finiteness, infiniteness, NaN, and NA,
#' respectively, and \code{length()} to obtain the number of information values.
#'
#' Use \code{print(x, markdown = TRUE)} or
#' \code{print(summary(x), markdown = TRUE)} to obtain Markdown tables.
#'
#' @field information A numeric value, vector, or matrix with the calculated
#'   Fisher information.
#' @field type Either \code{"cumulative"} or \code{"stageWise"}.
#' @field stage Integer vector identifying the represented analysis stages.
#' @field situations Optional character vector identifying the represented
#'   planning situations.
#' @param x A \code{FisherInformation} object.
#' @param ... Additional arguments passed to the respective method.
#' @param row.names Ignored.
#' @param optional Ignored.
#' @param markdown Whether to return Markdown output. The default uses the rpact
#'   Markdown output setting.
#'
#' @include class_core_parameter_set.R
#' @include f_core_utilities.R
#'
#' @keywords internal
#'
FisherInformation <- R6::R6Class(
    "FisherInformation",
    inherit = ParameterSet,
    private = list(
        designPlan = NULL
    ),
    public = list(
        information = NULL,
        type = NULL,
        stage = NULL,
        situations = NULL,
        initialize = function(information, type, stage, situations = NULL, designPlan = NULL) {
            self$information <- information
            self$type <- type
            self$stage <- stage
            self$situations <- situations
            private$designPlan <- designPlan

            super$initialize()
            self$.setParameterType("information", C_PARAM_GENERATED)
            self$.setParameterType("type", C_PARAM_DERIVED)
            self$.setParameterType("stage", C_PARAM_DERIVED)
            self$.setParameterType("situations", C_PARAM_DERIVED)
        },
        .getDesignPlan = function() {
            return(private$designPlan)
        },
        show = function(...) {
            return(self$.show(..., consoleOutputEnabled = TRUE))
        },
        .show = function(..., showType = 1, consoleOutputEnabled = FALSE) {
            self$.resetCat()
            if (showType == 2) {
                return(super$.show(..., showType = showType, consoleOutputEnabled = consoleOutputEnabled))
            }
            if (consoleOutputEnabled) {
                return(.showFisherInformationConsole(self, ...))
            }

            informationMatrix <- as.matrix(self)
            self$.cat(.getFisherInformationHeading(self, informationMatrix), ":\n\n",
                heading = 1, consoleOutputEnabled = FALSE
            )
            .showFisherInformationTable(self, informationMatrix, consoleOutputEnabled = FALSE)
        },
        .toString = function(startWithUpperCase = FALSE) {
            return("Fisher information")
        }
    )
)

.getFisherInformationMatrix <- function(x) {
    values <- x$information
    stage <- x$stage

    if (!is.numeric(values) || length(values) == 0L) {
        stopIllegalArgument(
            .pQuote("information"), " field of ", .pQuote("x"), " must contain numeric values",
            functionName = "as.matrix.FisherInformation",
            parameter = "information",
            value = values
        )
    }
    if (!is.numeric(stage) || length(stage) == 0L || anyNA(stage)) {
        stopIllegalArgument(
            .pQuote("stage"), " field of ", .pQuote("x"), " must identify at least one stage",
            functionName = "as.matrix.FisherInformation",
            parameter = "stage",
            value = stage
        )
    }

    if (!is.null(dim(values))) {
        if (nrow(values) != length(stage)) {
            stopIllegalArgument(
                "number of rows in the ", .pQuote("information"), " field must equal the length of ",
                .pQuote("stage"),
                functionName = "as.matrix.FisherInformation",
                parameter = "information",
                value = values,
                relatedParameter = "stage",
                relatedValue = stage
            )
        }
        result <- matrix(
            as.numeric(values),
            nrow = nrow(values),
            ncol = ncol(values),
            dimnames = dimnames(values)
        )
    } else if (length(stage) == 1L) {
        result <- matrix(as.numeric(values), nrow = 1L)
    } else {
        if (length(values) != length(stage)) {
            stopIllegalArgument(
                "length of the ", .pQuote("information"), " field must equal the length of ",
                .pQuote("stage"), " for a single planning situation",
                functionName = "as.matrix.FisherInformation",
                parameter = "information",
                value = values,
                relatedParameter = "stage",
                relatedValue = stage
            )
        }
        result <- matrix(as.numeric(values), ncol = 1L)
    }

    if (length(stage) == nrow(result)) {
        rownames(result) <- paste0("Stage ", stage)
    }
    if (!is.null(x$situations)) {
        if (length(x$situations) != ncol(result)) {
            stopIllegalArgument(
                "length of the ", .pQuote("situations"), " field must equal the number of information columns",
                functionName = "as.matrix.FisherInformation",
                parameter = "situations",
                value = x$situations
            )
        }
        colnames(result) <- x$situations
    }
    return(result)
}

#' @rdname FisherInformation
#' @export
as.matrix.FisherInformation <- function(x, ...) {
    .warnInCaseOfUnknownArguments(functionName = "as.matrix", ...)
    return(.getFisherInformationMatrix(x))
}

#' @rdname FisherInformation
#' @export
as.double.FisherInformation <- function(x, ...) {
    .warnInCaseOfUnknownArguments(functionName = "as.numeric", ...)
    return(as.numeric(x$information))
}

#' @rdname FisherInformation
#' @export
is.finite.FisherInformation <- function(x) {
    return(is.finite(x$information))
}

#' @rdname FisherInformation
#' @export
is.infinite.FisherInformation <- function(x) {
    return(is.infinite(x$information))
}

#' @rdname FisherInformation
#' @export
is.nan.FisherInformation <- function(x) {
    return(is.nan(x$information))
}

#' @rdname FisherInformation
#' @export
is.na.FisherInformation <- function(x) {
    return(is.na(x$information))
}

#' @rdname FisherInformation
#' @export
as.data.frame.FisherInformation <- function(x, row.names = NULL, optional = FALSE, ...) {
    .warnInCaseOfUnknownArguments(functionName = "as.data.frame", ...)
    informationMatrix <- as.matrix(x)
    situations <- colnames(informationMatrix)
    if (is.null(situations)) {
        situations <- paste0("situation ", seq_len(ncol(informationMatrix)))
    }

    result <- data.frame(
        Stage = rep(x$stage, times = ncol(informationMatrix)),
        Situation = rep(situations, each = nrow(informationMatrix)),
        information = as.numeric(informationMatrix),
        check.names = FALSE,
        stringsAsFactors = FALSE
    )
    names(result)[3] <- "Fisher information"
    return(result)
}

#' @rdname FisherInformation
#' @export
length.FisherInformation <- function(x) {
    return(length(x$information))
}

#' @rdname FisherInformation
#' @export
dim.FisherInformation <- function(x) {
    return(dim(x$information))
}

#' @rdname FisherInformation
#' @export
rownames.FisherInformation <- function(x) {
    return(rownames(x$information))
}

.getFisherInformationHeading <- function(x, informationMatrix) {
    typeDescription <- paste(
        .firstCharacterToUpperCase(.formatCamelCaseSingleWord(x$type, sep = "-")),
        "Fisher information"
    )
    nStages <- length(x$stage)
    nSituations <- ncol(informationMatrix)

    if (nStages == 1L) {
        heading <- paste0(typeDescription, " at stage ", x$stage)
        if (nSituations == 1L && !is.null(x$situations)) {
            heading <- paste0(heading, " (", x$situations, ")")
        } else if (nSituations > 1L) {
            heading <- paste0(heading, " by situation")
        }
    } else {
        heading <- paste0(typeDescription, " by stage")
        if (nSituations == 1L && !is.null(x$situations)) {
            heading <- paste0(heading, " (", x$situations, ")")
        } else if (nSituations > 1L) {
            heading <- paste0(heading, " and situation")
        }
    }
    return(heading)
}

.showFisherInformationTable <- function(object, informationMatrix, digits = NULL, consoleOutputEnabled) {
    if (is.null(colnames(informationMatrix))) {
        if (ncol(informationMatrix) == 1L) {
            colnames(informationMatrix) <- "Fisher information"
        } else {
            colnames(informationMatrix) <- paste("Situation", seq_len(ncol(informationMatrix)))
        }
    }
    if (!is.null(digits)) {
        informationMatrix[] <- .formatSummaryValues(as.numeric(informationMatrix), digits = digits)
    }
    if (consoleOutputEnabled) {
        print(informationMatrix, quote = FALSE)
        return(invisible())
    }
    .showMatrix(object, informationMatrix, digits = NA_integer_,
        consoleOutputEnabled = FALSE, rowLabel = "Stage", escapeMarkdown = TRUE
    )
}

.showFisherInformationConsole <- function(x, ...) {
    informationMatrix <- as.matrix(x)
    nStages <- nrow(informationMatrix)
    nSituations <- ncol(informationMatrix)
    cat(.getFisherInformationHeading(x, informationMatrix), ":\n", sep = "")

    if (nStages == 1L && nSituations > 1L) {
        output <- data.frame(
            Situation = colnames(informationMatrix),
            information = as.numeric(informationMatrix[1L, ]),
            check.names = FALSE
        )
        names(output)[2] <- "Fisher information"
        print(output, row.names = FALSE, ...)
    } else if (nStages > 1L && nSituations == 1L) {
        output <- data.frame(
            Stage = x$stage,
            information = as.numeric(informationMatrix[, 1L]),
            check.names = FALSE
        )
        names(output)[2] <- "Fisher information"
        print(output, row.names = FALSE, ...)
    } else {
        print.default(informationMatrix, ...)
    }

    return(invisible(x))
}

#'
#' @rdname FisherInformation
#'
#' @export
#'
print.FisherInformation <- function(x, ..., markdown = NA) {
    if (is.na(markdown)) {
        markdown <- .isMarkdownEnabled("print")
    }
    if (isTRUE(markdown)) {
        return(print.ParameterSet(x, ..., markdown = markdown))
    }
    return(x$show(...))
}

.showFisherInformationSummary <- function(summaryFactory, digits, consoleOutputEnabled) {
    summaryFactory$.resetCat()
    if (summaryFactory$output %in% c("all", "title")) {
        summaryFactory$.cat(summaryFactory$title, "\n\n",
            heading = 1, consoleOutputEnabled = consoleOutputEnabled
        )
    }
    if (summaryFactory$output %in% c("all", "overview")) {
        informationType <- .formatCamelCaseSingleWord(summaryFactory$object$type, sep = "-")
        summaryFactory$.cat("Information type: ", informationType, "\n\n",
            consoleOutputEnabled = consoleOutputEnabled
        )
        if (!consoleOutputEnabled) {
            summaryFactory$.cat("\n", consoleOutputEnabled = FALSE)
        }
    }
    if (summaryFactory$output %in% c("all", "body")) {
        .showFisherInformationTable(summaryFactory, as.matrix(summaryFactory$object),
            digits = digits, consoleOutputEnabled = consoleOutputEnabled
        )
    }
}

#' @rdname FisherInformation
#' @export
`[.FisherInformation` <- function(x, i, j, ..., drop = TRUE) {
    values <- as.matrix(x)

    if (missing(j)) {
        if (missing(i)) {
            return(values[])
        }
        return(values[i])
    }

    if (missing(i)) {
        return(values[, j, drop = drop])
    }

    return(values[i, j, drop = drop])
}
