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

#' @include f_error_handling.R
NULL

#'
#' @title
#' Signal a Console Notice
#'
#' @description
#' Signals the original notice to handlers and wraps its console display.
#'
#' @param condition The message condition to signal.
#' @param text The formatted console text.
#'
#' @noRd
#'
.signalRpactMessage <- function(condition, text) {
    withRestarts({
        signalCondition(condition)
        cat(text, file = stderr(), sep = "")
    }, muffleMessage = function() {
        return(invisible(NULL))
    })
    return(invisible(NULL))
}

#'
#' @title
#' Issue an rpact Console Notice
#'
#' @description
#' Preserves notice text for handlers and wraps its console display.
#'
#' @param ... Message components or a message condition.
#' @param domain Translation domain.
#' @param appendLF Whether to append a newline.
#'
#' @noRd
#'
.rpactMessage <- function(..., domain = NULL, appendLF = TRUE) {
    if (...length() == 1L && inherits(..1, "condition")) {
        base::message(..1)
        return(invisible(NULL))
    }
    text <- base::.makeMessage(..., domain = domain, appendLF = FALSE)
    consoleText <- .formatConsoleConditionMessage(text, prefixWidth = 0L)
    if (appendLF) {
        text <- paste0(text, "\n")
        consoleText <- paste0(consoleText, "\n")
    }
    condition <- simpleMessage(text, call = sys.call())
    .signalRpactMessage(condition, consoleText)
    return(invisible(NULL))
}

#'
#' @title
#' Issue an rpact Startup Notice
#'
#' @description
#' Signals a suppressible startup notice with an unwrapped condition message.
#'
#' @param ... Message components.
#' @param domain Translation domain.
#' @param appendLF Whether to append a newline.
#'
#' @noRd
#'
.rpactStartupMessage <- function(..., domain = NULL, appendLF = TRUE) {
    text <- base::.makeMessage(..., domain = domain, appendLF = FALSE)
    consoleText <- .formatConsoleConditionMessage(text, prefixWidth = 0L)
    if (appendLF) {
        text <- paste0(text, "\n")
        consoleText <- paste0(consoleText, "\n")
    }
    condition <- simpleMessage(text, call = sys.call())
    class(condition) <- c("packageStartupMessage", class(condition))
    .signalRpactMessage(condition, consoleText)
    return(invisible(NULL))
}
