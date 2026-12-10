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

#' @include f_error_handling.R
NULL

.formatRpactMessage <- function(..., domain) {
    text <- base::.makeMessage(..., domain = domain, appendLF = FALSE)
    return(.formatConsoleConditionMessage(text, prefixWidth = 0L))
}

.rpactMessage <- function(..., domain = NULL, appendLF = TRUE) {
    if (...length() == 1L && inherits(..1, "condition")) {
        condition <- ..1
    } else {
        text <- .formatRpactMessage(..., domain = domain)
        if (appendLF) {
            text <- paste0(text, "\n")
        }
        condition <- simpleMessage(text, call = sys.call())
    }
    base::message(condition)
    return(invisible(NULL))
}

.rpactStartupMessage <- function(..., domain = NULL, appendLF = TRUE) {
    text <- .formatRpactMessage(..., domain = domain)
    base::packageStartupMessage(text, domain = NA, appendLF = appendLF)
    return(invisible(NULL))
}
