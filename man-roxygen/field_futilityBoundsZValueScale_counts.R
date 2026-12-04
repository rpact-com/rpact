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

#' Field description: planned futility bounds on the Z scale
#' @field futilityBoundsZValueScale Directed interim Z boundaries for count-data power calculations with fixed exposure duration or variable exposure based on accrual and follow-up. In power calculations, each row represents an interim analysis. A rate-ratio limit has one shared column and a directed log-effect limit has one column per planning alternative. In fixed-exposure sample size calculations on either scale, each column gives the interim limits at the selected whole-block sample size for that alternative, in input order. NULL when the bounds are determined in the design.
#' @keywords internal
