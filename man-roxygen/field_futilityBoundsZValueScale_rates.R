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

#' Field description: planned futility bounds on the Z scale
#' @field futilityBoundsZValueScale Operative Z boundaries in the direction of rejection for plans and simulations with rates. Rows correspond to interim analyses. Sample size plans have one column per alternative at its calculated sample size. Power calculations and simulations use one common column or, for two-group effect-estimate limits, one column per alternative in the order of \code{pi1}. NULL for bounds determined in the design.
#' @keywords internal
