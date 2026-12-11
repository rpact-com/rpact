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

#' Field description: sample size intervals attaining target power
#' @field targetPowerIntervals Continuous total sample size intervals attaining target power for fixed-exposure count plans with two to ten analyses. Each row gives the input scenario index, treatment rate (lambda1), lower and upper total sample sizes, and upperAtDesignLimit indicating an upper endpoint at the admissibility limit. A scenario can have several intervals, including intervals with no whole allocation block. Equal endpoints denote a point within numerical power tolerance. NULL unless a scenario requires the nonmonotone search.
#' @keywords internal
