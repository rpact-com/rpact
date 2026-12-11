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

#' Field description: event count intervals attaining target power
#' @field targetPowerIntervals Data frame of continuous total event counts attaining the target power in a survival plan with two to ten analyses. Generated when at least one alternative requires the nonmonotone search, otherwise NULL. Each row gives the one-based input scenario, alternative hazard ratio, lower and upper event counts, and the logical upperAtDesignLimit flag for a finite futility or enrollment limit. A scenario can have several rows. Equal endpoints denote a point within numerical power tolerance.
#' @keywords internal
