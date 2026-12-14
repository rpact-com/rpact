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
#' @field targetPowerIntervals For means and rates, target-power intervals from the continuous nonmonotone search contain continuous total sample sizes. For conservative exact one-sample rates planning, each row gives the terminal range of admissible integer totals attaining target power for that alternative. Each row gives the one-based scenario, alternative (pi1 for rates), lower and upper total sample sizes, and upperAtDesignLimit indicating a finite admissibility limit. NULL when neither search applies.
#' @keywords internal
