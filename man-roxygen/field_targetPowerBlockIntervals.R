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

#' Field description: whole-block sample sizes attaining target power
#' @field targetPowerBlockIntervals Data frame of whole allocation blocks attaining target power for count sample size plans with two to ten analyses, uniform accrual and fixed follow-up after accrual. Each row gives the one-based input scenario, treatment rate (alternative), inclusive firstBlock and lastBlock, and their total sample sizes lower and upper. Only whole blocks within the range are eligible. An infinite lastBlock and upper denote all subsequent blocks. NULL when this search does not apply.
#' @keywords internal
