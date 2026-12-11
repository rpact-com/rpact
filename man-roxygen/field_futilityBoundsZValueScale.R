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
#' @field futilityBoundsZValueScale Operative interim Z boundaries in the direction of rejection, calculated from planned Fisher information. A matrix with one row per interim analysis and one column shared by all alternatives in a power calculation or simulation. In a sample size plan, each column corresponds to the sample size (means) or event count (survival) determined for that alternative, in input order. NULL for bounds determined in the design.
#' @keywords internal
