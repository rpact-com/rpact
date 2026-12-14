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

.usesStagewiseMeansConversion <- function(designPlan, method = NULL) {
    if (is.null(method)) {
        method <- designPlan$.design$treatmentEffectConversion
    }
    return(identical(method, "stagewise") && .isTrialDesignInverseNormal(designPlan$.design) &&
        (.isTrialDesignPlanMeans(designPlan) || inherits(designPlan, "SimulationResultsMeans")) &&
        isFALSE(designPlan$normalApproximation))
}

.getStagewiseMeansZScore <- function(statistic, df) {
    df[df <= 0] <- NA_real_
    logTail <- stats::pt(-abs(statistic), df, log.p = TRUE)
    return(sign(statistic) * stats::qnorm(logTail, lower.tail = FALSE, log.p = TRUE))
}

.getWeightedMeansTScore <- function(effect, rootInformation, df, weights, target = 0) {
    return(sum(weights * .getStagewiseMeansZScore(effect * rootInformation, df)) - target)
}

.invertWeightedMeansTScore <- function(target, rootInformation, df, weights) {
    if (is.na(target) || anyNA(df) || any(df <= 0)) {
        return(NA_real_)
    }
    if (target == 0) {
        return(0)
    }
    # Start on the Wald effect scale and expand until the combined t score brackets the target.
    upper <- abs(target) / sum(weights * rootInformation)
    while (.getWeightedMeansTScore(upper, rootInformation, df, weights) < abs(target)) {
        upper <- upper * 2
        if (!is.finite(upper)) {
            return(NA_real_)
        }
    }
    root <- .getOneDimensionalRoot(.getWeightedMeansTScore, lower = 0, upper = upper,
        rootInformation = rootInformation, df = df, weights = weights, target = abs(target),
        tolerance = 1e-12)
    return(sign(target) * root)
}

.getCumulativeMeansSimulationAllocation <- function(designPlan, stages) {
    if (length(designPlan$allocationRatioPlanned) == 1L) {
        return(designPlan$allocationRatioPlanned)
    }
    sizes <- .getNumberOfSubjectsTwoSample(diff(c(0, designPlan$plannedSubjects)), designPlan$allocationRatioPlanned)
    return(cumsum(sizes$n1)[stages] / cumsum(sizes$n2)[stages])
}

.getMeansInformationAtSize <- function(designPlan, n, allocation = designPlan$allocationRatioPlanned) {
    if (designPlan$groups == 1L) {
        return(n / designPlan$stDev[1L]^2)
    }
    counts <- .getNumberOfSubjectsTwoSample(n, allocation)
    thetaMult <- if (isTRUE(designPlan$meanRatio)) {
        designPlan$thetaH0^2
    } else {
        1
    }
    if (.usesHeterogeneousPooledMeans(designPlan)) {
        pooledVariance <- ((counts$n1 - 1) * designPlan$stDev[1L]^2 + (counts$n2 - 1) * designPlan$stDev[2L]^2) / (n - 2)
        return(1 / (pooledVariance * (1 / counts$n1 + thetaMult / counts$n2)))
    }
    return(.getFisherInformationMeansTwoSample(rep_len(designPlan$stDev, 2L), counts$n1, counts$n2, thetaMult))
}

.convertStagewiseMeansBounds <- function(designPlan, stages, bounds, directionSign, toZ) {
    rates <- designPlan$.design$informationRates
    increments <- diff(c(0, rates))
    n <- if (inherits(designPlan, "SimulationResultsMeans")) {
        matrix(diff(c(0, designPlan$plannedSubjects)), ncol = 1L)
    } else {
        increments %o% designPlan$maxNumberOfSubjects
    }
    information <- .getMeansInformationAtSize(designPlan, n)
    df <- .getMeansTDegreesOfFreedom(designPlan, n)
    result <- bounds
    for (row in seq_along(stages)) {
        contributing <- seq_len(stages[row])
        weights <- sqrt(increments[contributing] / rates[stages[row]])
        if (toZ) {
            effect <- directionSign * (bounds[row, ] - designPlan$thetaH0)
            score <- numeric(ncol(bounds))
            for (j in contributing) {
                statistic <- effect * sqrt(information[j, ])
                score <- score + weights[j] * .getStagewiseMeansZScore(statistic, df[j, ])
            }
            result[row, ] <- score
        } else {
            for (column in seq_len(ncol(bounds))) {
                index <- min(column, ncol(n))
                effect <- .invertWeightedMeansTScore(bounds[row, column], sqrt(information[contributing, index]),
                    df[contributing, index], weights)
                result[row, column] <- designPlan$thetaH0 + directionSign[column] * effect
            }
        }
    }
    return(result)
}

.getLimitingMeansTAnalysis <- function(designPlan) {
    design <- designPlan$.design
    stage <- .getFirstMeansTAnalysis(design)
    rate <- design$informationRates[stage]
    if (.usesStagewiseMeansConversion(designPlan) && identical(design$futilityBoundsScale, "treatmentEffect")) {
        active <- which(!is.na(design$futilityBounds) & (is.na(design$futilityStops) | design$futilityStops))
        if (length(active) > 0L) {
            increments <- diff(c(0, design$informationRates))[seq_len(max(active))]
            if (min(increments) < rate) {
                stage <- which.min(increments)
                rate <- increments[stage]
            }
        }
    }
    return(list(stage = stage, rate = rate))
}

.getInverseMeansSimulationZBounds <- function(designPlan, values, scale, stages, method) {
    bounds <- .getFutilityBoundsValuesMatrix(values, length(stages), 1L)
    treatmentEffect <- identical(scale, "treatmentEffect")
    if (treatmentEffect) {
        bounds <- (bounds - designPlan$thetaH0) * ifelse(.getDirectionUpper(designPlan), 1, -1)
    }
    sizes <- diff(c(0, designPlan$plannedSubjects))
    stagewise <- .usesStagewiseMeansConversion(designPlan, method)
    allocation <- if (designPlan$groups == 1L) {
        1
    } else {
        designPlan$allocationRatioPlanned
    }
    controlWeight <- if (isTRUE(designPlan$meanRatio)) {
        designPlan$thetaH0
    } else {
        1
    }
    for (i in seq_along(stages)) {
        bounds[i, 1L] <- .getSimulationMeansFutilityZCpp(bounds[i, 1L], sizes[seq_len(stages[i])],
            designPlan$.design$informationRates, designPlan$groups, designPlan$stDev, allocation,
            treatmentEffect, stagewise, controlWeight, .usesWelchDegreesOfFreedom(designPlan),
            pooledGroups = .usesHeterogeneousPooledMeans(designPlan))
    }
    return(bounds)
}
