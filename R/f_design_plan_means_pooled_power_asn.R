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

#'
#' @title
#' Construct a Beta Gaussian Quadrature Rule
#'
#' @description
#' Builds the Jacobi matrix on [0, 1] for the beta-distributed fraction U1 /
#' (U1 + U2) of independent chi-squared residuals. A zero shape parameter
#' gives a point mass at an endpoint.
#'
#' @param shape1,shape2 Beta shape parameters. A zero value represents a
#'   degenerate residual fraction.
#' @param order Number of quadrature nodes.
#'
#' @noRd
#'
.getPooledMeansBetaRule <- function(shape1, shape2, order) {
    if (shape1 == 0 || shape2 == 0) {
        return(list(nodes = as.numeric(shape2 == 0), weights = 1))
    }
    shapeSum <- shape1 + shape2
    jacobiIndices <- seq_len(order - 1L)
    recurrenceDenominators <- 2 * jacobiIndices + shapeSum - 2
    diagonal <- c(
        shape1 / shapeSum,
        0.5 + 0.5 * ((shape1 - shape2) / recurrenceDenominators) * ((shapeSum - 2) /
            (recurrenceDenominators + 2))
    )
    offDiagonal <- numeric(length(jacobiIndices))
    offDiagonal[1L] <- sqrt((shape1 / shapeSum) * (shape2 / shapeSum) / (shapeSum + 1))
    remainingIndices <- jacobiIndices[-1L]
    remainingDenominators <- recurrenceDenominators[-1L]
    offDiagonal[-1L] <- sqrt(
        (remainingIndices / remainingDenominators) *
            ((remainingIndices + shape1 - 1) / remainingDenominators) *
            ((remainingIndices + shape2 - 1) / (remainingDenominators + 1)) *
            ((remainingIndices + shapeSum - 2) / (remainingDenominators - 1))
    )
    jacobiMatrix <- diag(diagonal)
    jacobiMatrix[cbind(jacobiIndices, jacobiIndices + 1L)] <- offDiagonal
    jacobiMatrix[cbind(jacobiIndices + 1L, jacobiIndices)] <- offDiagonal
    eigendecomposition <- eigen(jacobiMatrix, symmetric = TRUE)
    return(list(
        nodes = pmin(1, pmax(0, eigendecomposition$values)),
        weights = eigendecomposition$vectors[1L, ]^2
    ))
}

#'
#' @title
#' Get the Pooled Means Stage Distribution
#'
#' @description
#' Constructs the quadrature mixture for the pooled t statistic in an
#' independent cohort, using the contrast weights for a difference or ratio
#' of means.
#'
#' @noRd
#'
.getPooledMeansStageDistribution <- function(cohortSize, designPlan, order) {
    groupSizes <- .getNumberOfSubjectsTwoSample(cohortSize, designPlan$allocationRatioPlanned)
    controlContrastWeight <- if (designPlan$meanRatio) {
        designPlan$thetaH0
    } else {
        1
    }
    rule <- .getPooledMeansBetaRule((groupSizes$n1 - 1) / 2, (groupSizes$n2 - 1) / 2, order)
    variances <- designPlan$stDev^2
    pooledVarianceMultiplier <- 1 / groupSizes$n1 + controlContrastWeight^2 / groupSizes$n2
    contrastVariance <- variances[1L] / groupSizes$n1 + controlContrastWeight^2 *
        variances[2L] / groupSizes$n2
    pooledVariances <- rule$nodes * variances[1L] + (1 - rule$nodes) * variances[2L]
    return(list(
        scale = sqrt(pooledVariances * pooledVarianceMultiplier / contrastVariance),
        weights = rule$weights,
        contrastSD = sqrt(contrastVariance), df = cohortSize - 2
    ))
}

#'
#' @title
#' Evaluate the Positive Pooled t Tail Integrand
#'
#' @description
#' For a positive numerator and threshold, rejection is a lower chi-squared
#' tail. Uses normal quantiles to avoid endpoint singularities, including
#' when the t threshold cannot be represented directly.
#'
#' @param logTThreshold Logarithm of the positive threshold on the t scale.
#' @param logPositiveProbability Logarithm of the probability of a positive
#'   numerator.
#'
#' @noRd
#'
.getPooledMeansPositiveTailIntegrand <- function(
        normalQuantiles,
        stage,
        noncentrality,
        logTThreshold,
        logPositiveProbability) {
    logNormalTail <- stats::pnorm(normalQuantiles, lower.tail = FALSE, log.p = TRUE)
    numeratorValues <- noncentrality + stats::qnorm(logNormalTail + logPositiveProbability,
        lower.tail = FALSE, log.p = TRUE
    )
    weightedTails <- numeric(length(normalQuantiles))
    for (quantileIndex in seq_along(normalQuantiles)) {
        logChiSquaredLimits <- log(stage$df) + 2 * (log(max(
            0,
            numeratorValues[quantileIndex]
        )) - logTThreshold - log(stage$scale))
        useSmallTailApproximation <- logChiSquaredLimits < -700
        chiSquaredTails <- numeric(length(logChiSquaredLimits))
        chiSquaredTails[useSmallTailApproximation] <- exp((stage$df / 2) *
            (logChiSquaredLimits[useSmallTailApproximation] - log(2)) - lgamma(1 + stage$df / 2))
        chiSquaredTails[!useSmallTailApproximation] <- stats::pchisq(exp(pmin(
            710,
            logChiSquaredLimits[!useSmallTailApproximation]
        )), stage$df)
        weightedTails[quantileIndex] <- sum(stage$weights * chiSquaredTails)
    }
    return(weightedTails * stats::dnorm(normalQuantiles))
}

#'
#' @title
#' Evaluate a Pooled Means Score Probability
#'
#' @description
#' Maps a normal score threshold to the central t scale. A mixture of
#' noncentral t probabilities supplies the fast path, with direct integration
#' for extreme thresholds or unreliable tail probabilities.
#'
#' @param scoreThreshold Threshold on the normal score scale.
#' @param upper Whether to return the probability above the threshold.
#'
#' @noRd
#'
.getPooledMeansScoreProbability <- function(scoreThreshold, stage, effect, upper = FALSE) {
    if (is.infinite(scoreThreshold)) {
        return(as.numeric((scoreThreshold > 0) != upper))
    }
    noncentrality <- effect / stage$contrastSD
    if (scoreThreshold == 0) {
        return(stats::pnorm(noncentrality, lower.tail = upper))
    }
    # Reflect both the score and its noncentrality to evaluate a positive threshold.
    noncentrality <- sign(scoreThreshold) * noncentrality
    logScoreTail <- stats::pnorm(-abs(scoreThreshold), log.p = TRUE)
    tThreshold <- stats::qt(logScoreTail, stage$df, lower.tail = FALSE, log.p = TRUE)
    useReflectedUpperTail <- upper == (scoreThreshold > 0)
    if (noncentrality < 0 && is.finite(tThreshold)) {
        # The central t upper tail bounds every negative-noncentrality upper tail.
        upperTailBound <- sum(stage$weights * stats::pt(tThreshold * stage$scale, stage$df,
            lower.tail = FALSE
        ))
        if (upperTailBound < 1e-13) {
            return(as.numeric(!useReflectedUpperTail))
        }
    }
    if (abs(noncentrality) < 20 && is.finite(tThreshold) && tThreshold < 1e100) {
        if (noncentrality == 0) {
            probabilities <- stats::pt(tThreshold * stage$scale, stage$df,
                lower.tail = !useReflectedUpperTail
            )
        } else {
            probabilities <- tryCatch(
                stats::pt(tThreshold * stage$scale, stage$df,
                    ncp = noncentrality,
                    lower.tail = !useReflectedUpperTail
                ),
                warning = function(condition) {
                    return(NA_real_)
                }
            )
        }
        if (all(is.finite(probabilities)) && (noncentrality >= 0 || !useReflectedUpperTail ||
                min(probabilities) > 1e-10)) {
            return(sum(stage$weights * probabilities))
        }
    }
    logTThreshold <- log(tThreshold)
    if (!is.finite(logTThreshold)) {
        # Invert the small-argument incomplete beta tail of the central t.
        halfDegreesOfFreedom <- stage$df / 2
        logTThreshold <- log(stage$df) / 2 - (logScoreTail + log(2 * halfDegreesOfFreedom) +
            lbeta(halfDegreesOfFreedom, 0.5)) / stage$df
    }
    logPositiveProbability <- stats::pnorm(noncentrality, log.p = TRUE)
    upperTailProbability <- exp(logPositiveProbability) * stats::integrate(
        .getPooledMeansPositiveTailIntegrand, -9, 9,
        stage = stage, noncentrality = noncentrality,
        logTThreshold = logTThreshold, logPositiveProbability = logPositiveProbability,
        abs.tol = 1e-10, rel.tol = 1e-8
    )$value
    if (useReflectedUpperTail) {
        return(upperTailProbability)
    }
    return(1 - upperTailProbability)
}

#'
#' @title
#' Evaluate the Pooled Means Score Residual
#'
#' @description
#' Subtracts a target cumulative probability from the score CDF for quantile
#' inversion.
#'
#' @noRd
#'
.getPooledMeansScoreResidual <- function(scoreThreshold, stage, effect, probability) {
    return(.getPooledMeansScoreProbability(scoreThreshold, stage, effect) - probability)
}

#'
#' @title
#' Evaluate Conditional Second-Stage Rejection
#'
#' @description
#' Inverts first-stage CDF values and computes the corresponding second-stage
#' rejection probabilities. Integrating on the probability scale handles a
#' first-stage density concentrated in a narrow part of the continuation
#' interval.
#'
#' @noRd
#'
.getPooledMeansConditionalRejection <- function(
        probabilities,
        firstStage,
        secondStage,
        effect,
        informationRates,
        finalCriticalValue,
        lowerScore,
        upperScore) {
    rejectionProbabilities <- numeric(length(probabilities))
    for (probabilityIndex in seq_along(probabilities)) {
        firstStageScore <- stats::uniroot(.getPooledMeansScoreResidual, c(lowerScore, upperScore),
            stage = firstStage, effect = effect, probability = probabilities[probabilityIndex],
            tol = 1e-10, extendInt = "upX"
        )$root
        secondStageLimit <- (finalCriticalValue - sqrt(informationRates[1L]) * firstStageScore) /
            sqrt(1 - informationRates[1L])
        rejectionProbabilities[probabilityIndex] <- .getPooledMeansScoreProbability(secondStageLimit,
            secondStage, effect,
            upper = TRUE
        )
    }
    return(rejectionProbabilities)
}

#'
#' @title
#' Compute One- or Two-Stage Pooled Means Stopping Probabilities
#'
#' @description
#' Evaluates immediate rejection and, with two stages, interim futility and
#' final rejection over the first-stage continuation region.
#'
#' @noRd
#'
.getPooledMeansRejectionProbabilities <- function(
        effect,
        stages,
        informationRates,
        criticalValues,
        futilityBounds) {
    firstStage <- stages[[1L]]
    firstRejectionProbability <- .getPooledMeansScoreProbability(criticalValues[1L], firstStage,
        effect,
        upper = TRUE
    )
    if (length(stages) == 1L) {
        return(c(firstRejectionProbability, 0, 0))
    }
    futilityProbability <- .getPooledMeansScoreProbability(futilityBounds, firstStage, effect)
    # Dropping at most 2e-12 probability avoids inverting a rounded CDF of 0 or 1.
    lowerProbability <- max(futilityProbability, 1e-12)
    upperProbability <- min(1 - firstRejectionProbability, 1 - 1e-12)
    finalRejectionProbability <- 0
    if (lowerProbability < upperProbability) {
        # Split where a zero second-stage score would just reject, also when the
        # second cohort has a very small combination weight.
        splitProbability <- .getPooledMeansScoreProbability(criticalValues[2L] /
            sqrt(informationRates[1L]), firstStage, effect)
        probabilityBreaks <- sort(unique(c(
            lowerProbability, upperProbability, min(upperProbability, max(lowerProbability, splitProbability))
        )))
        for (intervalIndex in seq_len(length(probabilityBreaks) - 1L)) {
            finalRejectionProbability <- finalRejectionProbability + stats::integrate(
                .getPooledMeansConditionalRejection,
                probabilityBreaks[intervalIndex], probabilityBreaks[intervalIndex + 1L],
                firstStage = firstStage, secondStage = stages[[2L]], effect = effect,
                informationRates = informationRates, finalCriticalValue = criticalValues[2L],
                lowerScore = max(-10, futilityBounds), upperScore = min(10, criticalValues[1L]),
                rel.tol = 1e-7, abs.tol = 1e-9
            )$value
        }
    }
    return(c(firstRejectionProbability, finalRejectionProbability, futilityProbability))
}

#'
#' @title
#' Construct a Pooled Means Score Quadrature Rule
#'
#' @description
#' Uses a normal-quantile coordinate for the truncated probability integral
#' to resolve rare stops near either end of the continuation region.
#'
#' @noRd
#'
.getPooledMeansScoreRule <- function(stage, effect, lower, upper, rule) {
    lowerProbability <- .getPooledMeansScoreProbability(lower, stage, effect)
    upperProbability <- 1 - .getPooledMeansScoreProbability(upper, stage, effect, upper = TRUE)
    lowerProbability <- max(lowerProbability, 1e-14)
    upperProbability <- min(upperProbability, 1 - 1e-14)
    if (lowerProbability >= upperProbability) {
        return(list(scores = numeric(0), weights = numeric(0)))
    }
    quantileWidth <- stats::qnorm(upperProbability) - stats::qnorm(lowerProbability)
    normalQuantileNodes <- stats::qnorm(lowerProbability) + quantileWidth * rule$nodes
    probabilities <- stats::pnorm(normalQuantileNodes)
    scores <- numeric(length(probabilities))
    for (scoreIndex in seq_along(scores)) {
        scores[scoreIndex] <- stats::uniroot(.getPooledMeansScoreResidual, c(-8, 8),
            stage = stage, effect = effect, probability = probabilities[scoreIndex],
            tol = 1e-10, extendInt = "upX"
        )$root
    }
    return(list(scores = scores, weights = quantileWidth * rule$weights * stats::dnorm(normalQuantileNodes)))
}

#'
#' @title
#' Compute Three-Stage Pooled Means Stopping Probabilities
#'
#' @description
#' Integrates over the independent stage scores to obtain three rejection
#' probabilities and two futility probabilities, working on the unnormalized
#' inverse-normal sum scale.
#'
#' @noRd
#'
.getPooledMeansThreeStageProbabilities <- function(
        effect,
        stages,
        informationRates,
        criticalValues,
        futilityBounds,
        rule) {
    combinationWeights <- sqrt(diff(c(0, informationRates)))
    firstStage <- stages[[1L]]
    reject1 <- .getPooledMeansScoreProbability(criticalValues[1L], firstStage, effect, upper = TRUE)
    futility1 <- .getPooledMeansScoreProbability(futilityBounds[1L], firstStage, effect)
    firstRule <- .getPooledMeansScoreRule(firstStage, effect, futilityBounds[1L], criticalValues[1L], rule)
    if (!length(firstRule$scores)) {
        return(c(reject1, 0, 0, futility1, 0))
    }
    firstStageSums <- combinationWeights[1L] * firstRule$scores
    secondStageFutilityLimit <- sqrt(informationRates[2L]) * futilityBounds[2L]
    secondStageEfficacyLimit <- sqrt(informationRates[2L]) * criticalValues[2L]
    secondStage <- stages[[2L]]
    upperTail <- vapply((secondStageEfficacyLimit - firstStageSums) / combinationWeights[2L],
        .getPooledMeansScoreProbability,
        numeric(1L),
        stage = secondStage, effect = effect, upper = TRUE
    )
    lowerTail <- vapply((secondStageFutilityLimit - firstStageSums) / combinationWeights[2L],
        .getPooledMeansScoreProbability,
        numeric(1L),
        stage = secondStage, effect = effect
    )
    reject2 <- sum(firstRule$weights * upperTail)
    futility2 <- sum(firstRule$weights * lowerTail)
    continuation <- sum(firstRule$weights * pmax(0, 1 - lowerTail - upperTail))

    # Given the independent final increment, final rejection requires the
    # second cumulative sum to be between max(lower, critical3 - increment)
    # and upper. Above the last cut every continuing path rejects.
    thirdStage <- stages[[3L]]
    lowerFinalScore <- (criticalValues[3L] - secondStageEfficacyLimit) / combinationWeights[3L]
    upperFinalScore <- (criticalValues[3L] - secondStageFutilityLimit) / combinationWeights[3L]
    reject3 <- continuation * .getPooledMeansScoreProbability(upperFinalScore, thirdStage,
        effect,
        upper = TRUE
    )
    thirdRule <- .getPooledMeansScoreRule(thirdStage, effect, lowerFinalScore, upperFinalScore, rule)
    for (scoreIndex in seq_along(thirdRule$scores)) {
        secondStageThresholds <- (criticalValues[3L] - combinationWeights[3L] *
            thirdRule$scores[scoreIndex] - firstStageSums) / combinationWeights[2L]
        secondStageTails <- vapply(secondStageThresholds, .getPooledMeansScoreProbability, numeric(1L),
            stage = secondStage, effect = effect, upper = TRUE
        )
        continuationMass <- sum(firstRule$weights * pmax(0, secondStageTails - upperTail))
        reject3 <- reject3 + thirdRule$weights[scoreIndex] * continuationMass
    }
    return(c(reject1, reject2, reject3, futility1, futility2))
}

#'
#' @title
#' Evaluate a Pooled Means Increment CDF
#'
#' @description
#' Evaluates the increment CDF using panel-wise Chebyshev interpolation with
#' Clenshaw recurrence when coefficients are available. Otherwise evaluates
#' the score mixture directly.
#'
#' @noRd
#'
.getPooledMeansKernelValues <- function(scoreThresholds, kernel) {
    if (is.null(kernel$coefficients)) {
        return(vapply(scoreThresholds, .getPooledMeansScoreProbability, numeric(1L),
            stage = kernel$stage, effect = kernel$effect
        ))
    }
    probabilities <- as.numeric(scoreThresholds >= kernel$upper)
    interiorIndices <- which(scoreThresholds > kernel$lower & scoreThresholds < kernel$upper)
    if (length(interiorIndices) > 0L) {
        panelPositions <- (scoreThresholds[interiorIndices] - kernel$lower) / kernel$width
        panelIndices <- pmin(ncol(kernel$coefficients), 1L + floor(panelPositions))
        chebyshevCoordinates <- 2 * (panelPositions - panelIndices + 1) - 1
        # Clenshaw recurrence for the panel's Chebyshev series.
        nextTerm <- numeric(length(chebyshevCoordinates))
        followingTerm <- nextTerm
        for (coefficientIndex in nrow(kernel$coefficients):2L) {
            term <- kernel$coefficients[
                coefficientIndex,
                panelIndices
            ] + 2 * chebyshevCoordinates * nextTerm - followingTerm
            followingTerm <- nextTerm
            nextTerm <- term
        }
        probabilities[interiorIndices] <- pmax(0, pmin(1, kernel$coefficients[
            1L,
            panelIndices
        ] + chebyshevCoordinates * nextTerm - followingTerm))
    }
    return(probabilities)
}

#'
#' @title
#' Construct a Pooled Means Increment CDF
#'
#' @description
#' Approximates the increment CDF on score panels. Checks the interpolant at
#' interlaced nodes against the t mixture and falls back to the mixture if
#' the tolerance cannot be met.
#'
#' @noRd
#'
.getPooledMeansKernel <- function(stage, effect) {
    limits <- vapply(c(1e-13, 1 - 1e-13), function(probability) {
        return(stats::uniroot(.getPooledMeansScoreResidual, c(-8, 8),
            stage = stage, effect = effect, probability = probability, extendInt = "upX", tol = 1e-10
        )$root)
    }, numeric(1L))
    kernel <- list(lower = limits[1L], upper = limits[2L], stage = stage, effect = effect)
    degree <- 12L
    degrees <- 0:degree
    nodes <- (1 + cos(pi * degrees / degree)) / 2
    probes <- (1 + cos(pi * (seq_len(degree) - 0.5) / degree)) / 2
    transform <- cos(pi * outer(degrees, degrees) / degree) * (2 / degree)
    endpointIndices <- c(1L, degree + 1L)
    transform[endpointIndices, ] <- transform[endpointIndices, ] / 2
    transform[, endpointIndices] <- transform[, endpointIndices] / 2
    for (panelCount in c(1L, 2L, 4L, 8L, 16L, 32L)) {
        kernel$width <- diff(limits) / panelCount
        panelOffsets <- seq_len(panelCount) - 1L
        scores <- kernel$lower + kernel$width * outer(nodes, panelOffsets, "+")
        nodeProbabilities <- vapply(scores, .getPooledMeansScoreProbability, numeric(1L),
            stage = stage,
            effect = effect
        )
        kernel$coefficients <- transform %*% matrix(nodeProbabilities, ncol = panelCount)
        validationScores <- kernel$lower + kernel$width * as.vector(outer(probes, panelOffsets, "+"))
        referenceProbabilities <- vapply(validationScores, .getPooledMeansScoreProbability, numeric(1L),
            stage = stage, effect = effect
        )
        if (max(abs(.getPooledMeansKernelValues(
                validationScores,
                kernel
            ) - referenceProbabilities)) < 1e-11) {
            return(kernel)
        }
    }
    kernel$coefficients <- NULL
    return(kernel)
}

#'
#' @title
#' Construct a Pooled Means Continuation Rule
#'
#' @description
#' Uses Gauss-Legendre interpolation and integration by parts to integrate
#' against a CDF from its values alone. For an interpolated integrand g, the
#' integral is g(1) times the CDF difference minus the integral of the
#' centered CDF times the derivative of g.
#'
#' @noRd
#'
.getPooledMeansContinuationRule <- function(order) {
    rule <- .getPooledMeansBetaRule(1, 1, order)
    nodes <- rule$nodes
    barycentricWeights <- (-1)^seq_along(nodes) * sqrt(rule$weights * nodes * (1 - nodes))
    nodeDifferences <- outer(nodes, nodes, "-")
    diag(nodeDifferences) <- 1
    derivativeMatrix <- outer(1 / barycentricWeights, barycentricWeights) / nodeDifferences
    diag(derivativeMatrix) <- 0
    diag(derivativeMatrix) <- -rowSums(derivativeMatrix)
    upperEndpointWeights <- barycentricWeights / (1 - nodes)
    return(list(
        nodes = nodes, atUpper = upperEndpointWeights / sum(upperEndpointWeights),
        derivative = rule$weights * derivativeMatrix
    ))
}

#'
#' @title
#' Evaluate a Pooled Means Cumulative Sum Probability
#'
#' @description
#' Convolves a weighted distribution of previous cumulative sums with the
#' next increment and evaluates the requested tail.
#'
#' @param incrementWeight Weight of the new independent score in the
#'   inverse-normal sum.
#'
#' @noRd
#'
.getPooledMeansSumProbability <- function(
        limit,
        previousSums,
        previousMasses,
        incrementWeight,
        kernel,
        upper = FALSE) {
    probabilities <- .getPooledMeansKernelValues((limit - previousSums) / incrementWeight, kernel)
    if (upper) {
        probabilities <- 1 - probabilities
    }
    return(sum(previousMasses * probabilities))
}

#'
#' @title
#' Compute Multistage Pooled Means Stopping Probabilities
#'
#' @description
#' Propagates the continuation distribution through successive independent
#' increments using panel quadrature. Returns stagewise stopping
#' probabilities and the accumulated quadrature mass correction.
#'
#' @noRd
#'
.getPooledMeansMultistageProbabilities <- function(
        effect,
        stages,
        informationRates,
        criticalValues,
        futilityBounds,
        rule) {
    kMax <- length(stages)
    increments <- sqrt(diff(c(0, informationRates)))
    rejectPerStage <- numeric(kMax)
    stopForFutility <- numeric(kMax - 1L)
    previousSums <- 0
    previousMasses <- 1
    massCorrection <- 0

    for (stageIndex in seq_len(kMax)) {
        kernel <- .getPooledMeansKernel(stages[[stageIndex]], effect)
        incrementWeight <- increments[stageIndex]
        efficacyLimit <- sqrt(informationRates[stageIndex]) * criticalValues[stageIndex]
        rejectPerStage[stageIndex] <- .getPooledMeansSumProbability(
            efficacyLimit, previousSums, previousMasses, incrementWeight, kernel,
            upper = TRUE
        )
        if (stageIndex == kMax) {
            break
        }
        futilityLimit <- sqrt(informationRates[stageIndex]) * futilityBounds[stageIndex]
        stopForFutility[stageIndex] <- .getPooledMeansSumProbability(
            futilityLimit, previousSums, previousMasses, incrementWeight, kernel
        )
        continuationProbability <- sum(previousMasses) - rejectPerStage[stageIndex] -
            stopForFutility[stageIndex]
        if (continuationProbability <= 1e-13) {
            break
        }

        # Replace open integration endpoints by bounds from the increment
        # quantiles. Each cut omits at most 1e-13 unconditional probability.
        lowerEndpoint <- max(futilityLimit, min(previousSums) + incrementWeight * kernel$lower)
        upperEndpoint <- min(efficacyLimit, max(previousSums) + incrementWeight * kernel$upper)
        if (lowerEndpoint >= upperEndpoint) {
            massCorrection <- massCorrection + continuationProbability
            break
        }
        # A narrow new increment can introduce sharp changes in the cumulative
        # CDF near the previous stopping limits. Integrate on separate panels
        # instead of differentiating one polynomial across the entire range.
        panelWidth <- incrementWeight * (kernel$upper - kernel$lower) / 3
        panelCount <- max(1L, min(32L, ceiling((upperEndpoint - lowerEndpoint) / panelWidth)))
        panelEdges <- seq(lowerEndpoint, upperEndpoint, length.out = panelCount + 1L)
        panelNodes <- rep(panelEdges[-length(panelEdges)], each = length(rule$nodes)) +
            as.vector(rule$nodes %o% diff(panelEdges))
        edgeCDF <- vapply(panelEdges, .getPooledMeansSumProbability, numeric(1L),
            previousSums = previousSums, previousMasses = previousMasses,
            incrementWeight = incrementWeight, kernel = kernel
        )
        nodeCDF <- vapply(panelNodes, .getPooledMeansSumProbability, numeric(1L),
            previousSums = previousSums, previousMasses = previousMasses,
            incrementWeight = incrementWeight, kernel = kernel
        )
        centeredNodeCDF <- matrix(nodeCDF - rep(edgeCDF[-length(panelEdges)], each = length(rule$nodes)),
            ncol = panelCount
        )
        panelWeights <- as.vector(rule$atUpper %o% diff(edgeCDF) - crossprod(
            rule$derivative,
            centeredNodeCDF
        ))
        # Measure the mass correction as part of the convergence check.
        # Discard negligible weights before the next convolution.
        panelWeights[panelWeights < 1e-14 / length(panelWeights)] <- 0
        quadratureMass <- sum(panelWeights)
        massCorrection <- massCorrection + abs(quadratureMass - continuationProbability)
        positiveWeights <- panelWeights > 0
        previousSums <- panelNodes[positiveWeights]
        previousMasses <- panelWeights[positiveWeights]
        if (quadratureMass == 0) {
            break
        }
        previousMasses <- previousMasses * (continuationProbability / quadratureMass)
    }
    return(c(rejectPerStage, stopForFutility, massCorrection))
}

#'
#' @title
#' Calculate Pooled Means Power and Average Sample Number
#'
#' @description
#' Evaluates stagewise rejection and futility for the planning alternatives,
#' increasing the quadrature order until the probabilities converge. Uses the
#' stopping probabilities to compute expected enrollment.
#'
#' @param designPlan The means power plan with resolved stopping boundaries
#'   and planned allocation.
#'
#' @noRd
#'
.getPooledMeansPower <- function(designPlan) {
    design <- designPlan$.design
    informationRates <- design$informationRates
    cumulativeSampleSizes <- informationRates * designPlan$maxNumberOfSubjects
    # Recover integer analysis sizes affected by floating-point multiplication
    # before differencing, particularly for cohorts with a single control.
    roundedSampleSizes <- round(cumulativeSampleSizes)
    nearInteger <- abs(cumulativeSampleSizes - roundedSampleSizes) <=
        4 * .Machine$double.eps * pmax(1, cumulativeSampleSizes)
    cumulativeSampleSizes[nearInteger] <- roundedSampleSizes[nearInteger]
    cohortSizes <- diff(c(0, cumulativeSampleSizes))
    groupSizes <- .getNumberOfSubjectsTwoSample(cohortSizes, designPlan$allocationRatioPlanned)
    if (any(cohortSizes <= 2 | groupSizes$n1 < 1 | groupSizes$n2 < 1)) {
        stopConflictingArguments(
            "Each cohort requires positive residual degrees of freedom and at least one subject per group.",
            functionName = "getPowerMeans", parameter = "maxNumberOfSubjects",
            value = designPlan$maxNumberOfSubjects,
            relatedParameter = "allocationRatioPlanned", relatedValue = designPlan$allocationRatioPlanned,
            constraint = "both group sizes >= 1 and total cohort size > 2",
            context = list(cohortSizes = cohortSizes), diagnosticId = "power.means_pooled_cohort_sizes"
        )
    }
    effect <- designPlan$alternative - designPlan$thetaH0
    if (isFALSE(designPlan$directionUpper)) {
        effect <- -effect
    }
    criticalValues <- .getCriticalValues(design)
    futilityBounds <- .getFutilityBounds(design)
    futilityBounds[is.na(futilityBounds)] <- -Inf
    previousProbabilities <- NULL
    for (order in c(8L, 16L, 32L, 64L, 128L)) {
        stages <- lapply(cohortSizes, .getPooledMeansStageDistribution,
            designPlan = designPlan, order = order
        )
        massCorrectionResolved <- TRUE
        if (length(informationRates) > 3L) {
            rule <- .getPooledMeansContinuationRule(order)
            probabilities <- vapply(effect, .getPooledMeansMultistageProbabilities,
                numeric(2L * length(informationRates)),
                stages = stages, informationRates = informationRates, criticalValues = criticalValues,
                futilityBounds = futilityBounds, rule = rule
            )
            massCorrectionResolved <- all(probabilities[nrow(probabilities), ] < 1e-8)
            probabilities <- probabilities[-nrow(probabilities), , drop = FALSE]
        } else if (length(informationRates) == 3L) {
            rule <- .getPooledMeansBetaRule(1, 1, order)
            probabilities <- vapply(effect, .getPooledMeansThreeStageProbabilities, numeric(5L),
                stages = stages, informationRates = informationRates, criticalValues = criticalValues,
                futilityBounds = futilityBounds, rule = rule
            )
        } else {
            probabilities <- vapply(effect, .getPooledMeansRejectionProbabilities, numeric(3L),
                stages = stages, informationRates = informationRates, criticalValues = criticalValues,
                futilityBounds = futilityBounds
            )
        }
        if (massCorrectionResolved && !is.null(previousProbabilities) &&
                max(abs(probabilities - previousProbabilities)) < 1e-8) {
            break
        }
        if (order == 128L) {
            stopRuntimeIssue("Pooled t probability integration did not converge.",
                functionName = "getPowerMeans", context = list(
                    cohortSizes = cohortSizes,
                    stDev = designPlan$stDev
                ),
                diagnosticId = "power.means_pooled_integration"
            )
        }
        previousProbabilities <- probabilities
    }
    rejectPerStage <- probabilities[seq_along(informationRates), , drop = FALSE]
    interimStages <- seq_len(length(informationRates) - 1L)
    futilityPerStage <- probabilities[length(informationRates) + interimStages, , drop = FALSE]
    rownames(rejectPerStage) <- paste("stage =", seq_along(informationRates))
    rownames(futilityPerStage) <- rownames(rejectPerStage)[interimStages]
    earlyStopsPerStage <- rejectPerStage[interimStages, , drop = FALSE] + futilityPerStage
    overallEarlyStop <- colSums(earlyStopsPerStage)
    savedFraction <- colSums((1 - informationRates[interimStages]) * earlyStopsPerStage)
    overallFutility <- if (length(interimStages) == 0L) {
        rep(NA_real_, length(effect))
    } else {
        colSums(futilityPerStage)
    }
    return(list(
        overallReject = colSums(rejectPerStage), rejectPerStage = rejectPerStage,
        overallFutility = overallFutility, futilityPerStage = futilityPerStage,
        overallEarlyStop = overallEarlyStop,
        averageSampleNumber = designPlan$maxNumberOfSubjects * (1 - savedFraction)
    ))
}
