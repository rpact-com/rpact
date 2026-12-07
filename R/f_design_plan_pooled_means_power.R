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

# Gaussian quadrature for the beta-distributed fraction U1 / (U1 + U2)
# of the independent chi-squared residuals. The Jacobi matrix is on [0, 1].
.getPooledMeansBetaRule <- function(a, b, order) {
    if (a == 0 || b == 0) {
        return(list(nodes = as.numeric(b == 0), weights = 1))
    }
    total <- a + b
    j <- seq_len(order - 1L)
    m <- 2 * j + total - 2
    diagonal <- c(a / total, 0.5 + 0.5 * ((a - b) / m) * ((total - 2) / (m + 2)))
    offDiagonal <- numeric(length(j))
    offDiagonal[1L] <- sqrt((a / total) * (b / total) / (total + 1))
    k <- j[-1L]
    v <- m[-1L]
    offDiagonal[-1L] <- sqrt((k / v) * ((k + a - 1) / v) *
        ((k + b - 1) / (v + 1)) * ((k + total - 2) / (v - 1)))
    jacobi <- diag(diagonal)
    jacobi[cbind(j, j + 1L)] <- offDiagonal
    jacobi[cbind(j + 1L, j)] <- offDiagonal
    rule <- eigen(jacobi, symmetric = TRUE)
    return(list(nodes = pmin(1, pmax(0, rule$values)), weights = rule$vectors[1L, ]^2))
}

.getPooledMeansStageDistribution <- function(n, plan, order) {
    counts <- .getNumberOfSubjectsTwoSample(n, plan$allocationRatioPlanned)
    weight <- if (plan$meanRatio) {
        plan$thetaH0
    } else {
        1
    }
    rule <- .getPooledMeansBetaRule((counts$n1 - 1) / 2, (counts$n2 - 1) / 2, order)
    variances <- plan$stDev^2
    h <- 1 / counts$n1 + weight^2 / counts$n2
    variance <- variances[1L] / counts$n1 + weight^2 * variances[2L] / counts$n2
    pooled <- rule$nodes * variances[1L] + (1 - rule$nodes) * variances[2L]
    return(list(scale = sqrt(pooled * h / variance), weights = rule$weights,
        contrastSD = sqrt(variance), df = n - 2))
}

# Given a positive normal numerator, rejection at a positive t threshold is
# a lower chi-square tail. Use this representation outside the reliable range
# of the noncentral-t routine and for t thresholds too large to represent.
.getPooledMeansPositiveTailIntegrand <- function(x, stage, ncp, logT, logPositive) {
    # Normal quantiles remove endpoint singularities of the uniform-probability integral.
    logP <- stats::pnorm(x, lower.tail = FALSE, log.p = TRUE)
    numerator <- ncp + stats::qnorm(logP + logPositive, lower.tail = FALSE, log.p = TRUE)
    result <- numeric(length(x))
    for (i in seq_along(x)) {
        logX <- log(stage$df) + 2 * (log(max(0, numerator[i])) - logT - log(stage$scale))
        small <- logX < -700
        tails <- numeric(length(logX))
        tails[small] <- exp((stage$df / 2) * (logX[small] - log(2)) - lgamma(1 + stage$df / 2))
        tails[!small] <- stats::pchisq(exp(pmin(710, logX[!small])), stage$df)
        result[i] <- sum(stage$weights * tails)
    }
    return(result * stats::dnorm(x))
}

.getPooledMeansScoreProbability <- function(z, stage, effect, upper = FALSE) {
    if (is.infinite(z)) {
        return(as.numeric((z > 0) != upper))
    }
    ncp <- effect / stage$contrastSD
    if (z == 0) {
        return(stats::pnorm(ncp, lower.tail = upper))
    }
    # Reflect both the score and its noncentrality to evaluate a positive threshold.
    ncp <- sign(z) * ncp
    logTail <- stats::pnorm(-abs(z), log.p = TRUE)
    t <- stats::qt(logTail, stage$df, lower.tail = FALSE, log.p = TRUE)
    wantTail <- upper == (z > 0)
    if (ncp < 0 && is.finite(t)) {
        # The central t upper tail bounds every negative-noncentrality upper tail.
        bound <- sum(stage$weights * stats::pt(t * stage$scale, stage$df, lower.tail = FALSE))
        if (bound < 1e-13) {
            return(as.numeric(!wantTail))
        }
    }
    if (abs(ncp) < 20 && is.finite(t) && t < 1e100) {
        if (ncp == 0) {
            probabilities <- stats::pt(t * stage$scale, stage$df, lower.tail = !wantTail)
        } else {
            probabilities <- tryCatch(
                stats::pt(t * stage$scale, stage$df, ncp = ncp, lower.tail = !wantTail),
                warning = function(w) {
                    return(NA_real_)
                }
            )
        }
        if (all(is.finite(probabilities)) && (ncp >= 0 || !wantTail || min(probabilities) > 1e-10)) {
            return(sum(stage$weights * probabilities))
        }
    }
    logT <- log(t)
    if (!is.finite(logT)) {
        # Invert the small-argument incomplete beta tail of the central t.
        a <- stage$df / 2
        logT <- log(stage$df) / 2 - (logTail + log(2 * a) + lbeta(a, 0.5)) / stage$df
    }
    logPositive <- stats::pnorm(ncp, log.p = TRUE)
    tail <- exp(logPositive) * stats::integrate(.getPooledMeansPositiveTailIntegrand, -9, 9,
        stage = stage, ncp = ncp, logT = logT, logPositive = logPositive,
        abs.tol = 1e-10, rel.tol = 1e-8)$value
    if (wantTail) {
        return(tail)
    }
    return(1 - tail)
}

.getPooledMeansScoreResidual <- function(z, stage, effect, probability) {
    return(.getPooledMeansScoreProbability(z, stage, effect) - probability)
}

# Integrate the second-stage rejection probability over the first-stage CDF.
# Quantile integration also works when a strong alternative concentrates the
# first-stage density in a very narrow part of the continuation interval.
.getPooledMeansConditionalRejection <- function(probabilities, first, second, effect, rates, critical, lowerScore, upperScore) {
    result <- numeric(length(probabilities))
    for (i in seq_along(probabilities)) {
        score <- stats::uniroot(.getPooledMeansScoreResidual, c(lowerScore, upperScore),
            stage = first, effect = effect, probability = probabilities[i],
            tol = 1e-10, extendInt = "upX")$root
        secondLimit <- (critical - sqrt(rates[1L]) * score) / sqrt(1 - rates[1L])
        result[i] <- .getPooledMeansScoreProbability(secondLimit, second, effect, upper = TRUE)
    }
    return(result)
}

.getPooledMeansRejectionProbabilities <- function(effect, stages, rates, critical, futility) {
    first <- stages[[1L]]
    reject <- .getPooledMeansScoreProbability(critical[1L], first, effect, upper = TRUE)
    if (length(stages) == 1L) {
        return(c(reject, 0, 0))
    }
    futilityProbability <- .getPooledMeansScoreProbability(futility, first, effect)
    # Dropping at most 2e-12 probability avoids inverting a rounded CDF of 0 or 1.
    left <- max(futilityProbability, 1e-12)
    right <- min(1 - reject, 1 - 1e-12)
    final <- 0
    if (left < right) {
        # Split where a zero second-stage score would just reject, also when the
        # second cohort has a very small combination weight.
        pivot <- .getPooledMeansScoreProbability(critical[2L] / sqrt(rates[1L]), first, effect)
        breaks <- sort(unique(c(left, right, min(right, max(left, pivot)))))
        for (i in seq_len(length(breaks) - 1L)) {
            final <- final + stats::integrate(.getPooledMeansConditionalRejection,
                breaks[i], breaks[i + 1L], first = first, second = stages[[2L]], effect = effect,
                rates = rates, critical = critical[2L], lowerScore = max(-10, futility), upperScore = min(10, critical[1L]),
                rel.tol = 1e-7, abs.tol = 1e-9)$value
        }
    }
    return(c(reject, final, futilityProbability))
}

# Use a normal-quantile coordinate for the truncated probability integral.
# This resolves rare stops close to either end of the continuation interval.
.getPooledMeansScoreRule <- function(stage, effect, lower, upper, rule) {
    left <- .getPooledMeansScoreProbability(lower, stage, effect)
    right <- 1 - .getPooledMeansScoreProbability(upper, stage, effect, upper = TRUE)
    left <- max(left, 1e-14)
    right <- min(right, 1 - 1e-14)
    if (left >= right) {
        return(list(scores = numeric(0), weights = numeric(0)))
    }
    width <- stats::qnorm(right) - stats::qnorm(left)
    nodes <- stats::qnorm(left) + width * rule$nodes
    probabilities <- stats::pnorm(nodes)
    scores <- numeric(length(probabilities))
    for (i in seq_along(scores)) {
        scores[i] <- stats::uniroot(.getPooledMeansScoreResidual, c(-8, 8),
            stage = stage, effect = effect, probability = probabilities[i],
            tol = 1e-10, extendInt = "upX")$root
    }
    return(list(scores = scores, weights = width * rule$weights * stats::dnorm(nodes)))
}

.getPooledMeansThreeStageProbabilities <- function(effect, stages, rates, critical, futility, rule) {
    weights <- sqrt(diff(c(0, rates)))
    first <- stages[[1L]]
    reject1 <- .getPooledMeansScoreProbability(critical[1L], first, effect, upper = TRUE)
    futility1 <- .getPooledMeansScoreProbability(futility[1L], first, effect)
    firstRule <- .getPooledMeansScoreRule(first, effect, futility[1L], critical[1L], rule)
    if (!length(firstRule$scores)) {
        return(c(reject1, 0, 0, futility1, 0))
    }
    # Work in units of the unnormalised inverse-normal sum.
    firstSum <- weights[1L] * firstRule$scores
    lower <- sqrt(rates[2L]) * futility[2L]
    upper <- sqrt(rates[2L]) * critical[2L]
    second <- stages[[2L]]
    upperTail <- vapply((upper - firstSum) / weights[2L], .getPooledMeansScoreProbability,
        numeric(1L), stage = second, effect = effect, upper = TRUE)
    lowerTail <- vapply((lower - firstSum) / weights[2L], .getPooledMeansScoreProbability,
        numeric(1L), stage = second, effect = effect)
    reject2 <- sum(firstRule$weights * upperTail)
    futility2 <- sum(firstRule$weights * lowerTail)
    continuation <- sum(firstRule$weights * pmax(0, 1 - lowerTail - upperTail))

    # Given the independent final increment, final rejection requires the
    # second cumulative sum to be between max(lower, critical3 - increment)
    # and upper. Above the last cut every continuing path rejects.
    third <- stages[[3L]]
    lowScore <- (critical[3L] - upper) / weights[3L]
    highScore <- (critical[3L] - lower) / weights[3L]
    reject3 <- continuation * .getPooledMeansScoreProbability(highScore, third, effect, upper = TRUE)
    thirdRule <- .getPooledMeansScoreRule(third, effect, lowScore, highScore, rule)
    for (i in seq_along(thirdRule$scores)) {
        threshold <- (critical[3L] - weights[3L] * thirdRule$scores[i] - firstSum) / weights[2L]
        tail <- vapply(threshold, .getPooledMeansScoreProbability, numeric(1L),
            stage = second, effect = effect, upper = TRUE)
        mass <- sum(firstRule$weights * pmax(0, tail - upperTail))
        reject3 <- reject3 + thirdRule$weights[i] * mass
    }
    return(c(reject1, reject2, reject3, futility1, futility2))
}

.getPooledMeansPower <- function(plan) {
    design <- plan$.design
    rates <- design$informationRates
    sizes <- diff(c(0, rates)) * plan$maxNumberOfSubjects
    counts <- .getNumberOfSubjectsTwoSample(sizes, plan$allocationRatioPlanned)
    if (any(sizes <= 2 | counts$n1 < 1 | counts$n2 < 1)) {
        stopConflictingArguments("Each cohort requires positive residual degrees of freedom and at least one subject per group.",
            functionName = "getPowerMeans", parameter = "maxNumberOfSubjects", value = plan$maxNumberOfSubjects,
            relatedParameter = "allocationRatioPlanned", relatedValue = plan$allocationRatioPlanned,
            constraint = "both group sizes >= 1 and total cohort size > 2",
            context = list(cohortSizes = sizes), diagnosticId = "power.means_pooled_cohort_sizes")
    }
    effect <- plan$alternative - plan$thetaH0
    if (isFALSE(plan$directionUpper)) {
        effect <- -effect
    }
    critical <- .getCriticalValues(design)
    futility <- .getFutilityBounds(design)
    futility[is.na(futility)] <- -Inf
    previous <- NULL
    for (order in c(8L, 16L, 32L, 64L, 128L)) {
        stages <- lapply(sizes, .getPooledMeansStageDistribution, plan = plan, order = order)
        if (length(rates) == 3L) {
            rule <- .getPooledMeansBetaRule(1, 1, order)
            probabilities <- vapply(effect, .getPooledMeansThreeStageProbabilities, numeric(5L),
                stages = stages, rates = rates, critical = critical, futility = futility, rule = rule)
        } else {
            probabilities <- vapply(effect, .getPooledMeansRejectionProbabilities, numeric(3L),
                stages = stages, rates = rates, critical = critical, futility = futility)
        }
        if (!is.null(previous) && max(abs(probabilities - previous)) < 1e-8) {
            break
        }
        if (order == 128L) {
            stopRuntimeIssue("Pooled t probability integration did not converge.",
                functionName = "getPowerMeans", context = list(cohortSizes = sizes, stDev = plan$stDev),
                diagnosticId = "power.means_pooled_integration")
        }
        previous <- probabilities
    }
    reject <- probabilities[seq_along(rates), , drop = FALSE]
    interim <- seq_len(length(rates) - 1L)
    futilityPerStage <- probabilities[length(rates) + interim, , drop = FALSE]
    rownames(reject) <- paste("stage =", seq_along(rates))
    rownames(futilityPerStage) <- rownames(reject)[interim]
    stops <- reject[interim, , drop = FALSE] + futilityPerStage
    early <- colSums(stops)
    savedFraction <- colSums((1 - rates[interim]) * stops)
    overallFutility <- if (length(interim) == 0L) {
        rep(NA_real_, length(effect))
    } else {
        colSums(futilityPerStage)
    }
    return(list(overallReject = colSums(reject), rejectPerStage = reject,
        overallFutility = overallFutility, futilityPerStage = futilityPerStage, overallEarlyStop = early,
        averageSampleNumber = plan$maxNumberOfSubjects * (1 - savedFraction)))
}
