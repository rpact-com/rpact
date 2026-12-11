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

.getPooledMeansStageDistribution <- function(n, designPlan, order) {
    counts <- .getNumberOfSubjectsTwoSample(n, designPlan$allocationRatioPlanned)
    weight <- if (designPlan$meanRatio) {
        designPlan$thetaH0
    } else {
        1
    }
    rule <- .getPooledMeansBetaRule((counts$n1 - 1) / 2, (counts$n2 - 1) / 2, order)
    variances <- designPlan$stDev^2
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

# Many transitions use the same increment CDF. Approximate it on panels in
# score space; check the interpolant at interlaced nodes against the t mixture.
.getPooledMeansKernelValues <- function(z, kernel) {
    if (is.null(kernel$coefficients)) {
        return(vapply(z, .getPooledMeansScoreProbability, numeric(1L),
            stage = kernel$stage, effect = kernel$effect))
    }
    value <- as.numeric(z >= kernel$upper)
    inside <- which(z > kernel$lower & z < kernel$upper)
    if (length(inside) > 0L) {
        position <- (z[inside] - kernel$lower) / kernel$width
        panel <- pmin(ncol(kernel$coefficients), 1L + floor(position))
        x <- 2 * (position - panel + 1) - 1
        # Clenshaw recurrence for the panel's Chebyshev series.
        nextTerm <- numeric(length(x))
        following <- nextTerm
        for (j in nrow(kernel$coefficients):2L) {
            term <- kernel$coefficients[j, panel] + 2 * x * nextTerm - following
            following <- nextTerm
            nextTerm <- term
        }
        value[inside] <- pmax(0, pmin(1, kernel$coefficients[1L, panel] + x * nextTerm - following))
    }
    return(value)
}

.getPooledMeansKernel <- function(stage, effect) {
    limits <- vapply(c(1e-13, 1 - 1e-13), function(p) {
        return(stats::uniroot(.getPooledMeansScoreResidual, c(-8, 8),
            stage = stage, effect = effect, probability = p, extendInt = "upX", tol = 1e-10)$root)
    }, numeric(1L))
    kernel <- list(lower = limits[1L], upper = limits[2L], stage = stage, effect = effect)
    degree <- 12L
    indices <- 0:degree
    nodes <- (1 + cos(pi * indices / degree)) / 2
    probes <- (1 + cos(pi * (seq_len(degree) - 0.5) / degree)) / 2
    transform <- cos(pi * outer(indices, indices) / degree) * (2 / degree)
    ends <- c(1L, degree + 1L)
    transform[ends, ] <- transform[ends, ] / 2
    transform[, ends] <- transform[, ends] / 2
    for (panels in c(1L, 2L, 4L, 8L, 16L, 32L)) {
        kernel$width <- diff(limits) / panels
        starts <- seq_len(panels) - 1L
        scores <- kernel$lower + kernel$width * outer(nodes, starts, "+")
        observed <- vapply(scores, .getPooledMeansScoreProbability, numeric(1L), stage = stage, effect = effect)
        kernel$coefficients <- transform %*% matrix(observed, ncol = panels)
        check <- kernel$lower + kernel$width * as.vector(outer(probes, starts, "+"))
        expected <- vapply(check, .getPooledMeansScoreProbability, numeric(1L), stage = stage, effect = effect)
        if (max(abs(.getPooledMeansKernelValues(check, kernel) - expected)) < 1e-11) {
            return(kernel)
        }
    }
    kernel$coefficients <- NULL
    return(kernel)
}

# On a Gauss-Legendre grid, integration by parts gives weights for integration
# against a CDF from its values alone. Interpolate the integrand at the nodes:
# integral(g dF) = g(1) * (F(1) - F(0)) - integral((F - F(0)) * g').
.getPooledMeansContinuationRule <- function(order) {
    rule <- .getPooledMeansBetaRule(1, 1, order)
    x <- rule$nodes
    barycentric <- (-1)^seq_along(x) * sqrt(rule$weights * x * (1 - x))
    differences <- outer(x, x, "-")
    diag(differences) <- 1
    derivative <- outer(1 / barycentric, barycentric) / differences
    diag(derivative) <- 0
    diag(derivative) <- -rowSums(derivative)
    atUpper <- barycentric / (1 - x)
    return(list(nodes = x, atUpper = atUpper / sum(atUpper),
        derivative = rule$weights * derivative))
}

.getPooledMeansSumProbability <- function(limit, sums, masses, increment, kernel, upper = FALSE) {
    probabilities <- .getPooledMeansKernelValues((limit - sums) / increment, kernel)
    if (upper) {
        probabilities <- 1 - probabilities
    }
    return(sum(masses * probabilities))
}

.getPooledMeansMultistageProbabilities <- function(effect, stages, rates, critical, futility, rule) {
    kMax <- length(stages)
    increments <- sqrt(diff(c(0, rates)))
    reject <- numeric(kMax)
    stopForFutility <- numeric(kMax - 1L)
    sums <- 0
    masses <- 1
    correction <- 0

    for (k in seq_len(kMax)) {
        kernel <- .getPooledMeansKernel(stages[[k]], effect)
        increment <- increments[k]
        upper <- sqrt(rates[k]) * critical[k]
        reject[k] <- .getPooledMeansSumProbability(upper, sums, masses, increment, kernel, upper = TRUE)
        if (k == kMax) {
            break
        }
        lower <- sqrt(rates[k]) * futility[k]
        stopForFutility[k] <- .getPooledMeansSumProbability(lower, sums, masses, increment, kernel)
        continuing <- sum(masses) - reject[k] - stopForFutility[k]
        if (continuing <= 1e-13) {
            break
        }

        # Replace open integration endpoints by bounds from the increment
        # quantiles. Each cut omits at most 1e-13 unconditional probability.
        left <- max(lower, min(sums) + increment * kernel$lower)
        right <- min(upper, max(sums) + increment * kernel$upper)
        if (left >= right) {
            correction <- correction + continuing
            break
        }
        # A narrow new increment can introduce sharp changes in the cumulative
        # CDF near the previous stopping limits. Integrate on separate panels
        # instead of differentiating one polynomial across the entire range.
        panelWidth <- increment * (kernel$upper - kernel$lower) / 3
        panels <- max(1L, min(32L, ceiling((right - left) / panelWidth)))
        edges <- seq(left, right, length.out = panels + 1L)
        nodes <- rep(edges[-length(edges)], each = length(rule$nodes)) +
            as.vector(rule$nodes %o% diff(edges))
        edgeCDF <- vapply(edges, .getPooledMeansSumProbability, numeric(1L),
            sums = sums, masses = masses, increment = increment, kernel = kernel)
        nodeCDF <- vapply(nodes, .getPooledMeansSumProbability, numeric(1L),
            sums = sums, masses = masses, increment = increment, kernel = kernel)
        inside <- matrix(nodeCDF - rep(edgeCDF[-length(edges)], each = length(rule$nodes)), ncol = panels)
        weights <- as.vector(rule$atUpper %o% diff(edgeCDF) - crossprod(rule$derivative, inside))
        # Measure the mass correction as part of the convergence check.
        # Discard negligible weights before the next convolution.
        weights[weights < 1e-14 / length(weights)] <- 0
        total <- sum(weights)
        correction <- correction + abs(total - continuing)
        active <- weights > 0
        sums <- nodes[active]
        masses <- weights[active]
        if (total == 0) {
            break
        }
        masses <- masses * (continuing / total)
    }
    return(c(reject, stopForFutility, correction))
}

.getPooledMeansPower <- function(designPlan) {
    design <- designPlan$.design
    rates <- design$informationRates
    planned <- rates * designPlan$maxNumberOfSubjects
    # Recover integer analysis sizes affected by floating-point multiplication
    # before differencing, particularly for cohorts with a single control.
    rounded <- round(planned)
    nearInteger <- abs(planned - rounded) <= 4 * .Machine$double.eps * pmax(1, planned)
    planned[nearInteger] <- rounded[nearInteger]
    sizes <- diff(c(0, planned))
    counts <- .getNumberOfSubjectsTwoSample(sizes, designPlan$allocationRatioPlanned)
    if (any(sizes <= 2 | counts$n1 < 1 | counts$n2 < 1)) {
        stopConflictingArguments("Each cohort requires positive residual degrees of freedom and at least one subject per group.",
            functionName = "getPowerMeans", parameter = "maxNumberOfSubjects", value = designPlan$maxNumberOfSubjects,
            relatedParameter = "allocationRatioPlanned", relatedValue = designPlan$allocationRatioPlanned,
            constraint = "both group sizes >= 1 and total cohort size > 2",
            context = list(cohortSizes = sizes), diagnosticId = "power.means_pooled_cohort_sizes")
    }
    effect <- designPlan$alternative - designPlan$thetaH0
    if (isFALSE(designPlan$directionUpper)) {
        effect <- -effect
    }
    critical <- .getCriticalValues(design)
    futility <- .getFutilityBounds(design)
    futility[is.na(futility)] <- -Inf
    previous <- NULL
    for (order in c(8L, 16L, 32L, 64L, 128L)) {
        stages <- lapply(sizes, .getPooledMeansStageDistribution, designPlan = designPlan, order = order)
        resolved <- TRUE
        if (length(rates) > 3L) {
            rule <- .getPooledMeansContinuationRule(order)
            probabilities <- vapply(effect, .getPooledMeansMultistageProbabilities, numeric(2L * length(rates)),
                stages = stages, rates = rates, critical = critical, futility = futility, rule = rule)
            resolved <- all(probabilities[nrow(probabilities), ] < 1e-8)
            probabilities <- probabilities[-nrow(probabilities), , drop = FALSE]
        } else if (length(rates) == 3L) {
            rule <- .getPooledMeansBetaRule(1, 1, order)
            probabilities <- vapply(effect, .getPooledMeansThreeStageProbabilities, numeric(5L),
                stages = stages, rates = rates, critical = critical, futility = futility, rule = rule)
        } else {
            probabilities <- vapply(effect, .getPooledMeansRejectionProbabilities, numeric(3L),
                stages = stages, rates = rates, critical = critical, futility = futility)
        }
        if (resolved && !is.null(previous) && max(abs(probabilities - previous)) < 1e-8) {
            break
        }
        if (order == 128L) {
            stopRuntimeIssue("Pooled t probability integration did not converge.",
                functionName = "getPowerMeans", context = list(cohortSizes = sizes, stDev = designPlan$stDev),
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
        averageSampleNumber = designPlan$maxNumberOfSubjects * (1 - savedFraction)))
}
