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

#' @include f_design_plan_rates.R
NULL

.usesExactRatesStageSizes <- function(plan) {
    return(.isTrialDesignPlanRates(plan) && isFALSE(plan$normalApproximation) &&
        (plan$.isPowerObject() || (plan$.isSampleSizeObject() &&
            isTRUE(plan$.design$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES))))
}

.assertExactRatesSided <- function(design, functionName) {
    if (design$sided != 1L) {
        stopConflictingArguments(
            functionName, "() requires a one-sided design ('sided' = 1) for exact one-sample binomial planning. ",
            "The supplied design has 'sided' = ", design$sided, " and 'normalApproximation' = FALSE.",
            functionName = functionName, parameter = "sided", value = design$sided,
            relatedParameter = "normalApproximation", relatedValue = FALSE, constraint = "sided = 1",
            diagnosticId = if (functionName == "getSampleSizeRates") {
                "rates.two_sided_exact_sample_size_unsupported"
            } else {
                "rates.exact_design_one_sided"
            }
        )
    }
}

.assertExactRatesDesign <- function(plan, functionName) {
    design <- plan$.design
    inverse <- .isTrialDesignInverseNormal(design)
    if (!inverse && !.isTrialDesignGroupSequential(design)) {
        stopConflictingArguments(
            functionName, "() requires a group sequential or inverse normal design for exact binomial planning.",
            functionName = functionName, parameter = "design", value = .getClassName(design),
            relatedParameter = "normalApproximation", relatedValue = FALSE,
            constraint = "group sequential or inverse normal design",
            diagnosticId = "rates.exact_power_design"
        )
    }
    .assertExactRatesSided(design, functionName)
    if (any(design$delayedInformation > 0, na.rm = TRUE)) {
        stopConflictingArguments(
            functionName, "() does not support delayed information for exact binomial planning.",
            functionName = functionName, parameter = "delayedInformation", value = design$delayedInformation,
            relatedParameter = "normalApproximation", relatedValue = FALSE, constraint = "no delayed information",
            diagnosticId = "rates.exact_design_delayed_information"
        )
    }
    if (design$kMax < 2L) {
        stopArgumentOutOfRange(
            functionName, "() requires at least two analyses for exact sequential binomial planning.",
            functionName = functionName, parameter = "kMax", value = design$kMax, lowerBound = 2L,
            relatedParameter = "normalApproximation", relatedValue = FALSE, constraint = "kMax >= 2",
            diagnosticId = "rates.exact_design_minimum_analyses"
        )
    }
    if (inverse && design$kMax > 10L) {
        stopArgumentOutOfRange(
            functionName, "() supports kMax <= 10 for exact inverse normal designs.",
            functionName = functionName, parameter = "kMax", value = design$kMax, upperBound = 10L,
            relatedParameter = "normalApproximation", relatedValue = FALSE,
            constraint = "kMax <= 10", context = list(design = .getClassName(design)),
            diagnosticId = "rates.exact_inverse_normal_maximum_analyses"
        )
    }
}

.getRoundedRatesStageSizes <- function(design, n) {
    return(round(design$informationRates * n))
}

.getExactRatesCumulativeSubjects <- function(plan) {
    design <- plan$.design
    .assertExactRatesDesign(plan, "getPowerRates")
    n <- plan$maxNumberOfSubjects
    .assertIsInClosedInterval(n, "maxNumberOfSubjects", lower = 1, upper = .Machine$integer.max)
    .assertIsSingleInteger(n, "maxNumberOfSubjects", validateType = FALSE)
    sizes <- .getRoundedRatesStageSizes(design, n)
    emptyStages <- which(diff(c(0, sizes)) < 1)
    if (length(emptyStages) > 0L) {
        stopConflictingArguments("getPowerRates() requires at least one subject to be added at each exact binomial ",
            "analysis. With 'maxNumberOfSubjects' = ", n, ", the rounded cumulative sample sizes are c(",
            paste(sizes, collapse = ", "), "). ", paste0("Analysis ", emptyStages, " adds 0 subjects.", collapse = " "),
            functionName = "getPowerRates", parameter = "maxNumberOfSubjects", value = n,
            relatedParameter = "informationRates", relatedValue = design$informationRates,
            constraint = "strictly increasing positive rounded cumulative sizes",
            context = list(cumulativeSubjects = sizes, stages = emptyStages), diagnosticId = "rates.exact_power_stage_sizes")
    }
    return(sizes)
}

# Count favorable outcomes (failures for a lower-tail alternative), so the
# rejection and futility sets are contiguous in the same direction at every look.
.getExactRatesBinomialScores <- function(plan, n) {
    counts <- 0:n
    p <- if (.getDirectionUpper(plan)) {
        stats::pbinom(counts - 1, n, plan$thetaH0, lower.tail = FALSE)
    } else {
        stats::pbinom(n - counts, n, plan$thetaH0)
    }
    # Preserve the exact Z = 0 tie at the central favorable count.
    if (plan$thetaH0 == 0.5 && n %% 2 == 1) {
        p[(n + 1) / 2 + 1] <- 0.5
    }
    return(.getOneMinusQNorm(p))
}

.getExactRatesFutilityLimits <- function(plan) {
    design <- plan$.design
    interim <- seq_len(design$kMax - 1L)
    futility <- as.numeric(.getPlanFutilityZValues(plan, interim))
    return(.getActiveFutilityZBounds(futility, design$futilityStops))
}

.getExactRatesDecisionLimits <- function(plan, sizes) {
    design <- plan$.design
    interim <- seq_len(design$kMax - 1L)
    futility <- .getExactRatesFutilityLimits(plan)
    critical <- .getCriticalValues(design)
    reject <- sizes + 1
    futilityCutoff <- rep(-1, length(interim))
    for (stage in seq_along(sizes)) {
        z <- .getExactRatesBinomialScores(plan, sizes[stage])
        reject[stage] <- sum(z < critical[stage])
        if (stage < design$kMax && !is.na(futility[stage])) {
            futilityCutoff[stage] <- min(reject[stage], sum(z <= futility[stage])) - 1
        }
    }
    return(list(reject = reject, futility = futilityCutoff))
}

.getExactInverseNormalRatesPower <- function(plan, sizes, rates) {
    design <- plan$.design
    k <- length(sizes)
    cohorts <- diff(c(0, sizes))
    scores <- lapply(cohorts, .getExactRatesBinomialScores, plan = plan)
    paths <- .getExactInverseRatesPathsCpp(scores, rates, design$informationRates,
        .getCriticalValues(design), .getExactRatesFutilityLimits(plan))
    reject <- paths$reject
    futility <- paths$futility
    early <- numeric(length(rates))
    expected <- rep(sizes[1L], length(rates))
    for (stage in seq_len(k - 1L)) {
        early <- early + reject[stage, ] + futility[stage, ]
        expected <- expected + cohorts[stage + 1L] * (1 - early)
    }
    return(list(averageSampleNumber = expected, overallReject = colSums(reject),
        overallFutility = colSums(futility), overallEarlyStop = early,
        rejectPerStage = reject, futilityPerStage = futility))
}

.getInverseRatesTargetDecision <- function(plan, alternatives, target) {
    design <- plan$.design
    cohorts <- diff(c(0, as.numeric(plan$numberOfSubjects)))
    scores <- lapply(cohorts, .getExactRatesBinomialScores, plan = plan)
    rates <- if (.getDirectionUpper(plan)) {
        alternatives
    } else {
        1 - alternatives
    }
    attained <- .getInverseRatesTargetCertifiedCpp(scores, rates, design$informationRates,
        .getCriticalValues(design), .getExactRatesFutilityLimits(plan), target)
    exactPower <- rep(NA_real_, length(alternatives))
    if (any(!attained)) {
        exactPower[!attained] <- .getExactRatesPower(plan, alternatives[!attained])$overallReject
        attained[!attained] <- exactPower[!attained] >= target
    }
    return(list(attained = attained, exactPower = exactPower))
}

.getExactRatesPower <- function(plan, rates = plan$pi1) {
    sizes <- as.numeric(plan$numberOfSubjects)
    increments <- diff(c(0, sizes))
    if (!.getDirectionUpper(plan)) {
        rates <- 1 - rates
    }
    if (.isTrialDesignInverseNormal(plan$.design)) {
        return(.getExactInverseNormalRatesPower(plan, sizes, rates))
    }
    limits <- .getExactRatesDecisionLimits(plan, sizes)
    kMax <- length(sizes)
    reject <- matrix(0, kMax, length(rates))
    futility <- matrix(0, kMax - 1L, length(rates))
    expected <- numeric(length(rates))
    for (i in seq_along(rates)) {
        mass <- 1
        for (stage in seq_len(kMax)) {
            n <- increments[stage]
            expected[i] <- expected[i] + n * sum(mass)
            previous <- which(mass > 0) - 1
            if (stage == kMax) {
                tail <- stats::pbinom(limits$reject[stage] - previous - 1, n, rates[i], lower.tail = FALSE)
                reject[stage, i] <- sum(mass[previous + 1] * tail)
            } else {
                added <- 0:n
                probability <- stats::dbinom(added, n, rates[i])
                nextMass <- numeric(sizes[stage] + 1)
                for (count in previous) {
                    index <- count + added + 1
                    nextMass[index] <- nextMass[index] + mass[count + 1] * probability
                }
                counts <- 0:sizes[stage]
                success <- counts >= limits$reject[stage]
                stopped <- counts <= limits$futility[stage]
                reject[stage, i] <- sum(nextMass[success])
                futility[stage, i] <- sum(nextMass[stopped])
                nextMass[success | stopped] <- 0
                mass <- nextMass
            }
        }
    }
    return(list(averageSampleNumber = expected, overallReject = colSums(reject),
        overallFutility = colSums(futility), overallEarlyStop = colSums(reject[-kMax, , drop = FALSE]) + colSums(futility),
        rejectPerStage = reject, futilityPerStage = futility))
}

.setExactRatesCandidate <- function(plan, n, sizes) {
    plan$maxNumberOfSubjects <- n
    plan$numberOfSubjects <- matrix(sizes, ncol = 1L)
    plan$futilityBoundsZValueScale <- .getDirectedPlanFutilityBounds(plan)
}

# Every admissible rounded schedule at or above n has at least these cohort
# sizes. Subtract the rounding errors at both ends of each interior cohort.
.getInverseRatesLowerSchedule <- function(design, n) {
    fractions <- diff(c(0, design$informationRates))
    roundingError <- c(0.5, rep(1, design$kMax - 2L), 0.5)
    margin <- 8 * .Machine$double.eps * n
    cohorts <- pmax(1, ceiling(n * fractions - roundingError - margin))
    return(cumsum(cohorts))
}

.getExactRatesDesignMaximum <- function(candidate, upper, limit) {
    design <- candidate$.design
    multipleInterimsInverse <- .isTrialDesignInverseNormal(design) && design$kMax >= 3L
    # Positive directed bounds increase with each cohort size. With multiple
    # interims, binary search on their lower schedule certifies an outer limit.
    positive <- as.numeric(candidate$futilityBoundsZValueScale) > 0
    lower <- 0
    higher <- as.numeric(.Machine$integer.max) + 1
    while (higher - lower > 1) {
        n <- floor((lower + higher) / 2)
        sizes <- if (multipleInterimsInverse) {
            .getInverseRatesLowerSchedule(design, n)
        } else {
            pmax(1, .getRoundedRatesStageSizes(design, n))
        }
        .setExactRatesCandidate(candidate, n, sizes)
        if (any(candidate$futilityBoundsZValueScale[positive] > upper[positive])) {
            higher <- n
        } else {
            lower <- n
        }
    }
    # A missing first stage also rules out all smaller totals. Limit work on
    # rounded schedule gaps beyond the user's search budget.
    boundaryLimit <- lower
    while (lower >= design$kMax) {
        sizes <- .getRoundedRatesStageSizes(design, lower)
        if (sizes[1L] == 0) {
            return(0)
        }
        if (all(diff(sizes) >= 1)) {
            if (multipleInterimsInverse) {
                .setExactRatesCandidate(candidate, lower, sizes)
            }
            if (!multipleInterimsInverse || all(candidate$futilityBoundsZValueScale <= upper)) {
                break
            }
        }
        if (lower > limit && boundaryLimit - lower >= limit) {
            return(NA_real_)
        }
        lower <- lower - 1
    }
    if (lower < design$kMax) {
        return(0)
    }
    return(lower)
}

.getExactRatesTailSizes <- function(design, n, stages, inverse) {
    if (inverse && design$kMax >= 3L) {
        # An interior cohort can shrink at a larger total. Certify all future
        # admissible totals using their common cohort-size lower bounds.
        return(diff(c(0, .getInverseRatesLowerSchedule(design, n))))
    }
    sizes <- .getRoundedRatesStageSizes(design, n)
    if (inverse) {
        return(diff(c(0, sizes)))
    }
    return(sizes[stages])
}

# For Bernoulli proportions the one-sided Chernoff exponent D(q || p)
# has second derivative 1 / (q * (1 - q)) in q and vanishes to first
# order at p. The maximum variance between p and q therefore gives the
# lower bound (q - p)^2 / (2 * maxVariance) on that exponent.
.getBinomialTailSizeBound <- function(null, alternative, logLevel, logFailure) {
    splits <- (1:15) / 16
    thresholds <- null + splits * (alternative - null)
    thresholds <- thresholds[thresholds > null & thresholds < alternative]
    if (length(thresholds) == 0L) {
        return(Inf)
    }
    nullPeak <- pmin(thresholds, pmax(null, 0.5))
    alternativePeak <- pmin(alternative, pmax(thresholds, 0.5))
    nullSizes <- -2 * logLevel * nullPeak * (1 - nullPeak) / (thresholds - null)^2
    alternativeSizes <- -2 * logFailure * alternativePeak * (1 - alternativePeak) /
        (alternative - thresholds)^2
    return(min(pmax(nullSizes, alternativeSizes)))
}

.getExactRatesTailStart <- function(plan, alternative, limit) {
    design <- plan$.design
    k <- design$kMax
    enabled <- rep_len(is.na(design$futilityStops) | design$futilityStops, k - 1L)
    stages <- c(which(enabled), k)
    critical <- .getCriticalValues(design, k)
    delta <- alternative - plan$thetaH0
    if (!.getDirectionUpper(plan)) {
        delta <- -delta
    }

    # Count favorable outcomes. At stage size m, an observed proportion above
    # q0 + sqrt(-log(a)/(2*m)) has exact null p-value < a (Hoeffding).
    # Under q1 = q0 + delta, missing this proportion
    # costs at most beta / length(stages) once the stage size exceeds required.
    # A union bound then gives failure probability at most beta.
    inverse <- .isTrialDesignInverseNormal(design)
    if (inverse) {
        # If every independent cohort Z score exceeds h, all interim
        # combinations clear nonpositive limits and the final sum clears its
        # critical value. Round h upwards to protect the weighted comparison.
        stages <- seq_len(k)
        weights <- sqrt(diff(c(0, design$informationRates)) / design$informationRates[k])
        critical <- max(0, critical) / sum(weights) + 32 * .Machine$double.eps * max(1, critical)
        logLevels <- rep(stats::pnorm(-critical, log.p = TRUE), k)
    } else {
        # Cumulative looks clear nonpositive interim limits at p < 1/2.
        logLevels <- c(rep(log(0.5), length(stages) - 1L), stats::pnorm(-critical, log.p = TRUE))
    }
    logFailure <- log(plan$getBeta()) - log(length(stages))
    required <- (sqrt(-logLevels) + sqrt(-logFailure))^2 / (2 * delta^2)
    if (inverse && k >= 4L && delta > 0) {
        null <- if (.getDirectionUpper(plan)) {
            plan$thetaH0
        } else {
            1 - plan$thetaH0
        }
        favorableRate <- if (.getDirectionUpper(plan)) {
            alternative
        } else {
            1 - alternative
        }
        required <- pmin(required, .getBinomialTailSizeBound(null, favorableRate, logLevels[1L], logFailure))
    }
    required <- required * (1 + 32 * .Machine$double.eps)
    sizes <- .getExactRatesTailSizes(design, limit, stages, inverse)
    if (delta <= 0 || critical > C_QNORM_MAXIMUM || any(sizes <= required)) {
        stopConflictingArguments(.getRatesFutilityBoundsDescription(design), "target power ", 100 * (1 - plan$getBeta()), "% for pi1 = ", alternative,
            " cannot be certified for all larger admissible sizes within rpact.exactRatesSearchLimit = ", limit, ".",
            functionName = "getSampleSizeRates", parameter = "rpact.exactRatesSearchLimit", value = limit,
            relatedParameter = "pi1", relatedValue = alternative,
            constraint = "search limit includes a sample size certifying the power tail",
            context = list(stages = stages, requiredStageSizesExclusive = required, targetPower = 1 - plan$getBeta(),
                futilityBounds = design$futilityBounds, futilityBoundsScale = design$futilityBoundsScale),
            diagnosticId = "rates.exact_conservative_tail_limit")
    }
    lower <- 0
    higher <- as.numeric(limit)
    while (higher - lower > 1) {
        n <- floor((lower + higher) / 2)
        # The actual cumulative sizes, two-stage cohort sizes and multistage
        # cohort lower bounds used here are all nondecreasing in n.
        sizes <- .getExactRatesTailSizes(design, n, stages, inverse)
        if (all(sizes > required)) {
            higher <- n
        } else {
            lower <- n
        }
    }
    # The certificate also covers schedules with coincident looks, but the
    # starting plan itself must be attainable within the user's search budget.
    while (higher <= limit && any(diff(c(0, .getRoundedRatesStageSizes(design, higher))) < 1)) {
        higher <- higher + 1
    }
    if (higher > limit) {
        stopConflictingArguments(.getRatesFutilityBoundsDescription(design), "target power ", 100 * (1 - plan$getBeta()),
            "% for pi1 = ", alternative, " requires an admissible certified starting size within rpact.exactRatesSearchLimit = ", limit, ".",
            functionName = "getSampleSizeRates", parameter = "rpact.exactRatesSearchLimit", value = limit,
            relatedParameter = "informationRates", relatedValue = design$informationRates,
            constraint = "strictly increasing rounded sizes at a certified starting total within the search limit",
            context = list(alternative = alternative, targetPower = 1 - plan$getBeta(),
                futilityBounds = design$futilityBounds, futilityBoundsScale = design$futilityBoundsScale),
            diagnosticId = "rates.exact_conservative_tail_schedule")
    }
    return(higher)
}

.stopExactRatesTargetMiss <- function(plan, alternatives, target, power, sizes, designMaximum, limit) {
    design <- plan$.design
    complete <- !is.na(designMaximum) && designMaximum <= limit
    context <- list(futilityBoundsScale = design$futilityBoundsScale, targetPower = target,
        achievedPower = power, sampleSize = sizes, designMaximum = designMaximum, conservative = plan$conservative)
    description <- .getRatesFutilityBoundsDescription(design)
    targetLabel <- paste0(100 * target, "%")
    if (anyNA(sizes)) {
        detail <- paste0("no admissible sample size was found for pi1 = ", paste(alternatives, collapse = ", "),
            "; power could not be calculated (target ", targetLabel, ").")
    } else {
        powerLabel <- sprintf("%.1f%%", 100 * power)
        close <- round(100 * power, 1) == round(100 * target, 1)
        powerLabel[close] <- paste0(100 * power[close], "%")
        powerLabel[powerLabel == targetLabel] <- paste0("<", targetLabel)
        scenarios <- paste0("pi1 = ", alternatives, ": ", powerLabel, " (N = ", sizes, ")")
        if (plan$conservative) {
            label <- "power at the largest admissible sample size"
        } else if (complete) {
            label <- "the highest attainable power"
        } else {
            label <- "the highest power found within the search limit"
        }
        detail <- paste0(label, " falls below the target of ", targetLabel, ". ",
            paste(scenarios, collapse = "; "), ".")
    }
    if (complete) {
        diagnosticId <- if (plan$conservative) {
            context$boundaryLimit <- designMaximum
            "rates.exact_conservative_target_unattainable"
        } else {
            "rates.exact_target_unattainable"
        }
        stopConflictingArguments(description, detail, " Consider less stringent futility bounds.",
            functionName = "getSampleSizeRates", parameter = "futilityBounds", value = design$futilityBounds,
            relatedParameter = "pi1", relatedValue = alternatives, constraint = "target power within the admissible design range",
            context = context, diagnosticId = diagnosticId)
    }
    stopConflictingArguments(description, detail, " The search was limited by rpact.exactRatesSearchLimit = ", limit, ".",
        functionName = "getSampleSizeRates", parameter = "rpact.exactRatesSearchLimit", value = limit,
        relatedParameter = "pi1", relatedValue = alternatives, constraint = "target power within the search limit",
        context = c(context, list(futilityBounds = design$futilityBounds, lastCandidate = limit)),
        diagnosticId = "rates.exact_sample_size_target_not_found")
}

.getExactRatesSampleSize <- function(plan) {
    limit <- getOption("rpact.exactRatesSearchLimit", 1000L)
    .assertIsSingleInteger(limit, "rpact.exactRatesSearchLimit", validateType = FALSE)
    .assertIsInClosedInterval(limit, "rpact.exactRatesSearchLimit", lower = 1, upper = .Machine$integer.max)
    design <- plan$.design
    k <- design$kMax
    target <- 1 - plan$getBeta()
    alternatives <- plan$pi1
    pending <- seq_along(alternatives)
    minimum <- rep(NA_real_, length(pending))
    diagnosticPower <- diagnosticSize <- rep(NA_real_, length(pending))
    designMaximum <- Inf

    # One-sample information uses the null rate, shared by all alternatives.
    candidate <- plan$clone(deep = TRUE)
    candidate$pi1 <- alternatives[1L]
    candidate$.setParameterType("futilityBoundsZValueScale", C_PARAM_GENERATED)
    upper <- pmin(.getCriticalValues(design, seq_len(k - 1L)) - 0.01, C_FUTILITY_BOUNDS_MAX_VALUE)
    n <- as.numeric(k)
    step <- 1
    starts <- rep(limit, length(alternatives))
    if (plan$conservative) {
        .setExactRatesCandidate(candidate, k, seq_len(k))
        if (any(candidate$futilityBoundsZValueScale > 0)) {
            designMaximum <- .getExactRatesDesignMaximum(candidate, upper, limit)
            if (is.na(designMaximum) || designMaximum > limit) {
                reason <- if (is.na(designMaximum)) {
                    "the largest admissible sample size could not be determined"
                } else {
                    paste("the largest admissible sample size is", designMaximum)
                }
                stopConflictingArguments(.getRatesFutilityBoundsDescription(design), reason,
                    ". Target power ", 100 * target, "% for pi1 = ", paste(alternatives, collapse = ", "),
                    " cannot be certified within rpact.exactRatesSearchLimit = ", limit, ".",
                    functionName = "getSampleSizeRates", parameter = "rpact.exactRatesSearchLimit", value = limit,
                    relatedParameter = "futilityBounds", relatedValue = design$futilityBounds,
                    constraint = "search limit covers the finite design endpoint",
                    context = list(pi1 = alternatives, targetPower = target, designMaximum = designMaximum,
                        futilityBoundsScale = design$futilityBoundsScale),
                    diagnosticId = if (is.na(designMaximum)) {
                        "rates.exact_conservative_schedule_limit"
                    } else {
                        "rates.exact_conservative_search_limit"
                    })
            }
            starts[] <- designMaximum
        } else {
            starts <- vapply(alternatives, .getExactRatesTailStart, numeric(1L), plan = plan, limit = limit)
        }
        n <- max(starts)
        step <- -1
    }
    while (length(pending) > 0L && n >= k && n <= limit) {
        if (plan$conservative) {
            n <- min(n, max(starts[pending]))
        }
        cumulative <- .getRoundedRatesStageSizes(design, n)
        if (all(diff(c(0, cumulative)) >= 1)) {
            .setExactRatesCandidate(candidate, n, cumulative)
            if (any(candidate$futilityBoundsZValueScale > upper)) {
                # With multiple interims a rounded cohort can shrink at the next
                # total, bringing a weighted limit back into range.
                if (k >= 3L && .isTrialDesignInverseNormal(design)) {
                    n <- n + step
                    next
                }
                break
            }
            evaluating <- pending[n <= starts[pending]]
            if (plan$conservative && k >= 4L && .isTrialDesignInverseNormal(design)) {
                decision <- .getInverseRatesTargetDecision(candidate, alternatives[evaluating], target)
                attained <- decision$attained
                exactPower <- decision$exactPower
            } else {
                exactPower <- .getExactRatesPower(candidate, alternatives[evaluating])$overallReject
                attained <- exactPower >= target
            }
            # For a conservative miss only the upper endpoint is decisive.
            # Ascending search retains the first total attaining each scenario's best power.
            if (!plan$conservative || n == designMaximum) {
                improved <- !attained & (is.na(diagnosticPower[evaluating]) | exactPower > diagnosticPower[evaluating])
                diagnosticPower[evaluating[improved]] <- exactPower[improved]
                diagnosticSize[evaluating[improved]] <- n
            }
            minimum[evaluating[attained]] <- n
            if (plan$conservative) {
                # Descending: the first miss closes the terminal run of hits.
                pending <- setdiff(pending, evaluating[!attained])
            } else {
                pending <- pending[!attained]
            }
        }
        n <- n + step
    }
    if (anyNA(minimum)) {
        if (!plan$conservative) {
            # Check whether the searched range already exhausted every admissible total.
            .setExactRatesCandidate(candidate, k, seq_len(k))
            if (any(candidate$futilityBoundsZValueScale > 0)) {
                designMaximum <- .getExactRatesDesignMaximum(candidate, upper, limit)
            }
        }
        failed <- is.na(minimum)
        .stopExactRatesTargetMiss(plan, alternatives[failed], target, diagnosticPower[failed],
            diagnosticSize[failed], designMaximum, limit)
    }
    sizes <- reject <- matrix(NA_real_, k, length(minimum))
    bounds <- futility <- matrix(NA_real_, k - 1L, length(minimum))
    expected <- matrix(NA_real_, 3L, length(minimum))
    for (i in seq_along(minimum)) {
        sizes[, i] <- .getRoundedRatesStageSizes(design, minimum[i])
        .setExactRatesCandidate(candidate, minimum[i], sizes[, i])
        bounds[, i] <- as.numeric(candidate$futilityBoundsZValueScale)
        midpoint <- (plan$thetaH0 + alternatives[i]) / 2
        power <- .getExactRatesPower(candidate, c(plan$thetaH0, midpoint, alternatives[i]))
        expected[, i] <- power$averageSampleNumber
        reject[, i] <- power$rejectPerStage[, 3L]
        futility[, i] <- power$futilityPerStage[, 3L]
    }
    if (plan$conservative) {
        plan$targetPowerIntervals <- data.frame(scenario = seq_along(minimum), alternative = alternatives,
            lower = minimum, upper = designMaximum, upperAtDesignLimit = is.finite(designMaximum))
        plan$.setParameterType("targetPowerIntervals", C_PARAM_GENERATED)
    }
    plan$futilityBoundsZValueScale <- bounds
    plan$futilityBoundsPValueScale <- stats::pnorm(-bounds)
    plan$.setParameterType("futilityBoundsZValueScale", C_PARAM_GENERATED)
    plan$.setParameterType("futilityBoundsPValueScale", C_PARAM_GENERATED)
    return(list(informationRates = matrix(design$informationRates, ncol = 1L),
        maxNumberOfSubjects = sizes[k, ], numberOfSubjects = sizes, rejectPerStage = reject,
        futilityPerStage = futility, expectedNumberOfSubjectsH0 = expected[1L, ],
        expectedNumberOfSubjectsH01 = expected[2L, ], expectedNumberOfSubjectsH1 = expected[3L, ]))
}
