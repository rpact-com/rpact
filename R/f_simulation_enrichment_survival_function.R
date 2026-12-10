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

#'
#' @title Compute additional events for a stage in enrichment survival simulation
#'
#' @description
#' Internal helper used by enrichment survival simulation to compute the number
#' of events to schedule for the given stage. The function supports conditional
#' sample size reassessment when `conditionalPower` is specified and returns
#' a single numeric value representing new events for the specified stage.
#'
#' @param ... Currently unused; reserved for compatibility with user-supplied callbacks.
#' @param stage Integer stage index (1-based as used by callers). Note: the function
#'        internally converts to 0-based (`stage <- stage - 1`) for calculations.
#' @param directionUpper Logical or `NA`; one-sided test direction.
#' @param conditionalPower Numeric target conditional power (or `NA` to use planned events).
#' @param conditionalCriticalValue Numeric vector of conditional critical values (indexed by stage - 1).
#' @param plannedEvents Numeric vector of cumulative planned events per stage.
#' @param eventsOverStages Numeric vector/matrix with events observed over stages (not extensively checked).
#' @param allocationRatioPlanned Numeric vector of allocation ratios (active : control) per stage.
#' @param selectedPopulations Logical matrix indicating selected populations per stage (rows = populations, cols = stages).
#' @param estimatedTheta Numeric hypothesized effect (hazard ratio) used instead of observed effects when provided.
#' @param thetaH0 Numeric null-hypothesis hazard ratio.
#' @param overallEffects Numeric matrix of observed overall effect estimates (rows = alternatives/populations, cols = stages).
#' @param minNumberOfEventsPerStage Numeric vector of minimum events allowed per stage.
#' @param maxNumberOfEventsPerStage Numeric vector of maximum events allowed per stage.
#'
#' @details
#' - If `conditionalPower` is `NA` the function returns the planned incremental
#'   events for the stage: `plannedEvents[stage+1] - plannedEvents[stage]`.
#' - Otherwise, if any population is selected at the current stage the function computes a
#'   standardized effect (`thetaStandardized`) using `overallEffects` or
#'   `estimatedTheta` and applies the conditional power formula. If the conditional
#'   critical value is very large (> 8) the upper bound `maxNumberOfEventsPerStage`
#'   for the next stage is returned. The result is clipped to the supplied min/max
#'   event bounds.
#' - The function returns a single numeric value (new events for the stage). Callers
#'   should ensure inputs are valid; this helper does not perform extensive argument checking.
#'
#' @return A single numeric value giving the number of new events to schedule for the stage.
#'
#' @examples
#' \dontrun{
#' # return planned increment when no conditional power is requested
#' .getSimulationSurvivalEnrichmentStageEvents(
#'     stage = 2,
#'     directionUpper = TRUE,
#'     conditionalPower = NA_real_,
#'     conditionalCriticalValue = rep(NA_real_, 1),
#'     plannedEvents = c(100, 200),
#'     eventsOverStages = c(100, 200),
#'     allocationRatioPlanned = c(1, 1),
#'     selectedPopulations = matrix(TRUE, nrow = 3, ncol = 2),
#'     thetaH0 = 1,
#'     estimatedTheta = NA_real_,
#'     overallEffects = matrix(1, nrow = 3, ncol = 2),
#'     minNumberOfEventsPerStage = c(0, 50),
#'     maxNumberOfEventsPerStage = c(0, 200)
#' )
#' }
#'
#' @keywords internal
#' @noRd
#'
.getSimulationSurvivalEnrichmentStageEvents <- function(
        ...,
        stage,
        directionUpper,
        conditionalPower,
        conditionalCriticalValue,
        plannedEvents,
        eventsOverStages,
        allocationRatioPlanned,
        selectedPopulations,
        thetaH0,
        estimatedTheta,
        overallEffects,
        minNumberOfEventsPerStage,
        maxNumberOfEventsPerStage) {
    stage <- stage - 1 # to be consistent with non-enrichment situation
    gMax <- nrow(overallEffects)

    if (!is.na(conditionalPower)) {
        if (any(selectedPopulations[1:gMax, stage + 1], na.rm = TRUE)) {
            if (is.na(estimatedTheta)) {
                if (is.na(directionUpper) || isTRUE(directionUpper)) {
                    thetaStandardized <- log(max(
                        min(
                            overallEffects[selectedPopulations[1:gMax, stage + 1], stage],
                            na.rm = TRUE
                        ),
                        thetaH0 * (1 + 1e-07)
                    ) / thetaH0)
                } else {
                    thetaStandardized <- log(min(
                        max(
                            overallEffects[selectedPopulations[1:gMax, stage + 1], stage],
                            na.rm = TRUE
                        ),
                        thetaH0 * (1 - 1e-07)
                    ) / thetaH0)
                }
            } else {
                thetaStandardized <- log(min(
                    estimatedTheta,
                    thetaH0 * (1 +
                        ifelse(
                            is.na(directionUpper) ||
                                isTRUE(directionUpper),
                            1e-07,
                            -1e-07
                        ))
                ) / thetaH0)
            }

            if (conditionalCriticalValue[stage] > 8) {
                newEvents <- maxNumberOfEventsPerStage[stage + 1]
            } else {
                newEvents <- (1 + allocationRatioPlanned[stage])^2 /
                    allocationRatioPlanned[stage] *
                    (max(
                        0,
                        conditionalCriticalValue[stage] +
                            .getQNorm(conditionalPower),
                        na.rm = TRUE
                    ))^2 /
                    thetaStandardized^2
                newEvents <- min(
                    max(minNumberOfEventsPerStage[stage + 1], newEvents),
                    maxNumberOfEventsPerStage[stage + 1]
                )
            }
        } else {
            newEvents <- 0
        }
    } else {
        newEvents <- plannedEvents[stage + 1] - plannedEvents[stage]
    }
    return(newEvents)
}

.getSimulationSurvivalEnrichmentStageEventsBasic <- function(
        ...,
        stage,
        directionUpper,
        conditionalPower,
        conditionalCriticalValue,
        plannedEvents,
        allocationRatioPlanned,
        selectedPopulations,
        thetaH0,
        thetaH1,
        overallEffects,
        minNumberOfEventsPerStage,
        maxNumberOfEventsPerStage) {
    stage <- stage - 1 # to be consistent with non-enrichment situation
    gMax <- nrow(overallEffects)

    if (!is.na(conditionalPower)) {
        if (any(selectedPopulations[1:gMax, stage + 1], na.rm = TRUE)) {
            if (is.na(thetaH1)) {
                if (is.na(directionUpper) || isTRUE(directionUpper)) {
                    thetaStandardized <- log(max(
                        min(
                            overallEffects[selectedPopulations[1:gMax, stage + 1], stage],
                            na.rm = TRUE
                        ),
                        thetaH0 * (1 + 1e-07)
                    ) / thetaH0)
                } else {
                    thetaStandardized <- log(min(
                        max(
                            overallEffects[selectedPopulations[1:gMax, stage + 1], stage],
                            na.rm = TRUE
                        ),
                        thetaH0 * (1 - 1e-07)
                    ) / thetaH0)
                }
            } else {
                thetaStandardized <- log(min(
                    thetaH1,
                    thetaH0 * (1 +
                        ifelse(
                            is.na(directionUpper) ||
                                isTRUE(directionUpper),
                            1e-07,
                            -1e-07
                        ))
                ) / thetaH0)
            }

            if (conditionalCriticalValue[stage] > 8) {
                newEvents <- maxNumberOfEventsPerStage[stage + 1]
            } else {
                newEvents <- (1 + allocationRatioPlanned[stage])^2 /
                    allocationRatioPlanned[stage] *
                    (max(
                        0,
                        conditionalCriticalValue[stage] +
                            .getQNorm(conditionalPower),
                        na.rm = TRUE
                    ))^2 /
                    thetaStandardized^2
                newEvents <- min(
                    max(minNumberOfEventsPerStage[stage + 1], newEvents),
                    maxNumberOfEventsPerStage[stage + 1]
                )
            }
        } else {
            newEvents <- 0
        }
    } else {
        newEvents <- plannedEvents[stage + 1] - plannedEvents[stage]
    }
    return(newEvents)
}

.getEnrichmentSurvivalPathBounds <- function(stageResults, effects, informationRates, allocation) {
    # Subsets are disjoint, even when the tested populations overlap.
    events <- stageResults$subsetEventsPerStage
    if (is.null(events)) {
        events <- stageResults$cumulativeEventsPerStage
    }
    interim <- seq_along(effects)
    increments <- colSums(events[, interim, drop = FALSE])
    information <- .getPlannedSurvivalIntersectionInformation(increments,
        rep_len(allocation, length(interim)), informationRates[interim])
    return(effects * sqrt(information))
}
