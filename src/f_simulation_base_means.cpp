// |
// |  rpact: Confirmatory Adaptive Clinical Trial Design and Analysis
// |  This file is part of the rpact R package.
// |
// |  RPACT — Statistical Tools for Drug Development
// |
// |  Authors: Gernot Wassmer, PhD, and Friedrich Pahlke, PhD
// |  SPDX-FileCopyrightText: RPACT GmbH, Germany <info@rpact.com>
// |  SPDX-License-Identifier: LGPL-3.0-only
// |
// |  Licensed under the GNU Lesser General Public License, version 3.
// |  License text: https://www.gnu.org/licenses/lgpl-3.0.html
// |
// |  Package documentation: https://www.rpact.org
// |  Resources and customer portal: https://connect.rpact.app
// |  Consulting and services: https://www.rpact.com
// |  Contact: info@rpact.com
// |

#include <Rcpp.h>

// [[Rcpp::plugins(cpp11)]]

#include "f_utilities.h"
#include "rpact_types.h"

using namespace Rcpp;

NumericVector getTestStatisticsMeans(
		double designNumber,
		NumericVector informationRates,
		int groups,
		bool normalApproximation,
		bool meanRatio,
		double thetaH0,
		NumericVector allocationRatioPlanned,
		NumericVector sampleSizesPerStage,
		NumericVector testStatisticsPerStage) {

	NumericVector pValuesSeparate = NumericVector(testStatisticsPerStage.size(), NA_REAL);
	double value = 1;
	int stage = sampleSizesPerStage.length();
	// basic input validation to avoid out-of-bounds access and unclear crashes
	if (stage <= 0) {
		Rcpp::stop("Internal error: 'sampleSizesPerStage' must have positive length");
	}

	double overallTestStatistic = vectorProduct(sqrt(sampleSizesPerStage), testStatisticsPerStage) /
			sqrt(sum(sampleSizesPerStage));
	if (normalApproximation) {
		pValuesSeparate = 1.0 - Rcpp::pnorm(testStatisticsPerStage);
	} else {
		for (int i = 0; i < pValuesSeparate.length(); ++i) {
			double df = sampleSizesPerStage[i] - groups;
			pValuesSeparate[i] = 1.0 - R::pt((double) testStatisticsPerStage[i], df, true, false);
		}
	}
	if (designNumber <= 1L) { // fixed or group sequential design
		if (normalApproximation) {
			value = overallTestStatistic;
		} else {
			value = getQNorm(R::pt(overallTestStatistic, sum(sampleSizesPerStage) - groups, true, false));
		}
	} else if (designNumber == 2L) { // inverse normal design
		if (stage == 1) {
			if (normalApproximation) {
				value = testStatisticsPerStage[0];
			} else {
				value = getQNorm(R::pt((double) testStatisticsPerStage[0],
						(double) sampleSizesPerStage[0] - groups, true, false));
			}
		} else {
			if (normalApproximation) {
				value = (sqrt((double) informationRates[0]) * testStatisticsPerStage[0] +
						vectorProduct(sqrt(tail(head(informationRates, stage), stage - 1) -
								head(informationRates, stage - 1)),
								tail(head(testStatisticsPerStage, stage), stage - 1))) /
										sqrt((double) informationRates[stage - 1]);

			} else {
				NumericVector helperVec;
				for (int i = 1; i < stage; i++) {
					helperVec.push_back(getQNorm(R::pt((double) testStatisticsPerStage[i],
							(double) sampleSizesPerStage[i] - groups, true, false)));
				}
				value = (sqrt((double) informationRates[0]) *
						getQNorm(R::pt((double) testStatisticsPerStage[0],
								(double) sampleSizesPerStage[0] - groups, true, false)) +
						vectorProduct(sqrt(tail(head(informationRates, stage), stage - 1) -
								head(informationRates, stage - 1)), helperVec)) /
										sqrt((double) informationRates[stage - 1]);
			}
		}
	} else if (designNumber == 3L) { // Fisher's design
		NumericVector weightsFisher = rep(NA_REAL, stage);
		weightsFisher[0] = 1;
		if (stage > 1) {
			for (int i = 1; i < stage; ++i) {
				weightsFisher[i] = sqrt((double) informationRates[i] - informationRates[i - 1]) /
						sqrt((double) informationRates[0]);
			}
		}
		if (normalApproximation) {
			NumericVector helperVec = 1 - pnorm(head(testStatisticsPerStage, stage));
			for (int i = 0; i < stage; ++i) {
				value *= pow((double) helperVec[i], (double) weightsFisher[i]);
			}
		} else {
			for (int i = 0; i < stage; ++i) {
				double q = testStatisticsPerStage[i];
				int df = sampleSizesPerStage[i] - groups;
				double tDistribution = 1 - R::pt(q, df, true, false);
				value *= pow(tDistribution, (double) weightsFisher[i]);
			}
		}
	}

	double standardizedEffectEstimate;
	if (groups == 1) {
		standardizedEffectEstimate = overallTestStatistic / sqrt(sum(sampleSizesPerStage));
	} else {
		NumericVector allocationRatios = rangeVector(allocationRatioPlanned, 0, stage - 1);
		double numerator = !meanRatio ? 1 : pow(thetaH0, 2);
		standardizedEffectEstimate = overallTestStatistic *
			sqrt(1 / sum(allocationRatios / (1 + allocationRatios) * sampleSizesPerStage) +
				numerator / sum(1 / (1 + allocationRatios) * sampleSizesPerStage));
	}

	NumericVector result = NumericVector(3 + pValuesSeparate.size(), NA_REAL);
	result[0] = value;
	result[1] = overallTestStatistic;
	result[2] = standardizedEffectEstimate;
	for (int i = 0; i < pValuesSeparate.size(); i++) {
		result[3 + i] = pValuesSeparate[i];
	}
	return result;
}

double getSimulationMeansStageSubjects(
		int stage,
		bool meanRatio,
		double thetaH0,
		int groups,
		NumericVector plannedSubjects,
		NumericVector allocationRatioPlanned,
		NumericVector minNumberOfSubjectsPerStage,
		NumericVector maxNumberOfSubjectsPerStage,
		NumericVector sampleSizesPerStage,
		double thetaH1,
		NumericVector stDevH1,
		double conditionalPower,
		double conditionalCriticalValue) {

	if (R_IsNA(conditionalPower)) {
		return plannedSubjects[stage - 1] - plannedSubjects[stage - 2];
	}

	double stDev1H1 = stDevH1[0];
	double stDev2H1 = stDev1H1;
	if (stDevH1.length() > 1) {
		stDev2H1 = stDevH1[1];
	}

	double thetaStandardized;
	
	if (groups == 1) {
	  thetaStandardized = thetaH1 / stDev1H1;
	} else {
	  double allocationRatio = allocationRatioPlanned[stage - 1];	  
	  thetaH0 = meanRatio ? thetaH0 : 1;
    thetaStandardized = thetaH1 /
	      sqrt(pow(stDev1H1, 2) * (1.0 + 1 / allocationRatio) + 
	        pow(stDev2H1, 2) * pow(thetaH0, 2) * (1.0 + allocationRatio)); 
	}

	double stageSubjects = pow(std::max(0.0, conditionalCriticalValue + getQNorm(conditionalPower)), 2) /
			  pow(std::max(1e-12, thetaStandardized), 2);

	return std::min(
		std::max((double) minNumberOfSubjectsPerStage[stage - 1], stageSubjects),
		(double) maxNumberOfSubjectsPerStage[stage - 1]);
}

namespace {

struct TwoSampleGroup {
    double n = 0;
    double mean = 0;
    double sumSquares = 0;

    void add(const TwoSampleGroup& cohort) {
        double total = n + cohort.n;
        double difference = cohort.mean - mean;
        sumSquares += cohort.sumSquares + difference * difference * n * cohort.n / total;
        mean += difference * cohort.n / total;
        n = total;
    }
};

TwoSampleGroup simulateTwoSampleGroup(double n, double mean, double sd) {
    TwoSampleGroup group;
    group.n = n;
    group.mean = R::rnorm(mean, sd / std::sqrt(n));
    group.sumSquares = sd * sd * R::rchisq(n - 1);
    return group;
}

struct TwoSampleScore {
    double t;
    double z;
};

double welchDegreesOfFreedom(double v1, double v2, double n1, double n2) {
    double weight = v1 / (v1 + v2);
    return 1 / (weight * weight / (n1 - 1) + (1 - weight) * (1 - weight) / (n2 - 1));
}

double studentToNormalScore(double t, double df) {
    double logTail = R::pt(-std::abs(t), df, true, true);
    return std::copysign(R::qnorm(logTail, 0, 1, false, true), t);
}

TwoSampleScore getTwoSampleScore(const TwoSampleGroup& treatment, const TwoSampleGroup& control, double direction,
        bool pooled, double controlWeight) {
    if (pooled) {
        double df = treatment.n + control.n - 2;
        double variance = (treatment.sumSquares + control.sumSquares) / df;
        double se = std::sqrt(variance * (1 / treatment.n + controlWeight * controlWeight / control.n));
        double t = direction * (treatment.mean - controlWeight * control.mean) / se;
        return {t, studentToNormalScore(t, df)};
    }
    double v1 = treatment.sumSquares / ((treatment.n - 1) * treatment.n);
    double v2 = control.sumSquares / ((control.n - 1) * control.n);
    double df = welchDegreesOfFreedom(v1, v2, treatment.n, control.n);
    double t = direction * (treatment.mean - control.mean) / std::sqrt(v1 + v2);
    return {t, studentToNormalScore(t, df)};
}

struct TwoSampleTrial {
    bool pooled = false;
    double controlWeight = 1;
    TwoSampleGroup treatment;
    TwoSampleGroup control;
    double weightedZ = 0;

    TwoSampleScore simulateStage(double subjects, double allocation, double centeredEffect,
            double sd1, double sd2, double direction, bool inverseNormal,
            double previousRate, double rate) {
        TwoSampleGroup first = simulateTwoSampleGroup(subjects * allocation / (1 + allocation), centeredEffect, sd1);
        TwoSampleGroup second = simulateTwoSampleGroup(subjects / (1 + allocation), 0, sd2);
        TwoSampleScore stage = getTwoSampleScore(first, second, direction, pooled, controlWeight);
        treatment.add(first);
        control.add(second);
        if (inverseNormal) {
            weightedZ += std::sqrt(rate - previousRate) * stage.z;
            return {stage.t, weightedZ / std::sqrt(rate)};
        }
        return {stage.t, getTwoSampleScore(treatment, control, direction, pooled, controlWeight).z};
    }
};

} // namespace

// Effective information of the inverse-normal statistic for each realized cohort prefix.
// [[Rcpp::export(name = ".getInverseNormalMeansInformationCpp", rng = false)]]
NumericVector getInverseNormalMeansInformation(NumericVector cohorts, NumericVector rates,
        int groups, NumericVector stDev, NumericVector allocation, double controlVarianceMultiplier) {
    NumericVector information(cohorts.size());
    double weightedSum = 0;
    for (int j = 0; j < cohorts.size(); ++j) {
        double variance = stDev[0] * stDev[0] / cohorts[j];
        if (groups == 2) {
            double ratio = allocation.size() == 1 ? allocation[0] : allocation[j];
            double n2 = cohorts[j] / (1 + ratio);
            double n1 = cohorts[j] * ratio / (1 + ratio);
            double sd2 = stDev[stDev.size() - 1];
            variance = stDev[0] * stDev[0] / n1 + controlVarianceMultiplier * sd2 * sd2 / n2;
        }
        double increment = rates[j] - (j == 0 ? 0 : rates[j - 1]);
        weightedSum += std::sqrt(increment / variance);
        information[j] = weightedSum * weightedSum / rates[j];
    }
    return information;
}

// [[Rcpp::export(name = ".getSimulationMeansFutilityZCpp")]]
double getSimulationMeansFutilityZ(double directedEffect, NumericVector cohortSizes,
        NumericVector rates, int groups, NumericVector stDev, NumericVector allocation,
        bool treatmentEffect, bool stagewise, double controlWeight, bool useWelch, bool pooledGroups = false) {
    int stages = cohortSizes.size();
    if (stages == 0 || stages > rates.size() || stDev.size() < 1 ||
            (groups == 2 && allocation.size() != 1 && allocation.size() < stages)) {
        Rcpp::stop("Invalid stage history for means futility conversion");
    }
    bool cumulative = treatmentEffect && !stagewise;
    double score = 0;
    for (int j = 0; j < (cumulative ? 1 : stages); ++j) {
        double n = cumulative ? sum(cohortSizes) : cohortSizes[j];
        double variance = stDev[0] * stDev[0] / n;
        double df = n - groups;
        if (groups == 2) {
            double n1 = 0;
            double n2 = 0;
            int first = cumulative ? 0 : j;
            int end = cumulative ? stages : j + 1;
            for (int cohort = first; cohort < end; ++cohort) {
                double ratio = allocation.size() == 1 ? allocation[0] : allocation[cohort];
                n1 += cohortSizes[cohort] * ratio / (1 + ratio);
                n2 += cohortSizes[cohort] / (1 + ratio);
            }
            double sd2 = stDev[stDev.size() - 1];
            double v1 = stDev[0] * stDev[0] / n1;
            double controlSd = controlWeight * sd2;
            double v2 = controlSd * controlSd / n2;
            variance = v1 + v2;
            if (treatmentEffect && pooledGroups) {
                double pooledVariance = ((n1 - 1) * stDev[0] * stDev[0] + (n2 - 1) * sd2 * sd2) / df;
                variance = pooledVariance * (1 / n1 + controlWeight * controlWeight / n2);
            }
            if (useWelch) {
                df = welchDegreesOfFreedom(v1, v2, n1, n2);
            }
        }
        double z = directedEffect / std::sqrt(variance);
        if (treatmentEffect) {
            z = studentToNormalScore(z, df);
        }
        if (cumulative) {
            return z;
        }
        double increment = rates[j] - (j == 0 ? 0 : rates[j - 1]);
        score += std::sqrt(increment / rates[stages - 1]) * z;
    }
    return score;
}

List getSimulationStepMeans(
		int k,
		TwoSampleTrial* trial,
        bool pathBounds, bool treatmentEffect, bool stagewise, double& futilityBound,
		double kMax,
		double designNumber,
		NumericVector informationRates,
		NumericVector futilityBounds,
		NumericVector alpha0Vec,
		NumericVector criticalValues,
		bool meanRatio,
		double thetaH0,
		double alternative,
		NumericVector stDev,
		int groups,
		bool normalApproximation,
		NumericVector plannedSubjects,
		bool directionUpper,
		NumericVector allocationRatioPlanned,
		NumericVector minNumberOfSubjectsPerStage,
		NumericVector maxNumberOfSubjectsPerStage,
		double conditionalPower,
		double thetaH1,
		NumericVector stDevH1,
		double effectEstimate,
		NumericVector sampleSizesPerStage,
		NumericVector testStatisticsPerStage,
		NumericVector testStatistic,
		int calcSubjectsFunctionType,
		Nullable<Function> calcSubjectsFunctionR,
		Rcpp::XPtr<calcSubjectsFunctionMeansPtr> calcSubjectsFunctionCppXPtr) {

	double nz, testResult, simulatedConditionalPower, conditionalCriticalValue;
	double thetaStandardized = 0;
	double stageSubjects = plannedSubjects[0];
	double testStatisticValue;
	double criticalValue = criticalValues[k - 1];

	double stDev1H1 = stDevH1[0];
	double stDev2H1 = stDev1H1; 
	if (stDevH1.length() > 1) {
		stDev2H1 = stDevH1[1];
	}

	// perform sample size size recalculation for stages 2,..., kMax
	simulatedConditionalPower = 0;
	if (k > 1) {

		// validate vectors needed for multi-stage calculations
		if (criticalValues.length() < k) {
			Rcpp::stop("Internal error: 'criticalValues' must have length >= k for k>1");
		}
		if (designNumber != 3L && informationRates.length() < k) {
			Rcpp::stop("Internal error: 'informationRates' must have length >= k for k>1 and non-Fisher designs");
		}
		if (groups > 1 && allocationRatioPlanned.length() < k) {
			Rcpp::stop("Internal error: 'allocationRatioPlanned' must have length >= k when groups > 1");
		}

		testStatisticValue = testStatistic[0]; // value

		// used effect size is either estimated from test statistic or pre-fixed
		if (R_IsNA(thetaH1)) {
			thetaH1 = effectEstimate;
		} else {
			thetaH1 = thetaH1 - thetaH0;
		}
		if (groups == 1) {
		  thetaStandardized = thetaH1 / stDev1H1;
		} else {
		  double allocationRatio = allocationRatioPlanned[k - 1];	  
		  if (!meanRatio) {
		    thetaStandardized = thetaH1 / 
		      sqrt(pow(stDev1H1, 2) * (1.0 + 1 / allocationRatio) + 
		      pow(stDev2H1, 2) * (1.0 + allocationRatio)); 
		  } else {
		    thetaStandardized = thetaH1 /
		      sqrt(pow(stDev1H1, 2) * (1.0 + 1 / allocationRatio) + 
		        pow(stDev2H1, 2) * pow(thetaH0, 2) * (1.0 + allocationRatio)); 
		  }
		}
		
		if (!R_IsNA(directionUpper) && !directionUpper) {
			thetaH1 = -thetaH1;
			thetaStandardized = -thetaStandardized;
		}

		// conditional critical value to reject the null hypotheses at the next stage of the trial
		if (designNumber == 3L) { // Fisher's design
			conditionalCriticalValue = getOneMinusQNorm(pow(criticalValue /
					testStatisticValue,
					1.0 / sqrt((double) (informationRates[k - 1] -
							informationRates[k - 2]) / informationRates[0])));
		} else {
			conditionalCriticalValue = (criticalValue *
					sqrt((double) informationRates[k - 1]) -
					testStatisticValue * sqrt((double) informationRates[k - 2])) /
							sqrt((double) informationRates[k - 1] - informationRates[k - 2]);
		}

		if (calcSubjectsFunctionType == 1 && calcSubjectsFunctionR.isNotNull()) {
			RObject proposed = as<Function>(calcSubjectsFunctionR)(
					_["stage"] = k,
					_["meanRatio"] = meanRatio,
					_["thetaH0"] = thetaH0,
					_["groups"] = groups,
					_["plannedSubjects"] = plannedSubjects,
					_["sampleSizesPerStage"] = sampleSizesPerStage,
					_["allocationRatioPlanned"] = allocationRatioPlanned,
					_["minNumberOfSubjectsPerStage"] = minNumberOfSubjectsPerStage,
					_["maxNumberOfSubjectsPerStage"] = maxNumberOfSubjectsPerStage,
					_["conditionalPower"] = conditionalPower,
					_["thetaH1"] = thetaH1,
					_["stDevH1"] = stDevH1,
					_["conditionalCriticalValue"] = conditionalCriticalValue);
            if ((pathBounds || trial != nullptr) && (Rf_xlength(proposed) != 1 || !Rf_isNumeric(proposed))) {
                Rcpp::stop("The sample size callback must return one numeric cohort size for stage %d.", k);
            }
            stageSubjects = Rf_asReal(proposed);
		} else {
			calcSubjectsFunctionMeansPtr fun = *calcSubjectsFunctionCppXPtr;
			stageSubjects = fun(
				k,
				meanRatio,
				thetaH0,
				groups,
				plannedSubjects,
				allocationRatioPlanned,
				minNumberOfSubjectsPerStage,
				maxNumberOfSubjectsPerStage,
				sampleSizesPerStage,
				thetaH1,
				stDevH1,
				conditionalPower,
				conditionalCriticalValue);
		}

    }

    if (pathBounds && normalApproximation && (!R_FINITE(stageSubjects) || stageSubjects <= 0)) {
        Rcpp::stop("Invalid cohort size at stage %d: size %g must be finite and positive.", k, stageSubjects);
    }
    if ((pathBounds && !normalApproximation) || trial != nullptr) {
        double ratio = groups == 1 ? 1 : allocationRatioPlanned[k - 1];
        double n1 = groups == 1 ? stageSubjects : stageSubjects * ratio / (1 + ratio);
        double n2 = groups == 1 ? stageSubjects : stageSubjects / (1 + ratio);
        if (!R_FINITE(stageSubjects) || stageSubjects <= groups || n1 < 1 || n2 < 1 ||
                (trial != nullptr && !trial->pooled && (n1 <= 1 || n2 <= 1))) {
            Rcpp::stop("Invalid cohort size at stage %d: size %g, groups %d, allocation %g. "
                "Positive residual degrees of freedom and valid group sizes are required.", k, stageSubjects, groups, ratio);
        }
    }
    if (k > 1) {
        simulatedConditionalPower = getOneMinusPNorm(conditionalCriticalValue -
            thetaStandardized * sqrt(stageSubjects));
    }

    if (k == 1) {
        sampleSizesPerStage = NumericVector::create(stageSubjects);
    } else {
        sampleSizesPerStage.push_back(stageSubjects);
    }
    futilityBound = k < kMax ? futilityBounds[k - 1] : NA_REAL;
    if (pathBounds && !R_IsNA(futilityBound)) {
        if (normalApproximation) {
            NumericVector information = getInverseNormalMeansInformation(sampleSizesPerStage,
                informationRates, groups, stDev, allocationRatioPlanned, meanRatio ? thetaH0 * thetaH0 : 1);
            futilityBound *= std::sqrt(information[k - 1]);
        } else {
            futilityBound = getSimulationMeansFutilityZ(futilityBound, sampleSizesPerStage,
                informationRates, groups, stDev, allocationRatioPlanned,
                treatmentEffect, stagewise, meanRatio ? thetaH0 : 1,
                trial != nullptr && !trial->pooled, trial != nullptr && trial->pooled);
        }
        if (!R_FINITE(futilityBound) || futilityBound > 6 || futilityBound > criticalValue - 0.01) {
            Rcpp::stop("Invalid converted futility bound at stage %d: cohort size %g, cumulative size %g, "
                "Z bound %g, efficacy bound %g.", k, stageSubjects, sum(sampleSizesPerStage), futilityBound, criticalValue);
        }
    }

	double stDev1 = stDev[0];
	double stDev2 = stDev1; 
	if (stDev.length() > 1) {
		stDev2 = stDev[1];
	}

    if (trial != nullptr) {
        // Simulate the centered null contrast on the control-mean scale.
        // Welch can scale the control observations directly. Pool residuals on the original outcome scale.
        double controlSd = meanRatio && !trial->pooled ? thetaH0 * stDev2 : stDev2;
        TwoSampleScore score = trial->simulateStage(stageSubjects, allocationRatioPlanned[k - 1],
            alternative - thetaH0, stDev1, controlSd, directionUpper ? 1 : -1,
            designNumber == 2, k == 1 ? 0 : informationRates[k - 2], informationRates[k - 1]);
        testResult = score.t;
        testStatistic = NumericVector::create(score.z);
        effectEstimate = trial->treatment.mean - trial->controlWeight * trial->control.mean;
    } else if (groups == 1) {
		nz = (alternative - thetaH0) / stDev1 * sqrt(stageSubjects);
		if (normalApproximation) {
			testResult = (2.0 * directionUpper - 1.0) * R::rnorm(nz, 1.0);
		} else {
			testResult = (2.0 * directionUpper - 1.0) *
				getRandomTDistribution(stageSubjects - 1, nz);
		}
	} else {
		double allocationRatio = allocationRatioPlanned[k - 1];
		if (!meanRatio) {
			nz = (alternative - thetaH0) * sqrt(stageSubjects) / 
			  sqrt(pow(stDev1, 2) * (1.0 + 1 / allocationRatio) + 
			  pow(stDev2, 2) * (1.0 + allocationRatio)); 
		} else {
			nz = (alternative - thetaH0) * sqrt(stageSubjects) /
			  sqrt(pow(stDev1, 2) * (1.0 + 1 / allocationRatio) + 
			    pow(stDev2, 2) * pow(thetaH0, 2) * (1.0 + allocationRatio)); 
		}
		if (normalApproximation) {
			testResult = (2.0 * directionUpper - 1.0) * R::rnorm(nz, 1.0);
		} else {
			testResult = (2.0 * directionUpper - 1.0) *
				getRandomTDistribution(stageSubjects - 2, nz);
		}
	}

	if (k > 1) {
		testStatisticsPerStage.push_back(testResult);
	} else {
		testStatisticsPerStage = NumericVector::create(testResult);
	}
    if (trial == nullptr) {
        testStatistic = getTestStatisticsMeans(designNumber, informationRates, groups, normalApproximation,
            meanRatio, thetaH0, allocationRatioPlanned, sampleSizesPerStage, testStatisticsPerStage);
        effectEstimate = testStatistic[2] * stDev1;
    }
    testStatisticValue = testStatistic[0];

	double simulatedRejections = 0;
	double simulatedFutilityStop = 0;
	bool trialStop = false;
	if (k == kMax) {
		trialStop = true;
	}
	if (designNumber == 3L) { // Fisher's design
		if (!R_IsNA(testStatisticValue) && !R_IsNA(criticalValue) && testStatisticValue <= criticalValue) {
			simulatedRejections = 1;
			trialStop = true;
		}
		double testStatisticPValueSeparate = testStatistic[3 + k - 1]; // pValuesSeparate
		if (k < kMax && !R_IsNA(testStatisticPValueSeparate)) {
			double alpha0 = alpha0Vec[k - 1];
			if (!R_IsNA(alpha0) && testStatisticPValueSeparate >= alpha0) {
				simulatedFutilityStop = 1;
				trialStop = true;
			}
		}
	} else {
		if (!R_IsNA(testStatisticValue) && !R_IsNA(criticalValue) && testStatisticValue >= criticalValue) {
			simulatedRejections = 1;
			trialStop = true;
		}
		if (k < kMax && !R_IsNA(testStatisticValue)) {
			if (!R_IsNA(futilityBound) && testStatisticValue <= futilityBound) {
				simulatedFutilityStop = 1;
				trialStop = true;
			}
		}
	}

	if (trial == nullptr && !R_IsNA(directionUpper) && !directionUpper) {
		effectEstimate = -effectEstimate;
	}

	return List::create(
		_["trialStop"] = trialStop,
		_["sampleSizesPerStage"] = sampleSizesPerStage,
		_["testStatisticsPerStage"] = testStatisticsPerStage,
		_["testStatistic"] = testStatistic,
		_["effectEstimate"] = effectEstimate,
		_["simulatedSubjects"] = stageSubjects,
		_["simulatedRejections"] = simulatedRejections,
		_["simulatedFutilityStop"] = simulatedFutilityStop,
		_["simulatedConditionalPower"] = simulatedConditionalPower
	);
}

Rcpp::XPtr<calcSubjectsFunctionMeansPtr> getSimulationMeansStageSubjectsXPtr() {
  return Rcpp::XPtr<calcSubjectsFunctionMeansPtr>(new calcSubjectsFunctionMeansPtr(&getSimulationMeansStageSubjects));
}

// [[Rcpp::export(name = ".getSimulationMeansLoopCpp")]]
List getSimulationMeansLoopCpp(
		NumericVector alternative,
		int kMax,
		int maxNumberOfIterations,
		int designNumber,
		NumericVector informationRates,
		NumericVector futilityBounds,
		NumericVector alpha0Vec,
		NumericVector criticalValues,
		bool meanRatio,
		double thetaH0,
		NumericVector stDev,
		int groups,
		bool normalApproximation,
		NumericVector plannedSubjects,
		bool directionUpper,
		NumericVector allocationRatioPlanned,
		NumericVector minNumberOfSubjectsPerStage,
		NumericVector maxNumberOfSubjectsPerStage,
		double conditionalPower,
		double thetaH1,
		NumericVector stDevH1,
		int calcSubjectsFunctionType,
		Nullable<Function> calcSubjectsFunctionR,
		SEXP calcSubjectsFunctionCpp,
		bool useWelch = false, bool pathBounds = false, bool treatmentEffect = false, bool stagewise = false, bool pooledGroups = false) {

	Rcpp::XPtr<calcSubjectsFunctionMeansPtr> calcSubjectsFunctionCppXPtr = getSimulationMeansStageSubjectsXPtr();
	if (calcSubjectsFunctionType == 0) {
		calcSubjectsFunctionR = NULL;
	}
	else if (calcSubjectsFunctionType == 2) {
		calcSubjectsFunctionR = NULL;
		calcSubjectsFunctionCppXPtr = Rcpp::XPtr<calcSubjectsFunctionMeansPtr>(calcSubjectsFunctionCpp);
	}

    int cols = alternative.length();

	NumericMatrix sampleSizes(kMax, cols);
	std::fill(sampleSizes.begin(), sampleSizes.end(), 0.0) ;

	NumericMatrix rejectPerStage(kMax, cols);
	std::fill(rejectPerStage.begin(), rejectPerStage.end(), 0.0) ;

	NumericVector overallReject = NumericVector(cols, 0.0);

    NumericMatrix futilityPerStage(kMax - 1, cols);
	std::fill(futilityPerStage.begin(), futilityPerStage.end(), 0.0) ;

    NumericVector futilityStop = NumericVector(cols, 0.0);

    NumericMatrix iterations(kMax, cols);
	std::fill(iterations.begin(), iterations.end(), 0.0) ;

    NumericVector expectedNumberOfSubjects = NumericVector(cols, 0.0);

    NumericMatrix conditionalPowerAchieved (kMax, cols);
	std::fill(conditionalPowerAchieved.begin(), conditionalPowerAchieved.end(), NA_REAL) ;

	int len = alternative.length() * maxNumberOfIterations * kMax;
	NumericVector dataIterationNumber = NumericVector(len, NA_REAL);
	NumericVector dataStageNumber = NumericVector(len, NA_REAL);
	NumericVector dataAlternative = NumericVector(len, NA_REAL);
	NumericVector dataNumberOfSubjects = NumericVector(len, NA_REAL);
	NumericVector dataNumberOfCumulatedSubjects = NumericVector(len, NA_REAL);
	NumericVector dataRejectPerStage = NumericVector(len, NA_REAL);
	NumericVector pathZ(pathBounds ? len : 0, NA_REAL);
	NumericVector dataFutilityPerStage = NumericVector(len, NA_REAL);
	NumericVector dataTestStatistic = NumericVector(len, NA_REAL);
	NumericVector dataTestStatisticsPerStage = NumericVector(len, NA_REAL);
	NumericVector dataTrialStop = NumericVector(len, NA_REAL);
	NumericVector dataConditionalPowerAchieved = NumericVector(len, NA_REAL);
	NumericVector dataEffectEstimate = NumericVector(len, NA_REAL);
	NumericVector dataPValuesSeparate = NumericVector(len, NA_REAL);

	bool trialStop;
	List stepResult;
	double effectEstimate;

	double simulatedSubjectsStep;
	double simulatedRejectionsStep;
	double simulatedFutilityStopStep;
	double simulatedConditionalPowerStep;

	NumericVector testStatistic;
	NumericVector sampleSizesPerStage;
	NumericVector testStatisticsPerStage;

	double index = 1;
	for (int i = 1; i <= alternative.length(); i++) {
		NumericVector simulatedSubjects(kMax);
		NumericVector simulatedRejections(kMax);
		NumericVector simulatedFutilityStop(kMax - 1);
		NumericVector simulatedConditionalPower(kMax);

		for (int j = 1; j <= maxNumberOfIterations; j++) {
			trialStop = false;
			TwoSampleTrial trial;
            trial.pooled = pooledGroups;
            trial.controlWeight = pooledGroups && meanRatio ? thetaH0 : 1;
			effectEstimate = 0;

			for (int k = 1; k <= kMax; k++) {
				if (trialStop) {
					break;
				}

				double appliedBound;
				stepResult = getSimulationStepMeans(
					k,
					(useWelch || pooledGroups) ? &trial : nullptr,
                    pathBounds, treatmentEffect, stagewise, appliedBound,
					kMax,
					designNumber,
					informationRates,
					futilityBounds,
					alpha0Vec,
					criticalValues,
					meanRatio,
					thetaH0,
					(double) alternative[i - 1],
					stDev,
					groups,
					normalApproximation,
					plannedSubjects,
					directionUpper,
					allocationRatioPlanned,
					minNumberOfSubjectsPerStage,
					maxNumberOfSubjectsPerStage,
					conditionalPower,
					thetaH1,
					stDevH1,
					effectEstimate,
					sampleSizesPerStage,
					testStatisticsPerStage,
					testStatistic,
					calcSubjectsFunctionType,
					calcSubjectsFunctionR,
					calcSubjectsFunctionCppXPtr);

				trialStop = stepResult["trialStop"];
				sampleSizesPerStage = stepResult["sampleSizesPerStage"];
				testStatisticsPerStage = stepResult["testStatisticsPerStage"];
				testStatistic = stepResult["testStatistic"];
				simulatedSubjectsStep = stepResult["simulatedSubjects"];
				simulatedRejectionsStep = stepResult["simulatedRejections"];
				simulatedFutilityStopStep = stepResult["simulatedFutilityStop"];
				effectEstimate = stepResult["effectEstimate"];
				if (k > 1) {
					simulatedConditionalPowerStep = stepResult["simulatedConditionalPower"];
				} else {
					simulatedConditionalPowerStep = NA_REAL;
				}
				iterations(k - 1, i - 1) = iterations(k - 1, i - 1) + 1;
				simulatedSubjects[k - 1] = simulatedSubjects[k - 1] + simulatedSubjectsStep;
				simulatedRejections[k - 1] = simulatedRejections[k - 1] + simulatedRejectionsStep;
				if (k < kMax) {
					simulatedFutilityStop[k - 1] = simulatedFutilityStop[k - 1] + simulatedFutilityStopStep;
				}
				simulatedConditionalPower[k - 1] = simulatedConditionalPower[k - 1] + simulatedConditionalPowerStep;

				dataIterationNumber[index - 1] = j;
				dataStageNumber[index - 1] = k;
				dataAlternative[index - 1] = alternative[i - 1];
				dataNumberOfSubjects[index - 1] = simulatedSubjectsStep;
				dataNumberOfCumulatedSubjects[index - 1] = sum(sampleSizesPerStage);
				dataRejectPerStage[index - 1] = simulatedRejectionsStep;
				dataFutilityPerStage[index - 1] = simulatedFutilityStopStep;
                if (pathBounds) {
                    pathZ[index - 1] = appliedBound;
                }
				dataTestStatistic[index - 1] = testStatistic[0]; // value
				dataTestStatisticsPerStage[index - 1] = testStatisticsPerStage[k - 1];
				dataTrialStop[index - 1] = trialStop;
				dataConditionalPowerAchieved[index - 1] = simulatedConditionalPowerStep;
				dataEffectEstimate[index - 1] = effectEstimate;
				if (designNumber == 3L) { // Fisher's design
					dataPValuesSeparate[index - 1] = testStatistic[3 + k - 1]; // pValuesSeparate
				}
				index++;
			}
		}

		double simulatedOverallSubjects = sum(rangeVector(simulatedSubjects, 0, kMax - 1));
		sampleSizes(_, i - 1) = simulatedSubjects / iterations(_, i - 1);
		rejectPerStage(_, i - 1) = simulatedRejections / maxNumberOfIterations;
		overallReject[i - 1] = sum(simulatedRejections / maxNumberOfIterations);
		futilityPerStage(_, i - 1) = simulatedFutilityStop / maxNumberOfIterations;
		futilityStop[i - 1] = sum(simulatedFutilityStop / maxNumberOfIterations);
		expectedNumberOfSubjects[i - 1] = simulatedOverallSubjects / maxNumberOfIterations;
		if (kMax > 1) {
			NumericVector helper = conditionalPowerAchieved(_, i - 1);
			NumericVector result = simulatedConditionalPower / iterations(_, i - 1);
			for(int n = 1; n < kMax; n++) {
				helper[n] = result[n];
			}
			conditionalPowerAchieved(_, i - 1) = helper;
		}
	}

	DataFrame data = DataFrame::create(
		_["iterationNumber"] = dataIterationNumber,
		_["stageNumber"] = dataStageNumber,
		_["alternative"] = dataAlternative,
		_["numberOfSubjects"] = dataNumberOfSubjects,
		_["numberOfCumulatedSubjects"] = dataNumberOfCumulatedSubjects,
		_["rejectPerStage"] = dataRejectPerStage,
		_["futilityPerStage"] = dataFutilityPerStage,
		_["testStatistic"] = dataTestStatistic,
		_["testStatisticsPerStage"] = dataTestStatisticsPerStage,
		_["effectEstimate"] = dataEffectEstimate,
		_["trialStop"] = dataTrialStop,
		_["conditionalPowerAchieved"] = dataConditionalPowerAchieved,
		_["pValue"] = dataPValuesSeparate
	);

	return List::create(
		_["pathZ"] = pathZ,
		_["sampleSizes"] = sampleSizes,
		_["iterations"] = iterations,
		_["rejectPerStage"] = rejectPerStage,
		_["overallReject"] = overallReject,
		_["futilityPerStage"] = futilityPerStage,
		_["futilityStop"] = futilityStop,
		_["expectedNumberOfSubjects"] = expectedNumberOfSubjects,
		_["conditionalPowerAchieved"] = conditionalPowerAchieved,
		_["data"] = data
	);
}
