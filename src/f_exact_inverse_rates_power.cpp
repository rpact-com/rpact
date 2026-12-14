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
#include <vector>

using namespace Rcpp;

namespace {
struct BinomialLook {
    NumericVector scores;
    NumericMatrix mass, rejectTail, futilityTail;
    double weight, denominator, critical, lower;

    BinomialLook(NumericVector localScores, NumericVector rates, double increment,
                 double information, double critical, double lower)
        : scores(localScores), mass(scores.size(), rates.size()),
          rejectTail(scores.size(), rates.size()), futilityTail(scores.size(), rates.size()),
          weight(std::sqrt(increment)), denominator(std::sqrt(information)),
          critical(critical), lower(lower) {
        const int n = scores.size() - 1;
        for (int i = 0; i < rates.size(); ++i) {
            for (int x = 0; x <= n; ++x) {
                mass(x, i) = R::dbinom(x, n, rates[i], false);
                rejectTail(x, i) = R::pbinom(x - 1, n, rates[i], false, false);
                futilityTail(x, i) = R::pbinom(x, n, rates[i], true, false);
            }
        }
    }

    // First count reaching efficacy (>=), or escaping futility (>).
    int cutoff(double firstTerm, double laterTerms, bool firstLook, bool efficacy) const {
        int low = 0, high = scores.size();
        while (low < high) {
            int mid = low + (high - low) / 2;
            // Keep the first term separate, as in the inverse normal simulation.
            double z = firstLook ? scores[mid] :
                (firstTerm + (laterTerms + weight * scores[mid])) / denominator;
            if (efficacy ? z >= critical : z > lower) {
                high = mid;
            } else {
                low = mid + 1;
            }
        }
        return(low);
    }
};

struct ExactRatesPaths {
    std::vector<BinomialLook> looks;
    NumericMatrix reject, futility, pathMass;
    unsigned int visits = 0;

    ExactRatesPaths(int stages, int scenarios)
        : reject(stages, scenarios), futility(stages - 1, scenarios), pathMass(stages, scenarios) {
        for (int i = 0; i < scenarios; ++i) {
            pathMass(0, i) = 1;
        }
    }

    void visit(int stage, double firstTerm, double laterTerms) {
        if (++visits % 8192 == 0) {
            checkUserInterrupt();
        }
        const BinomialLook& look = looks[stage];
        const bool final = stage + 1 == reject.nrow();
        int success = look.cutoff(firstTerm, laterTerms, stage == 0, true);
        int continuation = 0;
        if (!final && !NumericVector::is_na(look.lower)) {
            continuation = std::min(success, look.cutoff(firstTerm, laterTerms, stage == 0, false));
        }
        for (int i = 0; i < reject.ncol(); ++i) {
            if (success < look.scores.size()) {
                reject(stage, i) += pathMass(stage, i) * look.rejectTail(success, i);
            }
            if (continuation > 0) {
                futility(stage, i) += pathMass(stage, i) * look.futilityTail(continuation - 1, i);
            }
        }
        if (final) {
            return;
        }
        for (int x = continuation; x < success; ++x) {
            bool reachable = false;
            for (int i = 0; i < reject.ncol(); ++i) {
                pathMass(stage + 1, i) = pathMass(stage, i) * look.mass(x, i);
                reachable = reachable || pathMass(stage + 1, i) > 0;
            }
            if (reachable) {
                double term = look.weight * look.scores[x];
                if (stage == 0) {
                    visit(stage + 1, term, 0);
                } else {
                    visit(stage + 1, firstTerm, laterTerms + term);
                }
            }
        }
    }
};
}

// [[Rcpp::export(name = ".getExactInverseRatesPathsCpp", rng = false)]]
List getExactInverseRatesPathsCpp(List scores, NumericVector rates, NumericVector information,
                                 NumericVector critical, NumericVector lower) {
    ExactRatesPaths paths(scores.size(), rates.size());
    double previous = 0;
    for (int j = 0; j < scores.size(); ++j) {
        paths.looks.emplace_back(as<NumericVector>(scores[j]), rates, information[j] - previous,
            information[j], critical[j], j < lower.size() ? lower[j] : NA_REAL);
        previous = information[j];
    }
    paths.visit(0, 0, 0);
    return List::create(_["reject"] = paths.reject, _["futility"] = paths.futility);
}

// A path which rejects after rounding every weighted increment down also
// rejects in the original design: moving a statistic up can only avoid
// futility or produce earlier efficacy. This bound is used solely to prove
// attainment; unresolved totals are evaluated by the exact path engine.
// [[Rcpp::export(name = ".getInverseRatesTargetCertifiedCpp", rng = false)]]
LogicalVector getInverseRatesTargetCertifiedCpp(List scores, NumericVector rates, NumericVector information,
        NumericVector critical, NumericVector lower, double target) {
    const int resolution = 16;
    LogicalVector certified(rates.size());
    for (int i = 0; i < rates.size(); ++i) {
        std::vector<long double> mass(1, 1);
        int first = 0;
        long double rejected = 0;
        for (int j = 0; j < scores.size(); ++j) {
            NumericVector local = scores[j];
            double root = std::sqrt(information[j]);
            double weight = std::sqrt(information[j] - (j == 0 ? 0 : information[j - 1]));
            // Subtract a margin before flooring, including at exact grid ties,
            // to dominate roundoff in the original weighted comparisons.
            std::vector<int> increment(local.size());
            for (int x = 0; x < local.size(); ++x) {
                increment[x] = static_cast<int>(std::floor(resolution * weight * local[x] - 1e-10));
            }
            int nextFirst = first + increment.front();
            std::vector<long double> next(mass.size() + increment.back() - increment.front(), 0);
            for (int x = 0; x < local.size(); ++x) {
                double probability = R::dbinom(x, local.size() - 1, rates[i], false);
                int offset = increment[x] - increment.front();
                for (size_t s = 0; s < mass.size(); ++s) {
                    next[s + offset] += mass[s] * probability;
                }
            }
            int begin = 0, end = next.size();
            if (j < lower.size() && !NumericVector::is_na(lower[j])) {
                while (begin < end && (nextFirst + begin) / (resolution * root) <= lower[j]) {
                    ++begin;
                }
            }
            while (end > begin && (nextFirst + end - 1) / (resolution * root) >= critical[j]) {
                rejected += next[--end];
            }
            if (rejected > target + 1e-10) {
                certified[i] = true;
                break;
            }
            if (begin == end) {
                break;
            }
            mass.assign(next.begin() + begin, next.begin() + end);
            first = nextFirst + begin;
        }
    }
    return certified;
}
