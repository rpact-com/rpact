# Basic Class for Analysis Results

A basic class for analysis results.

## Details

`AnalysisResults` is the basic class for

- [`AnalysisResultsFisher`](https://docs.rpact.org/main/reference/AnalysisResultsFisher.md),

- [`AnalysisResultsGroupSequential`](https://docs.rpact.org/main/reference/AnalysisResultsGroupSequential.md),

- [`AnalysisResultsInverseNormal`](https://docs.rpact.org/main/reference/AnalysisResultsInverseNormal.md),

- [`AnalysisResultsMultiArmFisher`](https://docs.rpact.org/main/reference/AnalysisResultsMultiArmFisher.md),

- [`AnalysisResultsMultiArmInverseNormal`](https://docs.rpact.org/main/reference/AnalysisResultsMultiArmInverseNormal.md),

- [`AnalysisResultsConditionalDunnett`](https://docs.rpact.org/main/reference/AnalysisResultsConditionalDunnett.md),

- [`AnalysisResultsEnrichmentFisher`](https://docs.rpact.org/main/reference/AnalysisResultsEnrichmentFisher.md),

- [`AnalysisResultsEnrichmentInverseNormal`](https://docs.rpact.org/main/reference/AnalysisResultsEnrichmentInverseNormal.md).

## `.getStageResultParametersToShow()`

Selects the stage-result fields for the design and endpoint. For general
estimates it checks each field's applicability on the stage-result
object.

## `.show(showType, digits, consoleOutputEnabled)`

Formats the design, inputs, stage statistics, and generated results.
General-estimates output includes the supplied estimates and standard
errors. The analysis and stage-result parameter types determine which
calculated fields apply.
