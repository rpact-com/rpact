# Stage Results of General Estimates

Class for stage results calculated from endpoint-independent estimates,
standard errors, and degrees of freedom.

## Details

Obtain these objects with
[`getStageResults()`](https://docs.rpact.org/main/reference/getStageResults.md)
or from
[`getAnalysisResults()`](https://docs.rpact.org/main/reference/getAnalysisResults.md)
using a general-estimates dataset.

## `initialize()`

Stores statistics for the supplied input form and records the null
effect and alternative direction for R-code reconstruction. Overall
fields apply to cumulative input. For a group sequential analysis with
cumulative input, independent stage-wise statistics are inapplicable for
display. The first look's values remain in the object for inference at
that look.
