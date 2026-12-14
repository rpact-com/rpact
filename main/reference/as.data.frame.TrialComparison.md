# Trial Comparison Data Frame

Converts a trial comparison to a data frame, optionally prepared for
reporting.

Converts a comparison summary to a data frame of its underlying
comparison.

## Usage

``` r
# S3 method for class 'TrialComparison'
as.data.frame(
  x,
  row.names = NULL,
  optional = FALSE,
  ...,
  niceColumnNamesEnabled = FALSE,
  includeAllParameters = FALSE,
  harmonizeColumnNames = TRUE,
  removeConstantParameters = FALSE,
  transposed = FALSE,
  removeVariableParameters = FALSE,
  digits = NA_integer_,
  ceilingEnabled = FALSE,
  output = "data.frame",
  strict = FALSE
)

# S3 method for class 'TrialComparisonSummary'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)
```

## Arguments

- x:

  A `TrialComparison` or `TrialComparisonSummary`.

- row.names:

  Optional row names for the result.

- optional:

  Unused; included for compatibility with
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html).

- ...:

  For a `TrialComparisonSummary`, arguments passed to
  `as.data.frame.TrialComparison()`. Otherwise currently unused.

- niceColumnNamesEnabled:

  Logical. If `TRUE`, nice looking column names will be used; syntactic
  names (variable names) otherwise (see
  [`make.names`](https://rdrr.io/r/base/make.names.html)).

- includeAllParameters:

  If `TRUE`, include all parameters supported by the existing data-frame
  methods of the individual objects.

- harmonizeColumnNames:

  If `TRUE` (default), apply the class-specific mappings described
  below. If `FALSE`, retain original parameter names and omit extra
  fields that are included only to support these mappings. Readable
  labels remain controlled by `niceColumnNamesEnabled`.

- removeConstantParameters:

  If `TRUE`, retain identifiers and only parameters with different
  object profiles, using the same rules as
  [`summary()`](https://rdrr.io/r/base/summary.html).

- transposed:

  If `TRUE`, return parameters as rows and comparison records as
  columns, labelled by object and available stage/situation coordinates.
  Shared scalar profiles use `Value`; duplicate labels receive unique
  suffixes. If exactly one supplied or default input vector matches all
  situations across stages, its caption replaces `Situation` (for
  example, `Alternative 1`). Ambiguous axes retain `Situation`; shared
  profiles require agreement across objects. Mixed column types are
  converted to a common type by transposition.

- removeVariableParameters:

  If `TRUE`, return shared parameter profiles once, with stage and
  situation coordinates where needed, without object identifiers. Cannot
  be combined with `removeConstantParameters = TRUE`.

- digits:

  Integer number of decimal places for numeric parameters, or `NA` to
  retain full precision. Parameter profiles are compared before
  rounding.

- ceilingEnabled:

  If `TRUE`, round sample-size and event-count parameters upwards to
  integers, using rpact parameter metadata. Variances are excluded.

- output:

  Output mode: `"data.frame"` (default), `"auto"`, `"html"`, or `"pdf"`.
  Reporting modes add class `TrialComparisonTable` and rendering
  attributes; they still return a data frame. `"auto"` selects HTML or
  LaTeX during knitting. `"pdf"` produces LaTeX tables for a PDF
  document, not a PDF file.

- strict:

  If `TRUE`, incompatible column types or unresolved component
  dimensions raise an error. The default `FALSE` warns and retains the
  complete conflicting values as character, without truncation.

## Value

A data.frame, unrounded and with all columns by default. Reporting modes
additionally inherit from `TrialComparisonTable` for automatic knitr
output.

## Details

Comparison summaries, including results of `%vs%` chains, are converted
through `getComparison(x)`. Summary display limits do not restrict the
returned data. Numeric vectors retain their values and types. Additional
component domains use `component` and `componentIndex` coordinates;
arrays additionally use `componentDimension1`, `componentDimension2`,
and further dimension indices. Independent components occupy separate
rows rather than a Cartesian product. Related interval vectors share the
`accrual` or `survival` component domain; a terminal interval boundary
without an associated rate has an `NA` rate. Observed dataset columns
share the `observedData` domain and retain row indices. Other row values
are repeated across these components; select the appropriate component
before aggregating or plotting to avoid counting repeated results.
Transposed output remains a presentation format and may contain
character data.

With `harmonizeColumnNames = TRUE`, fixed-plan sample size columns are
harmonized when the comparison includes interim analyses: `nFixed`,
`nFixed1`, and `nFixed2` become `numberOfSubjects`, `numberOfSubjects1`,
and `numberOfSubjects2`. Fixed survival events use
`cumulativeEventsPerStage` in mixed comparisons with interim analyses.
Available sample-size H1 expectations use `expectedNumberOfSubjects` and
`expectedNumberOfEvents`, referring to each scenario's supplied
alternative. See
[`getComparison()`](https://docs.rpact.org/main/reference/getComparison.md)
for the class-specific rules and reference values.

Shared profiles use the same exact comparison as
[`summary.TrialComparison()`](https://docs.rpact.org/main/reference/summary.TrialComparison.md),
applied to the selected harmonized or original columns. The summary's
`harmonizeColumnNames` argument can be set independently of this
data-frame option. Filtering precedes rounding, readable labels and
transposition. Common scalar parameters are returned once; common stage
or situation profiles retain their coordinates. Reporting modes render
HTML in a horizontally scrollable container or LaTeX longtables split
into column blocks with repeated identifier columns. LaTeX output
requires the suggested rmarkdown package and registers the longtable
dependency through knitr metadata. Other knitting targets use ordinary
data-frame output. Reporting does not modify the comparison or its
contained objects.

Multi-arm survival simulations use `categoryType` and `category`
coordinates. `comparison` rows (for example, `Treatment 1 vs. Control`)
contain stage-wise and cumulative event counts for treatment plus
control. `arm` rows contain individual-arm events, selections,
rejections and drop-out summaries, including a separate `Control`
category. Arm-independent simulation results occur on `overall` /
`All arms` rows. Input and design settings remain available for
grouping. Result cells outside their applicable category are `NA`. The
unfiltered data frame retains this expanded structure for plotting and
grouping. Parameter filters use semantically normalized profiles: design
settings do not acquire an arm dimension from repeated rows, whereas
arm-level results retain their group domain even if all values are
equal. Shared output combines the observed coordinate domains of the
common profiles, without constructing new combinations or taking the
first object's row layout. Scalars and lower-dimensional profiles are
repeated only on compatible observed coordinates. Shared scalar-only
output omits coordinate columns.
