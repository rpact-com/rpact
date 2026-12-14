# Dataset of General Estimates

Class for stage-wise or cumulative general estimates with standard
errors and optional degrees of freedom.

## Details

Use [`getDataset`](https://docs.rpact.org/main/reference/getDataset.md)
with `est`, `se`, and optional `df` to provide independent stage-wise
estimates for an inverse normal or Fisher combination test. Use
`cumEst`, `cumSe`, and optional `cumDf` to provide cumulative estimates
at successive looks for a group sequential test. Fixed single-look
designs accept either form. Positive fractional degrees of freedom are
supported. The default of `Inf` uses a normal reference distribution at
every look.

The estimates are endpoint-independent. Test statistics and information
are calculated directly from estimates, standard errors, and degrees of
freedom. Test statistics are calculated as
`(estimate - thetaH0) / standardError`, using the stage-wise or
cumulative inputs as supplied. Cumulative results are only available
when the dataset supplies cumulative estimates.

## Fields

- `stages`:

  The stage numbers of the trial. Is a numeric vector of length `kMax`
  containing whole numbers.

- `estimates`:

  The supplied stage-wise or cumulative estimates.

- `degreesOfFreedom`:

  The corresponding degrees of freedom. If omitted, these are set to
  `Inf`.

- `standardErrors`:

  The supplied stage-wise or cumulative standard errors.

## `.initByDataFrame(dataFrame)`

Reads one complete stage-wise or cumulative set of inputs and records
its form. Validates the standard errors and degrees of freedom and
defaults omitted degrees of freedom to `Inf`.

## `.getDataFrameColumnCaption(parameterName, niceColumnNamesEnabled)`

Uses `cumEst`, `cumSe`, and `cumDf` as machine-readable column names for
cumulative input. Other columns and display captions use the inherited
method.

## `.toString(startWithUpperCase)`

Returns the dataset label, identifying cumulative input when present and
capitalizing the initial letter when requested.
