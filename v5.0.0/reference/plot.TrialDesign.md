# Trial Design Plotting

Plots a trial design.

## Usage

``` r
# S3 method for class 'TrialDesign'
plot(
  x,
  y,
  ...,
  main = NA_character_,
  xlab = NA_character_,
  ylab = NA_character_,
  type = NA_integer_,
  palette = "Set1",
  theta = seq(-1, 1, 0.01),
  nMax = NA_integer_,
  plotPointsEnabled = NA,
  legendPosition = "auto",
  showSource = FALSE,
  grid = 1,
  plotSettings = NULL
)

# S3 method for class 'TrialDesignCharacteristics'
plot(x, y, ..., type = 1L, grid = 1)
```

## Arguments

- x:

  The trial design, obtained from  
  [`getDesignGroupSequential()`](https://docs.rpact.org/v5.0.0/reference/getDesignGroupSequential.md),  
  [`getDesignInverseNormal()`](https://docs.rpact.org/v5.0.0/reference/getDesignInverseNormal.md)
  or  
  [`getDesignFisher()`](https://docs.rpact.org/v5.0.0/reference/getDesignFisher.md).

- y:

  Not available for this kind of plot (is only defined to be compatible
  to the generic plot function).

- ...:

  Optional plot arguments. At the moment `xlim` and `ylim` are
  implemented for changing x or y axis limits without dropping data
  observations.

- main:

  The main title.

- xlab:

  The x-axis label.

- ylab:

  The y-axis label.

- type:

  The plot type (default = `1`). The following plot types are available:

  - `1`: creates a 'Boundaries' plot

  - `3`: creates a 'Stage Levels' plot

  - `4`: creates a 'Error Spending' plot

  - `5`: creates a 'Power and Early Stopping' plot

  - `6`: creates an 'Average Sample Size and Power / Early Stop' plot

  - `7`: creates an 'Power' plot

  - `8`: creates an 'Early Stopping' plot

  - `9`: creates an 'Average Sample Size' plot

  - `"all"`: creates all available plots and returns it as a grid plot
    or list

- palette:

  The palette, default is `"Set1"`.

- theta:

  A vector of standardized effect sizes (theta values), default is a
  sequence from -1 to 1.

- nMax:

  The maximum sample size. Must be a positive integer of length 1.

- plotPointsEnabled:

  Logical. If `TRUE`, additional points will be plotted.

- legendPosition:

  The legend position. The default, `"auto"`, measures the legend and
  chooses among six inside positions by minimizing overlap with points,
  line segments, reference lines, bars, boxes, and error bars. Long
  labels are wrapped and entries arranged vertically in automatic mode.
  Oversized legends and faceted plots use the outside right position.
  This heuristic uses the current graphics device (seven inches square
  when no device is open); resizing may require recreating the plot or
  setting a position explicitly. Manual positions are:

  - `-1` or `"none"`: hide the legend

  - `"left"`, `"right"`, `"bottom"`, `"top"`: outside the plot

  - `0`: default outside position with a square aspect ratio

  - `1`, `2`, `3`: inside left, at the top, center, or bottom

  - `4`, `5`, `6`: inside right, at the top, center, or bottom

  - `NA`: retain the legacy plot-specific positioning rules

- showSource:

  Logical. If `TRUE`, the parameter names of the object will be printed
  which were used to create the plot; that may be, e.g., useful to check
  the values or to create own plots with the base R `plot` function.
  Alternatively `showSource` can be defined as one of the following
  character values:

  - `"commands"`: returns a character vector with plot commands

  - `"axes"`: returns a list with the axes definitions

  - `"test"`: all plot commands will be validated with `eval(parse())`
    and returned as character vector (function does not stop if an error
    occurs)

  - `"validate"`: all plot commands will be validated with
    `eval(parse())` and returned as character vector (function stops if
    an error occurs)

  Note: no plot object will be returned if `showSource` is a character.

- grid:

  An integer value specifying the output of multiple plots. By default
  (`1`) a list of `ggplot` objects will be returned. If a `grid` value
  \> 1 was specified, a grid plot will be returned if the number of
  plots is \<= specified `grid` value; a list of `ggplot` objects will
  be returned otherwise. If `grid = 0` is specified, all plots will be
  created using [`print`](https://rdrr.io/r/base/print.html) command and
  a list of `ggplot` objects will be returned invisible. Note that one
  of the following packages must be installed to create a grid plot:
  'ggpubr', 'gridExtra', or 'cowplot'.

- plotSettings:

  An object of class `PlotSettings` created by
  [`getPlotSettings()`](https://docs.rpact.org/v5.0.0/reference/getPlotSettings.md).

## Value

Returns a `ggplot2` object.

## Details

Generic function to plot a trial design.

Generic function to plot a trial design.

Note that
[`nMax`](https://docs.rpact.org/v5.0.0/reference/param_nMax.md) is not
an argument that it passed to `ggplot2`. Rather, the underlying
calculations (e.g. power for different theta's or average sample size)
are based on calls to function
[`getPowerAndAverageSampleNumber()`](https://docs.rpact.org/v5.0.0/reference/getPowerAndAverageSampleNumber.md)
which has argument
[`nMax`](https://docs.rpact.org/v5.0.0/reference/param_nMax.md). I.e.,
[`nMax`](https://docs.rpact.org/v5.0.0/reference/param_nMax.md) is not
an argument to ggplot2 but to
[`getPowerAndAverageSampleNumber()`](https://docs.rpact.org/v5.0.0/reference/getPowerAndAverageSampleNumber.md)
which is called prior to plotting.

## See also

[`plot()`](https://docs.rpact.org/v5.0.0/reference/plot.TrialDesignSet.md)
to compare different designs or design parameters visual.

## Examples

``` r
if (FALSE) { # \dontrun{
design <- getDesignInverseNormal(
    kMax = 3, alpha = 0.025,
    typeOfDesign = "asKD", gammaA = 2,
    informationRates = c(0.2, 0.7, 1),
    typeBetaSpending = "bsOF"
)
if (require(ggplot2)) {
    plot(design) # default: type = 1
}
} # }
```
