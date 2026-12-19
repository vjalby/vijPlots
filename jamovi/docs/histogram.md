# Histogram

## Overview

Shows the distribution of a continuous variable: its range is cut into intervals
of equal width (the bins), and the height of each bar shows how many values fall
into it. A density curve, a normal curve and reference lines can be added.

## When to use it

Use a Histogram to see the **shape** of a distribution: where the values are
concentrated, whether they are symmetric or skewed, whether there are several
peaks or isolated values.

- To compare the distributions of several groups, **Box Plot** and **Raincloud
  Plot** take less space.
- To check whether a variable follows a normal distribution (or another one), use
  **Q-Q & P-P Plots**: departures are easier to see against a straight line.
- For the categories of a nominal or ordinal variable, use **Bar Plot**.

## Options

### Variables

- **Variable** — the continuous variable. Required.
- **Group** — draws one histogram per group on the same plot, in different
  colors.
- **Facet** — repeats the plot for each level of a variable.

Cases with a missing value in any of these variables are left out.

### Y-Axis

- **Count** — the number of values in each bin.
- **Density** — the bars are rescaled so that their total area is 1. With a
  group variable, the area is 1 for each group, so that groups of different sizes
  can be compared.

### Bin Size

- **Width** — the width of the bins, in the unit of the variable. With 0, the
  range of the data is divided by 30.
- **Position [boundary]** — a value where a bin must start. With 0, it is set
  automatically.

The shape may depend a lot on the bins: try several widths, and prefer round
values. For ages, a width of 5 and a boundary of 20 give the bins 20-25, 25-30,
and so on.

### Grouping

With a group variable:

- **Stacked** — the bars of the groups are on top of each other: their total is
  easy to read, but only the lowest group has a common baseline.
- **Overlapping** — the histograms are drawn over each other, with the
  transparency given by **Bin opacity**.

### Options

- **Show bins** — the bars.
- **Show lines** — a line joining the tops of the bins (a frequency polygon).
  With several groups, lines alone are often easier to read than overlapping
  bars.
- **Mean line** (dashed) and **Median line** (dotted) — one line per group.
  **Show label** writes their values.
- **Show density** — a smooth estimate of the distribution (kernel density),
  which does not depend on the bins.
- **Show normal curve** — the normal distribution with the same mean and standard
  deviation as the data, one per group.

With counts, the curves are rescaled to match the height of the bars.

### Colors, Facets, Axes and Titles

Without a group, choose the **Fill** and **Border** colors of the bins. With a
group, the palette gives the fill or the border color of each group, and the
other color is common to all.

The other settings are described in [Facets, axes and titles](topics/appearance.md).

## Results

The histogram. A normal curve is not drawn for a group whose values are all
equal.

## Example

Using the `vijPlots` dataset, put `Var 1` into **Variable**, then tick **Show
normal curve**, **Mean line**, **Median line** and **Show label**.

The distribution has a single peak and is roughly symmetric: the mean (1972.92)
and the median (1980.99) are close, and the bars follow the normal curve.

## References

The plots are drawn with ggplot2.

- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
