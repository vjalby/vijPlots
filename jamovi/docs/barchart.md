# Error Bar Chart

## Overview

Shows a statistic of a continuous variable (mean, median, sum...) in each category
of another variable, as bars. Error bars and the observations themselves can be
added.

## When to use it

Use an Error Bar Chart to compare the **means** of several groups with their
precision, or totals such as sales per region.

- To count the cases in each category, use **Bar Plot**.
- **Lollipop Plot** shows the same statistics more lightly, without error bars.
- A bar only shows one number: very different distributions can have the same
  mean. Tick **Show observations**, or use **Box Plot** or **Raincloud Plot**.

## Options

### Variables

- **Variable** — the continuous variable to summarise. Required.
- **X-Axis** — the categories, one bar for each. Required.
- **Group** — splits each category into one bar (or one segment) per group.
- **Facet** — repeats the plot for each level of a variable.

### Statistic

**Mean**, **Median**, **Sum**, **Max** or **Min** of the variable in each bar.

### Bar Type

With a group variable:

- **Grouped** — side by side, with a small gap. All the bars have the same width,
  even when a group is absent from a category.
- **Grouped (tight)** — side by side, touching each other. When a group is absent
  from a category, the other bars are widened to fill the space.
- **Stacked** — on top of each other. Use it only with **Sum**, whose total is
  then written at the end of the stack: stacked means or medians add up to a
  height without any meaning.

### Sorting

Sorts the categories by the chosen statistic, computed on all the cases of the
category, groups and facets together.

### Plot Options

- **Ignore missing groups** leaves out the cases with a missing category, group or
  facet. Unticked, they are shown as "(Missing)". Cases with a missing value in
  the variable are always left out.
- **Reverse stacking order** reverses the segments of the stacked bars.
- **Horizontal plot** swaps the axes. Useful when the categories have long
  names.
- **Show observations** draws each value as a point over its bar, with a random
  sideways shift. Available with the mean and the median, for bars that are not
  stacked.
- **Show value labels** writes the value of each bar, rounded to **Decimal
  precision** decimals.

### Error Bars

Available with the mean, for bars that are not stacked:

- **Standard deviation** — the mean ± 1 SD. It describes the **spread of the
  values**, and does not shrink when the sample grows.
- **Standard error** — the mean ± 1 SE. It describes the **precision of the
  mean**.
- **Confidence interval** — the range of plausible values for the mean, at the
  chosen **Level**. It is based on Student's t distribution or, with **Use
  bootstrap**, on 1000 resamplings of the data, which do not assume that the
  values are normally distributed.

As the three have very different lengths, always say which one is shown: the
default title of the axis does. Two 95% intervals that do not overlap indicate a
difference, but two that overlap do not prove its absence: use a test.

### Colors, Facets, Axes and Titles

Without a group, untick **Use color No.** to give each category its own color.

Bars are compared by their length: keep 0 in the range of the axis. The other
settings are described in [Facets, axes and titles](topics/appearance.md).

## Results

The bar chart. A bar based on a single value has no error bar. Levels without any
case are shown only if **Retain unused levels in analyses** is ticked for the
variable.

## Example

Using the `vijPlots` dataset, put `Var 2` into **Variable** and `Group` into
**X-Axis**. Under **Error Bars & Observations**, choose **Confidence interval**.

The mean decreases from A (1670.5) to B (1568.7) and C (1479.0). The interval of
group C is the widest, as it has the fewest cases: from 1333 to 1626.

Tick **Show observations** to see how much the groups overlap.

## References

- Cumming, G., Fidler, F., & Vaux, D. L. (2007). Error bars in experimental
  biology. *The Journal of Cell Biology, 177*(1), 7–11.

The plots are drawn with ggplot2.

- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
