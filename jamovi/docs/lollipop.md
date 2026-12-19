# Lollipop Plot

## Overview

Shows a statistic of a continuous variable in each group, as a dot at the end of a
line starting from 0. It can also show the minimum and maximum of each group, or
all the values.

## When to use it

Use a Lollipop Plot as a lighter alternative to a bar chart, especially with many
groups or close values: the eye goes to the dots rather than to large bars.

- To add error bars, use **Error Bar Chart**.
- To count the cases in each category, use **Bar Plot**.
- To show the distribution of each group, use **Box Plot** or **Raincloud Plot**.

## Options

### Variables

- **Variable** — the continuous variable. Required.
- **Group** — the groups, one lollipop for each. Required.
- **Facet** — repeats the plot for each level of a variable.

Cases with a missing value in any of these variables are left out.

**Horizontal plot** swaps the axes: a good choice with many groups or long names.

### Y-Axis

- **Mean**, **Median**, **Max**, **Min** — the statistic shown by the dot.
- **Values** — one dot per value. Best when each group has a single value, for
  example one row per country.
- **Min / Max** — a line from the smallest to the largest value of the group, with
  a light dot at the minimum and a dark one at the maximum.

### Sorting

Sorts the groups by the statistic shown, facets together. With **Values** and
**Min / Max**, they are sorted by their maximum. Sorting makes the plot much easier
to read, unless the groups have a natural order.

### Size, Colors, Facets, Axes and Titles

**Lollipop Size & Colors** sets the color and size of the dots and lines. With
**Min / Max**, the two dots are a lighter and a darker shade of the dot color.

The other settings are described in [Facets, axes and titles](topics/appearance.md).

## Results

The lollipop plot. The statistic does not tell how many cases it is based on:
check the size of the groups before drawing conclusions.

## Example

Using the `vijPlots` dataset, put `Var 1` into **Variable** and `Status` into
**Group**. Choose **Mean** and **Decreasing**, and tick **Horizontal plot**.

Widowed people have the highest mean (2069) and single people the lowest (1924).
But there are only 4 widowed cases: their first place should not be taken
seriously.

## References

The plots are drawn with ggplot2.

- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
