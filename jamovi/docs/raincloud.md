# Raincloud Plot

## Overview

Combines three views of a continuous variable: the shape of its distribution (the
"cloud"), a box plot, and the values themselves (the "rain").

## When to use it

Use a Raincloud Plot to compare groups while still showing the raw data: the
cloud reveals what a box plot hides, such as two peaks, and the points show how
many values there are.

- With many groups, or thousands of values, **Box Plot** is easier to read.
- To study a single distribution in detail, use **Histogram**.

## Options

### Variables

- **Variable** — the continuous variable. Required.
- **Group (Side-by-side)** — one raincloud per group, next to each other.
- **Group (Overlapped)** — the groups are drawn over each other, in different
  colors with a legend. Best with two or three groups.

The two groups can be combined: for example, men and women overlapped within each
age group.

### Plot Options

- **Ignore missing groups** leaves out the cases with a missing group. Unticked,
  they form a "(Missing)" group. Cases with a missing value in the variable are
  always left out.
- **Nudged boxplots** places the box plots of overlapped groups side by side, so
  that none is hidden.
- **Horizontal plot** swaps the axes: the clouds are then above the points, which
  gives the plot its name.
- **Reverse disposition** puts the cloud on the other side of the points.

### Color Options

**Use color No.** gives all the rainclouds the same color of the palette.
**Alpha** sets the opacity of overlapped groups, from 0 (transparent) to 1
(opaque). The other settings are described in
[Facets, axes and titles](topics/appearance.md).

## Results

For each group:

- **The cloud** — a smooth estimate of the distribution, limited to the range of
  the data. All the clouds share the same scale: a high, narrow cloud means
  concentrated values, not more values. A small group of very close values can
  therefore flatten the others.
- **The box plot** — the median, the quartiles and whiskers of 1.5 times the
  height of the box. The outliers are not marked, since all the values are drawn.
- **The points** — one per value. They are moved at random sideways, so that they
  do not hide each other; only their position along the axis of the variable has
  a meaning.

A group with a single distinct value has no cloud.

## Example

Using the `vijPlots` dataset, put `Var 2` into **Variable** and `Group` into
**Group (Side-by-side)**. Tick **Horizontal plot**.

The three clouds have a single peak and overlap widely. The points show what the
clouds do not: group C has far fewer values (24) than B (62), so its shape is less
reliable.

## References

The plots are drawn with ggplot2. The bandwidth of the clouds is chosen with the
Sheather-Jones method.

- Allen, M., Poggiali, D., Whitaker, K., Marshall, T. R., & Kievit, R. A. (2019).
  Raincloud plots: a multi-platform tool for robust data visualization. *Wellcome
  Open Research, 4*, 63.
- Sheather, S. J., & Jones, M. C. (1991). A reliable data-based bandwidth
  selection method for kernel density estimation. *Journal of the Royal
  Statistical Society B, 53*(3), 683-690.
- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
