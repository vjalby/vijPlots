# Box Plot

## Overview

Summarises the distribution of one or several continuous variables: the box
contains the middle half of the values, with a line at the median, and the
whiskers show the spread of the others. The outliers are drawn as points.

## When to use it

Use a Box Plot to **compare** the center and the spread of several groups or
variables, and to spot outliers.

- A box plot does not show the shape of a distribution: two peaks, for example,
  are invisible. Use **Raincloud Plot** or **Histogram** to see them.
- With very few values per group, a box is misleading: show the values
  themselves, with **Raincloud Plot** or **Error Bar Chart**.
- To compare means and their precision, use **Error Bar Chart**.

## Options

### Variables

- **Variables** — one or several continuous variables. Required. Several
  variables share the same axis, so they should be in the same unit.
- **Group** — with a single variable, one box per group. With several variables,
  the boxes of the groups are side by side for each variable, in different
  colors.
- **Label** — the variable used to name the outliers, such as an identifier.
- **Facet** — repeats the plot for each level of a variable.

Each variable uses all its own values: a case with a missing value in one variable
is still used for the others.

### Plot Options

- **Ignore missing groups** leaves out the cases with a missing group or facet.
  Unticked, they get their own "(Missing)" box or facet.
- **Outliers** draws the values beyond the whiskers. Unticking it hides them, but
  does not change the box nor the whiskers.
- **Mean** adds a square at the mean.
- **Horizontal plot** swaps the axes. Useful when the names are long.

### Sorting (by median)

Sorts the boxes by their median: the variables when there are several, the
groups otherwise.

### Box Elements

**Whiskers** sets how far they extend, and so which values are outliers:

- **1.5 × IQR (Tukey)** — to the last value within 1.5 times the height of the
  box (the interquartile range). This is the usual definition.
- **3 × IQR** — the same with 3 times, to keep only the extreme values as
  outliers.
- **Min–max** — to the smallest and largest values. There are no outliers.

**Draw staples** adds a small line at the end of the whiskers. **Notched box**
narrows the box around the median: when the notches of two boxes do not overlap,
their medians are likely to differ.

An outlier is not an error: it is a value to check. With the Tukey rule, a few
are expected in a large sample, even a perfectly normal one.

### Colors, Facets, Axes and Titles

Each box has its own color. Tick **Use color No.** to give them all the same one
(not with several variables and a group, where the colors identify the groups).

The other settings are described in [Facets, axes and titles](topics/appearance.md).

## Results

The box plot. From bottom to top, a box shows the first quartile, the median and
the third quartile. Levels without any case are shown only if **Retain unused
levels in analyses** is ticked for the variable.

## Example

Using the `vijPlots` dataset, put `Var 2` into **Variables**, `Group` into
**Group** and `Num` into **Label**, then tick **Mean**.

The medians decrease from A (1660) to B (1617) and C (1463), but the boxes
overlap widely. Three outliers are labelled with their number: case 63 in
group A, cases 83 and 92 in group B.

## References

- Tukey, J. W. (1977). *Exploratory Data Analysis*. Addison-Wesley.
- McGill, R., Tukey, J. W., & Larsen, W. A. (1978). Variations of box plots. *The
  American Statistician, 32*(1), 12–16.

The plots are drawn with ggplot2.

- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
