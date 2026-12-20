# Bar Plot

## Overview

Shows how the observations are distributed across the categories of a nominal
or ordinal variable: one bar per category, whose length is a count or a
percentage. A second variable can split each category into groups, and a third
one can repeat the plot in facets.

## When to use it

Use a Bar Plot for **categorical** variables, when you want to compare the size
of the categories.

- To show the **mean or median** of a continuous variable in each category, use
  **Error Bar Chart** or **Lollipop Plot**.
- To show the distribution of a continuous variable, use **Histogram**.
- To show the parts of a whole with few categories, **Pie Chart** is an
  alternative, though lengths are easier to compare than angles.
- To show the association between two categorical variables with areas
  proportional to the counts, use **Mosaic Plot**.
- For questions with several possible answers, use the **Multiple Response**
  analyses.

## Options

### Variables

- **Category Axis** — the variable whose categories are the bars. Required.
- **Group** — splits each category into one bar (or one segment) per group,
  with a legend.
- **Counts (optional)** — use it when the data are already summarised, with one
  row per category and a column giving the number of cases. Without it, each row
  counts for one case, or for its weight if the data set is weighted in jamovi.
  Counts may be decimal, but not negative or missing.
- **Facet** — repeats the plot for each level of a variable.

**Ignore missing values** leaves out the rows with a missing value in any of
these variables. Unticked, missing values get their own "(Missing)" bar, group
or facet.

### Bar Type

- **Grouped** — the bars of the groups are side by side, with a small gap. All the
  bars have the same width, even when a group is absent from a category.
- **Grouped (tight)** — side by side, touching each other. When a group is absent
  from a category, the other bars are widened to fill the space.
- **Stacked** — on top of each other. Without a group variable, a single bar is
  divided into the categories.

Grouped bars make the groups easy to compare; stacked bars, with counts or
percentages of the total, show the total of each category better.

### Y-Axis

**Count** shows the number of cases. **Percent** shows percentages; with a group
variable, choose what adds up to 100%:

- **Of total** — all the bars together add up to 100%. With **Stacked**, the
  height of a bar is the share of the category in the whole data.
- **Within categories** — the bars of each category add up to 100%. Use it to
  compare the *composition* of the categories. With **Stacked**, all the bars
  have the same height. **Overall (all categories)**, in Plot Options, adds a bar
  to compare them with.
- **Within groups** — the bars of each group add up to 100%. Use it to compare
  the *profile* of groups of different sizes, with grouped bars: once **Stacked**,
  the height of a bar adds percentages of different groups and means nothing.

The last two answer different questions: "what percentage of women are aged
20-30?" is not "what percentage of the people aged 20-30 are women?". With
facets, the percentages are computed separately in each facet.

### Sorting

**None** keeps the order of the levels, as defined in the data. Prefer it for
ordinal variables, whose order has a meaning. **Increasing** and **Decreasing**
sort the categories by their total count, all groups and facets together.
Missing values always come last.

**Pareto curve** adds the cumulative percentage over bars sorted in decreasing
order, to show how many categories account for most of the cases. With counts,
the percentages are read on a second axis, on the right. It is only available
for vertical bars sorted in decreasing order, not stacked, without group or
facet.

### Plot Options

- **Value labels** writes the count or percentage of each bar, in the **Middle**
  of the bar or at its **Top**. The labels of stacked bars are always in the
  middle.
- **Hide % below 5%** removes the labels of the smallest percentages, which do
  not fit in their bar. The bars themselves are unchanged.
- **Horizontal plot** swaps the axes. Useful when the categories have long
  names.
- **Reverse stacking order** reverses the segments of the stacked bars.
- **Overall (all categories)** adds a last bar, slightly apart, with the
  composition of all the categories together. Only available with a group variable
  and percentages **Within categories**. With facets, there is one in each facet.

### Small Categories

Combines the rare categories into a single "Other" category, for the category
axis, the group, or both:

- **Proportion less than** combines the categories below the given percentage of
  all the cases.
- **Auto** combines the smallest categories, as many as possible while "Other"
  remains the smallest one.

"Other" is always placed after the other categories, whatever the sorting. At
least two categories must be concerned: a single small category is left as it
is. Missing values are never combined.

### Colors, Facets, Axes and Titles

By default, all the bars have the same color when there is no group: untick
**Use color No.** to give each category its own.

In **Axes** and **Legend & Axis Titles**, the X-axis is always the horizontal one
and the Y-axis the vertical one, also for a horizontal plot. A **Manual** range
is expressed in percentages (0 to 100) when the axis shows percentages. Keep 0
in the range: bars are compared by their length, so a truncated axis exaggerates
the differences.

An empty axis title gives the name of the variable.

The other settings are described in [Facets, axes and titles](topics/appearance.md).

## Results

### Frequency Table

Shown when **Frequency table** is ticked: the count, percentage and cumulative
percentage of each category. With a group variable, the rows are arranged in
blocks: one per category, as the bars of the plot, or one per group when the plot
shows percentages **Within groups**. With **Within categories** and **Within
groups**, each block adds up to 100%. With **Count** and **Of total**, the
percentages are those of the total: a block's total is the share of the category,
a last row gives the overall total, and there are no cumulative percentages.
**Overall (all categories)** adds a last block, as in the plot. The categories are in the same
order as in the plot. The number of cases left out because of missing values
is given in a note.

### Plot

The bar plot. Levels without any case are shown only if **Retain unused levels in
analyses** is ticked for the variable.

## Example

Using the `vijPlots` dataset, we want to know whether men and women have the same
age distribution.

Put `Age` into **Category Axis** and `Sex` into **Group**. Under Y-Axis, choose
**Percent** and **Within groups**, so that the comparison does not depend on the
number of men and women. Keep **Sorting** on **None**, as the ages are already in
their natural order, and tick **Frequency table**.

The most frequent age is 40-50 for both, but men are slightly younger: 19.7% of
them are aged 20-30, against 13.5% of the women. Five cases are left out because
of missing values.

For a Pareto chart, remove `Sex`, replace `Age` with `Status`, choose **Count**,
then **Decreasing** and **Pareto curve**: the first three statuses account for
75.9% of the cases.

## References

The plots are drawn with ggplot2, the percentages are computed with ggstats and
the small categories are combined with forcats.

- Larmarange, J. (2026). *ggstats: Extension to 'ggplot2' for Plotting Stats*
  [R package].
- Wickham, H. (2025). *forcats: Tools for Working with Categorical Variables
  (Factors)* [R package].
- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
