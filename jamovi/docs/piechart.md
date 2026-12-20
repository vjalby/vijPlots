# Pie Chart

## Overview

Shows the share of each category of a variable in the whole, as the slices of a
pie or of a ring (donut chart).

## When to use it

Use a Pie Chart only for a **few categories** (up to four or five) that make up a
meaningful whole, when the message is simple: "more than half", "about a quarter".

Angles and areas are hard to compare. In most cases, prefer a **Bar Plot**: it is
easier to read with close values or many categories, and it can show groups.

## Options

### Variables

- **Variable** — the variable whose categories are the slices. Required.
- **Counts (optional)** — use it when the data are already summarised, with one
  row per category and a column giving the number of cases. Without it, each row
  counts for one case, or for its weight if the data set is weighted in jamovi.
  Counts may be decimal, but not negative or missing.
- **Facet** — draws one pie for each level of a variable. Each pie is a whole of
  its own (100%), whatever its number of cases.

### Options

- **Ignore missing values** leaves out the rows with a missing value. Unticked,
  they form a "(Missing)" slice or facet.
- **Frequency table** shows the counts and percentages.
- **Clockwise** reverses the direction of the slices.
- **Donut chart** draws a ring.
- **Always show legend** keeps the legend when the labels already give the
  categories.

### Sorting

**None** keeps the order of the levels. **Increasing** and **Decreasing** sort the
slices by their total count, all facets together.

### Labels

Choose what is written on the slices: the count, the percentage, the category
(**Group**), or the category with one of them. Writing the categories on the
slices avoids going back and forth between the pie and its legend.

Under **Labels**:

- **Type** — plain text, or a label with a background.
- **Hide labels below 5%** — removes the labels of the smallest slices. Tick
  **Always show legend** as well, so that these slices can still be identified.
- **Prevent overlap** — moves the labels that would overlap.
- **Offset** — moves the labels away from the center.
- **% Accuracy** — the number of decimals of the percentages.

### Small Categories

Combines the rare categories into a single "Other" slice, which you can rename and
color:

- **Proportion less than** combines the categories below the given percentage of
  all the cases.
- **Auto** combines the smallest categories, as many as possible while "Other"
  remains the smallest one.

"Other" is always the last slice, whatever the sorting. At least two categories
must be concerned: a single small category is left as it is. Missing values are
never combined.

### Colors, Facets, Legend and Titles

These settings are described in [Facets, axes and titles](topics/appearance.md).

## Results

### Frequency Table

Shown when **Frequency table** is ticked: the count, percentage and cumulative
percentage of each category, for each facet. The number of cases left out because
of missing values is given in a note.

### Plot

The pie chart. Levels without any case appear in the legend only if **Retain
unused levels in analyses** is ticked for the variable.

## Example

Using the `vijPlots` dataset, put `Age` into **Variable**. Choose the **Group +
Percent** labels, and tick **Frequency table**.

Two slices are very small: "< 20" and "70+". Under **Small Categories**, choose
**Proportion less than** and enter 10: they become a single "Other" slice, with
9.5% of the cases. The largest slice is 40-50, with 32.0%.

## References

- Cleveland, W. S., & McGill, R. (1984). Graphical perception: Theory,
  experimentation, and application to the development of graphical methods.
  *Journal of the American Statistical Association, 79*(387), 531–554.

The plots are drawn with ggplot2, the percentages are computed with ggstats and
the small categories are combined with forcats.

- Larmarange, J. (2026). *ggstats: Extension to 'ggplot2' for Plotting Stats*
  [R package].
- Wickham, H. (2025). *forcats: Tools for Working with Categorical Variables
  (Factors)* [R package].
- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
