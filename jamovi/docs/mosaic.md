# Mosaic Plot

## Overview

Shows a contingency table as tiles whose **areas are proportional to the counts**.
Each category is a column: its width is the share of the category in all the
cases, and its tiles show how the category is divided into groups.

## When to use it

Use a Mosaic Plot to see the association between two categorical variables. If
they are independent, the columns are all divided at the same heights; the more
the heights differ, the stronger the association.

Unlike a 100% stacked **Bar Plot**, it also shows the size of the categories: a
striking percentage in a very narrow column is based on few cases.

- To compare precise values, use **Bar Plot**.
- To test the association, use jamovi's **Independent Samples χ² test of
  association**, under **Frequencies**.

## Options

### Variables

- **Category Axis** — the variable defining the columns. Required.
- **Group** — the variable dividing each column. Required.
- **Counts (optional)** — use it when the data are already summarised, with one
  row per combination and a column giving the number of cases. Without it, each
  row counts for one case, or for its weight if the data set is weighted in
  jamovi.
- **Facet** — draws one mosaic for each level of a variable, each with its own
  percentages and residuals.

### Plot Options

- **Ignore missing values** leaves out the rows with a missing value. Unticked,
  they get their own "(Missing)" column, tiles or facet.
- **Reverse stacking order** reverses the tiles of each column.
- **Hide axes** hides both axis lines and lets the tiles fill the plot.
- **Horizontal plot** swaps the axes: the categories are then rows.

### X-Axis and Y-Axis

- **Category %** writes the share of each category under its name, that is, the
  width of its column.
- **X-Axis Order** sorts the categories by their total count.
- The **Y-Axis** shows percentages (**Percent**), the names of the groups
  (**Group label**) or nothing (**None**). The names replace the legend, unless
  **Always show group legend** is ticked. They are placed beside the first column:
  a group absent from this column is not named.

### Label Options

Writes in each tile the count, the percentage **within the category** or the
Pearson residual. The tiles that are too small (below 5% in height or width) have
no label.

### Tile Options

**Map to Pearson residuals** uses the opacity of the tiles to show where the data
depart from independence: the more opaque, the larger the residual. The opacity
does not tell the direction: choose the **Pearson residuals** labels to see the
sign. Tick **Legend** to show its scale.

The opacity is relative: the largest residual is always fully opaque, even when it
is small.

### Colors, Facets, Axes and Titles

These settings are described in [Facets, axes and titles](topics/appearance.md).

## Results

The mosaic plot. The Pearson residual of a tile compares its count $O$ with the
count $E$ expected if the two variables were independent:

$$r = \frac{O - E}{\sqrt{E}}$$

It is positive when the tile has more cases than expected, negative when it has
fewer. As a rule of thumb, values beyond ±2 deserve attention. The sum of their
squares is the χ² statistic.

## Example

Using the `vijPlots` dataset, put `Age` into **Category Axis** and `Sex` into
**Group**. Tick **Category %** and choose the **Percent** labels.

The widest column is 40-50, with 32.4% of the cases. Women account for 41.7% of
the 20-30 and 59.1% of the 50-70. The column of the 70+ shows 80% of women, but it
is the narrowest one: it has only 5 cases.

Choose the **Pearson residuals** labels: none of those displayed exceeds 1, so
nothing suggests an association between age and sex.

## References

The plots are drawn with ggplot2 and ggh4x.

- Friendly, M. (1994). Mosaic displays for multi-way contingency tables. *Journal
  of the American Statistical Association, 89*(425), 190-200.
- Hartigan, J. A., & Kleiner, B. (1984). A mosaic of television ratings. *The
  American Statistician, 38*(1), 32-35.
- van den Brand, T. (2025). *ggh4x: Hacks for 'ggplot2'* [R package].
- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
