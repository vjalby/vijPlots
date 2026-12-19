# vijPlots

vijPlots provides the main statistical plots, in the **Plots** tab of jamovi. All of
them can be customised: colors, labels, axes, titles, facets.

## Which plot to choose?

### One continuous variable

- [Histogram](histogram.md) — the shape of a distribution.
- [Q-Q & P-P Plots](qqplot.md) — is the variable normally distributed?

### A continuous variable in several groups

- [Box Plot](boxplot.md) — the median, the spread and the outliers.
- [Raincloud Plot](raincloud.md) — the distribution and all the values.
- [Error Bar Chart](barchart.md) — the means and their precision, or totals.
- [Lollipop Plot](lollipop.md) — a lighter alternative to bars.

### Two continuous variables

- [Scatter Plot](scatterplot.md) — the relationship between them.

### Categorical variables

- [Bar Plot](barplot.md) — the counts or percentages of the categories, with
  groups and facets.
- [Pie Chart](piechart.md) — the parts of a whole, with few categories.
- [Mosaic Plot](mosaic.md) — the association between two variables.
- [Likert Plot](likertplot.md) — answers on an ordered scale, with comparison
  tests.

### Questions with several possible answers

- [Frequencies](mrfrequencies.md) — how many times each option was chosen.
- [Crosstab](mrcrosstabs.md) — the same, compared between groups.

### Changes over time

- [Line Chart](linechart.md) — one or several trends.
- [Area Chart](areachart.md) — a total and its parts.

## Good to know

- The color, axis and title settings are common to all the plots:
  [Facets, axes and titles](topics/appearance.md).
- If a variable is not accepted, check its measure type in the data tab: the
  categories must be nominal or ordinal, the measurements continuous.
- The categories are shown in the order of the levels of the variable. Change it in
  the data tab, or use the **Sorting** option.
- Percentages, means and other statistics are computed by the plots: use the raw
  data. If your data are already counted, use **Counts (optional)** in Bar Plot,
  Pie Chart and Mosaic Plot.

## Example data

The examples use the datasets provided with the module: open **Data Library**, then
**vijPlots**.

- `vijPlots` — 150 cases, for most plots.
- `Likert` — three questions answered by 20 people, for the Likert Plot.
- `Credit Cards` — the cards owned by 18 people, for the Multiple Response analyses.
