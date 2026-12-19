# vijPlots

vijPlots provides the main statistical plots, in the **Plots** tab of jamovi. All of
them can be customised: colors, labels, axes, titles, facets.

## Which plot to choose?

### Continuous variables

To see the distribution of **one variable**:

- [Histogram](histogram.md) — the shape of the distribution.
- [Q-Q & P-P Plots](qqplot.md) — is the variable normally distributed?

To compare **several groups**:

- [Box Plot](boxplot.md) — the median, the spread and the outliers.
- [Raincloud Plot](raincloud.md) — the distribution and all the values.
- [Error Bar Chart](barchart.md) — the means and their precision, or totals.
- [Lollipop Plot](lollipop.md) — a lighter alternative to bars.

To see the relationship between **two variables**:

- [Scatter Plot](scatterplot.md) — one point per case, with a regression line.

### Categorical variables

To show how the cases are distributed across **categories**:

- [Bar Plot](barplot.md) — the counts or percentages, with groups and facets.
- [Pie Chart](piechart.md) — the parts of a whole, with few categories.

To see the association between **two variables**:

- [Mosaic Plot](mosaic.md) — tiles whose areas are proportional to the counts.

To show the answers on an **ordered scale**, from "disagree" to "agree":

- [Likert Plot](likertplot.md) — one bar per question, with comparison tests.

### Multiple response questions

For questions with **several possible answers** ("check all that apply"):

- [Frequencies](mrfrequencies.md) — how many times each option was chosen.
- [Crosstab](mrcrosstabs.md) — the same, compared between groups.

### Time series

To show **changes over time**:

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
