# Crosstab (Multiple Response)

## Overview

Compares between groups the answers to a question with several possible answers
("check all that apply"): a table crosses the options with the groups, and a bar
plot shows it.

## When to use it

Use it to see whether the options chosen depend on the age, the region, the
customer type...

- Without groups, use **Frequencies** in the same menu.
- When only one answer is possible, use **Bar Plot** with a group variable.

The usual χ² test is not given: it requires each case to be counted only once,
whereas a person can choose several options here.

## Options

### How the answers are coded

Choose the tab that corresponds to your data, then add a **Grouping Variable** in
the same tab:

- **Dummy Variables** — one variable per option, telling whether it was chosen
  (0/1, No/Yes...). **Counted value** is the value meaning "chosen", written
  exactly as in the data. **Option name** is the title of the options.
- **Multi-valued Variable** — a single variable containing all the options chosen,
  such as `VISA;Amex`. **Separator** is the character between the options. Untick
  **Treat empty values as missing** if an empty answer means "none of the
  options".

Cases with a missing group are left out.

### Values

What the table and the plot show:

- **Counts** — the number of times the option was chosen in the group.
- **% of cases** — the share of people **of the group** who chose the option.
- **% of responses** — the share of the option in all the choices made **by the
  group**. Each group adds up to 100%.
- **% by row** — how the people who chose the option are divided into the groups.
  Each option adds up to 100%.

To compare groups of different sizes, use **% of cases**: "57% of the adults have
this card, against 17% of the seniors".

### Table

- **Total row** — the sum of each column. With the percentages of cases, it is
  usually above 100%.
- **Number of cases** — the size of each group, with counts. With **% by row**, it
  is the share of each group in all the cases: an option whose percentages are
  close to this row was chosen equally in all the groups.
- **Overall (all groups)** — a column for all the groups together.

### Sorting

Sorts the options by their total count, all groups together. **None** keeps the
order of the variables, or of the values in the data.

### Plot Options

- **X-Axis** — **Columns (Groups)** shows one cluster of bars per group, with the
  options as colors. **Rows (Options)** shows one cluster per option, with the
  groups as colors: it makes the groups easier to compare.
- **Bar Type** — **Grouped**, **Grouped (tight)** or **Stacked**.
- **Value labels** — writes the value of each bar. **Hide % below 5%** removes the
  smallest percentages when the labels are inside the bars.
- **Reverse stacking order** and **Horizontal plot**.

### Colors, Axes and Titles

These settings are described in [Facets, axes and titles](topics/appearance.md).

## Results

- **Crosstab** — the options in rows, the groups in columns.
- **Plot** — the same values, without the totals.

## Example

Using the `Credit Cards` dataset, choose **Dummy Variables**. Put `Mastercard`,
`Amex`, `VISA` and `Diners Club` into **Option Variables**, and `Age` into
**Grouping Variable**. Choose **% of cases**, then **Rows (Options)** under **Plot
Options**.

VISA is the most common card in the three age groups. Diners Club differs the most:
57.1% of the adults have one, against 25.0% of the young adults and 16.7% of the
seniors. But each group has only 4 to 7 people: one person more or less changes
these figures a lot.

## References

The plots are drawn with ggplot2.

- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
