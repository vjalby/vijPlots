# Frequencies (Multiple Response)

## Overview

Counts the answers to a question with several possible answers ("check all that
apply"): a table and a bar plot show how many times each option was chosen.

## When to use it

Use it for questions such as "Which credit cards do you have?", where each person
can choose none, one or several options.

- When only one answer is possible, use **Bar Plot**.
- To compare the answers between groups, use **Crosstab** in the same menu.

## Options

### How the answers are coded

Choose the tab that corresponds to your data:

- **Dummy Variables** — one variable per option, telling whether it was chosen
  (0/1, No/Yes...). Put all of them into **Option Variables**.
- **Multi-valued Variable** — a single variable containing all the options chosen,
  such as `VISA;Amex`.

With dummy variables:

- **Counted value** — the value meaning "chosen", written exactly as in the data:
  1 by default, but it may be `Yes`, or the label of the level if it has one.
- **Option name** — the title of the options in the table and the plot.

With a multi-valued variable:

- **Separator** — the character between the options, `;` by default. The spaces
  around it are ignored.
- **Treat empty values as missing** — an empty answer is left out of the number of
  cases. Untick it if an empty answer means "none of the options": the case is
  then counted.

### Table

- **Counts** — the number of times the option was chosen.
- **% of responses** — the share of the option in all the choices made. The total
  is 100%.
- **% of cases** — the share of people who chose the option. The total is usually
  above 100%, as a person can choose several options.
- **Total** — the row of totals.

**% of cases** is most often the one to report: "76% of the customers have a VISA
card".

### Sorting

Sorts the options by count, in the table and in the plot. **None** keeps the order
of the variables, or of the values in the data.

### Plot and Plot Options

Choose what the bars show: **Counts**, **% of responses** or **% of cases**.
**Value labels** writes it, in the **Middle** of the bars or at their **Top**.
**Horizontal plot** is useful with long option names.

### Colors, Axes and Titles

Untick **Use color No.** to give each option its own color. The other settings are
described in [Facets, axes and titles](topics/appearance.md).

## Results

- **Frequencies** — the table. The number of cases is given in a note: with dummy
  variables, a case is a row with at least one non-missing value, even if no option
  was chosen.
- **Frequency Plot** — one bar per option.

## Example

Using the `Credit Cards` dataset, choose **Dummy Variables** and put `Mastercard`,
`Amex`, `VISA` and `Diners Club` into **Option Variables**.

VISA comes first: 13 of the 17 people have one, that is 76.5% of the cases, but
38.2% of the 34 cards. The total of 200% of the cases means that people have 2
cards on average. One of the 18 rows is left out, as it is empty.

Choose **Multi-valued Variable** and use `Credit Cards` instead: the results are
the same.

## References

The plots are drawn with ggplot2.

- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
