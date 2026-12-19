# Line Chart

## Overview

Shows how one or several continuous variables change over time, or along another
ordered variable: the successive values are joined by a line.

## When to use it

Use a Line Chart when the order of the X-axis has a meaning (dates, years, weeks,
doses) and you want to show a **trend** or compare several of them.

- For categories without an order, use **Bar Plot** or **Error Bar Chart**: a line
  between them would suggest an evolution that does not exist.
- To show how a total is divided over time, use **Area Chart**.
- For the relationship between two measurements, use **Scatter Plot**.

## Options

### Variables

- **X-Axis** — the time variable: numbers, ordered levels or dates. Required.
- **Variables** — the continuous variables to draw. Required.
- **Group** — one line per group.

The colors identify the groups when there is a single variable, and the variables
when there are several. The groups are then identified by the type of line (solid,
dashed...).

The data must contain **one row per time point** (and per group). Nothing is
averaged: with several rows for the same time, the line goes up and down through
all the values. Summarise the data first if necessary.

### Plot Options, Sizes

- **Ignore missing groups** leaves out the rows with a missing group. Unticked,
  they form a "(Missing)" line.
- **Show points** draws the values on the lines. Points show where the data really
  are, above all when the times are unevenly spaced.
- **Dot size** and **Line width** set the sizes.

Rows with a missing time are left out. A missing value leaves a gap in the line.

### X-Axis

Numbers and dates are placed according to their value. Ordered levels are equally
spaced, whatever the time between them.

Tick **X-Axis is a date** when the variable contains dates written as text:

- **Input format** — the order of the day, month and year in the data. The
  separator may be `-`, `/`, `.` or nothing, and the year must have four digits.
  **Auto** tries ISO, then US, then EU: choose the format yourself for dates like
  01/02/2023, which are ambiguous.
- **Display format** — how the dates are written on the axis.
- **Date breaks** — the interval between two dates on the axis.

If one of the dates cannot be read, a message is shown and the variable is treated
as a list of levels.

### Axes and Titles

For dates, enter a **Manual** range of the X-axis in the same format as the data.
**Tick count** only applies to numbers; use **Date breaks** for dates.

Unlike bars, lines do not need to start at 0, but a narrow range makes small
changes look large.

The other settings are described in [Facets, axes and titles](topics/appearance.md).

## Results

The line chart.

## Example

Using the `vijPlots` dataset, put `date ISO` into **X-Axis**, and `Var 1` and
`Var 2` into **Variables**. Tick **X-Axis is a date** and choose the **Oct**
display format, to write the months only.

`Var 1` reaches its maximum in April, with a value almost as high at the end of
December. The points are close together in January and February, then about a month
apart: the dates are placed according to the real time between them.

## References

The plots are drawn with ggplot2.

- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
