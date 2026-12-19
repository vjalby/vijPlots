# Area Chart

## Overview

Shows how a quantity changes over time, as a filled area. With several groups or
variables, the areas are stacked to show the total and how it is divided.

## When to use it

Use an Area Chart when the **total** matters as much as its parts: sales by
product, energy by source, population by age group.

- To compare the evolution of the parts with each other, use **Line Chart**: in a
  stacked plot, only the lowest area has a horizontal baseline.
- The stacked areas must be amounts that can be added. Do not stack means,
  percentages of different totals or temperatures.

## Options

### How the data are arranged

Choose the tab that corresponds to your data:

- **One variable** — a single column of values, with an optional **Group**: one
  row per time point and per group.
- **Several variables** — one column per area, and one row per time point.

In both cases, **X-Axis** is the time variable: numbers, ordered levels or dates.

Nothing is averaged: with several rows for the same time and the same area, the
values are added up in the stacked positions. Summarise the data first if necessary.

### Plot Options

- **Ignore missing groups** leaves out the rows with a missing group. Unticked,
  they form a "(Missing)" area.
- **Show lines** draws a line around the areas, with the given **Line width**.
- **Position**:
  - **Stacked** — on top of each other. The height is the total.
  - **Stacked 100%** — the share of each area in the total, at each time. The
    changes of the total itself are no longer visible.
  - **Overlapping** — all the areas start from 0, with some transparency. Readable
    with two or three areas only.

Rows with a missing time or value are left out: unlike in a line chart, the area
continues to the next value without a gap.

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

### Axes and Titles

For dates, enter a **Manual** range of the X-axis in the same format as the data.
**Tick count** only applies to numbers; use **Date breaks** for dates. Keep 0 in the
range of the Y-axis, as the areas are compared by their height.

The other settings are described in [Facets, axes and titles](topics/appearance.md).

## Results

The area chart. The areas are stacked in the order of the legend, the first one at
the top.

## Example

Using the `vijPlots` dataset, choose **Several variables**. Put `date ISO` into
**X-Axis**, and `Var 1` and `Var 2` into **Variables**. Tick **X-Axis is a date** and
choose the **Oct** display format.

The total is the highest at the beginning of April, when both variables are high.
Choose **Stacked 100%** to see the share of each one: at the beginning of November,
`Var 1` represents three quarters of the total.

## References

The plots are drawn with ggplot2.

- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
