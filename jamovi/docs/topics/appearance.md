# Facets, axes and titles

The settings below work in the same way in most vijPlots analyses. An analysis only
shows those that make sense for its plot.

## Color Palette

- **jmv Default** follows the palette chosen in jamovi's settings.
- **Set**, **Pastel**, **Accent**, **Paired**, **Dark 2** are made for categories
  without an order.
- **Blues**, **Greens**, **Blue to Purple**... go from light to dark: use them for
  ordered categories.
- **Red and Blue**, **Brown and Green**... have two opposite colors around a light
  one: use them for a scale with a middle point.

When all the bars or boxes have the same color, **Use color No.** chooses which
color of the palette.

Colors cannot always be told apart in print or by color-blind readers: avoid red
and green palettes, and do not use too many groups.

## Facets

A facet variable repeats the plot for each of its levels, in a grid.

- **Column** or **Row** — sets the number of columns or of rows of the grid. The
  other dimension is deduced from the number of facets.
- **Facet Labels** — the size, font, alignment and style of the titles of the
  facets.

The facets share the same axes, so that they can be compared at a glance, unless
**Free scales** is available and ticked.

## Axes

**X-Axis** is always the horizontal axis and **Y-Axis** the vertical one, also when
**Horizontal plot** is ticked.

- **Label font size** and **Label rotation** — the labels along the axis. Rotate
  them by 45° or 90° when they overlap.
- **Tick count** — the approximate number of intervals on a numeric axis, adjusted
  to obtain round values. 0 is automatic.
- **Grid lines** — lines across the plot, to read the values more easily.
- **Hide axis** — removes the line and the ticks, but keeps the labels.
- **Range** — with **Manual**, enter the minimum and the maximum of a numeric
  axis. It works like a zoom: the values outside the range are not shown, but they
  are still used in the calculations. When the axis shows percentages, enter them
  from 0 to 100.

Keep 0 in the range when the plot uses bars or areas, which are compared by their
length.

## Legend & Axis Titles

An empty field gives the default title, usually the name of the variable. Type a
space to have no title.

**Position** places the legend around the plot, and each title along its axis.

## Plot Titles

**Title**, **Subtitle** and **Caption** are empty by default, except the title of the
Q-Q & P-P Plots. The caption is placed below the plot: use it for the source of the
data or the meaning of the error bars.

## Copying and saving

To copy a plot or save it as an image or a PDF file, right-click on it in the
results.
