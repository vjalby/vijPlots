# Scatter Plot

## Overview

Shows the relationship between two continuous variables: each case is a point,
placed according to its two values. Colors, shapes, sizes and labels can add up
to four other variables.

## When to use it

Use a Scatter Plot to see whether two continuous variables are related, and how:
direction, strength, linear or curved shape, clusters, unusual cases. Look at it
before computing a correlation or fitting a regression.

- For a variable measured over time, use **Line Chart**.
- To compare a continuous variable between categories, use **Box Plot** or
  **Raincloud Plot**.

## Options

### Variables

- **X-Axis** and **Y-Axis** — the two continuous variables. Required. When one is
  thought to explain the other, put it on the X-axis.
- **Group** — one color per group.
- **Label** — the text written next to each point, such as a name.
- **Point Size** — a continuous variable shown by the size of the points (a
  bubble chart). Sizes are hard to compare precisely: use it for a secondary
  variable.
- **Facet** — repeats the plot for each level of a variable.

### Plot Options

- **Plot frame** draws a frame around the plot instead of the two axes.
- **Ignore missing groups** leaves out the cases with a missing group or facet.
  Unticked, they are shown as "(Missing)". Cases with a missing X, Y or size are
  always left out; a missing label only leaves its point without a label.
- **Prevent overlap** removes the labels that would overlap another one.

### Reference Lines

Draws a horizontal or a vertical line at a given value, for example a threshold
or a mean.

### Regression Line

**Show line** adds a fitted line, one per group and per facet:

- **Linear** — the least-squares straight line.
- **Smooth** — a curve that follows the points locally (loess), useful to see
  whether a straight line is suitable.

**Confidence interval** adds a 95% band around the line. It shows the uncertainty
of the line itself, not where the points are expected to be. It is not drawn for
Smooth lines fitted on more than 10,000 points.

### Colors & Element Sizes

- **Single** — the color of the points without a group.
- **Shape by group** — also gives each group its own shape, which remains readable
  in black and white or by color-blind readers.
- **Point**, **Line**, **Label** — the sizes. **Line** also sets the thickness of
  the reference lines.

### Facets, Axes and Titles

With facets, **Free scales** gives each one its own axes. The points are better
spread out, but the facets can no longer be compared at a glance.

The other settings are described in [Facets, axes and titles](topics/appearance.md).

## Results

The scatter plot. The equation of the regression line and the correlation are not
displayed: use jamovi's **Regression** analyses to obtain them.

## Example

Using the `vijPlots` dataset, put `Var 2` into **X-Axis** and `Var 4` into
**Y-Axis**, then tick **Show line**.

The line goes down slightly, but the points are widely scattered around it: the
relationship is very weak (the correlation is -0.17).

Now add `Group` into **Group**: only the line of group A goes down clearly, those
of B and C are almost flat.

## References

- Cleveland, W. S., & Devlin, S. J. (1988). Locally weighted regression: An
  approach to regression analysis by local fitting. *Journal of the American
  Statistical Association, 83*(403), 596–610.

The plots are drawn with ggplot2.

- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
