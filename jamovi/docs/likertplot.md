# Likert Plot

## Overview

Shows the answers to one or several questions asked on the same ordered scale, such
as "Strongly disagree" to "Strongly agree": one bar per question, divided into the
levels of the scale. A frequency table and comparison tests between groups are
also available.

## When to use it

Use a Likert Plot for the items of a questionnaire that share the same scale of
agreement, satisfaction, frequency...

- For a single categorical variable, or a scale without an order, use **Bar
  Plot**.
- For questions with several possible answers, use the **Multiple Response**
  analyses.

## Options

### Variables

- **Likert Variables** — one or several questions. Required. They must be ordinal,
  or continuous with integer values.
- **Grouping Variable** — compares the answers of several groups, and makes the
  comparison tests available.

Missing answers are left out question by question: the percentages of each bar are
based on the answers to this question.

### Data

- **Tidy up levels** — puts all the variables on one common scale, in the right
  order. Tick it when some levels were never chosen in some questions: the order
  of the levels may otherwise be wrong.
- **Convert variables to integer** — ignores the labels of the levels and uses
  their values (1, 2, 3...). Needed when the variables are not all of the same
  type.
- **Ignore missing groups** — leaves out the cases with a missing group.
  Unticked, they form a "(Missing)" group, also used in the tests.
- **Variable descriptions as names** — uses the description of the variables,
  entered in jamovi's data tab, instead of their names. Useful to show the full
  text of the questions.

The first two options, the median, the mean and the tests require levels with
numeric values.

### Group By

With a grouping variable, **By variable** puts the groups side by side for each
question, to compare the groups. **By group** puts the questions side by side for
each group, to compare the questions.

### Table

**Frequency table** gives the number of answers (N) and the counts or percentages
of each level, with the **Median** and the **Mean & SD** on request. The mean
assumes that the levels are equally spaced, which is debatable for a Likert scale.

### Comparison Tests

These tests compare the groups, question by question. They use the ranks of the
answers, so they do not assume equally spaced levels:

- **Mann-Whitney U** — for exactly two groups.
- **Kruskal-Wallis** — for two groups or more.
- **Post Hoc** — compares the groups two by two, with the **Dunn**, **Conover** or
  **DSCF** (Dwass-Steel-Critchlow-Fligner) method.

The more tests are computed, the higher the risk of finding a difference by
chance. **p-Value Adjustment** corrects for it:

- **Groupwise** — for the pairs of groups within each question (post hoc tests).
- **Overall** — for all the p-values of the table, over all the questions.

The DSCF p-values already include a groupwise adjustment, and no other one can be
applied. Among the methods, **Holm** is a safe default: it controls the same risk
as Bonferroni while being more powerful. **BH** and **BY** control the proportion
of false discoveries, a less strict criterion.

### Plot

- **Centered** — the bars are centered on the middle of the scale: disagreement on
  the left, agreement on the right. A bar shifted to the right means more
  agreement.
- **Stacked** — all the bars go from 0 to 100%. **Add median line** draws a line
  at 50%: the level it crosses is the median answer.
- **Sort Variables** — sorts the questions by the share of answers in the upper
  half of the scale, without the middle level.
- **Reverse level order** — reverses the levels in the plot.
- **Horizontal label wrap** and **Vertical label wrap** — the length at which long
  labels continue on the next line.

Sorting and reversing concern the plot only, not the tables.

### Labels

**Show % labels** writes the percentage of each level. **Hide % below 5%** removes
the smallest ones; those below 1% are never written. **Show totals** adds, on each
side of a centered plot, the total of the lower and upper halves of the scale,
without the middle level.

### Colors, Axes and Titles

The palettes go from one color to another through a neutral one, for the middle
level. They have 11 colors at most. The other settings are described in
[Facets, axes and titles](topics/appearance.md).

## Results

- **Frequency Table** — when ticked, one row per question, or per question and
  group.
- **Comparison Tests** — the statistic and p-value of the selected tests. A p-value
  above .05 does not prove that the groups answer alike.
- **Plot** — the Likert plot.

## Example

Using the `Likert` dataset, put `Question 1`, `Question 2` and `Question 3` into
**Likert Variables**.

The totals on both sides of the plot give the main result: 45% of the answers to
Question 2 are favorable, against 35% for Question 3 and 25% for Question 1. Choose
**Descending** under **Sort Variables** to put them in this order.

Now put `Sex` into **Grouping Variable** and tick **Mann-Whitney U**: the smallest
p-value is .41, for Question 1. With 20 people only, nothing indicates that men and
women answer differently.

## References

- Heiberger, R. M., & Robbins, N. B. (2014). Design of diverging stacked bar charts
  for Likert scales and other applications. *Journal of Statistical Software,
  57*(5), 1–32.

The plots are drawn with ggstats. The post hoc tests are adapted from PMCMRplus.

- Larmarange, J. (2026). *ggstats: Extension to 'ggplot2' for Plotting Stats*
  [R package].
- Pohlert, T. (2024). *PMCMRplus: Calculate Pairwise Multiple Comparisons of Mean
  Rank Sums Extended* [R package].
