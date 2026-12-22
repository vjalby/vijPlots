# Q-Q & P-P Plots

## Overview

Compares the distribution of a continuous variable with a theoretical one, normal
by default. If the variable follows this distribution, the points are close to the
reference line.

## When to use it

Use a Q-Q plot to check a distribution assumption, for example the normality of
the residuals of a model, and to see **how** the data depart from it.

- **Q-Q plot** compares the quantiles. It is the most common one, and the most
  sensitive to the tails.
- **P-P plot** compares the cumulative probabilities. It is more sensitive to the
  center of the distribution.
- To see the shape of the distribution itself, use **Histogram**.

## Options

### Variables

- **Variable** — the continuous variable. Required.
- **Grouping Variable** — compares each group with the distribution. The data
  are standardized and the parameters estimated within each group, so each one is
  the plot of that group alone. Parameters that you enter are common to all the
  groups.

Cases with a missing value are left out.

### Distribution

Normal, Log-normal, Beta, Cauchy, Chi-squared, Exponential, F, Gamma, Logistic,
Student, Uniform or Weibull. Some require particular data: positive values for the
Log-normal, Chi-squared, F, Gamma and Weibull distributions, non-negative ones for
the Exponential, values between 0 and 1 for the Beta.

### Data Transform

- **Natural log transform** — uses the logarithm of the values, which must be
  positive.
- **Standardize values** — subtracts the mean and divides by the standard
  deviation. Not available with the distributions that require positive values.

### Plot Options

**Reference line** draws one of:

- **Identity line** (y = x) — where the points would be if the data followed the
  distribution exactly, with the parameters used.
- **Q-Q line** — passes through the first and third quartiles of the data. It only
  judges the shape: the points can follow it even if the mean or the spread
  differ.

**Confidence band** shows how far the points can be from the line by chance alone.
With the **Q-Q line**, the Bootstrap and Equal Local Levels bands do not follow the
line: they stay around the identity line. Prefer the identity line with them.

**Detrended plot** shows the distance to the reference line instead of the values:
the line becomes horizontal and small departures are easier to see.

**One plot per group** draws the groups in separate plots instead of colors.

### Parameter Values

- **Maximum-likelihood (MLE)** — for all the distributions except Student.
- **Method of moments (MME)** — for the Normal, Log-normal, Beta, Exponential,
  Gamma, Logistic and Uniform distributions, based on the unbiased variance.
- **Parameter values** — enter your own.

The meaning of **Parameter 1** and **Parameter 2** depends on the distribution:

- Normal: mean, standard deviation
- Log-normal: mean and standard deviation of the logarithms
- Beta: shape 1, shape 2
- Cauchy, Logistic: location, scale
- Chi-squared, Student: degrees of freedom
- F: degrees of freedom 1 and 2
- Exponential: rate
- Gamma: shape, rate
- Uniform: minimum, maximum
- Weibull: shape, scale

### Confidence Band Methods

- **Pointwise** — built for each point separately: some points out of the band are
  expected, even when the distribution is right.
- **Bootstrap** — the same idea, by simulation. With the identity line and above
  about 1000 values, it gives practically the same band as Pointwise.
- **Kolmogorov-Smirnov** — for all the points together, based on the test of the
  same name. Very wide in the tails.
- **Tail-Sensitive (Normal)** — for all the points together, with more precise
  tails. Only valid for the Normal distribution: no band is drawn with the others.
- **Equal Local Levels** — for all the points together, with the same attention
  given to the center and to the tails.

With a method built for all the points together, a single point out of the band is
enough to doubt the distribution. P-P plots offer **Equal Local Levels** and
**Bootstrap**. The Bootstrap and Tail-Sensitive bands are limited to 10,000 values
per group.

### Facets, Axes and Titles

With **One plot per group**, **Free scales** gives each plot its own axes. The
other settings are described in [Facets, axes and titles](topics/appearance.md).

## Results

### Plot

How to read a Q-Q plot, with the sample on the vertical axis:

- points along the line — the distribution is suitable;
- both ends away from the center (low on the left, high on the right) — more
  extreme values than expected;
- both ends towards the center — fewer extreme values than expected;
- a curve — a skewed distribution;
- one or two isolated points at an end — possible outliers.

### Parameter Estimates

The parameters of the theoretical distribution, one row per group. The
maximum-likelihood estimate of the standard deviation is slightly smaller than the
one given by **Descriptives**, as it divides by the number of values *n*, not by
*n* - 1.

## Example

Using the `vijPlots` dataset, put `Var 1` into **Variable** and tick **Confidence
band**.

The table gives a mean of 1972.92 and a standard deviation of 486.86. All the
points follow the line and stay inside the band: nothing contradicts the normality
of the variable. It does not prove it either, above all with a small sample, whose
band is wide.

## References

- Aldor-Noiman, S., Brown, L. D., Buja, A., Rolke, W., & Stine, R. A. (2013). The
  power to see: A new graphical test of normality. *The American Statistician,
  67*(4), 249–260.
- Loy, A., Follett, L., & Hofmann, H. (2016). Variations of Q-Q plots: The power
  of our eyes! *The American Statistician, 70*(2), 202–214.

The points, lines and bands are computed with the methods of the qqplotr package,
the Equal Local Levels bands with the qqconf package. The plots are drawn with
ggplot2.

- Almeida, A., Loy, A., & Hofmann, H. (2018). ggplot2 compatible quantile-quantile
  plots in R. *The R Journal, 10*(2), 248–261.
- Weine, E., McPeek, M. S., & Abney, M. (2023). Application of equal local levels
  to improve Q-Q plot testing bands with R package qqconf. *Journal of Statistical
  Software, 106*(10), 1–31.
- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
