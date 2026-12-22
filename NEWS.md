# vijPlots 1.5.1 (2026-12-19)

* Help pages for all the analyses, shown in the help panel of jamovi 29
* Q-Q & P-P Plots: faster tail-sensitive band
* Q-Q & P-P Plots: the Bootstrap and Tail-sensitive bands are limited to 10,000 observations per group (they could run out of memory on large variables); the Pointwise, Kolmogorov-Smirnov and ELL bands have no limit
* Q-Q & P-P Plots: large variables (above about 150,000 observations with a confidence band) no longer leave jamovi calculating forever
* Q-Q & P-P Plots: the Tail-sensitive band is no longer drawn with a non-Normal distribution, for which it is not valid (only a warning was shown)
* Scatterplot: the Smooth line now works on large data (above about 50,000 points it used to never show); its confidence interval is not drawn above 10,000 points per line
* Area Chart: with "Stacked 100%", the manual range of the Y-axis is now entered in percentages (0 to 100), as in the other plots
* Bar Plot: with a group, percentages can be computed "Of total", the new default; the plot and the frequency table follow this choice. Existing documents keep their setting
* Bar Plot: with a group and counts, the frequency table is now arranged by category, with percentages of the total (it was arranged by group, with percentages within groups)
* Bar Plot: "Overall (all categories)" option, adding a last bar with the percentages of all the categories together (percentages within categories)

# vijPlots 1.5.0 (2026-12-13)

* Pie Chart: option to combine the small categories into an "Other" category (automatically or below a given proportion), with its own label and color
* Bar Plot: option to combine the small categories of the category axis and/or the group into an "Other" category (automatically or below a given proportion), with its own label and color
* Bar Plot: Pareto curve option (cumulative percentage over the bars sorted in decreasing order, with a secondary % axis in count mode)
* Infinite values of numeric variables (e.g. from a computed variable) are now treated as missing values
* Fixed wrong plots with variables named like internal columns (e.g. a group named `x` in Q-Q plots); the remaining conflicting names are reported as errors
* Q-Q & P-P Plots: with a grouping variable, the data are now standardized and the distribution parameters estimated within each group (they were computed on all the data, so groups were compared to a pooled distribution)
* Mosaic Plot: the Pearson residuals now include the missing values kept as a category (when "Ignore missing values" is unchecked)
* Scatter Plot: "Group shapes" now supports up to 18 groups (instead of 11)
* Scatter Plot: "Free scales" option for facets
* Q-Q & P-P Plots: "One plot per group" option (one facet per group instead of colors)
* Q-Q & P-P Plots: the bootstrap and tail-sensitive bands are now reproducible (they changed at every redraw)
* Q-Q & P-P Plots: a warning is shown when the tail-sensitive band is used with a non-Normal distribution
* Raincloud Plot: the density clouds are now drawn by vijPlots (slightly different look at the ends of the data; no cloud for a group with a single value)
* Lighter module (10.6 MB instead of 26.5 MB): several dependencies (qqplotr, ggpp, FactoMineR, ggforce, fitdistrplus, ggdist) replaced by built-in code

# vijPlots 1.4.0 (2026-11-08)

* Bar Plot / Pie Chart: optional frequency table
* Pie Chart: sorting option (increasing/decreasing counts), option to hide % labels below 5% and option to keep missing values
* Bar Plot: missing values are now kept in percent mode when "Ignore missing values" is unchecked
* Bar Plot / Pie Chart / Mosaic Plot: missing, negative or infinite weights are now always rejected
* Mosaic Plot: fixed the facet of missing values (when "Ignore missing values" is unchecked)
* Box Plot: whisker options (1.5 × IQR, 3 × IQR, min-max)
* Error Bar Chart: option to show the individual observations over the bars
* Bar Plot / Multiple Response Crosstabs: option to hide % labels below 5%
* Likert Plot: the frequency table follows the "Group By" option
* Likert Plot: sorting now applies to the plot only; the frequency table and pairwise comparisons keep the selection order
* Likert Plot: fixed the adjusted p-values of the Mann-Whitney and Kruskal-Wallis tests, shown on the wrong variables when variables were sorted
* Likert Plot: fixed "Reverse level order" with plain integer variables
* Likert Plot: "Tidy up levels" now also applies to integer variables
* Likert Plot: "Tidy up levels" now refuses a label used for different values (it shifted the numeric values)
* Likert Plot: the pairwise comparisons table shows the group variable above its two group columns
* Line Chart: fixed the missing group not drawn with several variables
* Scatter Plot: "Points with missing group/label" replaced by "Ignore missing groups"; points with a missing label are now kept
* Missing values kept as a category are now labelled "(Missing)" instead of "NA"
* Grid lines option for numeric axes
* "Hide axis" option for each axis (axis line and ticks)
* The fixed-length color palettes are now extended by interpolation
* Code optimization (smaller .omv files: summary plots now store aggregated data)

# vijPlots 1.3.3 (2026-10-11)

* Clockwise option added to piechart
* Some ggsci color palettes added
* Line Chart: fixed the legend order of the variables (now the selected order instead of alphabetical order)
* Line/Area Chart: improved manual date range support

# vijPlots 1.3.2 (2026-09-13)

* **Multivariate analyses (PCA/CA/MCA) have been removed and transferred to vijMulti module**
* Mosaic Plot
* Facet label options (font, size, alignment, background style)
* Histogram: option to show mean/median reference lines, with an optional value label
* Multiple Response Plots: the "Counted value" option now accepts any text (e.g. Y/N)
* Line/Area Chart: manual X-axis date range can now be entered as text, and fixed breaks falling outside the specified range
* Multiple Response Frequencies/Crosstabs: fixed a value containing only the separator (e.g. ";") not being treated as missing
* Two new color palettes based on the Carbon Design System (Carbon:Dark, Carbon:Light)
* Improved error handling
* Code optimization and fixes

# vijPlots 1.3.0 (2026-08-17)

* Code optimization and fixes everywhere
* MCA (Burt method): Fixed variable discrimination computation
* Histogram: Stacking group densities and normal curves when Grouping:stacked option is selected
* Histogram: Options to hide bins and to show lines
* Scatter Plot: Option to use different shapes. Option to set label text size
* Fixed stacking order in barplot/barchart/mrcrosstab
* Support for weights in barplot/piechart
* Improved ggplot2 4.0 support

# vijPlots 1.2.2 (2026-07-31)

* Fixed compatibility with ggplot2 4.0 / jamovi 28.1
* Option to ignore missing groups in Raincloud plot
* typo / translations fixes

# vijPlots 1.2.1 (2026-06-08)

* Improved x-axis limits for line and area plots

# vijPlots 1.2.0 (2026-05-31)

* Option to use contingency table (instead of observation table) for Correspondence analysis
* Bar chart for quantitative variables with error bars

# vijPlots 1.1.0 (2026-03-21)

* Axis tick option

# vijPlots 1.0.0 (2026-03-01)

* Axis options to set axis label sizes, rotation, range
* Regression line in scatter plot
* Density line in histogram
* Faceting added to scatter plot and box plot
* Bar plot reworked with labels and percent by group/category
* Pie chart label options
* Option to show % labels in MR Frequencies & Crosstabs plots
* Single color option for scatter plot without group
* Option to choose 1 color from palette for bar plot, box plot, MR plot without group
* Unused levels are now retained in boxplot, barplot, raincloud (if checked in variable settings)
* More color palettes
* Tidy up Option UI
* French translation completed
* Spanish translation completed
* Plot sizing options removed (built in jamovi 2.7.16+)
* Module icon (with jamovi 2.7.19+)

# vijPlots 0.11.1 (2025-12-21, beta)

* Multiple Response Frequencies/crosstab can handle multi-valued variables

# vijPlots 0.11.0 (2025-12-16, beta)

* Multiple Correspondence Analysis (using FactoMineR)
* Update Correspondence Analysis (using FactoMineR)
* Option to save PCA scores in Principal Component Analysis
* Viridis and Dichromat palettes added
* Title/Subtitle/Caption options for all plots
* Legend and axis label options for all plots
* Small fixes and improvements

# vijPlots 0.10.0 (2025-09-03, beta)

* Principal Component Analysis
* Plot Titles & Subtitle in Correspondence Analysis
* "Use variable's description as name" for Likert, CA, PCA
* Moved vijPlots menu to Jamovi 2.7 "Plots" ribbon

# vijPlots 0.9.5 (2025-07-20, beta)

* Table and tests (KW, post hoc) added to Likert Plot
* Improve data handling for Likert Plot
* Principal Component Plot (work in progress)

# vijPlots 0.9.1 (2025-06-06, beta)

* Correspondence (analysis) Plot
* Improve text size computation for Likert Plot

# vijPlots 0.8.0 (2025-03-01, beta)

* Q-Q & P-P Plots (using qqplotr package)
* Raincloud plot
* Improved Boxplot: Labels (for outliers), staples, notched box, horizontal plot, legend at bottom, NA's, custom plot size
* Improved Likert plot: Fix bugs with "by group" total computation and with "reverse staking order", fix missing values exclusion, add % accuracy setting, ignore group NA setting.
* Fix label position in Scatterplot

# vijPlots 0.7.0 (2024-12-11, beta)

* Line Chart
* Area Chart
* Option "Auto" for text color in Barchart and Piechart using ggstats::hex_bw()
* Sort (by median) in Boxplot
* Color Options in Multiple Response Frequencies & Crosstab
* Option to convert variables to integer in Likert Plot.
* Likert Plot can plot a single variable

# vijPlots 0.6.0 (2024-11-10, beta)

* Lollipop plot
* Improve normal curve in histogram using ggh4x

# vijPlots 0.5.0 (2024-11-01, beta)

* French translation
* bug fixes

# vijPlots 0.4.0 (2024-10-27, alpha)

* barplot and scatterplot geom wrappers added.
* merged with vijMR (multiple response) and vijLikert

# vijPlots 0.2.0 (2024-10-21, alpha)

* boxplot and pie chart geom wrappers added.

# vijPlots 0.1.0 (2024-10-15, alpha)

* First public release with histogram geom wrapper.
