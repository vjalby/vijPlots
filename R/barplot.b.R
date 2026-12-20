barplotClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "barplotClass",
    inherit = barplotBase,
    private = list(
        .init = function() {
            # Weight message
            vijWeightsMessage(self, self$options$counts)
            # Stretchable dimensions
            if (!is.null(self$options$facet)) {
                nbOfFacet <- nlevels(self$data[[self$options$facet]])
                if (self$options$facetBy == "column") {
                    nbOfColumn <- self$options$facetNumber
                    nbOfRow <- ceiling(nbOfFacet / nbOfColumn)
                } else {
                    nbOfRow <- self$options$facetNumber
                    nbOfColumn <- ceiling(nbOfFacet / nbOfRow)
                }
                width <- max(450, 200*nbOfColumn)
                height <- max(350, 300*nbOfRow)
            } else {
                width <- 450
                height <- 350
            }
            # Fixed dimension
            fixed_width <- 50 # Y-Axis legend
            fixed_height <- 50 # X-Axis legend
            # Legend: the groups, or (stacked bars without group) the categories (see .plot())
            if (!is.null(self$options$columns) || self$options$barType == "stack") {
                if (self$options$legendPosition %in% c('top','bottom'))
                    fixed_height <- fixed_height + 50
                else
                    fixed_width <- fixed_width + 100
            }
            # Secondary % axis of the Pareto curve
            if (private$.paretoCurve() && self$options$yaxis == "count")
                fixed_width <- fixed_width + 50
            # Set the image dimensions
            image <- self$results$plot
            if (is.null(image[['setSize2']])) { # jamovi < 2.7.16
                image$setSize(width + fixed_width, height + fixed_height)
            } else {
                image$setSize2(width, height, fixed_width, fixed_height)
            }
            # Frequency table columns: percentages are computed within each "outer" block
            table <- self$results$frequencies
            blockNames <- private$.tableBlocks()
            if (!is.null(self$options$facet))
                table$getColumn('facet')$setTitle(self$options$facet)
            if (!is.null(blockNames$outer))
                table$getColumn('outer')$setTitle(blockNames$outer)
            if (!is.null(blockNames$inner))
                table$getColumn('inner')$setTitle(blockNames$inner)
            # Percentages of the total: cumulating them over the groups of each category means nothing
            if (blockNames$ofTotal)
                table$getColumn('cumPercent')$setVisible(FALSE)
        },
        .tableBlocks = function() {
            # One block per category, as the bars (a block's total is the height of the stacked bar), except
            # for the percentages within groups. Counts: percentages of the total (percentWithin has no effect)
            if (is.null(self$options$columns))
                list(outer = NULL, inner = self$options$rows, ofTotal = FALSE)
            else if (self$options$yaxis == "percent" && self$options$percentWithin == "group")
                list(outer = self$options$columns, inner = self$options$rows, ofTotal = FALSE)
            else
                list(outer = self$options$rows, inner = self$options$columns,
                     ofTotal = self$options$yaxis == "count" || self$options$percentWithin == "total")
        },
        .paretoCurve = function() {
            # Decreasing order, vertical bars, no group, not stacked, no facet
            self$options$pareto && self$options$order == "decreasing" && is.null(self$options$columns) &&
                self$options$barType != "stack" && !self$options$horizontal && is.null(self$options$facet)
        },
        .overallBar = function() {
            # Group variable, percentages within categories
            self$options$overall && !is.null(self$options$columns) &&
                self$options$yaxis == "percent" && self$options$percentWithin == "category"
        },
        .run = function() {
            if (is.null(self$options$rows))
                return()

            varNames <- c(self$options$rows, self$options$columns, self$options$facet)
            categoryName <- self$options$rows

            # ".COUNTS" is the column name used for the weights
            vijCheckReservedNames(self, varNames, c(".COUNTS", if (private$.paretoCurve()) ".CUM"))

            weighted <- vijWeightedData(self, varNames, countsName = self$options$counts,
                                        ignoreNA = self$options$ignoreNA)
            if (is.null(weighted))
                return()

            # Lump the small categories into "Other" (see vijLumpLevels())
            otherLevel <- trimws(self$options$lumpLabel)
            if (otherLevel == "")
                otherLevel <- .("Other")
            lumpNames <- c(if (self$options$lumpRows) categoryName, if (self$options$lumpColumns) self$options$columns)
            lumpedNames <- character(0)
            for (varName in lumpNames) {
                lumpedVar <- vijLumpLevels(weighted$data[[varName]], weighted$data$.COUNTS,
                                           method = self$options$lump, prop = self$options$lumpProp / 100,
                                           otherLevel = otherLevel)
                if (!is.null(lumpedVar)) {
                    weighted$data[[varName]] <- lumpedVar
                    lumpedNames <- c(lumpedNames, varName)
                }
            }

            # Sum the counts per combination of variables: the state is saved into the .omv,
            # so store one row per bar/slice rather than one row per case.
            # Pareto curve: empty levels (shown on the axis) get a 0 row, removed from the bars in .plot()
            plotData <- dplyr::count(weighted$data, dplyr::pick(dplyr::all_of(varNames)), wt = .data[[".COUNTS"]], name = ".COUNTS",
                                     .drop = !private$.paretoCurve())

            # Sort the categories by overall count
            if (self$options$order == "decreasing")
                plotData[[categoryName]] <- forcats::fct_infreq(plotData[[categoryName]], w = plotData$.COUNTS)
            else if (self$options$order == "increasing")
                plotData[[categoryName]] <- forcats::fct_rev(forcats::fct_infreq(plotData[[categoryName]], w = plotData$.COUNTS))
            # "Other" last, whatever the order
            for (varName in lumpedNames)
                plotData[[varName]] <- forcats::fct_relevel(plotData[[varName]], otherLevel, after = Inf)

            # Overall category (counts summed over the categories), last. NA becomes a text level: ggplot2 would
            # put it after "Overall". make.unique(): a category may already have one of these names
            if (private$.overallBar()) {
                overallData <- dplyr::count(plotData, dplyr::pick(dplyr::all_of(setdiff(varNames, categoryName))),
                                            wt = .data[[".COUNTS"]], name = ".COUNTS")
                categories <- plotData[[categoryName]]
                newLevels <- utils::tail(make.unique(c(levels(categories), vijLabelNA(self)(NA), .("Overall [category]"))), 2)
                if (anyNA(categories))
                    categories <- forcats::fct_na_value_to_level(categories, newLevels[1])
                plotData[[categoryName]] <- forcats::fct_expand(categories, newLevels[2])
                overallData[[categoryName]] <- factor(newLevels[2], levels(plotData[[categoryName]]))
                plotData <- rbind(plotData, overallData)
            }

            if (self$options$frequencyTable) {
                blockNames <- private$.tableBlocks()
                vijFrequencyTable(self, plotData, inner = blockNames$inner,
                                  outer = blockNames$outer, facet = self$options$facet, nMissing = weighted$nMissing,
                                  ofTotal = blockNames$ofTotal)
            }

            # Pareto curve: cumulative proportion, in bar order ("Other", then NA last)
            if (private$.paretoCurve()) {
                plotData <- plotData[order(plotData[[categoryName]], na.last = TRUE), ]
                plotData$.CUM <- cumsum(plotData$.COUNTS) / sum(plotData$.COUNTS)
            }

            # "lumped" attribute (names of the lumped variables) passed to plot to set the "Other" color
            attr(plotData, "lumped") <- lumpedNames
            image <- self$results$plot
            image$setState(plotData)
        },

        .plot = function(image, ggtheme, theme, ...) {
            # Long by design (reviewed 2026-10-09): a linear `plot <- plot + ...` build; splitting
            # it would scatter the plot's construction without simplifying it.
            if (is.null(image$state))
                return(FALSE)
            plotData <- image$state
            lumpedNames <- attr(plotData, "lumped")

            #### Variables ####

            categoryVar <- rlang::sym(self$options$rows)
            groupVar <- vijVar(self$options$columns)
            # Missing values (ignoreNA unchecked) shown as "(Missing)": axis, legend, facet strips
            labelNA <- vijLabelNA(self)

            if (self$options$borderColor == "none")
                borderColor <- NA
            else
                borderColor <- self$options$borderColor

            positionStack <- (self$options$barType == "stack")
            if (self$options$barType == "dodge2")
                position <- ggplot2::position_dodge2(preserve = "single", width = 0.9)
            else if(self$options$barType == "dodge")
                position <- ggplot2::position_dodge(width = 0.9)
            else
                position <- self$options$barType

            yaxis <- self$options$yaxis

            # ggstats::StatProp drops the rows whose fill/by is NA (stats::aggregate), unlike stat = "count":
            # make NA an explicit level (still drawn with the scale's na.value) to keep the NA bars.
            # Done after ordering, so that NA stays last, and only if NA is present (an empty NA level
            # would otherwise be shown, as scales use drop = FALSE).
            if (yaxis == "percent") {
                for (varName in c(self$options$rows, self$options$columns)) {
                    if (anyNA(plotData[[varName]]))
                        plotData[[varName]] <- forcats::fct_na_value_to_level(plotData[[varName]])
                }
            }

            reverseStack <- (self$options$reverseStack && positionStack)

            if (reverseStack)
                position <- ggplot2::position_stack(reverse = TRUE)

            # Correct Single color option
            if (positionStack || !is.null(groupVar))
                singleColor <- FALSE
            else
                singleColor <- self$options$singleColor

            if (singleColor)
                oneColorOfPalette <- vijOneColorOfPalette(self$options$colorPalette, "fill", theme, self$options$colorNo)

            # "Other" color (last level), only if the fill variable (category or group) was lumped
            fillName <- if (is.null(groupVar)) self$options$rows else self$options$columns
            if (fillName %in% lumpedNames)
                otherColor <- switch(self$options$lumpColor, lightgray = "#D9D9D9", darkgray = "#666666", NULL)
            else
                otherColor <- NULL

            # Correct labelPosition option
            if (positionStack)
                labelPosition <- "middle"
            else
                labelPosition <- self$options$labelPosition

            # Correct textColor option
            if (labelPosition == "top")
                textColor <- "black"
            else if (self$options$textColor == "auto" && singleColor)
                textColor <- ggstats::hex_bw(oneColorOfPalette)
            else
                textColor <- self$options$textColor

            #### AES ####

            if (is.null(groupVar)) { # No group
                byVar <- 1
                fillVar <- categoryVar
                if (positionStack)
                    xVar <- 1
                else
                    xVar <- categoryVar
            } else { # with group
                xVar <- categoryVar
                fillVar <- groupVar
                byVar <- switch(self$options$percentWithin, total = 1, group = groupVar, category = categoryVar)
            }

            # Bars and labels without the 0 rows of the empty levels (added in .run() for the Pareto curve only)
            plot <- ggplot2::ggplot(plotData[plotData$.COUNTS > 0, ], ggplot2::aes(x = !!xVar, fill = !!fillVar, by = !!byVar, weight = .data[[".COUNTS"]]))

            #### Bars ####

            geomBar <- function(...) ggplot2::geom_bar(..., position = position, color = borderColor)

            if (yaxis == "count") {
                if (singleColor)
                    plot <- plot + geomBar(ggplot2::aes(y = ggplot2::after_stat(count)), stat = "count", fill = oneColorOfPalette)
                else
                    plot <- plot + geomBar(ggplot2::aes(y = ggplot2::after_stat(count)), stat = "count", show.legend = TRUE) # show.legend needed to display unused levels
            } else {
                if (singleColor)
                    plot <- plot + geomBar(ggplot2::aes(y = ggplot2::after_stat(prop)), stat = ggstats::StatProp, fill = oneColorOfPalette)
                else
                    plot <- plot + geomBar(ggplot2::aes(y = ggplot2::after_stat(prop)), stat = ggstats::StatProp, show.legend = TRUE)
            }

            #### Pareto curve ####

            paretoCurve <- private$.paretoCurve()
            if (paretoCurve) {
                # Cumulative proportion, times the total count on a count axis (secondary % axis below)
                cumFactor <- if (yaxis == "count") sum(plotData$.COUNTS) else 1
                curveAes <- ggplot2::aes(x = !!categoryVar, y = .data[[".CUM"]] * !!cumFactor, group = 1)
                plot <- plot + ggplot2::geom_line(curveAes, data = plotData, inherit.aes = FALSE, linewidth = 0.8, color = "black") +
                    ggplot2::geom_point(curveAes, data = plotData, inherit.aes = FALSE, size = 2.5, color = "black")
            }

            #### Labels ####

            if (self$options$showLabels) {
                # Default justifications
                vjust2 <- 0.5
                hjust2 <- 0.5
                vfactor <- 1
                labelPrefix <- ""

                # Change justifications
                if (positionStack) {
                    if (reverseStack)
                        labPosition <- ggplot2::position_stack(vjust = 0.5, reverse = TRUE)
                    else
                        labPosition <- ggplot2::position_stack(vjust = 0.5)
                } else {
                    if(self$options$barType == "dodge2")
                        labPosition <- ggplot2::position_dodge2(preserve = "single", width = 0.9)
                    else
                        labPosition <- ggplot2::position_dodge(width = 0.9)
                    if (self$options$labelPosition == "middle") {
                        vfactor <- 2
                    } else {
                        if (self$options$horizontal) {
                            # Text starts at the bar's end, after two spaces: the same gap whatever the
                            # label length (a negative hjust is a fraction of the label's own width)
                            hjust2 <- 0
                            labelPrefix <- "  "
                        } else {
                            vjust2 <- -0.6
                        }
                    }
                }

                # Label formats (a space before the text when it follows the end of a horizontal bar)
                countLabel <- vijFormatCount(self$options[['decSymbol']], prefix = labelPrefix)
                percentLabel <- scales::label_percent(accuracy = as.numeric(self$options$accuracy), suffix = ' %',
                                                      decimal.mark = self$options[['decSymbol']], prefix = labelPrefix)

                # Labels of the small percentages (under 5%) are hidden, only where the label is over its bar (a label
                # above the bar overlaps nothing). The NA labels are dropped by na.rm.
                hideBelow <- if (self$options$hideLabelsBelow && labelPosition == "middle") 0.05 else 0

                # Count labels

                geomText <- function(...) ggplot2::geom_text(...,
                                                             position = labPosition, vjust = vjust2, hjust = hjust2,
                                                             fontface = "bold", size = self$options$labelFontSize / ggplot2::.pt,
                                                             na.rm = TRUE)

                if (yaxis == "count") {
                    if (textColor == "auto") {
                        plot <- plot + geomText(ggplot2::aes(y = ggplot2::after_stat(count)/vfactor, label = countLabel(ggplot2::after_stat(count)),
                                                             color = ggplot2::after_scale(ggstats::hex_bw(.data$fill))),
                                                 stat = "count")
                    } else {
                        plot <- plot + geomText(ggplot2::aes(y = ggplot2::after_stat(count)/vfactor, label = countLabel(ggplot2::after_stat(count))),
                                                 stat = "count", color = textColor)
                    }
                } else { # Percent
                    percentText <- rlang::expr(ifelse(ggplot2::after_stat(prop) < !!hideBelow, NA_character_,
                                                      percentLabel(ggplot2::after_stat(prop))))
                    if (textColor == "auto") {
                        plot <- plot + geomText(ggplot2::aes(y = ggplot2::after_stat(prop)/vfactor, label = !!percentText,
                                                             color = ggplot2::after_scale(ggstats::hex_bw(.data$fill))),
                                                 stat = ggstats::StatProp)
                    } else {
                        plot <- plot + geomText(ggplot2::aes(y = ggplot2::after_stat(prop)/vfactor, label = !!percentText),
                                                 stat = ggstats::StatProp, color = textColor)
                    }
                }
            }

            #### Finishing ####

            # Legend
            if (is.null(groupVar) && !positionStack)
                plot <- plot + ggplot2::guides(fill = "none")

            # Axis labels and scales
            percentFormat <- scales::label_percent(suffix = ' %', decimal.mark = self$options[['decSymbol']])
            if (yaxis == "count") {
                yLab <- .("Count")
                yScaleFactor <- 1
                labelFnct <- ggplot2::waiver()
            } else {
                yLab <- .("Percent")
                yScaleFactor <- 100
                labelFnct <- percentFormat
            }

            # Show unused levels (if checked in data/var setting)
            # A quarter of a bar of space before the overall category, the last one (palette: not in jamovi 2.7's ggplot2)
            if (private$.overallBar() && utils::packageVersion("ggplot2") >= "4.0.0")
                plot <- plot + ggplot2::scale_x_discrete(drop = FALSE, labels = labelNA, palette = function(n) c(seq_len(n - 1), n + 0.25))
            else
                plot <- plot + ggplot2::scale_x_discrete(drop = FALSE, labels = labelNA)

            # Axis Limits & flip
            if (self$options$horizontal) {
                if (self$options$xAxisRangeType == "manual") { # Horizontal and manual
                    plot <- plot + ggplot2::coord_flip(ylim = c(self$options$xAxisRangeMin/yScaleFactor, self$options$xAxisRangeMax/yScaleFactor))
                } else {
                    plot <- plot + ggplot2::coord_flip(clip = "off")
                }
            } else {
                if (self$options$yAxisRangeType == "manual") {
                    plot <- plot + ggplot2::coord_cartesian(ylim = c(self$options$yAxisRangeMin/yScaleFactor, self$options$yAxisRangeMax/yScaleFactor))
                } else {
                    plot <- plot + ggplot2::coord_cartesian(clip = "off")
                }
            }

            #### Ticks & Axis Expansion ####
            categoryAxisHidden <- if (self$options$horizontal) self$options$yHideAxis else self$options$xHideAxis
            # lower expansion is set to 0 when the category axis is hidden
            expandLow <- if (categoryAxisHidden) 0 else 0.05
            # upper expansion is increased when labels are at top
            expandHigh <- if (self$options$showLabels && labelPosition == "top") 0.1 else 0.05
            # Value axis expansion is changed with automatic range only
            valueRangeAuto <- if (self$options$horizontal) self$options$xAxisRangeType == "auto" else self$options$yAxisRangeType == "auto"
            expand_arg <- if (valueRangeAuto) ggplot2::expansion(mult = c(expandLow, expandHigh)) else ggplot2::waiver()

            # Secondary % axis of the Pareto curve on a count axis
            secAxis <- if (paretoCurve && yaxis == "count") ggplot2::sec_axis(~ . / cumFactor, name = .("Cumulative %"), labels = percentFormat) else ggplot2::waiver()

            if (self$options$horizontal && self$options$xTicks > 0) {
                plot <- plot + ggplot2::scale_y_continuous(breaks = scales::breaks_extended(self$options$xTicks + 1), labels = labelFnct, expand = expand_arg, sec.axis = secAxis)
            } else if (!self$options$horizontal && self$options$yTicks > 0) {
                plot <- plot + ggplot2::scale_y_continuous(breaks = scales::breaks_extended(self$options$yTicks + 1), labels = labelFnct, expand = expand_arg, sec.axis = secAxis)
            } else {
                plot <- plot + ggplot2::scale_y_continuous(labels = labelFnct, expand = expand_arg, sec.axis = secAxis)
            }

            # facet
            if (!is.null(self$options$facet)) {
                facetVar <- rlang::sym(self$options$facet)
                if (self$options$facetBy == "column")
                    plot <- plot + ggplot2::facet_wrap(ggplot2::vars(!!facetVar), ncol = as.numeric(self$options$facetNumber),
                                                       labeller = ggplot2::as_labeller(labelNA))
                else
                    plot <- plot + ggplot2::facet_wrap(ggplot2::vars(!!facetVar), nrow = as.numeric(self$options$facetNumber),
                                                       labeller = ggplot2::as_labeller(labelNA))
            }

            # Theme and colors
            plot <- plot + ggtheme + vijColorScale(self$options$colorPalette, "fill", theme, drop = FALSE, labels = labelNA, # drop to include unused levels in color scales
                                                     lastColor = otherColor)

            # Grid lines (value axis only)
            plot <- plot + vijGridLines(self$options$theme,
                                        x = self$options$horizontal && self$options$xGridLines,
                                        y = !self$options$horizontal && self$options$yGridLines)

            # Hide axis line and ticks
            plot <- plot + vijHideAxis(x = self$options$xHideAxis, y = self$options$yHideAxis)

            # Titles & Labels
            defaults <- list(y = yLab, x = categoryVar, legend = groupVar)
            plot <- plot + vijTitlesAndLabels(self$options, defaults, plot = plot) + vijTitleAndLabelFormat(self$options)

            # Legend position
            plot <- plot + ggplot2::theme(legend.key.spacing.y = grid::unit(1, "mm"), legend.byrow = TRUE)

            vijDebugPlot(self, plot)

            return(plot)

        })
)
