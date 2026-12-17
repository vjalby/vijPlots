scatterplotClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "scatterplotClass",
    inherit = scatterplotBase,
    private = list(
        .init = function() {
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
                width <- max(350, 350*nbOfColumn)
                height <- max(350,350*nbOfRow)
            } else {
                width <- 450
                height <- 450
            }
            # Fixed dimensions
            fixed_height <- 50 # X-Axis legend
            fixed_width <- 75 # Y-Axis legend
            if( !is.null(self$options$group) || !is.null(self$options$ptSize) ) {
                if (self$options$legendPosition %in% c('top','bottom')) {
                    if( !is.null(self$options$group) && !is.null(self$options$ptSize) )
                        fixed_height <- fixed_height + 100 # two legends
                    else
                        fixed_height <- fixed_height + 50 # one legend
                } else {
                    fixed_width <- fixed_width + 100
                }
            }
            # Set the image dimensions
            image <- self$results$plot
            if (is.null(image[['setSize2']])) { # jamovi < 2.7.16
                image$setSize(width + fixed_width, height + fixed_height)
            } else {
                image$setSize2(width, height, fixed_width, fixed_height)
            }
        },
        .run = function() {
            xaxis <- self$options$xaxis
            yaxis <- self$options$yaxis
            groupVar <- self$options$group
            labelVar <- self$options$labelVar
            sizeVar <- self$options$ptSize

            if (is.null(xaxis) || is.null(yaxis))
                return(FALSE)

            plotData <- jmvcore::select(self$data, c(xaxis, yaxis, groupVar, labelVar, sizeVar, self$options$facet))
            plotData[[xaxis]] <- vijToNumeric(plotData[[xaxis]])
            plotData[[yaxis]] <- vijToNumeric(plotData[[yaxis]])
            if(!is.null(sizeVar))
                plotData[[sizeVar]] <- vijToNumeric(plotData[[sizeVar]])

            # Points need x, y (and size): always left out when one is missing
            plotData <- vijDropMissing(plotData, c(xaxis, yaxis, sizeVar))
            # Missing groups/facets: left out, or kept as "(Missing)" (ignoreNA unchecked).
            # A missing label never removes the point: it is just not labelled.
            # (keepNA, the former option, is hidden and has no effect)
            if (self$options$ignoreNA)
                plotData <- vijDropMissing(plotData, c(groupVar, self$options$facet))

            if (nrow(plotData) == 0)
                return(FALSE)

            if (self$options$regLine && self$options$lineMethod == "loess" && self$options$lineSE &&
                private$.largestFit(plotData) > 10000)
                vijWarningMessage(self, .("The confidence interval is not drawn for Smooth lines fitted on more than 10,000 points."))

            image <- self$results$plot
            image$setState(plotData)
        },
        .plot = function(image, ggtheme, theme, ...) {
            if (is.null(image$state))
                return(FALSE)

            plotData <- image$state

            #### Set variables ####

            xaxis <- rlang::sym(self$options$xaxis)
            yaxis <- rlang::sym(self$options$yaxis)
            groupVar <- vijVar(self$options$group)
            labelVar <- vijVar(self$options$labelVar)
            sizeVar <- vijVar(self$options$ptSize)
            facetVar <- vijVar(self$options$facet)
            # Missing values (ignoreNA unchecked) shown as "(Missing)": legend, facet strips
            labelNA <- vijLabelNA(self)

            if (self$options$groupShapes) {
                shapeVar <- groupVar
            } else {
                shapeVar <- NULL
            }

            #### Main plot ####

            plot <- ggplot2::ggplot(plotData, ggplot2::aes(x = !!xaxis, y = !!yaxis, color = !!groupVar, fill = !!groupVar))

            if (!is.null(sizeVar)) {
                if (is.null(groupVar)) {
                    plot <- plot + ggplot2::geom_point(ggplot2::aes(size = !!sizeVar), color = self$options$singleColor)
                } else {
                    plot <- plot + ggplot2::geom_point(ggplot2::aes(size = !!sizeVar, shape = !!shapeVar))
                }
            } else {
                if (is.null(groupVar)) {
                    plot <- plot + ggplot2::geom_point(color = self$options$singleColor, size = self$options$pointSize)
                } else {
                    plot <- plot + ggplot2::geom_point(ggplot2::aes(shape = !!shapeVar), size = self$options$pointSize)
                }
            }

            #### Regression line ####

            if (self$options$regLine) {
                loess <- self$options$lineMethod == "loess"
                nFit <- if (loess) private$.largestFit(plotData) else 0
                # Smooth line: approximate trace above 1000 points (same fit, the exact one is O(n^2)), no interval above 10,000
                methodArgs <- if (nFit > 1000) list(control = stats::loess.control(trace.hat = "approximate")) else list()
                plot <- plot + ggplot2::geom_smooth(method = self$options$lineMethod, se = self$options$lineSE && nFit <= 10000,
                                                    formula = y ~ x, method.args = methodArgs,
                                                    linewidth = self$options$lineSize, show.legend = FALSE)
            }

            # order must be set explicitly on every merged aesthetic (color/fill/shape),
            # not just size: an unset order (0) is broken by an internal hash rather than
            # code order, so its position relative to size's order=99 is not deterministic.
            plot <- plot + ggplot2::guides(color = ggplot2::guide_legend(override.aes = list(size=4), order = 1),
                                           fill = ggplot2::guide_legend(order = 1),
                                           shape = ggplot2::guide_legend(order = 1),
                                           size = ggplot2::guide_legend(order = 99))

            #### Labels ####

            if (!is.null(labelVar)) {
                x_scale <- max(plotData[[self$options$xaxis]], na.rm=TRUE) - min(plotData[[self$options$xaxis]], na.rm = TRUE)
                plot <- plot + ggplot2::geom_text(ggplot2::aes(label = !!labelVar), color = "black",
                                         na.rm = TRUE, size = self$options$labelTextSize / ggplot2::.pt, hjust = 0, nudge_x = 0.02*x_scale,
                                         check_overlap = self$options$overlap)
                # Enlarge graphic by 10% at right (for labels)
                maxx <- max(plotData[[self$options$xaxis]], na.rm=T) + 0.1*x_scale
                plot <- plot + ggplot2::expand_limits(x = maxx)
            }

            #### Reference lines ####

            if (self$options$hline)
                plot <- plot + ggplot2::geom_hline(yintercept = self$options$yinter,  color="black", linewidth = self$options$lineSize/2)
            if (self$options$vline)
                plot <- plot + ggplot2::geom_vline(xintercept = self$options$xinter,  color="black", linewidth = self$options$lineSize/2)

            #### Colors and axes ####

            # Theme and colors
            plot <- plot + ggtheme + vijColorScale(self$options$colorPalette, "color", theme, drop = FALSE, labels = labelNA) +
                                    vijColorScale(self$options$colorPalette, "fill", theme, drop = FALSE, labels = labelNA)

            # Grid lines
            plot <- plot + vijGridLines(self$options$theme,
                                        x = self$options$xGridLines,
                                        y = self$options$yGridLines)

            # Hide axis line and ticks
            plot <- plot + vijHideAxis(x = self$options$xHideAxis, y = self$options$yHideAxis)

            # Shapes
            if (self$options$groupShapes && !is.null(groupVar)) {
                #plot <- plot + ggplot2::scale_shape_manual(values = c(16, 17, 15, 18, 8, 3, 4,16, 17, 15, 18, 8, 3, 4))
                plot <- plot + ggplot2::scale_shape_manual(values = c(16, 17, 15, 18, 1, 2, 0, 5, 6, 3, 4, 8, 9, 10, 11, 12, 13 ,14), na.value = 7, labels = labelNA)
            }

            # Axis Limits
            if (self$options$yAxisRangeType == "manual")
                yLim <- c(self$options$yAxisRangeMin, self$options$yAxisRangeMax)
            else
                yLim <- NULL
            if (self$options$xAxisRangeType == "manual")
                xLim <- c(self$options$xAxisRangeMin, self$options$xAxisRangeMax)
            else
                xLim <- NULL
            plot <- plot + ggplot2::coord_cartesian(ylim = yLim, xlim = xLim)

            # Ticks
            if (self$options$xTicks > 0) {
                plot <- plot  + ggplot2::scale_x_continuous(breaks = scales::breaks_extended(self$options$xTicks + 1))
            }
            if (self$options$yTicks > 0) {
                plot <- plot  + ggplot2::scale_y_continuous(breaks = scales::breaks_extended(self$options$yTicks + 1))
            }

            # Border
            if( self$options$plotBorder ) {
                plot <- plot + ggplot2::theme(axis.line = ggplot2::element_line(linewidth = 0),
                                              panel.border = ggplot2::element_rect(color = "black", fill = NA, linewidth = 1)
                                        )
            }

            # Facet
            if (!is.null(facetVar)) {
                scales <- if (self$options$facetFreeScales) "free" else "fixed"
                if (self$options$facetBy == "column")
                    plot <- plot + ggplot2::facet_wrap(ggplot2::vars(!!facetVar), ncol = as.numeric(self$options$facetNumber),
                                                       scales = scales, labeller = ggplot2::as_labeller(labelNA))
                else
                    plot <- plot + ggplot2::facet_wrap(ggplot2::vars(!!facetVar), nrow = as.numeric(self$options$facetNumber),
                                                       scales = scales, labeller = ggplot2::as_labeller(labelNA))
            }

            # Titles & Labels
            defaults <- list(y = yaxis, x = xaxis, legend = groupVar, sizeLegend = sizeVar)
            plot <- plot + vijTitlesAndLabels(self$options, defaults, plot = plot) + vijTitleAndLabelFormat(self$options)

            vijDebugPlot(self, plot)

            return(plot)
        },
        # Largest number of points of one fitted line (one fit per group and facet)
        .largestFit = function(plotData) {
            by <- c(self$options$group, self$options$facet)
            if (is.null(by)) nrow(plotData) else max(table(plotData[by], useNA = "ifany"))
        }

        )
)
