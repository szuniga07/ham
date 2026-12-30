#' Confidence interval graphs for group class objects
#'
#' @param x group object.
#' @param y type of confidence interval object, specify either 'group', 'time', 'roll', or 'eb'.
#' @param order specify confidence interval object order as 'alpha' or 'numeric' for alphabetical or numerical ordering in the y='group' graph.
#' @param decreasing logical TRUE or FALSE that indicates a decreasing or increasing order in displayed results in the y='group' or 'eb' graphs. When
#' decreasing=TRUE, the results go from high to low in alphabetical or numerical order. When decreasing=FALSE, results go from low to high.
#' Default is decreasing=FALSE.
#' @param gcol pick confidence interval line colors for groups in the 'group' or 'eb' graph. Default is 'blue'.
#' @param gband logical TRUE or FALSE that indicates whether group lines have confidence bands for trend over time results. Default is FALSE.
#' @param pcol select point color for 'group' or 'eb' only confidence intervals. Default is 'red'.
#' @param overall logical TRUE or FALSE that indicates whether to include the overall sample confidence intervals (i.e., not each group). Default is FALSE.
#' @param ocol indicate the optional overall line color. Default is 'gray' when overall=TRUE.
#' @param oband logical TRUE or FALSE that indicates whether to add an overall confidence band. Default is FALSE.
#' @param tgt specify 1 or more values on the x-axis of where to add a target line when y='group' or 'eb'. Or 1 or more values on the y-axis of where to add a
#' target line when y='time' or 'roll'. Default is NULL.
#' @param tcol select a color for the target line. Default is 'gray'.
#' @param tpline add one or more time point vertical line(s) using x-axis values when y='time' or y='roll'. Default is NULL.
#' @param tpcol specify a color for the time point line, tpline. Default is NULL.
#' @param xlim specify plot's x-axis limits with a 2 value vector.
#' @param ylim specify plot's y-axis limits with a 2 value vector.
#' @param main the main title of the plot.
#' @param xlab a vector label for the x-axis.
#' @param ylab a vector label for the y-axis.
#' @param lwd select the line width. Default is 1.
#' @param adj.alpha factor modifying the opacity alpha of the confidence interval bands, in the range of 0 to 1. Default is 0.4.
#' @param cex A numerical value giving the amount by which plotting text and symbols should be magnified relative to the default of 1.
#' @param cex.axis The magnification to be used for axis annotation relative to the current setting of cex. Default is 1.
#' @param cex.lab The magnification to be used for x and y labels relative to the current setting of cex. Default is 1.
#' @param cex.main The magnification to be used for main titles relative to the current setting of cex. Default is 1.
#' @param cex.text The magnification to be used for the text added into the plot relative to the current setting of 1.
#' @param round.c an integer indicating the number of decimal places to be used for rounding values. Default is 2.
#' @param name logical TRUE or FALSE that indicates whether group names
#' should be added to the 'time' or 'roll' plots. Default is FALSE.
#' @param abbrv the minimum length of the abbreviations. Default is 5.
#' @param roll.x one of 2 character options to graph rolling average x-axis values as either the 'Start' or 'Stop' of the time period.
#' Selecting 'Start' indicates the time point on the x-axis as the first month (e.g., roll=12 will have a graph that starts at 1 on the x-axis).
#' The default is 'Stop' (e.g., roll=12 will have a graph that starts at 12 on the x-axis).
#' @param x.axis a vector of unique character or numeric values that makes up x-axis values to
#' replace the time variable values. For use only when y="time" or y="roll". This will be most helpful if you prefer
#' current calendar months/years instead of values starting at 1 (e.g., x.axis= sort(unique(data$Year)) for 1900-1999,
#' not 1-100). Must have equal lengths for unique x.axis values and replaced values (i.e., nrow(x)). Default is NULL.
#' @param y.axis a vector of unique character or numeric values that makes up y-axis values to replace
#' the outcome variable values. For use only when y="time" or y="roll". This will be most helpful if your outcome
#' needs to be converted such as rate per 1,000 patient days. The values are spaced equally between the minimum lower
#' confidence interval and maximum upper confidence interval when either y="time" or y="roll", equal to length(y.axis).
#' Review x$Time.CI$Group or x$Roll.CI$Rolling.All to view ranges. Default is NULL.
#' @param ... additional arguments.
#'
#' @return plot of group level confidence intervals, including estimates over time periods.
#' @importFrom graphics box title
#' @export
#'
#' @seealso [group()] for the 'group' class object.
#'
#' @examples
#' #Simple graph for confidence intervals using the t-distribution
#' gr1 <- group(x="program", y="los", z="month", data=hosprog, dist="t",
#' increment=3, rolling=6)
#' # Group level confidence intervals
#' plot(x=gr1, y="group", order="numeric", lwd=4, gcol= "blue", pcol="red",
#' overall=TRUE, oband=TRUE, ocol="gray", tcol="green", tgt=4.5,
#' cex=1, cex.axis=1, cex.lab=1, cex.text=2,
#' cex.main=1.25, name=TRUE, adj.alpha=.2)
#'
#' # Empirical Bayes shrinkage graph, estimates pulled towards the adjusted "average"
#' # solid triangles are shrunken values, hollow triangles are observed means
#' plot(x=gr1, y="eb", order="numeric", lwd=4, gcol= "blue", pcol="red",
#' overall=TRUE, ocol="gray", tcol="green", tgt=4.5, cex=2, cex.axis=1,
#' cex.lab=1, cex.text=2, cex.main=1.25, name=TRUE, adj.alpha=.2)
#'
#' #Trend plots over time in the 3 month increments (i.e., quarters)
#' plot(x=gr1, y="time", lwd=4, gcol=c("red", "blue"), gband=TRUE, overall=TRUE,
#'   oband=TRUE, ocol="gray", tcol="green", tgt=4, tpline=3,
#'   tpcol="yellow", name=TRUE, cex.axis=1, cex.lab=1, cex.text=2,
#'   cex.main=1.25, adj.alpha=.3)
#'
#' #Plot for rolling 6-month averages
#' plot(x=gr1, y="roll", lwd=4, gcol=c("red", "blue"), gband=TRUE, overall=TRUE,
#'   oband=TRUE, ocol="gray", tcol="green", tgt=4, tpline=c(4,6),
#'   tpcol="yellow", name=TRUE, cex.axis=1, cex.lab=1, cex.text=2,
#'   cex.main=1.25, adj.alpha=.3)
#'
#'   # Helpful note: You can plot aggregated data if you used the argument asis=TRUE in group(),


plot.group <- function(x, y="group", order="alpha", decreasing=NULL, gcol="blue", gband=FALSE, pcol="red",
                       overall=FALSE, ocol="gray", oband=FALSE, tgt=NULL, tcol="gray", tpline=NULL,
                       tpcol="gray", xlim=NULL, ylim=NULL, main=NULL,
                       xlab=NULL, ylab=NULL, lwd=1, adj.alpha=0.4,
                       cex=1, cex.axis=1, cex.lab=1, cex.main=1, cex.text=1, round.c=2,
                       name=FALSE, abbrv=5, roll.x="Stop", x.axis=NULL, y.axis=NULL, ...) {
  if(any(is.null(c(x, y)) == TRUE)) {
    stop("Error: Expecting both an x and y argument.")
  }
  if (any(class(x) == "group") == FALSE) {stop("Error: Expecting group class object." )}
  if (!y %in% c("group", "time", "roll", "eb")) {stop("Error: Expecting y='group', y='time', y='roll', or y='eb'." )}
  if(!is.null(decreasing)) {
    if (is.logical(decreasing) == FALSE) {stop("Error: Expecting 'decreasing' is a logical (TRUE or FALSE) class object." )}
  }
  #Set decreasing argument
  if(!is.null(decreasing)) {
    decreasing <- decreasing
  } else {
    decreasing <- FALSE
  }

  ##########################################
  # Plot function for confidence intervals #
  ##########################################
  plot_ci_fnc <- function(x, alpha_num, decreasing=decreasing, main, xlab, ylab, lwd, Lcol, Pcol, tgt, Cbar,
                          roundVal, adj.alpha, xlim, ylim, abbrv, ocol, tcol,
                          cex, cex.axis, cex.lab, cex.main) {
    # Get analysis info #
    xcivar <- x[["Variables"]][["x"]]
    ycivar <- x[["Variables"]][["y"]]
    ciconf_lev <- x[["CI"]]
  # Get data frames #
    #Overall
    ydf <- x[["Group.CI"]][["adf_all"]]
    #Main group data
    cidf <- x[["Group.CI"]]
    #Get data in alphabetical or numerical order
    if (alpha_num=="alpha") {
      if(decreasing == FALSE) {
        adf <- cidf$adf_alpha
      } else {
        adf <- cidf$adf_alpha[rev(1:nrow(cidf$adf_alpha)), ]
      }
    }
    if (alpha_num=="numeric") {
      if(decreasing == FALSE) {
        adf <- cidf$adf_numeric
      } else {
        adf <- cidf$adf_numeric[rev(1:nrow(cidf$adf_numeric)), ]
      }
    }
      mainYmn <- ydf$PointEst
    #Main title
    if(!is.null(main) ) {
      main_ttl <- main
    } else {
      main_ttl <- paste0(ciconf_lev * 100, "% ", "Confidence Intervals of ", ycivar, " by ", xcivar)
    }
      # Create x and y labels
      if (!is.null(xlab)) {
        xlab <- xlab
      } else {
        xlab <- paste0("Overall mean of ", round(mainYmn, roundVal), ", ", ciconf_lev * 100, "% ", "CI",
                       " [", round(cidf[["adf_all"]][,"Lower"], roundVal), ", ", round(cidf[["adf_all"]][,"Upper"], roundVal),"]")
      }
      if (!is.null(ylab)) {
        ylab <- ylab
      } else {
        ylab <- ""
      }
    rng <- seq(min(adf[, 3:4]), max(adf[, 3:4]),length.out=nrow(adf))
    plot(rng, 1:nrow(adf), type="n", ylab=ylab,
         xlab= xlab, axes=F,  cex.lab=cex.lab, xlim=xlim, ylim=ylim)
    title(main_ttl, cex.main = cex.main)
    for (i in 1:nrow(adf)) {
      lines(c(adf[,'Lower'][i], adf[,'Upper'][i]), c(i,i), lwd=lwd, col=Lcol)
      points(adf[,'PointEst'][i],i, pch=24, col=Pcol, bg=Pcol, cex=cex)
    }
    #Mean line
    if(overall == TRUE) {
      abline(v=mainYmn, lwd=lwd, col= ocol, lty=3)
    }
    #Target line
    if(!is.null(tgt)) {
      for (i in 1:length(tgt)) {
        abline(v=tgt[i], lwd=lwd, col= tcol, lty=1)
        }
      }
  axis(1)
    axis(2,at=1:nrow(adf),labels= abbreviate(rownames(adf), minlength=abbrv), las=1, cex.axis=cex.axis )
    axis(4,at=1:nrow(adf),labels=round(adf[, "PointEst"], roundVal), las=1, cex.axis= cex.axis)
    ## Add confidence bar ##
    #Create x and y data
    cidf[["adf_all"]][,"Lower"]
    Cbar_x <- c(rep(cidf[["adf_all"]][,"Lower"], nrow(adf)), rep(cidf[["adf_all"]][,"Upper"], nrow(adf)))
    Cbar_y <- c(1:nrow(adf), nrow(adf):1)
    #Create shading
    if(Cbar== TRUE) {
      polygon(Cbar_x, Cbar_y, col= adjustcolor(ocol, alpha.f = adj.alpha), border= ocol )
    }
    box()
  }
  ############################################################
  ##            Function to create the time plot            ##
  ############################################################
  plot_fci_fnc <- function(x, y, xlim, ylim, lwd, LCol, cibands, ocibands,
                           Tot.Line, Tot.Color, Tgt.Color, Tgt.Line, main,
                           xlab, ylab, Time.Pt.Line, Tpt.Color, cex, cex.axis,
                           cex.lab, cex.main, cex.text, name, abbrv, adj.alpha) {

    # Get analysis info #
    xcivar <- x[["Variables"]][["x"]]
    ycivar <- x[["Variables"]][["y"]]
    zcivar <- x[["Variables"]][["z"]]
    Conf.Intrv <- x[["CI"]]
    # Get data frames #
    #Time data
    if(y== "time") {
      cidf <- x[["Time.CI"]][[1]]     #by time
      cidf_tot <- x[["Time.CI"]][[2]] #Overall
    }
    #Rolling data
    if(y== "roll") {
      cidf <- x[["Roll.CI"]][[1]]     #by time
      cidf_tot <- x[["Roll.CI"]][[2]] #Overall
      colnames(cidf)[which(colnames(cidf) %in% c("Group", roll.x))] <- c("x_lev","z_lev")
      colnames(cidf_tot)[which(colnames(cidf_tot) == roll.x)] <- "z_lev"
    }
    #Unique levels
    ctrs <- sort(na.omit(unique(cidf[["x_lev"]])))
    #Time periods
    times <- sort(na.omit(unique(cidf[["z_lev"]])))
    #Get confidence intervals for graphing
    min_ci <- cidf[["Lower"]]
    max_ci <- cidf[["Upper"]]
    # Get even and odd numbered groups #
    #Number of centers
    ctrs_nums <- 1:length(ctrs)
    # Even numbers
    even_groups <- ctrs_nums[ctrs_nums %% 2 == 0]
    # Odd numbers
    odd_groups <- ctrs_nums[ctrs_nums %% 2 != 0]

    #Make text out of the confidence level
    ConINT <- paste0(as.character(Conf.Intrv*100), "%")
    #Main title
    if (is.null(main)) {
      if(cibands == TRUE) {
        Main.Title <- paste0( ycivar, " trajectories per ", xcivar,  " by ",
                              zcivar, " with ", ConINT, " confidence bands")
      } else {
        Main.Title <- paste0( ycivar, " trajectories per ", xcivar,  " by ", zcivar)
      }

    } else {
      Main.Title <- main
    }
    # Create x and y labels
    if (!is.null(xlab)) {
      xlab <- xlab
    } else {
      xlab <- zcivar
    }
    if (!is.null(ylab)) {
      ylab <- ylab
    } else {
      ylab <- ycivar
    }
    #Set up colors
    my_clr <- rep_len(LCol, length.out= length(ctrs))
    plot(times, seq(min(min_ci, na.rm=T), max(max_ci, na.rm=T),
                    length.out=length(times)), type="n",cex.lab=cex.lab,
         axes=F, ylab=ylab, xlab=xlab, xlim=xlim, ylim=ylim )
    title(Main.Title, cex.main = cex.main)
    #Indicates x axis "at" values
    if(y == "time") {
      if(!is.null(x.axis)) {
      x.at <- sort(na.omit(unique(x[[ "Time.CI"]][["All"]][["z_lev"]])))
    } else {
      x.at <- NULL
    }
    }
    if(y == "roll") {  #Using cidf_tot because it uses z_lev for start or stop
      if(!is.null(x.axis)) {
        x.at <- sort(na.omit(unique(cidf_tot[["z_lev"]])))
      } else {
        x.at <- NULL
      }
    }
    #Indicates y axis "at" values
    if(y == "time") {
    if(!is.null(y.axis)) {
      y.at <- seq(min(x[[ "Time.CI"]][["Group"]][["Lower"]], na.rm=T), max(x[[ "Time.CI"]][["Group"]][["Upper"]], na.rm=T),
                  length.out=length(y.axis))
    } else {
      y.at <- NULL
      }
    }
    if(y == "roll") {
      if(!is.null(y.axis)) {
        y.at <- seq(min(x[[ "Roll.CI"]][["Rolling"]][["Lower"]], na.rm=T), max(x[[ "Roll.CI"]][["Rolling"]][["Upper"]], na.rm=T),
                    length.out=length(y.axis))
      } else {
        y.at <- NULL
      }
    }

    #Add x-axis value to graph
    if(!is.null(x.axis)) {
      axis(side=1, at=x.at, las=1, labels=x.axis, cex.axis=cex.axis)
    } else {
      axis(1)
    }
    ## Add y-axis value to graph ##
    if(!is.null(y.axis)) {
      axis(side=2, at=y.at, las=3, labels=y.axis, cex.axis=cex.axis)
    } else {
      axis(2)
    }
    box()
    #Confidence bands for group lines
    if(cibands == TRUE) {
      for (i in 1:length(ctrs)) {
        xx_t <- c( cidf[cidf$x_lev == ctrs[i], "z_lev"], rev(cidf[cidf$x_lev == ctrs[i], "z_lev"]))
        yy_t <- c(cidf[cidf$x_lev == ctrs[i], "Lower"], rev(cidf[cidf$x_lev == ctrs[i], "Upper"]))
        polygon(xx_t, yy_t,
                col = adjustcolor(my_clr[i], alpha.f = adj.alpha),
                border=adjustcolor(my_clr[i], alpha.f = adj.alpha))
        lines(cidf[cidf$x_lev == ctrs[i], "z_lev"] , cidf[cidf$x_lev == ctrs[i], "PointEst"],
              col=my_clr[i], lwd=lwd)
      }
    }
    if(cibands == FALSE) {
      for (i in 1:length(ctrs)) {
        lines(cidf[cidf$x_lev == ctrs[i], "z_lev"] , cidf[cidf$x_lev == ctrs[i], "PointEst"],
              lwd=lwd, col=my_clr[i])
      }
    }
    #Add text names
    if(name == TRUE) {
      #Odd
      for (i in odd_groups) {
        text(x=cidf[cidf$x_lev == ctrs[i], "z_lev"][which(times == min(cidf[cidf$x_lev == ctrs[i], "z_lev"], na.rm=T))],
             y=cidf[cidf$x_lev == ctrs[i], "PointEst"][which(times == min(cidf[cidf$x_lev == ctrs[i], "z_lev"], na.rm=T))],
             labels= abbreviate(ctrs[i], minlength=abbrv), cex= cex.text, col=my_clr[i])
      }
      #Evens
      for (i in even_groups) {
        text(x=cidf[cidf$x_lev == ctrs[i], "z_lev"][which(times == max(cidf[cidf$x_lev == ctrs[i], "z_lev"], na.rm=T))],
             y=cidf[cidf$x_lev == ctrs[i], "PointEst"][which(times == max(cidf[cidf$x_lev == ctrs[i], "z_lev"], na.rm=T))],
             labels= abbreviate(ctrs[i], minlength=abbrv), cex= cex.text, col=my_clr[i])
      }
    }
    ## Overall total lines ##
    #Confidence bands
    if (Tot.Line == TRUE ) {
      if (ocibands == TRUE ) {
        xx_t <- c( cidf_tot[, "z_lev"], rev(cidf_tot[, "z_lev"]))
        yy_t <- c(cidf_tot[, "Lower"], rev(cidf_tot[, "Upper"]))
        polygon(xx_t, yy_t,
                col = adjustcolor(Tot.Color, alpha.f = adj.alpha),
                border=adjustcolor(Tot.Color, alpha.f = adj.alpha))
        lines(cidf_tot[, "z_lev"] , cidf_tot[, "PointEst"], col=Tot.Color, lwd=lwd)
      }
    }
    #Add overall lines
    if (Tot.Line == TRUE ) {
      if (ocibands == FALSE ) {
        lines(cidf_tot[, "z_lev"] , cidf_tot[, "PointEst"], col=Tot.Color, lwd=lwd)
      }
    }
    #Add overall text names
    if(Tot.Line == TRUE) {
      if(name == TRUE) {
      text(x=cidf_tot[1, "z_lev"], y=cidf_tot[1, "PointEst"],
           labels= "All", cex= cex.text, col=Tot.Color)
      }
    }
    #Add target line
    if(!is.null(Tgt.Line)) {
    for (i in 1:length(Tgt.Line)) {
      abline(h= as.numeric(eval(parse(text=Tgt.Line[i] )) ),
             col=Tgt.Color, lty=3, lwd=lwd)
    }
    }
    #Add time point line
    if(!is.null(Time.Pt.Line)) {
    for (i in 1:length(Time.Pt.Line)) {
      abline(v= as.numeric(eval(parse(text=Time.Pt.Line[i] )) ),
             col=Tpt.Color, lty=1, lwd=lwd)
    }
    }
  }

  ##########################################
  # Plot function for empirical Bayes #
  ##########################################
  plot_eb_fnc <- function(x, alpha_num, decreasing=decreasing, main, xlab, ylab, lwd, Lcol, Pcol, tgt, Cbar,
                          roundVal, adj.alpha, xlim, ylim, abbrv, ocol, tcol,
                          cex, cex.axis, cex.lab, cex.main) {
    # Get analysis info #
    xcivar <- x[["Variables"]][["x"]]
    ycivar <- x[["Variables"]][["y"]]
    ciconf_lev <- x[["CI"]]
    # Get data frames #
    #Overall
    ydf <- x[["Group.CI"]][["adf_all"]]
    #Main group data
    cidf <- x[["EB.CI"]]
    #Get data in alphabetical or numerical order
    if (alpha_num=="alpha") {
      if(decreasing == FALSE) {
        adf <- cidf$EB.Alpha
      } else {
        adf <- cidf$EB.Alpha[rev(1:nrow(cidf$EB.Alpha)), ]
      }
    }
    if (alpha_num=="numeric") {
      if(decreasing == FALSE) {
        adf <- cidf$EB.Numeric
      } else {
        adf <- cidf$EB.Numeric[rev(1:nrow(cidf$EB.Numeric)), ]
      }
    }
    mainYmn <- ydf$PointEst
    #Main title
    if(!is.null(main) ) {
      main_ttl <- main
    } else {
      main_ttl <- paste0("Empirical Bayes: ", ciconf_lev * 100, "% ", "CIs of ", ycivar, " by ", xcivar)
    }
    # Create x and y labels
    if (!is.null(xlab)) {
      xlab <- xlab
    } else {
      xlab <- paste0("Overall mean of ", round(mainYmn, roundVal), " (Solid triangle=Shrunken mean)")
    }
    if (!is.null(ylab)) {
      ylab <- ylab
    } else {
      ylab <- ""
    }
    rng <- seq(min(adf[, c("Lower", "Upper")]), max(adf[, c("Lower", "Upper")]),length.out=nrow(adf))
    plot(rng, 1:nrow(adf), type="n", ylab=ylab,
         xlab= xlab, axes=F,  cex.lab=cex.lab, xlim=xlim, ylim=ylim)
    title(main_ttl, cex.main = cex.main)
    for (i in 1:nrow(adf)) {
      lines(c(adf[,'Lower'][i], adf[,'Upper'][i]), c(i,i), lwd=lwd, col=Lcol)
      #shrunken
      points(adf[,'PointEst'][i],i, pch=24, col=Pcol, bg=Pcol, cex=cex)
      #observed
      points(adf[,'Observed'][i],i, pch=2, col=Pcol, bg=Pcol, cex=cex)
    }
    #Mean line
    if(overall == TRUE) {
      abline(v=mainYmn, lwd=lwd, col= ocol, lty=3)
    }
    #Target line
    if(!is.null(tgt)) {
      for (i in 1:length(tgt)) {
        abline(v=tgt[i], lwd=lwd, col= tcol, lty=1)
      }
    }
    axis(1)
    axis(2,at=1:nrow(adf),labels= abbreviate(rownames(adf), minlength=abbrv), las=1, cex.axis=cex.axis )
    axis(4,at=1:nrow(adf),labels=round(adf[, "PointEst"], roundVal), las=1, cex.axis= cex.axis)
    box()
  }

  # Run the functions above #
  switch(y,
         "group"   = plot_ci_fnc(x=x, alpha_num=order, decreasing=decreasing,main=main,xlab=xlab,ylab=ylab,lwd=lwd, Lcol=gcol,
                                 Pcol=pcol, tgt=tgt, Cbar=oband,
                                 roundVal=round.c, adj.alpha=adj.alpha, xlim=xlim, ylim=ylim, abbrv=abbrv, ocol=ocol,
                                 tcol=tcol, cex=cex, cex.axis=cex.axis, cex.lab=cex.lab, cex.main=cex.main),
         "time"   = plot_fci_fnc(x=x, y=y, xlim=xlim, ylim=ylim, lwd=lwd, LCol=gcol, main=main,xlab=xlab,ylab=ylab,
                                 cibands=gband, ocibands=oband, Tot.Line=overall, Tot.Color=ocol, Tgt.Color=tcol,
                                 Tgt.Line=tgt, Time.Pt.Line=tpline, Tpt.Color=tpcol, cex=cex, cex.axis=cex.axis,
                                 cex.lab=cex.lab, cex.main=cex.main, cex.text=cex.text, name=name,
                                 abbrv=abbrv, adj.alpha=adj.alpha),
         "roll"   = plot_fci_fnc(x=x, y=y, xlim=xlim, ylim=ylim, lwd=lwd, LCol=gcol, main=main,xlab=xlab,ylab=ylab,
                                 cibands=gband, ocibands=oband, Tot.Line=overall, Tot.Color=ocol, Tgt.Color=tcol,
                                 Tgt.Line=tgt, Time.Pt.Line=tpline, Tpt.Color=tpcol, cex=cex, cex.axis=cex.axis,
                                 cex.lab=cex.lab, cex.main=cex.main, cex.text=cex.text, name=name,
                                 abbrv=abbrv, adj.alpha=adj.alpha),
         "eb"   = plot_eb_fnc(x=x, alpha_num=order, decreasing=decreasing, main=main,xlab=xlab,ylab=ylab,lwd=lwd, Lcol=gcol,
                                 Pcol=pcol, tgt=tgt, Cbar=oband,
                                 roundVal=round.c, adj.alpha=adj.alpha, xlim=xlim, ylim=ylim, abbrv=abbrv, ocol=ocol,
                                 tcol=tcol, cex=cex, cex.axis=cex.axis, cex.lab=cex.lab, cex.main=cex.main)
         )
}
