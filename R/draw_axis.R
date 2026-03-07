draw_axis <- function(min, max,
                      axisSide,
                      frac, div, flexible,
                      line=NULL, las=NULL,
                      scale=c(1, 0),
                      lab=NULL, labline=NULL, labcex=cex, centreTitlesToLabels=F,
                      lowerTickLimit=NA, lowerLabelLimit=NA,
                      upperTickLimit=NA, upperLabelLimit=NA,
                      forcedInterval=NA,
                      forcePrint=FALSE,
                      tcl=0.4,
                      ticklabels=T, ticksOut=T, lwd=par('lwd'), log=FALSE, ...) {
  # Add some axes
  ticksat <- pretty_ticks(min, max, frac, div=1, log=log, flexible, forcedInterval)
  if (is.null(ticksat)) {
    # min == max
    return()
  }
  Minorticksat <- pretty_ticks(min, max, frac, div, log=log, flexible, forcedInterval)
  Minorticksat <- Minorticksat[!(Minorticksat %in% ticksat)]

  if (!is.na(upperTickLimit)) {
    ticksat <- ticksat[ticksat <= upperTickLimit]
    Minorticksat <- Minorticksat[Minorticksat <= upperTickLimit]
  }
  if (!is.na(lowerTickLimit)) {
    ticksat <- ticksat[ticksat >= lowerTickLimit]
    Minorticksat <- Minorticksat[Minorticksat >= lowerTickLimit]
  }

  tcl <- abs(tcl)
  tclMult <- if (ticksOut) -1 else 1

  # Add minor ticks
  axis(side=axisSide, tcl=tclMult * tcl / 2, at=Minorticksat * scale[[1]] + scale[[2]], labels=NA, lwd=lwd, ...)
  # Add major ticks
  axis(side=axisSide, tcl=tclMult * tcl, at=ticksat * scale[[1]] + scale[[2]], labels=NA, lwd=lwd, ...)

  if (!is.na(upperLabelLimit)) {
    ticksat <- ticksat[ticksat <= upperLabelLimit]
    Minorticksat <- Minorticksat[Minorticksat <= upperLabelLimit]
  }
  if (!is.na(lowerLabelLimit)) {
    ticksat <- ticksat[ticksat >= lowerLabelLimit]
    Minorticksat <- Minorticksat[Minorticksat >= lowerLabelLimit]
  }
  if (!ticklabels) {
    return()
  }
  # Add labels
  if (forcePrint) {
    ta1 <- ticksat[c(T, F)]
    ta2 <- ticksat[c(F, T)]
    axis(side=axisSide, lwd=0, tcl=tclMult * tcl, line=line, at=ta1 * scale[[1]] + scale[[2]], labels=ta1, las=las, ...)
    axis(side=axisSide, lwd=0, tcl=tclMult * tcl, line=line, at=ta2 * scale[[1]] + scale[[2]], labels=ta2, las=las, ...)
  } else {
    axis(side=axisSide, lwd=0, tcl=tclMult * tcl, line=line, at=ticksat * scale[[1]] + scale[[2]], labels=ticksat, las=las, ...)
  }

  if (!is.null(lab)) {
    if (is.null(labline)) {

      margin <- 0.1

      labels <- ticksat
      labels <- labels[labels >= min & labels <= max]
      labels <- as.character(labels)

      label_width  <- max(strwidth(labels,  units="inches", cex=par("cex.axis"), font=par("font.axis")))
      label_height <- max(strheight(labels, units="inches", cex=par("cex.axis"), font=par("font.axis")))

      line_inch <- par("cin")[2] * par("cex")

      label_width_lines  <- label_width / line_inch
      label_height_lines <- label_height / line_inch

      axislas <- ifelse(is.null(las), par("las"), las)

      label_extent_lines <-
        switch(as.character(axislas),
               "0" = if (axisSide %in% c(1,3)) label_height_lines else label_width_lines,
               "1" = label_width_lines,
               "2" = if (axisSide %in% c(1,3)) label_width_lines else label_height_lines,
               "3" = label_height_lines
        )

      tick_outer <- line + par("mgp")[2] + label_extent_lines
      labline <- tick_outer + margin + 0.5 * labcex * par("cex")
    }

    if (centreTitlesToLabels) {
      displayedTicks <- Minorticksat
      displayedTicks <- displayedTicks[displayedTicks > min & displayedTicks < max] * scale[[1]] + scale[[2]]
      if (length(displayedTicks) > 0) {
        centre <- (max(displayedTicks) - min(displayedTicks)) / 2 + min(displayedTicks)
        draw_axis_label(side=axisSide, at=centre, lab, line=labline, cex=labcex, ...)
      } else {
        draw_axis_label(side=axisSide, lab, line=labline, cex=labcex, ...)
      }
    } else {
      draw_axis_label(side=axisSide, lab, line=labline, cex=labcex, ...)
    }
  }
}


draw_axis_label <- function(side, label, line, cex, at=NA, ...) {
  if (is.null(line)) {
    line <- 0.5
  }
  mtext(side=side, as.expression(label), line=line, cex=cex, at=at, ...)
}
