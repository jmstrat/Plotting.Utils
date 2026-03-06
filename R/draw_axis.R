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
      if (axisSide %in% c(2, 4)) {
        max_label_width <- max(strwidth(format(ticksat), units="inches", cex = labcex))
        max_label_width_lines <- grconvertX(max_label_width, from="inches", to="lines")
        labline <- max_label_width_lines + 0.3 + line + par("mgp")[2]
      } else {
        max_label_height <- max(strheight(format(ticksat),  units="inches", cex = labcex))
        max_label_height_lines <- grconvertY(max_label_height, from="inches", to="lines")
        labline <- max_label_height_lines + 0.3 + line + par("mgp")[2]
      }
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
