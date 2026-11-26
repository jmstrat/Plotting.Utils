draw_rounded_rect <- function(x_left, y_bottom, x_right, y_top, r_frac = 0.45,
                              col = "white", border = "black", lwd = 1) {
  ndc_x <- grconvertX(c(x_left, x_right), from = "user", to = "ndc")
  ndc_y <- grconvertY(c(y_bottom, y_top), from = "user", to = "ndc")

  cx <- mean(ndc_x)
  cy <- mean(ndc_y)
  w  <- abs(ndc_x[2] - ndc_x[1])
  h  <- abs(ndc_y[2] - ndc_y[1])

  h_in <- abs(grconvertY(y_top, from = "user", to = "inches") -
                grconvertY(y_bottom, from = "user", to = "inches"))
  w_in <- abs(grconvertX(x_right, from = "user", to = "inches") -
                grconvertX(x_left, from = "user", to = "inches"))
  r_in <- min(w_in, h_in) * r_frac

  vp <- grid::viewport(x = 0.5, y = 0.5, width = 1, height = 1)
  grob <- grid::roundrectGrob(
    x = grid::unit(cx, "npc"),
    y = grid::unit(cy, "npc"),
    width = grid::unit(w, "npc"),
    height = grid::unit(h, "npc"),
    r = grid::unit(r_in, "inches"),
    gp = grid::gpar(fill = col, col = border, lwd = lwd)
  )
  grid::grid.draw(grid::grobTree(grob, vp = vp))
}

#' @param x1 Lower x-coordinate for the vertical band.
#' @param x2 Upper x-coordinate for the vertical band.
#' @param col Base colour used for the shaded band, border, and label outline.
#' @param label Text description.
#' @param level Positive integer used to stagger labels
#' @param lane_step Step size in `ndc` between adjacent `level` lanes.
#' @param clamp_to_band If `TRUE`, clamps the label horizontally inside
#'   the visible band when it is wide enough to fit the label.
#' @param cex Numeric character expansion factor for the label text.
#' @param density Passed to [graphics::rect()].
#' @param alpha `[0, 1]` applied via [grDevices::adjustcolor()].
#' @param border_col Optional colour override for the shaded band border. Defaults
#'   to `col` with `alpha` applied.
#' @param lwd Line width for the border and label box outline.
#' @param r_frac `[0, 1]` corner radius.
#' @rdname annotate
#' @export
annotate.box <- function(x1, x2, col, label,
                         level = 0,
                         lane_step = 0.1,
                         clamp_to_band = TRUE,
                         cex = 0.75,
                         density = 25,
                         alpha = 0.70,
                         border_col = NULL,
                         lwd = 1,
                         lwd.border = 2,
                         r_frac = 0.45) {
  draw_band <- function(...) {
    usr <- par("usr")
    x_min <- min(x1, x2)
    x_max <- max(x1, x2)
    vis_x1 <- max(x_min, usr[1])
    vis_x2 <- min(x_max, usr[2])
    if (vis_x1 >= vis_x2) return(invisible(NULL))

    top <- grconvertY(1, from = "npc")
    bottom <- grconvertY(0, from = "npc")
    col_w_alpha <- adjustcolor(col, alpha.f = alpha)
    bdr_col <- if (is.null(border_col)) {
      col_w_alpha
    } else {
      adjustcolor(border_col, alpha.f = alpha)
    }

    rect(vis_x1, bottom, vis_x2, top,
         col = col_w_alpha, density = density,
         border = bdr_col, lwd = lwd)
  }

  draw_label <- function(...) {
    usr <- par("usr")
    x_min <- min(x1, x2)
    x_max <- max(x1, x2)
    vis_x1 <- max(x_min, usr[1])
    vis_x2 <- min(x_max, usr[2])
    if (vis_x1 >= vis_x2) return(invisible(NULL))

    col_w_alpha <- adjustcolor(col, alpha.f = alpha)
    y_ndc <- 0.95 - (level * lane_step)
    y_pos <- grconvertY(y_ndc, from = "npc")

    text_w <- strwidth(label, cex = cex)
    text_h <- strheight(label, cex = cex)
    em_x <- strwidth("M", cex = cex) * 0.5
    em_y <- strheight("M", cex = cex) * 0.5

    x_center <- mean(c(vis_x1, vis_x2))
    if (clamp_to_band) {
      half_w <- text_w / 2
      if ((vis_x2 - vis_x1) > 2 * half_w) {
        x_pos <- min(max(x_center, vis_x1 + half_w), vis_x2 - half_w)
      } else {
        x_pos <- x_center
      }
    } else {
      x_pos <- x_center
    }

    box_x_left   <- x_pos - (text_w / 2) - em_x
    box_x_right  <- x_pos + (text_w / 2) + em_x
    box_y_top    <- y_pos + em_y
    box_y_bottom <- y_pos - text_h - em_y

    draw_rounded_rect(
      x_left = box_x_left,
      y_bottom = box_y_bottom,
      x_right = box_x_right,
      y_top = box_y_top,
      r_frac = r_frac,
      col = "white",
      border = col_w_alpha,
      lwd = lwd.border
    )

    text(x_pos, y_pos, labels = label, adj = c(0.5, 1), cex = cex)
  }

  .queue_entry(draw_band, z = 0)
  .queue_entry(draw_label, z = 10)
  invisible(NULL)
}
