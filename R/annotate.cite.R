#' Build a structured citation entry
#'
#' @param authors Character vector of author names (optional).
#' @param title Article title (optional).
#' @param journal Journal name.
#' @param year Publication year.
#' @param volume Volume or issue (optional).
#' @param pages Page range (optional).
#' @param index Optional numeric index (for example `1` or `"[1]"`).
#' @return A list of class `"citation_entry"`.
#' @export
citation_entry <- function(authors = NULL,
                           title = NULL,
                           journal = NULL,
                           year = NULL,
                           volume = NULL,
                           pages = NULL,
                           index = NULL) {
  structure(
    list(
      authors = authors,
      title = title,
      journal = journal,
      year = year,
      volume = volume,
      pages = pages,
      index = index
    ),
    class = "citation_entry"
  )
}

.format_authors_acs <- function(authors) {
  if (is.null(authors) || length(authors) == 0L) return(NULL)
  paste(authors, collapse = "; ")
}

.citation_to_expr <- function(cite, default_index = NULL) {
  if (!inherits(cite, "citation_entry")) {
    prefix <- if (!is.null(default_index)) paste0("[", default_index, "] ") else ""
    return(paste0(prefix, as.character(cite)[1]))
  }

  idx_val <- if (!is.null(cite$index)) cite$index else default_index
  prefix_str <- if (!is.null(idx_val)) paste0("[", idx_val, "] ") else ""

  parts <- list()
  if (nzchar(prefix_str)) {
    parts[[length(parts) + 1L]] <- bquote(.(prefix_str))
  }

  authors_str <- .format_authors_acs(cite$authors)
  if (!is.null(authors_str) && nzchar(authors_str)) {
    sep <- if (!is.null(cite$title) || !is.null(cite$journal) || !is.null(cite$year)) ". " else ""
    parts[[length(parts) + 1L]] <- bquote(.(paste0(authors_str, sep)))
  }

  if (!is.null(cite$title) && nzchar(cite$title)) {
    sep <- if (!is.null(cite$journal) || !is.null(cite$year)) ". " else ""
    parts[[length(parts) + 1L]] <- bquote(.(paste0(cite$title, sep)))
  }

  if (!is.null(cite$journal) && nzchar(cite$journal)) {
    parts[[length(parts) + 1L]] <- bquote(italic(.(cite$journal)))
  }

  if (!is.null(cite$year) && nzchar(as.character(cite$year))) {
    lead <- if (!is.null(cite$journal)) " " else ""
    trail <- if (!is.null(cite$volume) || !is.null(cite$pages)) "," else ""
    parts[[length(parts) + 1L]] <- bquote(paste(.(lead), bold(.(as.character(cite$year))), .(trail)))
  }

  tail_parts <- character()
  if (!is.null(cite$volume) && nzchar(as.character(cite$volume))) {
    tail_parts <- c(tail_parts, paste0(" ", as.character(cite$volume)))
  }
  if (!is.null(cite$pages) && nzchar(as.character(cite$pages))) {
    sep <- if (length(tail_parts) > 0L) ", " else " "
    tail_parts <- c(tail_parts, paste0(sep, as.character(cite$pages)))
  }
  if (length(tail_parts) > 0L) {
    parts[[length(parts) + 1L]] <- bquote(.(paste0(tail_parts, collapse = "")))
  }

  if (length(parts) == 0L) return("")

  expr <- parts[[1L]]
  if (length(parts) > 1L) {
    for (i in 2:length(parts)) {
      expr <- bquote(paste(.(expr), .(parts[[i]])))
    }
  }
  as.expression(expr)
}

.render_cite_batch <- function(items, box, x, y, coords, col, cex, alpha) {
  if (length(items) == 0L) return(invisible(NULL))

  col_w_alpha <- adjustcolor(col, alpha.f = alpha)
  total_lines <- length(items)

  exprs <- lapply(seq_along(items), function(i) {
    it <- items[[i]]
    default_idx <- if (isTRUE(it$auto_number)) i else NULL
    .citation_to_expr(it$cite, default_index = default_idx)
  })

  heights_u <- vapply(exprs, function(ex) {
    max(strheight(ex, cex = cex), strheight("Mg", cex = cex), na.rm = TRUE)
  }, numeric(1))
  widths_u <- vapply(exprs, function(ex) {
    strwidth(ex, cex = cex)
  }, numeric(1))

  pad_u <- strheight("M", cex = cex) * 0.55
  steps_u <- heights_u + pad_u

  is_top <- grepl("^top", box)
  is_right <- grepl("right$", box)
  margin_x <- 0.02
  margin_y <- 0.04

  old_xpd <- par("xpd")
  on.exit(par(xpd = old_xpd), add = TRUE)
  par(xpd = if (coords == "ndc") NA else old_xpd)

  x_anchor_u <- if (is.null(x)) {
    grconvertX(if (is_right) (1 - margin_x) else margin_x, from = coords, to = "user")
  } else {
    grconvertX(x, from = coords, to = "user")
  }

  for (i in seq_along(items)) {
    line_idx <- i - 1L

    if (!is.null(y)) {
      start_u <- grconvertY(y, from = coords, to = "user")
      y_pos <- start_u - sum(steps_u[seq_len(i)]) + steps_u[i]
    } else if (is_top) {
      top_u <- grconvertY(1 - margin_y, from = coords, to = "user")
      y_pos <- top_u - (line_idx * steps_u[1L])
    } else {
      bottom_u <- grconvertY(margin_y, from = coords, to = "user")
      remaining_below <- if (i < total_lines) sum(steps_u[(i + 1L):total_lines]) else 0
      y_pos <- bottom_u + remaining_below + heights_u[i]
    }

    if (!is.null(x)) {
      x_pos <- x_anchor_u
    } else if (is_right) {
      x_pos <- x_anchor_u - (widths_u[i] / 2)
    } else {
      x_pos <- x_anchor_u + (widths_u[i] / 2)
    }

    text(x_pos, y_pos, labels = exprs[[i]], adj = c(0.5, 1),
         cex = cex, col = col_w_alpha)
  }

  invisible(NULL)
}

#' @param cite A `citation_entry` object (from [citation_entry()]), a named
#'   list of citation fields, or a character string.
#' @param box Position `x` and `y` are `NULL`, one of
#'   `"bottomright"`, `"bottomleft"`, `"topright"`, or `"topleft"`.
#' @param x Optional x-coordinate in `coords` units.
#' @param y Optional y-coordinate in `coords` units.
#' @param coords Coordinate system for placement and line stepping: `"npc"` or `"ndc"`
#' @param auto_number Logical; if `TRUE` and `cite` has no `index`, prefixes a
#'   sequential index based on how many citations have been drawn in `box`.
#' @rdname annotate
#' @export
annotate.cite <- function(cite,
                          box = c("bottomright", "bottomleft", "topright", "topleft"),
                          x = NULL,
                          y = NULL,
                          coords = c("ndc", "npc"),
                          auto_number = TRUE,
                          col = "grey40",
                          cex = 0.70,
                          alpha = 0.70) {
  box <- match.arg(box)
  coords <- match.arg(coords)

  if (is.list(cite) && !inherits(cite, "citation_entry")) {
    cite <- do.call(citation_entry, cite)
  }

  item <- list(cite = cite, auto_number = auto_number)

  draw_cite <- function(state) {
    if (is.null(state$cite_batches)) {
      state$cite_batches <- list()
    }
    if (is.null(state$cite_batches[[box]])) {
      batch_env <- new.env(parent = emptyenv())
      batch_env$items <- list()
      batch_env$scheduled <- FALSE
      state$cite_batches[[box]] <- batch_env
    }

    batch <- state$cite_batches[[box]]
    batch$items[[length(batch$items) + 1L]] <- item

    if (!isTRUE(batch$scheduled)) {
      batch$scheduled <- TRUE
      state$defer_draw(function(...) {
        .render_cite_batch(
          items = batch$items,
          box = box,
          x = x,
          y = y,
          coords = coords,
          col = col,
          cex = cex,
          alpha = alpha
        )
      })
    }
  }

  .queue_entry(draw_cite, z = 1)
  invisible(NULL)
}
