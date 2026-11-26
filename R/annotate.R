.ann_ctx <- new.env(parent = emptyenv())
.ann_ctx$active <- FALSE
.ann_ctx$items <- list()

.queue_entry <- function(draw, z) {
  entry <- list(z = z, draw = draw)
  if (isTRUE(.ann_ctx$active)) {
    .ann_ctx$items[[length(.ann_ctx$items) + 1L]] <- entry
    return(invisible(NULL))
  }
  .execute_entries(list(entry))
  invisible(NULL)
}

.execute_entries <- function(entries) {
  if (length(entries) == 0L) return(invisible(NULL))

  deferred <- list()
  state <- new.env(parent = emptyenv())
  state$defer_draw <- function(fn) {
    if (!is.function(fn)) {
      stop("`fn` passed to `state$defer_draw()` must be a function.", call. = FALSE)
    }
    deferred[[length(deferred) + 1L]] <<- fn
    invisible(NULL)
  }

  z_vals <- vapply(entries, function(e) e$z, numeric(1))
  ord <- order(z_vals, seq_along(entries))
  for (idx in ord) {
    entries[[idx]]$draw(state)
  }

  for (fn in deferred) {
    fn(state)
  }

  invisible(NULL)
}

#' Layered Plot Annotations
#'
#' Manage a layered drawing context for base R plots and draw vertical shaded
#' bands with rounded label boxes. When a context is active, annotations are
#' queued in call order and drawn by layer (background shading first,
#' foreground labels on top).
#'
#' @param draw A function that draws a single element.
#'
#' @examples
#' \dontrun{
#' plot(1:100, sin(seq(0, 10, length.out = 100)), type = "l",
#'      xlab = "Time", ylab = "Signal")
#'
#' create_annotation_context()
#' annotate.box(10, 28, col = "blue", label = "AAA", level = 0)
#' annotate.box(25, 42, col = "red",    label = "BBB", level = 1)
#' annotate.box(38, 90, col = "green",  label = "CCC", level = 0)
#' queue_annotation(function() abline(h = 0, lty = 2, col = "grey"))
#' flush_annotation_context()
#' }
#'
#' @name annotate
NULL

#' @rdname annotate
#' @export
create_annotation_context <- function() {
  .ann_ctx$active <- TRUE
  .ann_ctx$items <- list()
  invisible(NULL)
}

#' @rdname annotate
#' @export
queue_annotation <- function(draw, z=0, ...) {
  dots <- list(...)
  wrapped <- function(state) {
    do.call(draw, dots)
  }
  .queue_entry(wrapped, z = z)
}

#' @rdname annotate
#' @export
flush_annotation_context <- function() {
  if (!isTRUE(.ann_ctx$active)) return(invisible(NULL))
  entries <- .ann_ctx$items
  .ann_ctx$items <- list()
  .ann_ctx$active <- FALSE
  .execute_entries(entries)
  invisible(NULL)
}
