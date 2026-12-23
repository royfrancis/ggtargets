#' The cluster of each node, from the `cluster_by` column
#'
#' @param dag A `dag`.
#' @param cluster_by `NULL`, or the name of a node column.
#' @return `NULL` for `NULL`; otherwise a character vector with one value per
#'   node of `dag`, `NA` for a node with no value (`NA` or `""`).
#' @keywords internal
cluster_values <- function(dag, cluster_by) {
  if (is.null(cluster_by)) {
    return(NULL)
  }
  if (!is.character(cluster_by) || length(cluster_by) != 1L || is.na(cluster_by)) {
    stop(
      "dag_layout(): `cluster_by` must be NULL or a single node column name.",
      call. = FALSE
    )
  }
  if (!cluster_by %in% names(dag$nodes)) {
    stop(
      sprintf(
        "dag_layout(): `cluster_by` ('%s') is not a node column; the columns are %s.",
        cluster_by,
        paste(names(dag$nodes), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  value <- as.character(dag$nodes[[cluster_by]])
  # "" is how a spreadsheet says "no value", so it is in no cluster, like NA
  value[!is.na(value) & !nzchar(value)] <- NA_character_
  value
}

#' Check the `cluster_*` arguments of [style_metro()]
#'
#' @param ... The arguments, by name.
#' @return `NULL`, invisibly; an error for one that is not valid.
#' @keywords internal
check_cluster_style <- function(...) {
  x <- list(...)
  number <- function(arg, upper = Inf) {
    v <- x[[arg]]
    if (
      !is.numeric(v) ||
        length(v) != 1L ||
        !is.finite(v) ||
        v < 0 ||
        v > upper
    ) {
      stop(
        sprintf(
          "`%s` must be a single number%s.",
          arg,
          if (is.finite(upper)) {
            sprintf(" from 0 to %s", format(upper))
          } else {
            ", 0 or more"
          }
        ),
        call. = FALSE
      )
    }
  }
  color <- function(arg) {
    v <- x[[arg]]
    # a missing color is no fill or no border; a color name that grDevices
    # doesn't know is an error
    if (
      !(is.atomic(v) && length(v) == 1L && (is.na(v) || is_valid_color(v)))
    ) {
      stop(
        sprintf("`%s` must be a single color, or NA.", arg),
        call. = FALSE
      )
    }
  }
  string <- function(arg) {
    v <- x[[arg]]
    if (!is.null(v) && (!is.character(v) || length(v) != 1L || is.na(v))) {
      stop(sprintf("`%s` must be NULL or a single string.", arg), call. = FALSE)
    }
  }

  color("cluster_fill")
  color("cluster_stroke")
  number("cluster_stroke_width")
  lt <- x$cluster_linetype
  if (
    !(is.character(lt) || is.numeric(lt)) || length(lt) != 1L || is.na(lt)
  ) {
    stop("`cluster_linetype` must be a single linetype.", call. = FALSE)
  }
  number("cluster_alpha", upper = 1)
  number("cluster_radius")
  pad <- x$cluster_padding
  if (
    !is.numeric(pad) ||
      !length(pad) %in% 1:2 ||
      !all(is.finite(pad)) ||
      any(pad < 0)
  ) {
    stop(
      "`cluster_padding` must be one number, or two (horizontal, vertical), 0 or more.",
      call. = FALSE
    )
  }
  if (
    !is.logical(x$cluster_title) ||
      length(x$cluster_title) != 1L ||
      is.na(x$cluster_title)
  ) {
    stop("`cluster_title` must be TRUE or FALSE.", call. = FALSE)
  }
  string("cluster_title_font_family")
  size <- x$cluster_title_font_size
  if (
    !is.null(size) &&
      (!is.numeric(size) ||
        length(size) != 1L ||
        !is.finite(size) ||
        size <= 0)
  ) {
    stop(
      "`cluster_title_font_size` must be NULL or a single positive number.",
      call. = FALSE
    )
  }
  faces <- c("plain", "bold", "italic", "bold.italic")
  face <- x$cluster_title_font_face
  if (!is.character(face) || length(face) != 1L || !face %in% faces) {
    stop(
      sprintf(
        "`cluster_title_font_face` must be one of %s.",
        paste0("\"", faces, "\"", collapse = ", ")
      ),
      call. = FALSE
    )
  }
  # a color, or the name of a node column: told apart when drawing
  string("cluster_title_font_color")
  number("cluster_title_gap")
  invisible(NULL)
}

#' No clusters
#'
#' @return A list of `clusters` and `paths`, data frames with the columns of
#'   the layout's `clusters` and `cluster_paths`, and no rows.
#' @keywords internal
empty_clusters <- function() {
  list(
    clusters = data.frame(
      id = integer(0),
      cluster = character(0),
      run = integer(0),
      node = character(0),
      xmin = numeric(0),
      xmax = numeric(0),
      ymin = numeric(0),
      ymax = numeric(0),
      title = logical(0),
      title_x = numeric(0),
      title_y = numeric(0),
      stringsAsFactors = FALSE
    ),
    paths = data.frame(
      id = integer(0),
      x = numeric(0),
      y = numeric(0),
      order = integer(0)
    )
  )
}

#' The outline of a rectangle with rounded corners
#'
#' @param xmin,xmax,ymin,ymax The rectangle.
#' @param radius The corner radius, kept within half the rectangle's width
#'   and height. `0` is a plain rectangle.
#' @param n The number of points in each corner.
#' @return A data frame of `x` and `y`: the polygon's points, once around.
#' @keywords internal
rounded_rect <- function(xmin, xmax, ymin, ymax, radius, n = 9L) {
  r <- max(min(radius, (xmax - xmin) / 2, (ymax - ymin) / 2), 0)
  if (r == 0) {
    return(data.frame(
      x = c(xmin, xmax, xmax, xmin),
      y = c(ymin, ymin, ymax, ymax)
    ))
  }
  a <- seq(0, pi / 2, length.out = n)
  corner <- function(cx, cy, start) {
    data.frame(x = cx + r * cos(start + a), y = cy + r * sin(start + a))
  }
  # y grows down in layout space: from the top right corner, clockwise
  rbind(
    corner(xmax - r, ymin + r, -pi / 2),
    corner(xmax - r, ymax - r, 0),
    corner(xmin + r, ymax - r, pi / 2),
    corner(xmin + r, ymin + r, pi)
  )
}

#' Boxes around the labels of the clusters
#'
#' Rows are one node each, so a *run* is a maximal stretch of consecutive
#' rows in one cluster, and gets one box. Labels sit where their own row's
#' lanes end, so the labels of a run are not in one column; for a box to cover
#' the labels and nothing else, they are lined up at the right-most of the
#' run, and the leader lines of the nodes that moved are extended to the box.
#' A cluster of several runs has its title at its largest.
#'
#' @param nodes The layout's `nodes`, in row order.
#' @param labels The layout's `labels`, with their display `label`.
#' @param segments The layout's `segments`.
#' @param value The cluster of each row of `nodes` (`NA` for none).
#' @param style A [style_metro()] object.
#' @return A list of `labels` and `segments` (those given, with the labels
#'   moved), `clusters` (a list of `clusters` and `paths`, as
#'   [empty_clusters()]) and `right`, the furthest right that a box or title
#'   reaches (`-Inf` for no box).
#' @keywords internal
metro_clusters <- function(nodes, labels, segments, value, style) {
  n <- length(value)
  run <- rep(NA_integer_, n)
  last <- 0L
  for (i in seq_len(n)) {
    if (is.na(value[[i]])) {
      next
    }
    if (i == 1L || is.na(value[[i - 1L]]) || value[[i]] != value[[i - 1L]]) {
      last <- last + 1L
    }
    run[[i]] <- last
  }
  if (last == 0L) {
    return(list(
      labels = labels,
      segments = segments,
      clusters = empty_clusters(),
      right = -Inf
    ))
  }

  pad <- rep_len(style$cluster_padding, 2L)
  # a box is as tall as the text plus `pad`, but within its row, or the boxes
  # of neighboring rows would touch
  half_height <- max(
    min(style$label_font_size / 2 + pad[[2L]], style$scale - 2),
    0
  )
  # a leader line ends at the box, or 0.4 arc radius from the label as before
  lead <- min(pad[[1L]], 0.4 * style$arc_radius)
  at <- match(nodes$name, labels$name)
  widths <- label_width_px(
    labels$label[at],
    style$label_font_family,
    style$label_font_size
  )

  boxes <- vector("list", last)
  for (k in seq_len(last)) {
    rows <- which(run == k)
    x <- max(labels$x[at[rows]])
    labels$x[at[rows]] <- x
    leader <- segments$layer == "leader" & segments$from %in% nodes$name[rows]
    segments$xend[leader] <- x - lead
    boxes[[k]] <- data.frame(
      id = k,
      cluster = value[[rows[[1L]]]],
      run = NA_integer_,
      node = nodes$name[[rows[[1L]]]],
      xmin = x - pad[[1L]],
      xmax = x + label_width_pad * max(widths[rows]) + pad[[1L]],
      ymin = min(nodes$y[rows]) - half_height,
      ymax = max(nodes$y[rows]) + half_height,
      size = length(rows),
      title = FALSE,
      title_x = NA_real_,
      title_y = NA_real_,
      stringsAsFactors = FALSE
    )
  }
  clusters <- do.call(rbind, boxes)
  clusters$run <- stats::ave(clusters$id, clusters$cluster, FUN = seq_along)
  # the title goes to the biggest box of the cluster, the first if equal
  for (value_k in unique(clusters$cluster)) {
    of <- which(clusters$cluster == value_k)
    clusters$title[of[which.max(clusters$size[of])]] <- TRUE
  }
  right <- max(clusters$xmax)
  if (style$cluster_title) {
    shown <- which(clusters$title)
    clusters$title_x[shown] <- clusters$xmax[shown] + style$cluster_title_gap
    clusters$title_y[shown] <- (clusters$ymin[shown] + clusters$ymax[shown]) / 2
    title_end <- clusters$title_x[shown] +
      label_width_pad *
        label_width_px(
          clusters$cluster[shown],
          style$cluster_title_font_family,
          style$cluster_title_font_size,
          style$cluster_title_font_face
        )
    right <- max(right, title_end)
  }
  clusters$size <- NULL

  paths <- lapply(seq_len(nrow(clusters)), function(i) {
    outline <- rounded_rect(
      clusters$xmin[[i]],
      clusters$xmax[[i]],
      clusters$ymin[[i]],
      clusters$ymax[[i]],
      style$cluster_radius
    )
    data.frame(
      id = clusters$id[[i]],
      x = outline$x,
      y = outline$y,
      order = seq_len(nrow(outline))
    )
  })
  rownames(clusters) <- NULL
  list(
    labels = labels,
    segments = segments,
    clusters = list(clusters = clusters, paths = do.call(rbind, paths)),
    right = right
  )
}

#' The color of each cluster's title
#'
#' `cluster_title_font_color` of [style_metro()] is one color, or the name of
#' a node column: then the title has the color of the value of that column at
#' the first node of its box (the cluster's largest run), from `palette`
#' assigned over all the nodes, independently of `node_color`. When
#' `node_color` is the same column, nodes and titles are colored alike. A node
#' column named like a color is taken as the column.
#'
#' @param clusters The layout's `clusters`, the rows to color.
#' @param nodes The layout's `nodes`.
#' @param color The `cluster_title_font_color`.
#' @param palette As for [resolve_node_color()].
#' @return One color per row of `clusters`.
#' @keywords internal
resolve_cluster_title_color <- function(clusters, nodes, color, palette) {
  if (color %in% names(nodes)) {
    colors <- resolve_value_palette(nodes[[color]], palette)$colors
    return(colors[match(clusters$node, nodes$name)])
  }
  if (!is_valid_color(color)) {
    stop(
      sprintf(
        "`cluster_title_font_color` ('%s') is not a node column name or a valid color.",
        color
      ),
      call. = FALSE
    )
  }
  rep(color, nrow(clusters))
}
