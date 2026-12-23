# cluster_by: boxes around the labels of the nodes that share a value of a
# node column. The layout is tested as data (boxes, labels, view box), the
# drawing through the layers and the plot as built.

# a -> b -> c -> d -> e, with the stages X, Y, X, Y, X: no way to put the
# nodes of a stage together, so each stage is in several boxes
alternating_dag <- function() {
  as_dag(
    data.frame(from = c("a", "b", "c", "d"), to = c("b", "c", "d", "e")),
    nodes = data.frame(
      name = c("a", "b", "c", "d", "e"),
      g = c("X", "Y", "X", "Y", "X"),
      stringsAsFactors = FALSE
    )
  )
}

geoms_of <- function(layers) {
  vapply(
    layers,
    function(l) if (inherits(l, "Layer")) class(l$geom)[1] else class(l)[1],
    character(1)
  )
}

test_that("cluster_by = NULL changes nothing, and the layout has no boxes", {
  d <- stage_dag()
  lay <- dag_layout(d)
  expect_identical(nrow(lay$clusters), 0L)
  expect_identical(nrow(lay$cluster_paths), 0L)
  expect_identical(lay$nodes$name, metro_order(d$nodes$name, d$edges))
  expect_false("GeomPolygon" %in% geoms_of(dag_layers(lay)))
  expect_identical(
    sum(geoms_of(dag_layers(lay)) == "GeomText"),
    1L
  )
  # the boxes and the titles are two layers more, and nothing else is
  boxed <- dag_layout(d, cluster_by = "stage")
  expect_identical(
    length(dag_layers(boxed)),
    length(dag_layers(lay)) + 2L
  )
})

test_that("a cluster gets one box around its labels, and the nodes are in rows together", {
  lay <- dag_layout(stage_dag(), cluster_by = "stage")
  cl <- lay$clusters
  expect_identical(cl$cluster, c("data", "model", "report"))
  expect_identical(cl$run, rep(1L, 3))
  expect_identical(cl$node, c("raw", "fit", "report"))
  expect_true(all(cl$title))
  # the rows of each stage are consecutive
  rows <- split(lay$nodes$row, lay$nodes$stage)
  expect_true(all(vapply(rows, function(r) all(diff(sort(r)) == 1L), logical(1))))
  # every label is in its box, left of the right edge; each box is taller
  # than its rows
  for (i in seq_len(nrow(cl))) {
    members <- lay$nodes$stage == cl$cluster[[i]]
    labels <- lay$labels[match(lay$nodes$name[members], lay$labels$name), ]
    expect_true(all(labels$x > cl$xmin[[i]]))
    expect_true(all(labels$x < cl$xmax[[i]]))
    expect_true(all(labels$y > cl$ymin[[i]] & labels$y < cl$ymax[[i]]))
  }
})

test_that("the labels of a box are lined up, with their leader lines extended", {
  base <- dag_layout(stage_dag())
  lay <- dag_layout(stage_dag(), cluster_by = "stage")
  # in the model box (fit, fit2, eval) they share the right-most label x
  members <- lay$nodes$stage == "model"
  xs <- lay$labels$x[match(lay$nodes$name[members], lay$labels$name)]
  expect_length(unique(xs), 1L)
  expect_identical(xs[[1L]], max(base$labels$x[match(lay$nodes$name[members], base$labels$name)]))
  # a leader ends at its box (or 0.4 arc radius before the label), never
  # inside the label, and never shorter than it was
  leader <- lay$segments[lay$segments$layer == "leader", ]
  leader <- leader[match(lay$nodes$name, leader$from), ]
  label_x <- lay$labels$x[match(lay$nodes$name, lay$labels$name)]
  expect_true(all(leader$xend <= label_x))
  old <- base$segments[base$segments$layer == "leader", ]
  old <- old[match(lay$nodes$name, old$from), ]
  expect_true(all(leader$xend >= old$xend))
})

test_that("nothing but labels is under a box", {
  withr::local_seed(3)
  ran <- 0L
  for (i in 1:15) {
    n <- sample(6:20, 1)
    nm <- paste0("n", seq_len(n))
    edges <- do.call(
      rbind,
      lapply(2:n, function(j) {
        k <- sample(seq_len(j - 1), min(j - 1, sample(1:3, 1)))
        data.frame(from = nm[k], to = nm[j])
      })
    )
    d <- as_dag(
      edges,
      nodes = data.frame(
        name = nm,
        g = sample(c("A", "B", "C", NA), n, replace = TRUE),
        stringsAsFactors = FALSE
      )
    )
    lay <- dag_layout(d, cluster_by = "g")
    cl <- lay$clusters
    if (nrow(cl) == 0L) {
      next
    }
    ran <- ran + 1L
    seg <- lay$segments[lay$segments$layer != "leader", ]
    pts <- rbind(
      data.frame(x = lay$nodes$x, y = lay$nodes$y),
      data.frame(x = seg$x, y = seg$y),
      data.frame(x = seg$xend, y = seg$yend),
      lay$arcs[c("x", "y")],
      lay$edge_paths[c("x", "y")]
    )
    under <- vapply(
      seq_len(nrow(pts)),
      function(k) {
        any(
          pts$x[[k]] > cl$xmin & pts$x[[k]] < cl$xmax &
            pts$y[[k]] > cl$ymin & pts$y[[k]] < cl$ymax
        )
      },
      logical(1)
    )
    expect_false(any(under))
    # no line crosses a box either, even with both its ends outside it (the
    # lines are all horizontal or vertical, so this is their bounding box)
    crosses <- vapply(
      seq_len(nrow(seg)),
      function(k) {
        any(
          pmax(min(seg$x[[k]], seg$xend[[k]]), cl$xmin) <
            pmin(max(seg$x[[k]], seg$xend[[k]]), cl$xmax) &
            pmax(min(seg$y[[k]], seg$yend[[k]]), cl$ymin) <
              pmin(max(seg$y[[k]], seg$yend[[k]]), cl$ymax)
        )
      },
      logical(1)
    )
    expect_false(any(crosses))
    # the boxes are inside the view box, and don't overlap
    vb <- lay$viewbox
    expect_true(all(cl$xmin >= vb$left & cl$xmax <= vb$right))
    expect_true(all(cl$ymin >= vb$top & cl$ymax <= vb$bottom))
    ord <- cl[order(cl$ymin), ]
    expect_true(all(ord$ymax[-nrow(ord)] <= ord$ymin[-1L]))
    # one title for each cluster
    expect_identical(sum(cl$title), length(unique(cl$cluster)))
    # the rows are still a topological order
    expect_true(all(
      lay$nodes$row[match(d$edges$from, lay$nodes$name)] <
        lay$nodes$row[match(d$edges$to, lay$nodes$name)]
    ))
  }
  # the test has to have had cases to check
  expect_gt(ran, 0L)
})

test_that("a cluster that can't be together has a box for each run, and one title", {
  lay <- dag_layout(alternating_dag(), cluster_by = "g")
  cl <- lay$clusters
  expect_identical(cl$cluster, c("X", "Y", "X", "Y", "X"))
  expect_identical(cl$run, c(1L, 1L, 2L, 2L, 3L))
  expect_identical(sum(cl$title), 2L)
  # the title goes to the first of equal boxes
  expect_identical(cl$title, c(TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_true(all(is.na(cl$title_x[!cl$title])))
})

test_that("the title goes to the largest box of a cluster, not the first", {
  # a -> b -> c -> d, in the stages X, Y, X, X: X is in two boxes, a alone and
  # c with d, and the title is with the two
  d <- as_dag(
    data.frame(from = c("a", "b", "c"), to = c("b", "c", "d")),
    nodes = data.frame(name = c("a", "b", "c", "d"), g = c("X", "Y", "X", "X"))
  )
  cl <- dag_layout(d, cluster_by = "g")$clusters
  expect_identical(cl$cluster, c("X", "Y", "X"))
  expect_identical(cl$node, c("a", "b", "c"))
  expect_identical(cl$title, c(FALSE, TRUE, TRUE))
})

test_that("a node with no value, or an empty one, is in no cluster", {
  d <- stage_dag()
  d$nodes$stage[d$nodes$name == "raw"] <- NA
  d$nodes$stage[d$nodes$name == "report"] <- ""
  lay <- dag_layout(d, cluster_by = "stage")
  expect_identical(sort(lay$clusters$cluster), c("data", "model"))
  # a column of nothing but those: no boxes, and the default order
  d$nodes$stage <- NA_character_
  lay <- dag_layout(d, cluster_by = "stage")
  expect_identical(nrow(lay$clusters), 0L)
  expect_identical(lay$nodes$name, dag_layout(d)$nodes$name)
})

test_that("the view box has room for the boxes and titles", {
  d <- stage_dag()
  lay <- dag_layout(d, cluster_by = "stage")
  expect_gte(lay$viewbox$right, max(lay$clusters$xmax) + lay$style$scale)
  expect_gte(
    lay$viewbox$right,
    max(lay$clusters$title_x, na.rm = TRUE) + lay$style$scale
  )
  # a whole number of pixels wide, as without clusters
  expect_identical(lay$viewbox$width, round(lay$viewbox$width))
  # without titles, less room is needed
  quiet <- dag_layout(d, style_metro(cluster_title = FALSE), cluster_by = "stage")
  expect_lt(quiet$viewbox$right, lay$viewbox$right)
  expect_true(all(is.na(quiet$clusters$title_x)))
  # dagviz's minimal_width still leaves room for them
  wide <- dag_layout(d, style_metro(minimal_width = 20), cluster_by = "stage")
  expect_gte(wide$viewbox$right, max(wide$clusters$title_x, na.rm = TRUE))
  expect_gt(
    wide$viewbox$right,
    dag_layout(d, style_metro(minimal_width = 20))$viewbox$right
  )
  expect_identical(wide$viewbox$width, wide$viewbox$right - wide$viewbox$left)
})

test_that("cluster_paths are rounded rectangles, closed once around", {
  lay <- dag_layout(stage_dag(), cluster_by = "stage")
  paths <- lay$cluster_paths
  expect_setequal(unique(paths$id), lay$clusters$id)
  one <- paths[paths$id == 1L, ]
  cl <- lay$clusters[1L, ]
  expect_equal(range(one$x), c(cl$xmin, cl$xmax))
  expect_equal(range(one$y), c(cl$ymin, cl$ymax))
  expect_identical(one$order, seq_len(nrow(one)))
  # the corners are cut: no point at a corner of the rectangle
  expect_false(any(one$x == cl$xmin & one$y == cl$ymin))

  square <- dag_layout(
    stage_dag(),
    style_metro(cluster_radius = 0),
    cluster_by = "stage"
  )$cluster_paths
  expect_identical(nrow(square[square$id == 1L, ]), 4L)
})

test_that("rounded_rect() keeps its radius within the rectangle", {
  r <- rounded_rect(0, 10, 0, 4, radius = 100)
  # half the height at most: the rectangle's x range is still all there
  expect_equal(range(r$x), c(0, 10))
  expect_equal(range(r$y), c(0, 4))
  expect_identical(nrow(rounded_rect(0, 10, 0, 4, radius = 0)), 4L)
})

test_that("a box is drawn under everything, and adds no legend", {
  lay <- dag_layout(stage_dag(), cluster_by = "stage")
  layers <- dag_layers(lay)
  geoms <- geoms_of(layers)
  expect_identical(which(geoms == "GeomPolygon"), 1L)
  # the titles are a second text layer, after the labels
  text <- which(geoms == "GeomText")
  expect_length(text, 2L)
  expect_gt(text[[2L]], text[[1L]])
  expect_length(which(geoms == "GeomPoint"), 1L)
  # the same legends as without boxes (here the one for `type`'s shapes)
  expect_length(legends_of(ggplot_dag(stage_dag())), 1L)
  expect_length(legends_of(ggplot_dag(stage_dag(), cluster_by = "stage")), 1L)
})

test_that("the box takes its look from style_metro()", {
  lay <- dag_layout(
    stage_dag(),
    style_metro(
      cluster_fill = "tomato",
      cluster_stroke = "navy",
      cluster_stroke_width = 3,
      cluster_linetype = "dashed",
      cluster_alpha = 0.5
    ),
    cluster_by = "stage"
  )
  layer <- dag_layers(lay, zoom = 2)[[1L]]
  expect_identical(layer$aes_params$fill, "tomato")
  expect_identical(layer$aes_params$colour, "navy")
  expect_identical(layer$aes_params$linetype, "dashed")
  expect_identical(layer$aes_params$alpha, 0.5)
  # in pixels, so `zoom` scales it
  expect_equal(layer$aes_params$linewidth, 3 * 2 / ggplot2::.pt)
  # a light grey fill, rounded, no border, by default
  def <- style_metro()
  expect_identical(def$cluster_fill, "grey92")
  expect_true(is.na(def$cluster_stroke))
  expect_gt(def$cluster_radius, 0)
})

test_that("titles can be turned off, restyled and colored by a column", {
  d <- stage_dag()
  built <- function(style, ...) {
    p <- ggplot_dag(d, style = style, cluster_by = "stage", ...)
    geoms <- geoms_of(p$layers)
    list(
      p = p,
      geoms = geoms,
      data = ggplot2::ggplot_build(p)$data
    )
  }
  off <- built(style_metro(cluster_title = FALSE))
  expect_identical(sum(off$geoms == "GeomText"), 1L)
  expect_identical(sum(off$geoms == "GeomPolygon"), 1L)

  on <- built(
    style_metro(
      cluster_title_font_face = "italic",
      cluster_title_font_size = 12,
      cluster_title_font_family = "serif",
      cluster_title_font_color = "red"
    )
  )
  titles <- on$data[[which(on$geoms == "GeomText")[[2L]]]]
  expect_identical(titles$label, c("data", "model", "report"))
  expect_identical(unique(titles$colour), "red")
  expect_identical(unique(titles$fontface), "italic")
  expect_identical(unique(titles$family), "serif")

  # a node column: the color the nodes of that column get
  by_col <- built(
    style_metro(cluster_title_font_color = "stage"),
    node_color = "stage"
  )
  titles <- by_col$data[[which(by_col$geoms == "GeomText")[[2L]]]]
  nodes <- by_col$data[[which(by_col$geoms == "GeomPoint")]]
  lay <- dag_layout(d, cluster_by = "stage")
  first <- match(lay$clusters$node, lay$nodes$name)
  expect_identical(as.character(titles$colour), as.character(nodes$fill[first]))
  expect_length(unique(titles$colour), 3L)
})

test_that("cluster_title_font_color follows a palette", {
  d <- stage_dag()
  p <- ggplot_dag(
    d,
    style = style_metro(cluster_title_font_color = "stage"),
    # the default node colors need one for each node
    palette = c("red", "green", "blue", "orange", "purple", "black"),
    cluster_by = "stage"
  )
  geoms <- geoms_of(p$layers)
  titles <- ggplot2::ggplot_build(p)$data[[which(geoms == "GeomText")[[2L]]]]
  expect_identical(as.character(titles$colour), c("red", "green", "blue"))
})

test_that("a plot with boxes draws without warnings", {
  p <- ggplot_dag(
    stage_dag(),
    cluster_by = "stage",
    node_color = "stage",
    node_shape = "type",
    node_size = "seconds"
  )
  expect_no_warning(draw_plot(p))
  expect_no_warning(draw_plot(ggplot_dag(alternating_dag(), cluster_by = "g", zoom = 2)))
})

test_that("a hand-built layout without boxes draws as before", {
  lay <- dag_layout(stage_dag())
  lay$clusters <- NULL
  lay$cluster_paths <- NULL
  expect_false("GeomPolygon" %in% geoms_of(dag_layers(lay)))
})

test_that("tar_ggplot(cluster_by =) lays out and boxes the pipeline", {
  testthat::local_mocked_bindings(tar_dag = function(...) stage_dag())
  p <- tar_ggplot(cluster_by = "stage")
  ref <- ggplot_dag(stage_dag(), cluster_by = "stage")
  expect_identical(
    ggplot2::ggplot_build(p)$data,
    ggplot2::ggplot_build(ref)$data
  )
  # all six targets stay, unlike with collapse_by
  geoms <- geoms_of(p$layers)
  expect_identical(
    nrow(ggplot2::ggplot_build(p)$data[[which(geoms == "GeomPoint")]]),
    6L
  )
  expect_error(tar_ggplot(cluster_by = "nope"), "not a node column")
})

test_that("cluster_by works on a collapsed pipeline", {
  testthat::local_mocked_bindings(tar_dag = function(...) stage_dag())
  p <- tar_ggplot(collapse_by = "stage", cluster_by = "type")
  geoms <- geoms_of(p$layers)
  expect_true("GeomPolygon" %in% geoms)
  expect_identical(
    nrow(ggplot2::ggplot_build(p)$data[[which(geoms == "GeomPoint")]]),
    3L
  )
})

test_that("the title is in the font of the labels unless told otherwise", {
  s <- style_metro(
    label_font_family = "serif",
    label_font_size = 20,
    label_font_color = "navy"
  )
  expect_identical(s$cluster_title_font_family, "serif")
  expect_identical(s$cluster_title_font_size, 20)
  expect_identical(s$cluster_title_font_color, "navy")
  expect_identical(s$cluster_title_font_face, "bold")
  own <- style_metro(
    cluster_title_font_family = "mono",
    cluster_title_font_size = 9,
    cluster_title_font_color = "red"
  )
  expect_identical(own$cluster_title_font_family, "mono")
  expect_identical(own$cluster_title_font_size, 9)
  expect_identical(own$cluster_title_font_color, "red")
})

test_that("cluster_padding is the space between a box and its labels", {
  d <- stage_dag()
  # the data box has two rows, the report box one
  heights <- function(style) {
    cl <- dag_layout(d, style, cluster_by = "stage")$clusters
    cl$ymax - cl$ymin
  }
  lay <- dag_layout(d, style_metro(cluster_padding = 3), cluster_by = "stage")
  cl <- lay$clusters
  x <- vapply(
    cl$cluster,
    function(g) {
      lay$labels$x[match(lay$nodes$name[lay$nodes$stage == g][[1L]], lay$labels$name)]
    },
    numeric(1)
  )
  expect_equal(cl$xmin, x - 3, ignore_attr = TRUE)
  # one number is the horizontal and the vertical padding alike
  expect_equal(
    heights(style_metro(cluster_padding = 3, label_font_size = 10)),
    heights(style_metro(cluster_padding = c(3, 3), label_font_size = 10))
  )
  # the vertical padding adds to the text's height, up to the row (scale - 2)
  small <- function(pad) heights(style_metro(label_font_size = 10, cluster_padding = pad))
  expect_equal(small(c(5, 0)), c(30, 50, 10))
  expect_equal(small(c(5, 1)), c(32, 52, 12))
  # at most scale - 2 above and below, or the boxes of neighbors would touch
  expect_equal(small(c(5, 50)), c(36, 56, 16))
  # at the default font size the text is already that tall
  expect_equal(heights(style_metro(cluster_padding = c(5, 0))), heights(style_metro(cluster_padding = c(5, 6))))
})

test_that("a cluster column can be a factor or a number", {
  d <- stage_dag()
  d$nodes$f <- factor(d$nodes$stage)
  d$nodes$num <- c(1, 1, 2, 2, 3, 3)
  expect_identical(
    dag_layout(d, cluster_by = "f")$clusters$cluster,
    c("data", "model", "report")
  )
  expect_identical(
    dag_layout(d, cluster_by = "num")$clusters$cluster,
    c("1", "2", "3")
  )
})

test_that("the layout's cluster tables have the same columns with and without boxes", {
  d <- stage_dag()
  none <- dag_layout(d)
  some <- dag_layout(d, cluster_by = "stage")
  expect_identical(
    vapply(none$clusters, function(x) class(x)[[1L]], character(1)),
    vapply(some$clusters, function(x) class(x)[[1L]], character(1))
  )
  expect_identical(
    vapply(none$cluster_paths, function(x) class(x)[[1L]], character(1)),
    vapply(some$cluster_paths, function(x) class(x)[[1L]], character(1))
  )
})

test_that("every cluster is one box whenever the graph of the clusters has no cycle", {
  withr::local_seed(21)
  whole <- 0L
  for (i in 1:60) {
    n <- sample(5:25, 1)
    nm <- paste0("n", seq_len(n))
    edges <- do.call(
      rbind,
      lapply(2:n, function(j) {
        k <- sample(seq_len(j - 1), min(j - 1, sample(1:2, 1)))
        data.frame(from = nm[k], to = nm[j])
      })
    )
    g <- sample(c("A", "B", "C", NA), n, replace = TRUE)
    d <- as_dag(edges, nodes = data.frame(name = nm, g = g, stringsAsFactors = FALSE))
    # the graph of the clusters, a node in no cluster being one of its own
    key <- ifelse(is.na(g), paste0("n_", nm), paste0("g_", g))
    from <- key[match(edges$from, nm)]
    to <- key[match(edges$to, nm)]
    pairs <- unique(data.frame(from = from[from != to], to = to[from != to]))
    lay <- dag_layout(d, cluster_by = "g")
    if (is.null(find_cycle(unique(key), pairs))) {
      whole <- whole + 1L
      expect_identical(
        sort(lay$clusters$cluster),
        sort(unique(g[!is.na(g)]))
      )
    }
  }
  # the test has to have had cases to check
  expect_gt(whole, 0L)
})

test_that("a stage fed from a stage placed later is still one box", {
  d <- as_dag(
    data.frame(from = c("a1", "b1"), to = c("a2", "a2")),
    nodes = data.frame(name = c("a1", "b1", "a2"), g = c("A", "B", "A"))
  )
  lay <- dag_layout(d, cluster_by = "g")
  expect_identical(lay$clusters$cluster, c("B", "A"))
  expect_identical(lay$clusters$run, c(1L, 1L))
})
