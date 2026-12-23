---
name: ggtargets
description: Draw targets pipelines (or any DAG edge list) as metro-style ggplot2 diagrams with the ggtargets R package. Use when the user wants to visualize a targets pipeline, plot a dependency graph / DAG in R, color or shape nodes, collapse or cluster stages, or save such a plot.
---

# ggtargets

`ggtargets` draws a `targets` pipeline, or any directed acyclic graph (DAG) given as an edge list, as a "metro-style" diagram: round nodes, thick colored lines with rounded bends, labels to the right. The result is an ordinary `ggplot` object, so `+ labs()`, `+ theme()` and `ggsave()`-style tools apply (with the sizing caveats below). `targets` is only a suggested dependency: it is needed for `tar_*()` functions, not for plotting an edge list.

## Pick the entry point

| You have | Use |
|---|---|
| A `targets` pipeline (`_targets.R` in the working directory) | `tar_ggplot()` |
| Any DAG as an edge list | `ggplot_dag(as_dag(edges, nodes = nodes))` |
| A pipeline you want to edit before plotting | `tar_dag()` -> (`dag_collapse()`) -> `ggplot_dag()` |

## Quick start

```r
library(ggtargets)

# a targets pipeline (run from the project root)
tar_ggplot()
tar_ggplot(node_color = "status", palette = targets_status_colors())

# any DAG: `from`/`to` columns, plus optional node attributes
edges <- data.frame(from = c("a", "a", "b"), to = c("b", "c", "c"))
nodes <- data.frame(name = c("a", "b", "c"), role = c("in", "mid", "out"))
ggplot_dag(as_dag(edges, nodes = nodes), node_color = "role")
```

- `tar_ggplot()` runs `_targets.R` from the *current* directory. For a pipeline elsewhere use `withr::with_dir("path/to/project", tar_ggplot())`; `script =`/`store =` alone are not enough when the pipeline uses relative paths.
- To drop targets, pass `names =`, `allow =` or `exclude =` (tidyselect helpers work); they go to `targets::tar_network()`. Imported functions and objects are left out unless `targets_only = FALSE`.
- `as_dag(edges)` needs `from` and `to` columns; other edge columns are kept as edge attributes. `nodes` needs a `name` column, and nodes appear in the order given (then any more implied by `edges`). Order is never re-sorted, and layout follows it deterministically.

## Customizing

All of these are arguments of `tar_ggplot()` and `ggplot_dag()`:

| Argument | Values |
|---|---|
| `node_color` | `NULL` (each node its own color), a node column name (one color per distinct value, with a legend), or a single color |
| `palette` | a `function(n)` (default `metro_palette`), an unnamed color vector, or a named vector matched by value, e.g. `targets_status_colors()` |
| `edge_color` | `"source"` (default), `"target"`, or a single color |
| `node_shape`, `shapes` | `node_shape`: `NULL` (follows a `type` column if present), a node column, or one shape. Shapes: `"circle"`, `"square"`, `"diamond"`, `"triangle"`, `"triangle_down"`. `shapes`: named vector value -> shape; default `targets_node_shapes()` |
| `node_size`, `edge_width` | name of a numeric node / edge column (e.g. `"n"` after collapsing, or `"seconds"`, `"bytes"`). Ranges are set in `style_metro(node_size_range, edge_width_range)`. No size legend |
| `style` | `style_metro(...)`: `scale`, `node_radius`, `node_stroke`, `edge_stroke_width`, `label_font_*`, `arc_radius`, `cluster_*` and more |
| `cluster_by` | node column: its nodes sit together in a rounded box with the value as title (all nodes kept) |
| `collapse_by` (`tar_ggplot()`) | node column: nodes sharing a value merge into one (`"ingest (4)"`); same as `dag_collapse(dag, by)` |
| `fixed_size`, `zoom` | fixed panel size (default) and a size multiplier |

```r
ggplot_dag(dag, node_color = "role", node_shape = "role",
           shapes = c("diamond", "circle", "triangle"))
ggplot_dag(dag, style = style_metro(node_radius = 9, scale = 12))
ggplot_dag(dag, cluster_by = "stage",
           style = style_metro(cluster_fill = "lightyellow", cluster_title_font_color = "stage"),
           node_color = "stage")
```

## Pipeline stages

`targets` has no tag field, but it has a free-form `description`, which is the key to grouping a pipeline by stage. Set it per target or for a block:

```r
# _targets.R
library(targets)
tar_option_set(description = "ingest")
ingest <- list(tar_target(raw, read_data()), tar_target(clean, tidy(raw)))
tar_option_set(description = "model")
model <- list(tar_target(fit, fit_model(clean)))
tar_option_set(description = character(0))  # end the block
c(ingest, model)
```

```r
tar_ggplot(collapse_by = "description", node_size = "n", edge_width = "n")  # one node per stage
tar_ggplot(cluster_by = "description")                                      # every target, boxed by stage
```

`tar_dag()` returns the node columns `type`, `status`, `description`, `seconds`, `bytes`, `branches`, and any of them can be `cluster_by`/`collapse_by`. `cluster_by` and `collapse_by` combine (the column must exist in the collapsed graph).

## Saving and sizing

The panel has an absolute size (`zoom` px per data unit), so a bigger graph gives a bigger plot, not smaller nodes. Therefore:

- Save with `ggsave_dag("plot.png", p)` (`scale =` raises resolution, not physical size). Get the size with `dag_size(p)` (inches, includes legend), e.g. for knitr `fig.width`/`fig.height`.
- Do not add a *complete* theme (`+ theme_void()`, `+ theme_minimal()`): it replaces the panel size and turns fixed sizing off. Add individual `theme()` settings instead.
- A big graph is clipped in a small RStudio Plots pane: lower `zoom` or save it.

## Rules that cause errors

- Node columns `row`, `col`, `x`, `y` and `color_index` are reserved; `as_dag()` stops on them.
- Node names cannot be `NA`, empty, or contain `|` or a carriage return. The graph must be acyclic (the error names a cycle).
- `dag_collapse()` can create a cycle (`a -> b -> c` with `a`, `c` in one group): that is an error naming the groups and edges. Nodes with `NA`/`""` in the `by` column stay on their own, and a group can't be named like such a node.
- Palettes are never recycled: an unnamed palette shorter than the number of nodes/values is an error; a named palette leaves unmatched values gray with a warning. `NA` values are gray with no warning or legend entry.
- `ggplot_dag(cluster_by =)` needs a `dag`. For a `dag_layout`, pass `cluster_by` to `dag_layout()` instead.
- A `type` column changes shapes only for the values `shapes` names; others stay circles silently.
- `as_dag()` on a `list(vertices, edges)` (the `tar_dag()` path) keeps only `type`, `status`, `description`, `seconds`, `bytes`, `branches`. For other node metadata use an edge-list data frame plus `nodes =`, or add a column to `tar_dag()$nodes`.
- `zoom` is ignored with a warning when `fixed_size = FALSE`.

## Layout as data (advanced)

The pipeline has three plain-function stages, each usable alone: `as_dag()`/`tar_dag()` -> `dag_layout(dag, style, cluster_by)` -> `dag_layers(layout, ...)` + `dag_theme()`. `ggplot_dag(x)` is `ggplot() + dag_layers(layout) + dag_theme()` plus the fixed panel size. `dag_layout()` returns data frames (`nodes`, `segments`, `arcs`, `labels`, `clusters`, `cluster_paths`, `edge_paths`, `edges`) and a `viewbox`, and can be inspected or reused: plot one layout several ways without laying it out again. Coordinates are in SVG space (y grows down; `dag_theme()` reverses the y scale).

## More

Help pages: `?tar_ggplot`, `?ggplot_dag`, `?as_dag`, `?dag_collapse`, `?dag_layout`, `?style_metro`. Website with articles (Colors, Collapsing, Clustering, Gallery, ggplot2 integration): <https://royfrancis.github.io/ggtargets>.
