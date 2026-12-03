Here’s a prototype you can try; I haven’t applied it. It passes the full-graph layout into `process_ym()`, matches coordinates by vertex name, and disables per-subgraph rescaling so shared nodes retain their positions.

In `3_build_graph_and_metrics.R`, after `res_g` is created:

```r
full_layout <- res_g[[1]][, c("name", "x", "y")]
```

Pass it into the `rxExec()` call:

```r
results <- rxExec(
  FUN = process_ym,
  ym = rxElemArg(unique_ym),
  year_month = year_month,
  g = g,
  full_layout = full_layout,
  pal = pal,
  ds_Graphs = ds_Graphs,
  sql_server_available = sql_server_available,
  # ...
)
```

In `process_ym in 0_functions.R`, add `full_layout` to the arguments:

```r
  g,
  full_layout,
  pal,
```

Replace the layout-computation branches with:

```r
layout_rows <- match(vertex_names, full_layout$name)
if (anyNA(layout_rows)) {
  stop("Full-graph layout is missing coordinates for subgraph vertices.")
}

coords <- as.matrix(
  full_layout[layout_rows, c("x", "y"), drop = FALSE]
)
if (any(!is.finite(coords))) {
  stop("Full-graph layout contains non-finite coordinates.")
}

pad_bounds <- function(values) {
  bounds <- range(values)
  padding <- max(diff(bounds) * 0.05, 0.1)
  bounds + c(-padding, padding)
}

xlim <- pad_bounds(full_layout$x)
ylim <- pad_bounds(full_layout$y)
```

Then set fixed bounds on the graph plot and use the same coordinates for the label overlay:

```r
plot.igraph(
  sub_g,
  layout = coords,
  rescale = FALSE,
  xlim = xlim,
  ylim = ylim,
  main = main_title,
  vertex.size = vsize,
  vertex.label = NA,
  edge.arrow.size = 0.3,
  vertex.color = vcol
)

graphics::text(
  x = coords[top_indices, 1],
  y = coords[top_indices, 2],
  labels = vertex_names[top_indices],
  cex = 0.9,
  col = vcol[top_indices],
  font = 2
)
```

The fixed bounds are important: without them, subgraphs can still appear shifted or scaled differently even when they use the same coordinates.