process_ym <- function(
  ym,
  year_month,
  g,
  full_layout = full_layout,
  pal,
  ds_Graphs,
  sql_server_available
) {
  library(dplyr)
  library(stringr)
  library(tidytext)
  library(lubridate)
  library(igraph)
  library(wordcloud)
  library(sna)
  library(network)
  library(RColorBrewer)
  library(tidyr)

  sentiment_cols <- c(
    anticipation = "#00BCD4",
    fear = "#009688",
    trust = "#3F51B5",
    joy = "#afaf4c",
    anger = "#cf146b",
    sadness = "#2196F3",
    surprise = "#9C27B0",
    disgust = "#f76156",
    positive = "#3f7206",
    negative = "#B71C1C"
  )
  # date preparation - build the sub graphs
  eids <- which(year_month == ym)
  if (length(eids) == 0) {
    return(NULL)
  }
  nrc <- get_sentiments("nrc")
  sub_g <- igraph::subgraph.edges(g, eids, delete.vertices = TRUE)
  sub_net <- asNetwork(sub_g)
  bsn_ideg <- sna::degree(sub_net, cmode = "indegree")
  bsn_odeg <- sna::degree(sub_net, cmode = "outdegree")
  total_degree <- bsn_ideg + bsn_odeg
  top_indices <- order(total_degree, decreasing = TRUE)[seq_len(min(
    20L,
    length(total_degree)
  ))]
  vertex_names <- igraph::V(sub_g)$name
  if (is.null(vertex_names)) {
    vertex_names <- as.character(seq_len(igraph::vcount(sub_g)))
  }

  # Extract edge-level posts, attach community membership from the graph obj
  nodes <- igraph::as_data_frame(sub_g, what = "vertices")
  edges <- igraph::as_data_frame(sub_g, what = "edges")

  posts <- data.frame(
    name = edges$from,
    text = edges$text,
    created_at = lubridate::ymd(edges$created_at),
    document = seq_len(nrow(edges))
  ) |>
    merge(nodes[, c("name", "community")], by = "name", all.x = TRUE)

  tidy_posts <- build_tidy_posts(posts)

  sentiment_analysis <- tidy_posts |>
    inner_join(nrc, by = "word", relationship = "many-to-many")

  sentiment_summary <- sentiment_analysis |>
    count(sentiment, sort = TRUE)
  # Adding potential to colour the word cloud by sentiment, but not used in the current implementation
  sentiment_words <- sentiment_analysis |>
    filter(
      sentiment %in%
        c(
          "anticipation",
          "fear",
          "trust",
          "joy",
          "anger",
          "sadness",
          "surprise",
          "disgust"
        )
    ) |>
    count(word, sentiment, sort = TRUE) |>
    dplyr::group_by(word) |>
    dplyr::slice_max(n, n = 1, with_ties = FALSE) |>
    dplyr::ungroup()

  counts <- sentiment_summary$n
  names(counts) <- sentiment_summary$sentiment
  counts <- counts[order(counts)]
  global_freq <- tidy_posts |>
    count(word, sort = TRUE)
  # adding sentiment to the word cloud data frame for potential future use
  wc_words <- dplyr::left_join(
    global_freq,
    sentiment_words[, c("word", "sentiment")],
    by = "word"
  )
  wc_words$colour <- ifelse(
    is.na(wc_words$sentiment),
    "grey70",
    sentiment_cols[wc_words$sentiment]
  )
  make_wordcloud_base <- function(freq_df) {
    wordcloud(
      words = freq_df$word,
      freq = freq_df$n,
      max.words = 50,
      random.order = FALSE,
      rot.per = 0.35,
      #colors = RColorBrewer::brewer.pal(8, "Dark2")
      colors = wc_words$colour
    )
  }
  grid_matrix <- matrix(
    c(1, 1, 2, 3, 1, 1, 4, 4, 1, 1, 5, 5),
    nrow = 3,
    byrow = TRUE
  )
  net_size <- vcount(sub_g)
  cat(
    "Created subgraph for",
    ym,
    "with",
    net_size,
    "nodes and",
    ecount(sub_g),
    "edges\n"
  )
  main_title <- paste0(
    "Sub Graph for ",
    ym,
    " with ",
    net_size,
    " nodes and ",
    ecount(sub_g),
    " edges\n"
  )
  vsize <- if (!is.null(V(sub_g)$authority_score)) {
    V(sub_g)$authority_score * 10
  } else {
    rep(6, vcount(sub_g))
  }
  vcol <- vertexColours(sub_g)
  out_file <- paste0("images/SubGraph_", ym, ".svg")
  svg(out_file, width = 20, height = 12)
  layout(grid_matrix)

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
    padding <- max(diff(bounds) * 0.02, 0.1)
    bounds + c(-padding, padding)
  }

  xlim <- pad_bounds(full_layout$x)
  ylim <- pad_bounds(full_layout$y)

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
    x = coords[top_indices, 1] - 5,
    y = coords[top_indices, 2] - 20,
    labels = vertex_names[top_indices],
    cex = 0.9,
    col = vcol[top_indices],
    font = 2,
    pos = 3
  )
  communities <- igraph::vertex_attr(sub_g, "community")
  if (!is.null(communities)) {
    community_labels <- as.character(communities)
    first_in_community <- !duplicated(community_labels)
    community_cols <- stats::setNames(
      vcol[first_in_community],
      community_labels[first_in_community]
    )
    community_cols <- community_cols[order(as.numeric(names(community_cols)))]
    legend(
      "topright",
      legend = names(community_cols),
      col = community_cols,
      pch = 16,
      pt.cex = 1.2,
      bty = "n",
      title = "Community"
    )
  }

  # Plot 2 the sentiment barplot
  barplot(
    counts,
    horiz = TRUE,
    col = sentiment_cols[names(counts)],
    border = NA,
    main = "Sentiment Analysis Using NRC Lexicon",
    xlab = "Count",
    las = 1
  )

  # Plot 3 the word cloud
  make_wordcloud_base(global_freq) # row 2 col 2

  # Plot 4 the network metrics summary
  plot.new()

  text(
    0,
    1,
    labels = paste(
      "Accounts:",
      format(vcount(sub_g), big.mark = ","),
      "\n",
      "Reposts:",
      format(ecount(sub_g), big.mark = ","),
      "\n",
      "Communities:",
      length(unique(V(sub_g)$community)),
      "\n",
      "Largest Community:",
      sprintf("%.1f%%", max(prop.table(table(V(sub_g)$community))) * 100),
      "\n\n",
      "Most Active:\n",
      vertex_names[
        order(total_degree, decreasing = TRUE)[1]
      ]
    ),
    adj = c(0, 1),
    cex = 1.2
  )

  # Plot 5 Community Sizes
  comm_sizes <- sort(
    table(V(sub_g)$community),
    decreasing = TRUE
  )

  barplot(
    head(comm_sizes, 10),
    horiz = TRUE,
    col = community_cols[names(head(comm_sizes, 10))],
    las = 1,
    main = "Largest Communities",
    xlab = "Accounts"
  )
  dev.off()
  if (sql_server_available()) {
    # Each worker writes its own keys — no contention
    rxWriteObject(
      ds_Graphs,
      paste0("subgraph_igraph_", ym),
      sub_g,
      overwrite = TRUE
    )
    rxWriteObject(
      ds_Graphs,
      paste0("subgraph_statnet_", ym),
      sub_net,
      overwrite = TRUE
    )
  }
  list(ym = ym, sub_g = sub_g, sub_net = sub_net)
}
