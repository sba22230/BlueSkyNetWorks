process_Community <- function(
  entry,
  colour_selection
) {
  sub_g <- entry$graph
  layouts <- entry$layouts
  community_id <- entry$id

  if (!inherits(sub_g, "igraph")) {
    stop("sub_g must be an igraph community subgraph.", call. = FALSE)
  }
  if (length(colour_selection) == 0) {
    stop("colour_selection must contain at least one colour.", call. = FALSE)
  }
  net_size <- igraph::vcount(sub_g)
  if (net_size < 1) {
    stop("The community graph must contain at least one vertex.", call. = FALSE)
  }

  if (!is.list(layouts) || length(layouts) == 0) {
    stop(
      "No layouts were supplied for community ",
      community_id,
      ". Supply a named layout list or named coordinate matrices.",
      call. = FALSE
    )
  }
  if (is.null(names(layouts)) || any(!nzchar(names(layouts)))) {
    stop("Community layouts must be a named list.", call. = FALSE)
  }

  if (net_size > 2500) {
    selected_layout_name <- "drl_fast"
  } else if (net_size >= 1000) {
    selected_layout_name <- "nicely"
  } else {
    selected_layout_name <- "lgl"
  }

  coords <- layouts[[selected_layout_name]]
  if (is.null(coords)) {
    if (selected_layout_name == "drl") {
      coords <- igraph::layout_with_drl(
        sub_g,
        options = list(simmer.attraction = 0)
      )
    } else if (selected_layout_name == "nicely") {
      coords <- igraph::layout_nicely(sub_g, dim = 2)
    } else {
      weights <- igraph::edge_attr(sub_g, "weight")
      if (is.null(weights)) {
        weights <- rep(1, igraph::ecount(sub_g))
      }
      coords <- igraph::layout_with_fr(
        sub_g,
        dim = 2,
        niter = max(50, floor(net_size / 3)),
        start.temp = sqrt(net_size),
        weights = weights
      )
    }
  }

  coords <- as.matrix(coords)
  if (!is.numeric(coords)) {
    stop(
      "Layout '",
      selected_layout_name,
      "' must contain numeric coordinates.",
      call. = FALSE
    )
  }
  if (nrow(coords) != net_size || ncol(coords) != 2) {
    stop(
      "Layout '",
      selected_layout_name,
      "' is incompatible with the community graph: expected ",
      net_size,
      " rows and 2 columns, but got ",
      nrow(coords),
      " rows and ",
      ncol(coords),
      " columns.",
      call. = FALSE
    )
  }
  if (any(!is.finite(coords))) {
    stop(
      "Layout '",
      selected_layout_name,
      "' must contain only finite coordinates.",
      call. = FALSE
    )
  }

  bsn_ideg <- igraph::degree(sub_g, mode = "in")
  bsn_odeg <- igraph::degree(sub_g, mode = "out")
  vertex_names <- igraph::V(sub_g)$name
  if (is.null(vertex_names)) {
    vertex_names <- as.character(seq_len(net_size))
  }

  edges <- igraph::as_data_frame(sub_g, what = "edges")
  if ("text" %in% names(edges)) {
    edge_text <- as.character(edges$text)
  } else {
    edge_text <- rep(NA_character_, nrow(edges))
  }

  posts <- data.frame(
    text = edge_text,
    document = seq_len(nrow(edges)),
    stringsAsFactors = FALSE
  )

  tidy_posts <- data.frame(word = character(), document = integer())
  if (
    nrow(posts) > 0 &&
      any(nzchar(posts$text), na.rm = TRUE)
  ) {
    required_packages <- c("dplyr", "stringr", "tidytext")
    missing_packages <- required_packages[
      !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
    ]
    if (length(missing_packages) > 0) {
      stop(
        "Missing package(s) required for community text analysis: ",
        paste(missing_packages, collapse = ", "),
        call. = FALSE
      )
    }

    build_tidy_posts <- function(df) {
      custom_stops <- c(
        "speirgorm",
        "spéirgorm",
        "speirghorm",
        "spéirghorm",
        "ireland",
        "irish"
      )

      df |>
        dplyr::mutate(
          text = ifelse(is.na(text), "", text),
          text = stringr::str_to_lower(text),
          text = stringr::str_replace_all(
            text,
            "https?://\\S+|www\\.\\S+",
            " "
          ),
          text = stringr::str_replace_all(text, "[#@]", " "),
          text = stringr::str_replace_all(
            text,
            "&amp;|&lt;|&gt;",
            " "
          )
        ) |>
        dplyr::filter(!stringr::str_detect(text, "^RT")) |>
        tidytext::unnest_tokens(word, text, token = "words") |>
        dplyr::filter(
          !word %in% tidytext::stop_words$word,
          !word %in% stringr::str_remove_all(tidytext::stop_words$word, "'"),
          !word %in% custom_stops,
          nchar(word) > 1
        ) |>
        dplyr::mutate(document = as.integer(document))
    }

    tidy_posts <- build_tidy_posts(posts)
  }

  sentiment_summary <- data.frame(sentiment = character(), n = integer())
  if (nrow(tidy_posts) > 0) {
    nrc <- tidytext::get_sentiments("nrc")
    sentiment_analysis <- dplyr::inner_join(
      tidy_posts,
      nrc,
      by = "word",
      relationship = "many-to-many"
    )
    if (nrow(sentiment_analysis) > 0) {
      sentiment_summary <- sentiment_analysis |>
        dplyr::count(sentiment, sort = TRUE)
    }
  }

  global_freq <- if (nrow(tidy_posts) > 0) {
    dplyr::count(tidy_posts, word, sort = TRUE)
  } else {
    data.frame(word = character(), n = integer())
  }

  vsize <- igraph::vertex_attr(sub_g, "pagerank")
  if (is.null(vsize)) {
    vsize <- rep(6, net_size)
  } else {
    vsize <- as.numeric(vsize) + 1
  }

  kcore <- igraph::vertex_attr(sub_g, "kcore")
  if (is.null(kcore)) {
    vcol <- "steelblue"
  } else {
    kcore_index <- as.integer(kcore) + 1L
    kcore_index[is.na(kcore_index)] <- 1L
    kcore_index <- pmin(
      pmax(kcore_index, 1L),
      length(colour_selection)
    )
    vcol <- colour_selection[kcore_index]
  }

  out_dir <- "images"
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE)
  }
  out_file <- file.path(
    out_dir,
    paste0("Community_", community_id, ".svg")
  )

  old_par <- grDevices::devAskNewPage(FALSE)
  device_opened <- FALSE
  device_num <- NULL
  on.exit(
    {
      if (device_opened && device_num %in% grDevices::dev.list()) {
        grDevices::dev.off(device_num)
      }
      try(suppressWarnings(grDevices::devAskNewPage(old_par)), silent = TRUE)
    },
    add = TRUE
  )

  grDevices::svg(out_file, width = 20, height = 12)
  device_opened <- TRUE
  device_num <- grDevices::dev.cur()

  grid_matrix <- matrix(c(1, 2, 1, 3, 1, 4), nrow = 3, byrow = TRUE)
  graphics::layout(grid_matrix)

  igraph::plot.igraph(
    sub_g,
    layout = coords,
    main = paste0(
      "Community ",
      community_id,
      " (",
      selected_layout_name,
      ") size: ",
      net_size
    ),
    vertex.size = vsize,
    vertex.label.dist = 0.5,
    vertex.label.degree = -pi / 2,
    vertex.label.cex = 0.9,
    edge.arrow.size = 0.3,
    vertex.color = vcol
  )

  if (nrow(sentiment_summary) == 0) {
    plot.new()
    plot.window(xlim = c(0, 1), ylim = c(0, 1))
    graphics::text(
      0.5,
      0.55,
      "No NRC sentiment matches",
      cex = 1.2
    )
    graphics::text(
      0.5,
      0.45,
      "No matched emotion words were found",
      cex = 0.9
    )
    graphics::title(main = "Sentiment Analysis Using NRC Lexicon")
  } else {
    counts <- sentiment_summary$n
    names(counts) <- sentiment_summary$sentiment
    counts <- counts[order(counts)]
    graphics::barplot(
      counts,
      horiz = TRUE,
      col = grDevices::rainbow(length(counts), alpha = 0.7),
      border = NA,
      main = "Sentiment Analysis Using NRC Lexicon",
      xlab = "Count",
      las = 1
    )
  }

  if (nrow(global_freq) == 0) {
    graphics::plot.new()
    graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))
    graphics::text(
      0.5,
      0.55,
      "No words available",
      cex = 1.2
    )
    graphics::text(
      0.5,
      0.45,
      "The community has no usable post tokens",
      cex = 0.9
    )
    graphics::title(main = "Word Cloud")
  } else {
    if (!requireNamespace("wordcloud", quietly = TRUE)) {
      stop(
        "Package 'wordcloud' is required to render the word cloud.",
        call. = FALSE
      )
    }
    if (
      nrow(global_freq) >= 3 &&
        !requireNamespace("RColorBrewer", quietly = TRUE)
    ) {
      stop(
        "Package 'RColorBrewer' is required to colour the word cloud.",
        call. = FALSE
      )
    }
    cloud_colors <- if (nrow(global_freq) >= 3) {
      RColorBrewer::brewer.pal(min(8, nrow(global_freq)), "Dark2")
    } else {
      c("#1B9E77", "#D95F02")
    }
    wordcloud::wordcloud(
      words = global_freq$word,
      freq = global_freq$n,
      max.words = 200,
      random.order = FALSE,
      rot.per = 0.35,
      colors = cloud_colors
    )
  }

  total_degree <- bsn_ideg + bsn_odeg
  top_indices <- order(total_degree, decreasing = TRUE)[
    seq_len(min(20L, length(total_degree)))
  ]

  graphics::plot(
    bsn_ideg,
    bsn_odeg,
    type = "n",
    xlab = "Re-posts received",
    ylab = "Re-posts made",
    main = "In/Out Degree (top 20 labeled)"
  )
  graphics::points(
    bsn_ideg,
    bsn_odeg,
    pch = 16,
    cex = 0.7,
    col = grDevices::adjustcolor("steelblue", alpha.f = 0.35)
  )
  graphics::abline(0, 1, lty = 3)
  graphics::text(
    bsn_ideg[top_indices],
    bsn_odeg[top_indices],
    labels = vertex_names[top_indices],
    cex = 0.65,
    pos = 3,
    offset = 0.35,
    col = 2
  )

  grDevices::dev.off(device_num)
  device_opened <- FALSE

  normalizePath(out_file, winslash = "/", mustWork = TRUE)
}
