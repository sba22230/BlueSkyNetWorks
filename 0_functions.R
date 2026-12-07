v <- R.Version()

#### Lbrary handling code ####
list.of.packages <- c(
  'aricode',
  'arrow',
  'broom',
  'bskyr',
  'caret',
  'doParallel',
  'DT',
  'DBI',
  'dplyr',
  'fastNaiveBayes',
  'forcats',
  'future',
  'gganimate',
  'ggraph',
  'ggrepel',
  'ggplot2',
  'glmnet',
  'igraph',
  'intergraph',
  'lattice',
  'lubridate',
  'Matrix',
  'odbc',
  'purrr',
  'readr',
  'retry',
  'RevoScaleR',
  'rgexf',
  'rsample',
  'rsvg',
  'sna',
  'statnet',
  'stringi',
  'stringr',
  'text2vec',
  'tibble',
  'tidyr',
  'topicmodels',
  'visNetwork',
  'wordcloud2',
  'scales',
  'tictoc',
  'tm',
  'tidytext',
  'textdata'
)
new.packages <- list.of.packages[
  !(list.of.packages %in% installed.packages()[, 'Package'])
]
if (length(new.packages)) {
  install.packages(new.packages, dependencies = TRUE)
}
if (v$major == '4') {
  library(bskyr)
  library(furrr)
  library(patchwork)
  library(rgexf)
  library(statnet)
  library(tidytext)
  detected_workers <- floor(
    availableCores(constraints = "connections-16") * 0.7
  )
  wrkrs <- min(
    10L,
    max(1L, detected_workers)
  )
  message("Using ", wrkrs, " parallel worker(s) for API hydration.")
}
library(aricode)
library(arrow)
library(DT)
library(DBI)
library(dplyr)
library(fastNaiveBayes)
library(future)
library(ggraph)
library(ggrepel)
library(ggplot2)
library(igraph)
library(intergraph)
library(lubridate)
library(odbc)
library(purrr)
library(readr)
library(retry)
library(RevoScaleR) # RevoScaleR provides RxSqlServerData, rxDataStep, etc.
library(rsvg)
library(scales)
library(sna)
library(stringi)
library(stringr)
library(tibble)
library(tidyr)
library(topicmodels)
library(visNetwork)
library(tm)
library(tidytext)
library(textdata)
library(wordcloud2)

#### Path Functions ####
library(here)
# Return the repository root detected by here.
project_root <- function() {
  root <- here::here()
  if (!file.exists(file.path(root, "0_functions.R"))) {
    root <- file.path(root, "..")
  }
  normalizePath(root, winslash = "/", mustWork = FALSE)
}

# Return a path relative to the repository root.
project_path <- function(...) {
  normalizePath(
    file.path(project_root(), ...),
    winslash = "/",
    mustWork = FALSE
  )
}

# Backwards-compatible alias used by existing graph and SQL helpers.
here_parent <- function(...) {
  project_path(...)
}

# Required fields at each pipeline boundary. Additional fields may be present.
pipeline_schema <- list(
  posts = c("uri", "text"),
  reposts = c("original_uri", "handle", "uri"),
  threads = c("original_uri", "author", "uri"),
  nodes = c("name", "community"),
  edges = c("from", "to", "text", "created_at"),
  communities = c("name", "community"),
  layouts = c("name", "x", "y")
)

validate_schema <- function(data, schema_name, object_name = schema_name) {
  required <- pipeline_schema[[schema_name]]
  if (is.null(required)) {
    stop("Unknown pipeline schema: ", schema_name, call. = FALSE)
  }
  missing <- setdiff(required, names(data))
  if (length(missing)) {
    stop(
      object_name,
      " does not satisfy the ",
      schema_name,
      " schema. Missing columns: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(data)
}

preflight_pipeline <- function(
  required_files = character(),
  required_packages = list.of.packages,
  check_sql = FALSE,
  data_objects = list()
) {
  missing_packages <- required_packages[
    !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
  ]
  if (length(missing_packages)) {
    stop(
      "Missing required R packages: ",
      paste(missing_packages, collapse = ", "),
      call. = FALSE
    )
  }

  missing_files <- required_files[!file.exists(required_files)]
  if (length(missing_files)) {
    stop(
      "Missing required pipeline files: ",
      paste(missing_files, collapse = ", "),
      call. = FALSE
    )
  }

  if (check_sql && !exists("sql_server_available", mode = "function")) {
    stop("SQL availability checks are not initialized.", call. = FALSE)
  }
  if (check_sql && !sql_server_available()) {
    stop(
      "SQL Server is not available for the configured pipeline database.",
      call. = FALSE
    )
  }

  if (length(data_objects)) {
    for (object_name in names(data_objects)) {
      object <- data_objects[[object_name]]
      schema_name <- attr(object, "pipeline_schema")
      if (!is.null(schema_name)) {
        validate_schema(object, schema_name, object_name)
      }
    }
  }
  invisible(TRUE)
}
old_par <- par(no.readonly = TRUE)

#### Blue Sky Functions ####
orig_plan <- future::plan()
safe_chr <- function(x, ...) {
  val <- purrr::pluck(x, ..., .default = NA_character_)
  if (is.null(val)) NA_character_ else as.character(val)
}
safe_int <- function(x, ...) {
  val <- purrr::pluck(x, ..., .default = NA_integer_)
  if (is.null(val)) NA_integer_ else as.integer(val)
}

# Deduplicate by URI
dedup_posts <- function(posts) {
  posts %>%
    tibble::as_tibble() %>%
    distinct(uri, .keep_all = TRUE)
}

# Single page search with retry
search_page <- function(query, cursor = NULL, limit = 300) {
  retry(
    {
      bs_search_posts(
        query = query,
        limit = limit,
        cursor = cursor,
        clean = FALSE,
        auth = bs_auth
      )
    },
    when = "error",
    max_tries = 5,
    interval = runif(1, 1.0, 2.0)
  )
}

get_posts_from_resp <- function(resp) {
  if (is.list(resp) && !is.null(resp$posts)) {
    resp$posts
  } else if (
    is.list(resp) &&
      length(resp) > 0 &&
      all(vapply(resp, function(x) is.list(x) && !is.null(x$posts), logical(1)))
  ) {
    flatten(map(resp, "posts"))
  } else if (
    is.list(resp) &&
      length(resp) > 0 &&
      all(vapply(resp, function(x) !is.null(x$uri), logical(1)))
  ) {
    resp
  } else {
    list()
  }
}

# Deep pagination with "until" anchoring by last indexedAt
deep_search_posts <- function(
  query,
  hard_limit = 50000,
  chunk_limit = 100,
  checkpoint_path = project_path("data", "speirgorm_posts.parquet")
) {
  all_rows <- list()
  cursor <- NULL
  until <- NULL
  fetched <- 0
  iter <- 0
  #  Load existing checkpoint if available
  if (file.exists(checkpoint_path)) {
    checkpoint <- tryCatch(
      arrow::read_parquet(checkpoint_path),
      error = function(e) {
        message("Failed to read checkpoint: ", e$message)
        NULL
      }
    )
    if (!is.null(checkpoint) && nrow(checkpoint) > 0) {
      all_rows <- list(checkpoint)
      fetched <- nrow(checkpoint)
      # anchor forward: only query posts newer than the latest indexedAt
      latest <- max(as.POSIXct(checkpoint$indexedAt, tz = "UTC"), na.rm = TRUE)
      until <- NULL
      since <- format(latest, "%Y-%m-%dT%H:%M:%SZ")
      message("Resuming from checkpoint, last post at: ", since)
      query <- paste0(query, " since:", since)
    }
  }

  while (fetched < hard_limit) {
    iter <- iter + 1
    q <- if (!is.null(until)) paste0(query, " until:", until) else query

    resp <- search_page(q, cursor = cursor, limit = chunk_limit)
    posts <- get_posts_from_resp(resp)

    if (length(posts) == 0) {
      # No posts: attempt to push further back if we have an anchor
      if (!is.null(until)) {
        # Break if repeated emptiness
        message("No more posts for query window: ", q)
        break
      } else {
        message("No posts returned; stopping.")
        break
      }
    }

    df <- tibble(
      uri = map_chr(posts, ~ safe_chr(.x, "uri")),
      indexedAt = map_chr(posts, ~ safe_chr(.x, "indexedAt")),
      author_handle = map_chr(posts, ~ safe_chr(.x, "author", "handle")),
      text = map_chr(posts, ~ safe_chr(.x, "record", "text")),
      like_count = map_int(posts, ~ safe_int(.x, "likeCount")),
      bookmark_count = map_int(posts, ~ safe_int(.x, "bookmarkCount")),
      reply_count = map_int(posts, ~ safe_int(.x, "replyCount")),
      repost_count = map_int(posts, ~ safe_int(.x, "repostCount")),
      reply_parent_uri = map_chr(
        posts,
        ~ safe_chr(.x, "record", "reply", "parent", "uri")
      )
    )

    all_rows <- append(all_rows, list(df))
    fetched <- nrow(bind_rows(all_rows))
    message(sprintf("[Iter %d] Fetched %d total rows", iter, fetched))

    # Persist checkpoint every ~1k rows
    if (fetched %% 1000 < chunk_limit) {
      out <- bind_rows(all_rows) %>% distinct(uri, .keep_all = TRUE)
      tryCatch(
        {
          arrow::write_parquet(out, checkpoint_path)
          message("Checkpointed: ", checkpoint_path)
        },
        error = function(e) {
          message("Checkpoint failed: ", e$message)
        }
      )
    }

    # Update cursor and potential "until" anchor
    cursor <- resp$cursor %||% NULL

    if (is.null(cursor)) {
      # If the server ended this window,
      # push the anchor back using the oldest indexedAt
      # Convert indexedAt to POSIXct for proper comparison
      indexedAt_posix <- suppressWarnings(as.POSIXct(
        df$indexedAt,
        format = "%Y-%m-%dT%H:%M:%OSZ",
        tz = "UTC"
      ))
      if (all(is.na(indexedAt_posix))) {
        message("All indexedAt values are NA after conversion; stopping.")
        break
      }
      oldest <- df$indexedAt[which.min(indexedAt_posix)]
      if (!is.na(oldest) && !identical(oldest, until)) {
        until <- oldest
        # reset cursor to start a new anchored window
        cursor <- NULL
        message("Advancing until anchor to: ", until)
      } else {
        message("No cursor and no new anchor; stopping.")
        break
      }
    }

    # Gentle pacing
    Sys.sleep(runif(1, 0.5, 1.5))
  }

  bind_rows(all_rows) %>% distinct(uri, .keep_all = TRUE)
}

get_reposts_df <- function(uri) {
  Sys.sleep(runif(1, 0.2, 1.1))
  reposts <- tryCatch(
    {
      retry(
        bs_get_reposts(uri, limit = 500, auth = bs_auth, clean = TRUE),
        when = "error",
        max_tries = 4,
        interval = runif(1, 0.8, 1.8)
      )
    },
    error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("400", msg)) {
        message("Skipping invalid/missing repost: ", uri, " (Bad Request)")
        return(tibble(
          original_uri = uri,
          handle = character(),
          uri = character()
        ))
      } else if (grepl("502", msg)) {
        message("Temporary gateway error for ", uri, "; will retry later.")
        return(tibble(
          original_uri = uri,
          handle = character(),
          uri = character()
        ))
      } else {
        message("Failed to get reposts for ", uri, ": ", msg)
        return(tibble(
          original_uri = uri,
          handle = character(),
          uri = character()
        ))
      }
    }
  )
  if (
    is.null(reposts) || !inherits(reposts, "data.frame") || nrow(reposts) == 0
  ) {
    return(tibble(original_uri = uri, handle = character(), uri = character()))
  }
  reposts$original_uri <- uri
  tibble::as_tibble(reposts)
}

get_thread_df <- function(uri) {
  Sys.sleep(runif(1, 0.2, 0.7))
  thread <- tryCatch(
    {
      retry(
        bs_get_post_thread(uri, auth = bs_auth, clean = FALSE),
        when = "error",
        max_tries = 4,
        interval = runif(1, 0.8, 1.8)
      )
    },
    error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("400", msg)) {
        message("Skipping invalid/missing thread: ", uri, " (Bad Request)")
        return(tibble(
          original_uri = uri,
          author = character(),
          text = character(),
          uri = character()
        ))
      } else if (grepl("502", msg)) {
        message("Temporary gateway error for ", uri, "; will retry later.")
        return(tibble(
          original_uri = uri,
          author = character(),
          text = character(),
          uri = character()
        ))
      } else {
        message("Failed to get thread for ", uri, ": ", msg)
        return(tibble(
          original_uri = uri,
          author = character(),
          text = character(),
          uri = character()
        ))
      }
    }
  )
  if (is.null(thread) || length(thread) == 0) {
    return(tibble(
      original_uri = uri,
      author = character(),
      text = character(),
      uri = character()
    ))
  }
  tibble(
    original_uri = uri,
    author = map_chr(thread, ~ safe_chr(.x, "post", "author", "handle")),
    text = map_chr(thread, ~ safe_chr(.x, "post", "record", "text")),
    uri = map_chr(thread, ~ safe_chr(.x, "post", "uri"))
  )
}


# Chunking helper #

chunk_vec <- function(x, size) {
  split(x, ceiling(seq_along(x) / size))
}

hydrate_in_batches <- function(posts_df, batch_size = 400, tag = "speirgorm") {
  uris_reposts <- posts_df %>%
    filter(repost_count > 0) %>%
    pull(uri) %>%
    unique()
  uris_threads <- posts_df %>%
    filter(reply_count > 0) %>%
    pull(uri) %>%
    unique()

  rep_chunks <- chunk_vec(uris_reposts, batch_size)
  thr_chunks <- chunk_vec(uris_threads, batch_size)

  all_reposts <- list()
  all_threads <- list()

  # Load existing partial results if resuming
  reposts_checkpoint_path <- project_path(
    "data",
    sprintf("%s_hydrated_reposts.parquet", tag)
  )
  threads_checkpoint_path <- project_path(
    "data",
    sprintf("%s_hydrated_threads.parquet", tag)
  )

  if (file.exists(reposts_checkpoint_path)) {
    all_reposts <- list(arrow::read_parquet(reposts_checkpoint_path))
    message("Loaded existing reposts checkpoint: ", reposts_checkpoint_path)
  }
  if (file.exists(threads_checkpoint_path)) {
    all_threads <- list(arrow::read_parquet(threads_checkpoint_path))
    message("Loaded existing threads checkpoint: ", threads_checkpoint_path)
  }

  for (i in seq_along(rep_chunks)) {
    message(sprintf(
      "Hydrating reposts batch %d/%d (%d uris)",
      i,
      length(rep_chunks),
      length(rep_chunks[[i]])
    ))
    part <- future_map_dfr(
      rep_chunks[[i]],
      get_reposts_df,
      .progress = TRUE,
      .options = furrr_options(seed = 22230)
    )
    all_reposts <- append(all_reposts, list(part))

    # Write batch CSV
    tryCatch(
      {
        readr::write_csv(
          part,
          project_path("data", sprintf("reposts_batch_%s_%03d.csv", tag, i))
        )
      },
      error = function(e) message("Failed to write reposts batch: ", e$message)
    )

    # Checkpoint combined reposts (for resume capability)
    combined <- bind_rows(all_reposts) %>%
      distinct(original_uri, handle, uri, .keep_all = TRUE)
    tryCatch(
      {
        arrow::write_parquet(combined, reposts_checkpoint_path)
      },
      error = function(e) message("Failed to checkpoint reposts: ", e$message)
    )

    Sys.sleep(runif(1, 3, 6))
  }

  for (i in seq_along(thr_chunks)) {
    message(sprintf(
      "Hydrating threads batch %d/%d (%d uris)",
      i,
      length(thr_chunks),
      length(thr_chunks[[i]])
    ))
    part <- future_map_dfr(
      thr_chunks[[i]],
      get_thread_df,
      .progress = TRUE,
      .options = furrr_options(seed = 22230)
    )
    all_threads <- append(all_threads, list(part))

    # Write batch CSV
    tryCatch(
      {
        readr::write_csv(
          part,
          project_path("data", sprintf("threads_batch_%s_%03d.csv", tag, i))
        )
      },
      error = function(e) message("Failed to write threads batch: ", e$message)
    )

    # Checkpoint combined threads (for resume capability)
    combined <- bind_rows(all_threads) %>%
      distinct(original_uri, author, uri, .keep_all = TRUE)
    tryCatch(
      {
        arrow::write_parquet(combined, threads_checkpoint_path)
      },
      error = function(e) message("Failed to checkpoint threads: ", e$message)
    )

    Sys.sleep(runif(1, 3, 6))
  }

  reposts_df <- bind_rows(all_reposts) %>%
    distinct(original_uri, handle, uri, .keep_all = TRUE)
  threads_df <- bind_rows(all_threads) %>%
    distinct(original_uri, author, uri, .keep_all = TRUE)

  list(reposts_df = reposts_df, threads_df = threads_df)
}

#### SQL Functions ####
sql_server_available <- function(
  server = "localhost",
  database = "BlueSkyNet"
) {
  tryCatch(
    {
      con <- dbConnect(
        odbc(),
        Driver = "SQL Server",
        Server = server,
        Database = database,
        Trusted_Connection = "Yes",
        Port = 1433
      )
      dbDisconnect(con)
      TRUE
    },
    error = function(e) FALSE
  )
}

if (v$os != "linux-gnu" && sql_server_available()) {
  # --------------------------- #
  # Configuration: SQL Server
  # --------------------------- #
  # Edit these values for your environment
  sql_server <- "localhost" # e.g., "localhost\\SQLEXPRESS" or
  # "sqlserver.domain.com"
  database <- "BlueSkyNet"
  use_trusted_connection <- TRUE # set FALSE if using SQL auth
  # shareDir must be accessible by SQL Server compute context
  shareDir <- paste("H:\\AllShare\\", Sys.getenv("USERNAME"), sep = "")
  # change to a path accessible by SQL Server machine
  #sql_user <- "your_sql_user"
  # only used if not using trusted connection
  #sql_password <- "your_password"
  # only used if not using trusted connection
  #orgicc <- rxGetComputeContext()
  rxOptions(numCoresToUse = wrkrs)
  rxSetComputeContext("localpar")

  if (use_trusted_connection) {
    odbc_con <- dbConnect(
      odbc::odbc(),
      Driver = "SQL Server",
      Server = sql_server,
      Database = database,
      Trusted_Connection = "Yes"
    )

    connStr <- paste0(
      "Driver={SQL Server};Server=",
      sql_server,
      ";Database=",
      database,
      ";Trusted_Connection=Yes;"
    )
  } else {
    odbc_con <- dbConnect(
      odbc::odbc(),
      Driver = "SQL Server",
      Server = sql_server,
      Database = database,
      UID = sql_user,
      PWD = sql_password
    )

    connStr <- paste0(
      # nolint: object_name_linter.
      "Driver={SQL Server};Server=",
      sql_server,
      ";Database=",
      database,
      ";Uid=",
      sql_user,
      ";Pwd=",
      sql_password,
      ";"
    )
  }
  sql_cc <- RxInSqlServer(
    connectionString = connStr,
    numTasks = wrkrs,
    autoCleanup = TRUE,
    shareDir = shareDir
  )
  # Helper to create RxSqlServerData objects
  rx_sql_table <- function(table_name, connectionString = connStr) {
    RxSqlServerData(
      table = table_name,
      connectionString = connectionString,
      stringsAsFactors = FALSE
    )
  }

  # ODBC connection to read and write objects into SQL
  ds_Graphs <- RxOdbcData(table = "Graph_objects", connectionString = connStr)

  # SQL DDL code to create table if it does not exist
  ddl <- paste(
    " create table [",
    ds_Graphs@table,
    "] (",
    "     [id] varchar(200) not null, ",
    "     [value] varbinary(max), ",
    "     constraint unique_id unique (id))",
    sep = ""
  )
  if (!rxSqlServerTableExists(ds_Graphs@table, ds_Graphs@connectionString)) {
    rxOpen(ds_Graphs, "w")
    rxExecuteSQLDDL(ds_Graphs, ddl)
  }
}

#### Graph Function ####
get_graph_data <- function(num_posts) {
  # Step 1: Load data
  edges_df <- read_parquet(here_parent(
    "docs",
    "graphs",
    "speirgorm_edges.parquet"
  ))
  nodes_df <- read_parquet(here_parent(
    "docs",
    "graphs",
    "speirgorm_nodes.parquet"
  ))
  validate_schema(edges_df, "edges", "speirgorm_edges.parquet")
  validate_schema(nodes_df, "nodes", "speirgorm_nodes.parquet")

  # plan(multisession, workers = wrkrs)  ## to be moved closer to its use
  # ========================================================================== #
  # SECTION 1: Create the Graph
  # ========================================================================== #
  cat("\n=== Step 3a: Build the initial graph... ===\n")
  # Step 1: Build edge list (who reposted whom)
  # if tthe num_posts is set, then we sample that many posts
  # else we keep all reposts
  if (!is.null(num_posts) && nrow(edges_df) > num_posts) {
    # 1. Sample edges from edges_df
    sampled_edges <- edges_df %>% dplyr::sample_n(num_posts)
    # 2. Identify nodes appearing in sampled edges
    nodes_set <- union(sampled_edges$from, sampled_edges$to)
    # 3. Filter nodes_df to keep only relevant nodes
    sampled_nodes <- nodes_df %>% dplyr::filter(name %in% nodes_set)
    # 4. Assign to your expected output variables
    edges <- sampled_edges
    nodes <- sampled_nodes
    cat("Sampled", num_posts, "edges; resulting nodes:", nrow(nodes), "\n")
  } else {
    edges <- edges_df
    nodes <- nodes_df
    cat("Keeping all reposts; total reposts count:", nrow(edges), "\n")
  }

  n_iter <- round(nrow(edges) / 100)

  cat("Edges count:", nrow(edges), "\n")

  # Debug: inspect edges
  print(head(edges))

  # remove NAs
  #edges[is.na(edges)] <- "no text here"

  na_per_column <- colSums(is.na(edges))
  print("Number of NAs per column:")
  print(na_per_column)

  cat("\n=== Step 3b: Build node list (unique actors and posts ===\n")

  # Step 2: Build node list (unique actors and posts)
  cat("Nodes count:", nrow(nodes), "\n")

  # Debug: inspect nodes
  print(head(nodes))

  na_per_column <- colSums(is.na(nodes))
  print("Number of NAs per column:")
  print(na_per_column)
  g <- graph_from_data_frame(d = edges, vertices = nodes, directed = TRUE)
  # Simplify the graph before returning to the
  g <- igraph::simplify(
    g,
    remove.multiple = TRUE,
    remove.loops = TRUE,
    edge.attr.comb = list("first")
  )
  return(g)
}

save_graph_svg <- function(
  plot_or_expr,
  filename = "plot.svg",
  folder = "images",
  width = 16,
  height = 12
) {
  # Ensure folder exists
  if (!dir.exists(folder)) {
    dir.create(folder, recursive = TRUE)
  }

  filepath <- file.path(folder, filename)

  # Case 1: ggplot/ggraph object
  if (inherits(plot_or_expr, "ggplot")) {
    ggplot2::ggsave(
      filename = filepath,
      plot = plot_or_expr,
      device = "svg",
      width = width,
      height = height,
      units = "in"
    )
    message("Saved ggplot/ggraph SVG to: ", filepath)
    return(invisible(filepath))
  }

  # Case 2: lattice/trellis object
  if (inherits(plot_or_expr, "trellis")) {
    svg(filepath, width = width, height = height)
    print(plot_or_expr)
    dev.off()
    message("Saved lattice/trellis SVG to: ", filepath)
    return(invisible(filepath))
  }

  # Case 3: Base R / igraph / sna / network plotting expression or function
  svg(filepath, width = width, height = height)

  if (is.expression(plot_or_expr) || is.call(plot_or_expr)) {
    eval(plot_or_expr)
  } else if (is.function(plot_or_expr)) {
    plot_or_expr()
  } else if (isS4(plot_or_expr) || is.object(plot_or_expr)) {
    # Fallback: any other plottable object (e.g. recordedplot, gtable, etc.)
    print(plot_or_expr)
  } else {
    dev.off()
    stop("Input must be a ggplot, trellis, or a plotting expression/function.")
  }

  message("Saved base/igraph/sna/network SVG to: ", filepath)
  invisible(filepath)
  on.exit(dev.off(), add = TRUE)
}

save_network_svg <- function(
  g,
  filename = "network.svg",
  folder = "images",
  width = 16,
  height = 12,
  layout = NULL,
  title = NULL,
  vertex.size = 6,
  vertex.label = TRUE,
  vertex.label.cex = 0.5,
  edge.arrow.size = 0.3,
  vertex.color = "steelblue",
  vertex.frame.color = "gray",
  highlight_nodes = NULL,
  highlight_color = "tomato",
  highlight_size = 8,
  show_degree_hist = FALSE
) {
  if (!dir.exists(folder)) {
    dir.create(folder, recursive = TRUE)
  }

  filepath <- file.path(folder, filename)
  svg(filepath, width = width, height = height)
  on.exit(dev.off(), add = TRUE)

  if (show_degree_hist) {
    old_par <- par(mfrow = c(1, 2), mar = c(3, 3, 3, 1))
    on.exit(par(old_par), add = TRUE)
  }

  if (is.null(layout)) {
    layout_matrix <- igraph::layout_nicely(g)
  } else if (is.character(layout) && length(layout) == 1L) {
    layout_matrix <- switch(
      layout,
      nicely = igraph::layout_nicely(g),
      fr = igraph::layout_with_fr(g),
      kk = igraph::layout_with_kk(g),
      drl = igraph::layout_with_drl(g),
      igraph::layout_nicely(g)
    )
  } else {
    layout_matrix <- layout
  }

  node_size <- rep(vertex.size, igraph::vcount(g))
  node_color <- rep(vertex.color, igraph::vcount(g))

  if (!is.null(highlight_nodes) && length(highlight_nodes) > 0) {
    hit_nodes <- intersect(igraph::V(g)$name, highlight_nodes)
    if (length(hit_nodes) > 0) {
      hit_idx <- which(igraph::V(g)$name %in% hit_nodes)
      node_size[hit_idx] <- highlight_size
      node_color[hit_idx] <- highlight_color
    }
  }

  if (is.null(title)) {
    title <- paste0("Network (", igraph::vcount(g), " nodes)")
  }

  igraph::plot.igraph(
    g,
    layout = layout_matrix,
    main = title,
    vertex.size = node_size,
    vertex.color = node_color,
    vertex.frame.color = vertex.frame.color,
    vertex.label = if (vertex.label) igraph::V(g)$name else NA,
    vertex.label.cex = vertex.label.cex,
    edge.arrow.size = edge.arrow.size
  )

  if (show_degree_hist) {
    deg <- igraph::degree(g, mode = "all")
    hist(
      deg,
      main = "Degree distribution",
      xlab = "Degree",
      col = "lightblue",
      border = "gray"
    )
  }

  invisible(filepath)
}

normalize_handle <- function(h) {
  if (length(h) > 1) {
    # Vectorized handling: replace NA values with NA_character_ safely
    h[is.na(h)] <- NA_character_
    return(h)
  }
  if (is.na(h)) {
    return(NA_character_)
  }
  h
}

# helper: parse rgba(), rgb(), hex and named colors into r,g,b,a
parse_color_to_rgba <- function(cols, fallback = c(170, 170, 170, 1)) {
  res <- lapply(cols, function(cl) {
    if (is.na(cl) || cl == "") {
      return(fallback)
    }
    # rgba(r,g,b,a)
    m <- regmatches(
      cl,
      regexec(
        "^\\s*rgba\\s*\\(\\s*(\\d{1,3})\\s*,\\s*(\\d{1,3})\\s*,\\s*(\\d{1,3})\\s*,\\s*(0|1|0?\\.\\d+)\\s*\\)\\s*$",
        cl,
        perl = TRUE
      )
    )[[1]]
    if (length(m) > 0) {
      return(c(
        as.integer(m[2]),
        as.integer(m[3]),
        as.integer(m[4]),
        as.numeric(m[5])
      ))
    }
    # rgb(r,g,b)
    m2 <- regmatches(
      cl,
      regexec(
        "^\\s*rgb\\s*\\(\\s*(\\d{1,3})\\s*,\\s*(\\d{1,3})\\s*,\\s*(\\d{1,3})\\s*\\)\\s*$",
        cl,
        perl = TRUE
      )
    )[[1]]
    if (length(m2) > 0) {
      return(c(as.integer(m2[2]), as.integer(m2[3]), as.integer(m2[4]), 1))
    }
    # try col2rgb for hex/named
    rgb_mat <- tryCatch(col2rgb(cl), error = function(e) NULL)
    if (!is.null(rgb_mat)) {
      return(c(
        as.integer(rgb_mat[1, 1]),
        as.integer(rgb_mat[2, 1]),
        as.integer(rgb_mat[3, 1]),
        1
      ))
    }
    fallback
  })
  mat <- do.call(rbind, res)
  colnames(mat) <- c("r", "g", "b", "a")
  as.data.frame(mat)
}

# parallel single-item parser (returns named numeric vector r,g,b,a)
parse_color_single <- function(
  cl,
  fallback = c(r = 170, g = 170, b = 170, a = 1)
) {
  if (is.na(cl) || cl == "") {
    return(fallback)
  }
  m <- regmatches(
    cl,
    regexec(
      "^\\s*rgba\\s*\\(\\s*(\\d{1,3})\\s*,\\s*(\\d{1,3})\\s*,\\s*(\\d{1,3})\\s*,\\s*(0|1|0?\\.\\d+)\\s*\\)\\s*$",
      cl,
      perl = TRUE
    )
  )[[1]]
  if (length(m) > 0) {
    return(c(
      r = as.integer(m[2]),
      g = as.integer(m[3]),
      b = as.integer(m[4]),
      a = as.numeric(m[5])
    ))
  }
  m2 <- regmatches(
    cl,
    regexec(
      "^\\s*rgb\\s*\\(\\s*(\\d{1,3})\\s*,\\s*(\\d{1,3})\\s*,\\s*(\\d{1,3})\\s*\\)\\s*$",
      cl,
      perl = TRUE
    )
  )[[1]]
  if (length(m2) > 0) {
    return(c(
      r = as.integer(m2[2]),
      g = as.integer(m2[3]),
      b = as.integer(m2[4]),
      a = 1
    ))
  }
  rgb_mat <- tryCatch(col2rgb(cl), error = function(e) NULL)
  if (!is.null(rgb_mat)) {
    return(c(
      r = as.integer(rgb_mat[1, 1]),
      g = as.integer(rgb_mat[2, 1]),
      b = as.integer(rgb_mat[3, 1]),
      a = 1
    ))
  }
  fallback
}

library(igraph)
library(RColorBrewer)

vertexColours <- function(g, alpha = 0.75, community_levels = NULL) {
  comms <- as.factor(V(g)$community)
  if (is.null(community_levels)) {
    community_levels <- levels(comms)
  } else {
    community_levels <- as.character(community_levels)
    missing_communities <- setdiff(levels(comms), community_levels)
    if (length(missing_communities)) {
      stop(
        "community_levels is missing graph communities: ",
        paste(missing_communities, collapse = ", "),
        call. = FALSE
      )
    }
  }
  n_comms <- length(community_levels)

  if (n_comms == 0) {
    return(character(0))
  }

  # Combine 3 distinct qualitative palettes (8 + 8 + 12 = 28 colours)
  qual_cols <- c(
    brewer.pal(8, "Dark2"),
    brewer.pal(8, "Set2"),
    brewer.pal(12, "Paired")
  )

  if (n_comms <= length(qual_cols)) {
    cols <- qual_cols[seq_len(n_comms)]
  } else {
    cols <- colorRampPalette(qual_cols)(n_comms)
  }

  community_cols <- setNames(cols, community_levels)
  vertex_cols <- adjustcolor(
    community_cols[as.character(comms)],
    alpha.f = alpha
  )

  return(vertex_cols)
}

sanitize_xml <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&apos;", x, fixed = TRUE)
  x
}

# safe rescale helper
safe_rescale <- function(x) {
  if (all(is.na(x))) {
    return(rep(0, length(x)))
  }
  rng <- range(x, na.rm = TRUE)
  if (rng[1] == rng[2]) {
    return(rep(0, length(x)))
  }
  scales::rescale(x, to = c(0, 1), from = rng)
}

layout_exec <- function(
  edges_data,
  nodes_data,
  graph = NULL,
  layout_type,
  directed = FALSE,
  seed = NULL,
  community_separation = 5, # <--- NEW: controls spacing between communities
  ...
) {
  library(igraph)

  #------------------------------- #
  # 1. Input validation
  #------------------------------- #
  if (!is.character(layout_type) || length(layout_type) != 1) {
    stop("layout_type must be a single character string.")
  }

  valid_layouts <- c(
    "drl",
    "drl_fast",
    "fr",
    "graphopt",
    "lgl",
    "kk",
    "mds",
    "nicely",
    "tree"
  )

  if (!layout_type %in% valid_layouts) {
    stop(
      "Unknown layout_type: ",
      layout_type,
      ". Valid options: ",
      paste(valid_layouts, collapse = ", ")
    )
  }

  if (!is.null(seed)) {
    set.seed(seed)
  }

  #------------------------------- #
  # 2. Build graph
  #------------------------------- #
  if (inherits(graph, "igraph")) {
    graph_obj <- graph
    nodes_df <- as.data.frame(vertex_attr(graph_obj))
  } else {
    edges_df <- tryCatch(rxImport(edges_data), error = function(e) {
      stop("Failed to import edges_data: ", e$message)
    })
    nodes_df <- tryCatch(rxImport(nodes_data), error = function(e) {
      stop("Failed to import nodes_data: ", e$message)
    })

    if (nrow(edges_df) == 0 || nrow(nodes_df) == 0) {
      stop("Edges or nodes data is empty.")
    }

    graph_obj <- igraph::graph_from_data_frame(
      d = edges_df,
      vertices = nodes_df,
      directed = directed
    )
  }

  net_size <- vcount(graph_obj)
  if (net_size == 0) {
    stop("Graph has no vertices.")
  }

  # ------------------------------ #
  # 3. Ensure total_degree for tree layout
  # ------------------------------- #
  if (layout_type == "tree" && !"total_degree" %in% names(nodes_df)) {
    nodes_df$total_degree <- degree(graph_obj, mode = "total")
  }

  # ------------------------------- #
  # 4. Extract weights
  # ------------------------------- #
  edge_weights <- if ("weight" %in% edge_attr_names(graph_obj)) {
    E(graph_obj)$weight
  } else {
    NULL
  }

  # ------------------------------- #
  # 5. Precompute PCA-based coordinates
  # ------------------------------- #
  precompute_layout <- function(nodes_df, community_separation) {
    numeric_cols <- c(
      "posts_authored",
      "total_likes_on_posts",
      "betweenness_norm",
      "closeness_norm",
      "eigenvector_centrality",
      "authority_norm",
      "local_clustering",
      "total_degree",
      "community"
    )

    df <- nodes_df[, intersect(numeric_cols, names(nodes_df)), drop = FALSE]
    df[is.na(df)] <- 0

    # Drop constant columns — prcomp(scale. = TRUE) fails if variance == 0
    df <- df[, apply(df, 2, var) > 0, drop = FALSE]

    # PCA → 2D; fall back to random coords if no variable columns remain
    if (ncol(df) < 2) {
      coords <- matrix(runif(nrow(nodes_df) * 2), ncol = 2)
      colnames(coords) <- c("x_init", "y_init")
    } else {
      pca <- prcomp(df, scale. = TRUE)
      coords <- pca$x[, 1:2, drop = FALSE]
      colnames(coords) <- c("x_init", "y_init")
    }

    # Optional: separate communities in space
    if ("community" %in% names(nodes_df)) {
      comm <- as.numeric(as.factor(nodes_df$community))
      coords[, 1] <- coords[, 1] + comm * community_separation
    }

    coords
  }

  pre_coords <- precompute_layout(nodes_df, community_separation)

  # NEW: Helper for random community-clustered coordinates
  precompute_random_community_coords <- function(nodes_df, net_size) {
    if (!"community" %in% names(nodes_df)) {
      # Fallback to fully random if no community info
      warning("No 'community' column found; using fully random coordinates.")
      return(matrix(
        runif(net_size * 2),
        ncol = 2,
        dimnames = list(NULL, c("x_init", "y_init"))
      ))
    }

    comms <- as.factor(nodes_df$community)
    unique_comms <- levels(comms)
    n_comms <- length(unique_comms)

    # Generate random centers for each community (spread them out)
    comm_centers <- matrix(runif(n_comms * 2, -10, 10), ncol = 2)
    # Centers in a rough square

    # For each node, add small random noise around its community's center
    coords <- matrix(NA, nrow = nrow(nodes_df), ncol = 2)
    for (i in seq_along(unique_comms)) {
      comm <- unique_comms[i]
      idx <- which(comms == comm)
      noise <- matrix(rnorm(length(idx) * 2, mean = 0, sd = 1), ncol = 2)
      # Gaussian noise
      coords[idx, ] <- matrix(
        rep(comm_centers[i, ], each = length(idx)),
        ncol = 2
      ) +
        noise
    }

    colnames(coords) <- c("x_init", "y_init")
    coords
  }

  rand_coords <- precompute_random_community_coords(
    nodes_df,
    net_size
  )
  # ------------------------------- #
  # 6. Compute layout
  # ------------------------------- #
  coords <- tryCatch(
    {
      switch(
        layout_type,

        "drl" = layout_with_drl(
          graph_obj,
          use.seed = TRUE,
          seed = pre_coords
        ),

        "drl_fast" = layout_with_drl(
          graph_obj,
          options = list(simmer.attraction = 0)
        ),

        "fr" = layout_with_fr(
          graph_obj,
          dim = 2,
          niter = list(...)$niter %||% (net_size / 3),
          start.temp = sqrt(net_size),
          weights = edge_weights,
          coords = rand_coords
        ),

        "graphopt" = layout_with_graphopt(
          graph_obj,
          start = pre_coords,
          charge = 0.05,
          mass = 30,
          niter = 222
        ),

        "lgl" = layout_with_lgl(
          graph_obj,
          maxiter = min(100, list(...)$maxiter %||% 100),
          maxdelta = list(...)$maxdelta %||% net_size,
          area = net_size^2,
          coolexp = 1.2,
          root = which(nodes_df$total_degree == max(nodes_df$total_degree))
        ),

        "kk" = layout_with_kk(
          graph_obj,
          coords = rand_coords,
          maxiter = list(...)$maxiter %||% (net_size / 3),
          weights = edge_weights
        ),

        "mds" = layout_with_mds(graph_obj, dim = 2),

        "nicely" = layout_nicely(graph_obj, dim = 2),

        "tree" = layout_as_tree(
          graph_obj,
          root = which(nodes_df$total_degree == max(nodes_df$total_degree)),
          rootlevel = numeric(),
          mode = "out"
        ),

        stop("Unexpected layout_type (should not reach here)")
      )
    },
    error = function(e) {
      warning(
        "Layout computation failed for ",
        layout_type,
        ": ",
        e$message,
        ". Falling back to 'nicely'."
      )
      layout_nicely(graph_obj, dim = 2)
    }
  )

  # ------------------------------- #
  # 7. Prepare output
  # ------------------------------- #
  result_df <- as.data.frame(coords)
  colnames(result_df) <- if (ncol(result_df) >= 2) c("x", "y") else "x"
  result_df$name <- V(graph_obj)$name

  attr(result_df, "layout_type") <- layout_type
  attr(result_df, "net_size") <- net_size

  result_df
}
plot_top_nodes <- function(
  g,
  scores,
  xy,
  top_n = 50,
  title = NULL,
  vertex_cols,
  filename
) {
  top_nodes <- names(sort(scores, decreasing = TRUE))[seq_len(top_n)]

  save_graph_svg(
    plot_or_expr = function() {
      g_top <- induced_subgraph(g, vids = top_nodes)
      top_indices <- match(V(g_top)$name, V(g)$name)
      xy_top <- xy[top_indices, , drop = FALSE]
      top_vertex_cols <- vertex_cols[top_indices]

      plot.igraph(
        g_top,
        layout = xy_top,
        main = title,
        vertex.size = 4,
        vertex.label.cex = 0.25,
        edge.arrow.size = 0.9,
        vertex.color = top_vertex_cols
      )
      communities <- igraph::vertex_attr(g_top, "community")
      if (!is.null(communities)) {
        community_labels <- as.character(communities)
        first_in_community <- !duplicated(community_labels)
        community_cols <- stats::setNames(
          top_vertex_cols[first_in_community],
          community_labels[first_in_community]
        )
        community_cols <- community_cols[order(as.numeric(names(
          community_cols
        )))]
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
    },
    filename = filename,
    folder = project_path("docs", "images")
  )
}

# Worker function: processes one year-month slice #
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

  # build a grid layout for the plots: 3 rows, 2 columns
  grid_matrix <- matrix(
    c(1, 1, 2, 3, 1, 1, 4, 4, 1, 1, 5, 5),
    nrow = 3,
    byrow = TRUE
  )
  net_size <- vcount(sub_g)

  # plot creation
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

  # Precompute vertex aesthetics (bug fix: subg -> sub_g)
  vsize <- if (!is.null(V(sub_g)$authority_score)) {
    V(sub_g)$authority_score * 10
  } else {
    rep(6, vcount(sub_g))
  }
  vcol <- vertexColours(
    sub_g,
    community_levels = levels(as.factor(V(g)$community))
  )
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
    x = coords[top_indices, 1],
    y = coords[top_indices, 2],
    labels = vertex_names[top_indices],
    cex = 0.9,
    col = vcol[top_indices],
    font = 2,
    pos = 3,
    offset = 0.5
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

  vsize <- igraph::vertex_attr(sub_g, "authority_score")
  if (is.null(vsize)) {
    vsize <- rep(1, net_size)
  } else {
    vsize <- as.numeric(vsize) + 1
  }

  nodeColour <- igraph::vertex_attr(sub_g, "influence_score")
  if (is.null(nodeColour)) {
    vcol <- "steelblue"
  } else {
    kcore_index <- as.integer(nodeColour) + 1L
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

#### NLP helpers ####
# Tokenise, clean, and remove stop words.
# Returns one row per (document, word) with community membership preserved.
build_tidy_posts <- function(df) {
  # "ireland" / "irish" are corpus-wide ubiquitous (this is an Irish Bluesky
  # community) and are not discriminative for LDA; treat them like stop words.
  custom_stops <- tibble::tibble(
    word = c(
      "speirgorm",
      "spéirgorm",
      "speirghorm",
      "spéirghorm",
      "ireland",
      "irish"
    )
  )

  df |>
    dplyr::filter(!stringr::str_detect(text, "^RT")) |>
    dplyr::mutate(
      text = stringr::str_to_lower(text),
      text = stringr::str_replace_all(text, "https?://\\S+|www\\.\\S+", " "),
      text = stringr::str_replace_all(text, "[#@]", " "),
      text = stringr::str_replace_all(text, "&amp;|&lt;|&gt;", " ")
    ) |>
    tidytext::unnest_tokens(word, text, token = "words") |>
    dplyr::filter(
      !word %in% stop_words$word,
      !word %in% stringr::str_remove_all(stop_words$word, "'"),
      !word %in% custom_stops$word,
      nchar(word) > 1
    ) |>
    dplyr::mutate(document = as.integer(document))
}

plot_word_comparison_date <- function(graph, community_id) {
  replace_reg <- "https?://t.co/[A-Za-z\\d]+|http://[A-Za-z\\d]+|&amp;|&lt;|&gt;|RT|https"
  unnest_reg <- "([^\\p{L}\\d#@']|'(?![\\p{L}\\d#@]))"

  posts <- cbind(E(graph)$text, E(graph)$created_at) %>%
    as.data.frame() %>%
    mutate(V2 = ymd(V2))
  colnames(posts) <- c("text", "created_at")

  tidy_posts <- posts %>%
    filter(!str_detect(text, "^RT")) %>%
    mutate(text = str_replace_all(text, replace_reg, "")) %>%
    unnest_tokens(word, text, token = "regex", pattern = unnest_reg) %>%
    filter(
      !word %in% stop_words$word,
      !word %in% str_remove_all(stop_words$word, "'"),
      str_detect(word, "[a-z]")
    )

  word_time <- tidy_posts %>%
    group_by(word) %>%
    summarise(median_time = median(created_at))
  global_freq <- tidy_posts |>
    count(word, name = "global_n") |>
    mutate(global_freq = global_n / sum(global_n))

  counts_long <- tidy_posts %>% count(word, name = "n")
  N <- sum(counts_long$n)
  alpha <- 0.01

  counts <- counts_long %>%
    mutate(log_odds = log((n + alpha) / (N - n + alpha)))

  frequency <- tidy_posts %>%
    count(word, name = "n") %>%
    mutate(freq = n / sum(n)) %>%
    left_join(global_freq, by = "word") %>%
    left_join(counts %>% select(word, log_odds), by = "word") %>%
    left_join(word_time, by = "word")

  top_words <- frequency %>% slice_max(log_odds, n = 15)
  common_words <- frequency %>%
    mutate(diff = abs(freq - global_freq)) %>%
    slice_min(diff, n = 5)

  n_nodes <- vcount(graph)
  n_edges <- ecount(graph)
  avg_degree <- mean(degree(graph))
  density <- edge_density(graph)

  title_text <- paste0(
    "Community ",
    community_id,
    " — ",
    n_nodes,
    " nodes, ",
    n_edges,
    " edges\nAvg degree: ",
    round(avg_degree, 2),
    " | Density: ",
    round(density, 4)
  )

  list(
    frequency = frequency,
    top_words = top_words,
    common_words = common_words,
    title_text = title_text
  )
}

render_word_comparison_date <- function(
  graph,
  community_id,
  filename,
  folder = "images"
) {
  plot_data <- plot_word_comparison_date(graph, community_id)
  save_graph_svg(
    plot_or_expr = function() {
      plot(
        plot_data$frequency$median_time,
        plot_data$frequency$log_odds,
        pch = 16,
        col = rgb(0.12, 0.47, 0.71, 0.4),
        xlab = "Median posting time",
        ylab = "Distinctiveness (Dirichlet log-odds)",
        main = plot_data$title_text,
        sub = "Distinctive (blue bold) and common (green bold) words"
      )
      text(
        plot_data$top_words$median_time,
        plot_data$top_words$log_odds,
        labels = plot_data$top_words$word,
        cex = 0.7,
        col = "royalblue",
        pos = 3
      )
      text(
        plot_data$common_words$median_time,
        plot_data$common_words$log_odds,
        labels = plot_data$common_words$word,
        cex = 0.6,
        col = "forestgreen",
        pos = 1
      )
    },
    filename = filename,
    folder = folder
  )
}

ViewPostsByDate <- function(filter, comm_1, comm_2) {
  posts <- posts %>%
    filter(community == comm_1 | community == comm_2)

  invisible(NULL)
}

ViewCommunityContrastedByWords <- function(
  totals,
  counts,
  tidy_posts,
  comm_1,
  comm_2
) {
  N1 <- totals$N[totals$community == comm_1]
  N2 <- totals$N[totals$community == comm_2]
  alpha <- 0.01

  # 1. counts for the two communities
  counts_sub <- counts %>%
    select(
      word,
      count_1 = all_of(as.character(comm_1)),
      count_2 = all_of(as.character(comm_2))
    ) %>%
    mutate(
      count_1 = replace_na(count_1, 0),
      count_2 = replace_na(count_2, 0)
    )

  # 2. log-odds
  counts_sub <- counts_sub %>%
    mutate(
      log_odds_1 = log((count_1 + alpha) / (N1 - count_1 + alpha)),
      log_odds_2 = log((count_2 + alpha) / (N2 - count_2 + alpha)),
      log_odds = log_odds_1 - log_odds_2
    )

  # 3. frequencies
  freq <- tidy_posts %>%
    filter(community %in% c(comm_1, comm_2)) %>%
    count(community, word, name = "n") %>%
    left_join(
      tidy_posts %>%
        filter(community %in% c(comm_1, comm_2)) %>%
        count(community, name = "total"),
      by = "community"
    ) %>%
    mutate(freq = n / total) %>%
    select(community, word, freq) %>%
    pivot_wider(
      names_from = community,
      values_from = freq,
      values_fill = 0
    )

  # derive the actual column names, e.g. "26", "22"
  col_1 <- as.character(comm_1)
  col_2 <- as.character(comm_2)

  df <- freq %>%
    rename(
      freq_1 = all_of(col_1),
      freq_2 = all_of(col_2)
    ) %>%
    left_join(counts_sub %>% select(word, log_odds), by = "word") %>%
    mutate(
      freq_1 = ifelse(freq_1 == 0, 1e-6, freq_1),
      freq_2 = ifelse(freq_2 == 0, 1e-6, freq_2),
      dominant = case_when(
        freq_1 > freq_2 ~ "1",
        freq_2 > freq_1 ~ "2",
        TRUE ~ "equal"
      )
    )

  top_1 <- df %>% slice_max(log_odds, n = 10)
  top_2 <- df %>% slice_min(log_odds, n = 10)
  top20 <- bind_rows(top_1, top_2)

  common_words <- df %>%
    mutate(log_ratio = abs(log10(freq_1) - log10(freq_2))) %>%
    slice_min(log_ratio, n = 10)
  plot_df <- df %>%
    semi_join(top20, by = "word") %>%
    bind_rows(common_words) %>%
    distinct(word, .keep_all = TRUE)

  ggplot(plot_df, aes(x = freq_1, y = freq_2)) +
    geom_point(aes(color = dominant), alpha = 0.4, size = 2) +
    geom_density_2d(color = "grey70", alpha = 0.3) +
    geom_text_repel(
      data = top20,
      aes(label = word),
      size = 4,
      fontface = "bold",
      color = "black",
      max.overlaps = Inf
    ) +
    geom_text_repel(
      data = common_words,
      aes(label = word),
      size = 3,
      color = "grey20",
      fontface = "italic",
      max.overlaps = Inf
    ) +
    scale_x_log10(labels = percent_format()) +
    scale_y_log10(labels = percent_format()) +
    scale_color_manual(
      values = c("1" = "#1f77b4", "2" = "#d62728", "equal" = "grey40"),
      name = "More frequent in"
    ) +
    geom_abline(color = "red", linetype = "dashed") +
    labs(
      x = paste("Frequency in", comm_1),
      y = paste("Frequency in", comm_2),
      title = paste(
        "Word Frequency Comparison Between Communities",
        comm_1,
        "and",
        comm_2
      ),
      subtitle = "Log-odds distinctive words (bold) and common words (italic)"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "bottom",
      panel.grid.minor = element_blank()
    )
}


plan(orig_plan)
gc()
