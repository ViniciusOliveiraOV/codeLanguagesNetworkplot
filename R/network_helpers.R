# Check whether an R package is installed before using it.
# If the package is missing, show a clear installation message.
require_package <- function(package) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop(
      "Package '", package, "' is required. Install it with install.packages('",
      package, "').",
      call. = FALSE
    )
  }
}

# Convert a context column name into a readable label.
# Example: "web_frontend" becomes "web frontend".
format_context_name <- function(context_name) {
  gsub("_", " ", context_name)
}

# Safely read a vertex attribute from a graph.
# If the attribute does not exist, return a default value for every node.
vertex_attr_or <- function(graph, attr_name, default = NA_character_) {
  require_package("igraph")

  if (attr_name %in% igraph::vertex_attr_names(graph)) {
    igraph::vertex_attr(graph, attr_name)
  } else {
    rep(default, igraph::vcount(graph))
  }
}

# Safely read edge weights from a graph.
# If no weight column exists, treat every relationship as weight 1.
edge_weights_or_one <- function(graph) {
  require_package("igraph")

  if ("weight" %in% igraph::edge_attr_names(graph)) {
    igraph::E(graph)$weight
  } else {
    rep(1, igraph::ecount(graph))
  }
}

# Read a CSV file that describes programming languages.
# The file must contain a name column because igraph uses it as the node id.
read_language_list <- function(path) {
  # Stop early if the language data file path is wrong.
  if (!file.exists(path)) {
    stop("Could not find language list file: ", path, call. = FALSE)
  }

  # Load language details into R as a data frame.
  languages <- read.csv(path, stringsAsFactors = FALSE)

  # Check that every language has a name.
  if (!"name" %in% names(languages)) {
    stop("Language list must contain a 'name' column.", call. = FALSE)
  }

  languages
}

# Read a CSV file that describes relationships between programming languages.
# The file must contain source and target columns.
read_language_relationships <- function(path) {
  # Stop early if the relationship file path is wrong.
  if (!file.exists(path)) {
    stop("Could not find relationship file: ", path, call. = FALSE)
  }

  # Load the relationship data into R as a data frame.
  relationships <- read.csv(path, stringsAsFactors = FALSE)

  # Check that the required columns exist before building the graph.
  required_columns <- c("source", "target")
  missing_columns <- setdiff(required_columns, names(relationships))

  if (length(missing_columns) > 0) {
    stop(
      "Relationship file is missing column(s): ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  relationships
}

# Read a CSV file that scores language fit by software development context.
# Scores use a simple 0 to 5 scale where 5 means strongest fit.
read_context_fit <- function(path) {
  # Stop early if the context fit file path is wrong.
  if (!file.exists(path)) {
    stop("Could not find context fit file: ", path, call. = FALSE)
  }

  # Load the context scoring data into R as a data frame.
  fit <- read.csv(path, stringsAsFactors = FALSE)

  # Check that the rows can be connected back to the language list.
  if (!"language" %in% names(fit)) {
    stop("Context fit file must contain a 'language' column.", call. = FALSE)
  }

  # Convert every context score column to numeric values.
  context_columns <- setdiff(names(fit), "language")
  fit[context_columns] <- lapply(fit[context_columns], as.numeric)

  fit
}

# Check that relationship and context files only reference known languages.
# This prevents spelling mistakes from silently creating bad nodes.
validate_language_data <- function(languages, relationships, context_fit) {
  # Store the official language names from the language table.
  known_languages <- languages$name

  # Find relationship endpoints that are not listed as language nodes.
  relationship_names <- unique(c(relationships$source, relationships$target))
  unknown_relationship_names <- setdiff(relationship_names, known_languages)

  if (length(unknown_relationship_names) > 0) {
    stop(
      "Relationships reference unknown language(s): ",
      paste(unknown_relationship_names, collapse = ", "),
      call. = FALSE
    )
  }

  # Find context score rows that are not listed as language nodes.
  unknown_context_names <- setdiff(context_fit$language, known_languages)

  if (length(unknown_context_names) > 0) {
    stop(
      "Context fit file references unknown language(s): ",
      paste(unknown_context_names, collapse = ", "),
      call. = FALSE
    )
  }

  invisible(TRUE)
}

# Build an igraph network from language nodes and relationship edges.
# directed = FALSE means connections are interpreted as shared relationships.
build_language_network <- function(relationships, languages, directed = FALSE) {
  require_package("igraph")
  igraph::graph_from_data_frame(
    relationships,
    directed = directed,
    vertices = languages
  )
}

# Calculate simple measures that describe the whole language network.
# The result is returned as a one-row data frame for easy printing/exporting.
network_summary <- function(graph) {
  require_package("igraph")

  # Store edge weights once so the same meaning is reused in all summary values.
  weights <- edge_weights_or_one(graph)

  data.frame(
    languages = igraph::vcount(graph),
    relationships = igraph::ecount(graph),
    density = round(igraph::edge_density(graph), 3),
    connected_groups = igraph::components(graph)$no,
    average_connections = round(mean(igraph::degree(graph)), 2),
    total_relationship_weight = sum(weights),
    average_relationship_weight = round(mean(weights), 2)
  )
}

# Calculate measures for each programming language in the network.
# These measures help identify central languages and ecosystem bridges.
language_measures <- function(graph) {
  require_package("igraph")

  # Pull optional language details from the node data.
  family <- vertex_attr_or(graph, "family")
  paradigm <- vertex_attr_or(graph, "paradigm")
  typing <- vertex_attr_or(graph, "typing")
  primary_context <- vertex_attr_or(graph, "primary_context")

  # Use edge weights for relationship strength, but use unweighted paths for
  # betweenness/closeness so the measures stay intuitive while learning.
  weights <- edge_weights_or_one(graph)

  data.frame(
    name = igraph::V(graph)$name,
    family = family,
    paradigm = paradigm,
    typing = typing,
    primary_context = primary_context,
    connections = igraph::degree(graph),
    relationship_strength = igraph::strength(graph, weights = weights),
    betweenness = round(igraph::betweenness(graph, weights = NA), 2),
    closeness = round(igraph::closeness(graph, weights = NA, normalized = TRUE), 3),
    row.names = NULL
  )
}

# Build a recommendation table for every software development context.
# This shows where each language serves well or less directly.
context_recommendations <- function(context_fit, top_n = 4) {
  # Identify every scoring column except the language name column.
  context_columns <- setdiff(names(context_fit), "language")

  # Create an empty list that will hold one result row per context.
  rows <- vector("list", length(context_columns))

  for (i in seq_along(context_columns)) {
    # Work with one context at a time.
    context <- context_columns[i]
    scores <- context_fit[[context]]

    # Find the strongest languages for this context.
    ordered <- order(scores, decreasing = TRUE)
    best_languages <- context_fit$language[ordered][seq_len(min(top_n, length(ordered)))]

    # Find languages with weak fit scores for this context.
    weak_languages <- context_fit$language[scores <= 1]

    # Store the context result as a small data frame.
    rows[[i]] <- data.frame(
      context = format_context_name(context),
      strongest_fit = paste(best_languages, collapse = ", "),
      weak_or_indirect_fit = if (length(weak_languages) == 0) {
        "No very weak fits in this starter dataset"
      } else {
        paste(weak_languages, collapse = ", ")
      },
      strong_fit_count = sum(scores >= 4),
      average_fit = round(mean(scores), 2),
      stringsAsFactors = FALSE
    )
  }

  # Combine the list of rows into one table.
  do.call(rbind, rows)
}

# Turn language network and context scores into plain-language insights.
# This connects the numbers to real software development decisions.
language_insights <- function(graph, measures, context_fit) {
  require_package("igraph")

  # Find the language with the most direct relationships in the network.
  most_connected <- measures[which.max(measures$connections), ]

  # Find the language with the strongest weighted relationship total.
  strongest_relationships <- measures[which.max(measures$relationship_strength), ]

  # Find the language that bridges paths between different language clusters.
  main_bridge <- measures[which.max(measures$betweenness), ]

  # Find the most versatile language by adding all context fit scores.
  context_columns <- setdiff(names(context_fit), "language")
  fit_totals <- rowSums(context_fit[context_columns])
  most_versatile <- context_fit$language[which.max(fit_totals)]

  # Find the context with the fewest strong language fits.
  strong_fit_counts <- colSums(context_fit[context_columns] >= 4)
  most_specialized_context <- names(strong_fit_counts)[which.min(strong_fit_counts)]

  # Find the strongest pair relationship in the language graph.
  edge_table <- igraph::as_data_frame(graph, what = "edges")
  weights <- edge_weights_or_one(graph)
  strongest_edge <- edge_table[which.max(weights), ]
  strongest_pair <- paste0(
    strongest_edge$from,
    " <-> ",
    strongest_edge$to,
    " (weight ",
    max(weights),
    ")"
  )

  # Return insights as a data frame so they can be printed or exported.
  data.frame(
    practical_question = c(
      "Which language is most connected in this map?",
      "Which language has the strongest relationship total?",
      "Which language bridges different ecosystems?",
      "Which language is most versatile across contexts?",
      "Which context is most specialized in this dataset?",
      "Which pair has the strongest relationship?"
    ),
    answer = c(
      most_connected$name,
      strongest_relationships$name,
      main_bridge$name,
      most_versatile,
      format_context_name(most_specialized_context),
      strongest_pair
    ),
    practical_use = c(
      "A useful language to study when comparing many ecosystems.",
      "Often overlaps with many nearby languages or workflows.",
      "Helps explain how separate language communities connect.",
      "A good candidate for broad learning and prototyping.",
      "Usually needs more careful language choice for the job.",
      "Shows a strong influence, interoperability, or domain overlap."
    ),
    stringsAsFactors = FALSE
  )
}

# Save analysis tables to CSV files in the output folder.
# CSV files are useful because they can be opened in Excel or reused later.
save_analysis_outputs <- function(measures, insights, recommendations,
                                  output_dir = "output") {
  # Create the output folder if it does not exist yet.
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  # Define output file paths in one place.
  measures_path <- file.path(output_dir, "language_measures.csv")
  insights_path <- file.path(output_dir, "language_insights.csv")
  recommendations_path <- file.path(output_dir, "context_recommendations.csv")

  # Write the tables without row numbers to keep the CSV files clean.
  write.csv(measures, measures_path, row.names = FALSE)
  write.csv(insights, insights_path, row.names = FALSE)
  write.csv(recommendations, recommendations_path, row.names = FALSE)

  # Return the created paths so the main script can print them.
  c(
    measures = measures_path,
    insights = insights_path,
    recommendations = recommendations_path
  )
}

# Draw the language relationship network and optionally save it to an image.
# Nodes are programming languages, and edges are language relationships.
plot_language_network <- function(graph, output_path = NULL) {
  require_package("igraph")

  # Use a fixed seed so the layout is repeatable each time you run the script.
  set.seed(42)

  # Choose a force-directed layout, where related languages appear closer.
  layout <- igraph::layout_with_fr(graph)

  # Make highly connected languages slightly larger in the plot.
  connections <- igraph::degree(graph)
  vertex_size <- 12 + (connections * 2.5)

  # Color languages by family so language ecosystems are easier to scan.
  family <- vertex_attr_or(graph, "family", default = "Unknown")
  family[is.na(family) | family == ""] <- "Unknown"
  families <- sort(unique(family))
  palette <- c(
    "#2f80ed",
    "#27ae60",
    "#f2994a",
    "#9b51e0",
    "#eb5757",
    "#00a6a6",
    "#6b7280",
    "#f2c94c",
    "#56ccf2",
    "#bb6bd9",
    "#219653",
    "#d97706"
  )
  family_colors <- setNames(rep(palette, length.out = length(families)), families)
  vertex_color <- family_colors[family]

  # Scale edge thickness so stronger relationships are easier to see.
  weights <- edge_weights_or_one(graph)
  edge_width <- 0.8 + (weights / max(weights)) * 4

  # When an output path is provided, open a PNG device before plotting.
  if (!is.null(output_path)) {
    dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
    png(output_path, width = 1400, height = 1000)
    on.exit(dev.off(), add = TRUE)
  }

  # Use tighter margins so the graph has more room in the image.
  old_par <- par(mar = c(1, 1, 4, 1))
  on.exit(par(old_par), add = TRUE)

  # Draw the network with readable colors, labels, and sizing.
  plot(
    graph,
    layout = layout,
    vertex.color = vertex_color,
    vertex.frame.color = "#1f2933",
    vertex.label.color = "#111827",
    vertex.label.cex = 0.8,
    vertex.size = vertex_size,
    edge.color = "#9ca3af",
    edge.width = edge_width,
    main = "Programming Language Relationship Network"
  )

  # Add a legend so the node colors have practical meaning.
  legend(
    "bottomleft",
    legend = names(family_colors),
    col = unname(family_colors),
    pch = 19,
    pt.cex = 1.2,
    cex = 0.72,
    bty = "n",
    title = "Family"
  )

  # Return the output path invisibly so the function can be reused in scripts.
  invisible(output_path)
}

# Draw a heatmap showing how well each language fits each development context.
# Darker cells mean stronger fit, while lighter cells mean weaker fit.
plot_context_heatmap <- function(context_fit, output_path = NULL) {
  # Identify every scoring column except the language name column.
  context_columns <- setdiff(names(context_fit), "language")

  # Convert the score table into a matrix that image() can plot.
  score_matrix <- as.matrix(context_fit[context_columns])
  rownames(score_matrix) <- context_fit$language

  # Reverse row order so the first language appears at the top of the plot.
  display_matrix <- score_matrix[nrow(score_matrix):1, , drop = FALSE]

  # Create a color scale where 0 is light and 5 is dark.
  colors <- grDevices::colorRampPalette(
    c("#f9fafb", "#bfdbfe", "#2563eb", "#111827")
  )(6)

  # When an output path is provided, open a PNG device before plotting.
  if (!is.null(output_path)) {
    dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
    png(output_path, width = 1600, height = 1800)
    on.exit(dev.off(), add = TRUE)
  }

  # Leave enough margin room for long language and context names.
  old_par <- par(mar = c(10, 12, 4, 2))
  on.exit(par(old_par), add = TRUE)

  # Draw the heatmap without default axes so we can label it clearly.
  image(
    x = seq_along(context_columns),
    y = seq_len(nrow(display_matrix)),
    z = t(display_matrix),
    col = colors,
    breaks = seq(-0.5, 5.5, by = 1),
    axes = FALSE,
    xlab = "",
    ylab = "",
    main = "Language Fit by Software Development Context"
  )

  # Add readable axis labels for contexts and languages.
  axis(
    1,
    at = seq_along(context_columns),
    labels = format_context_name(context_columns),
    las = 2,
    cex.axis = 0.78
  )
  axis(
    2,
    at = seq_len(nrow(display_matrix)),
    labels = rownames(display_matrix),
    las = 2,
    cex.axis = 0.78
  )

  # Add the numeric score to every cell so the chart is also readable as data.
  for (row_index in seq_len(nrow(display_matrix))) {
    for (col_index in seq_along(context_columns)) {
      score <- display_matrix[row_index, col_index]
      text_color <- if (score >= 4) "#ffffff" else "#111827"
      text(col_index, row_index, labels = score, cex = 0.65, col = text_color)
    }
  }

  # Add a simple note explaining the scoring scale.
  mtext("Score scale: 0 = poor fit, 5 = strong fit", side = 3, line = 0.3, cex = 0.85)

  # Return the output path invisibly so the function can be reused in scripts.
  invisible(output_path)
}

# Draw a second network connecting languages to contexts where they fit well.
# This plot makes intersections between languages and use cases more visible.
plot_language_context_network <- function(context_fit, threshold = 4,
                                          output_path = NULL) {
  require_package("igraph")

  # Identify every scoring column except the language name column.
  context_columns <- setdiff(names(context_fit), "language")

  # Create one edge for each language-context pair above the threshold.
  edge_rows <- list()
  for (context in context_columns) {
    strong_rows <- context_fit[context_fit[[context]] >= threshold, ]
    if (nrow(strong_rows) > 0) {
      edge_rows[[context]] <- data.frame(
        source = strong_rows$language,
        target = format_context_name(context),
        weight = strong_rows[[context]],
        stringsAsFactors = FALSE
      )
    }
  }
  edges <- do.call(rbind, edge_rows)

  # Build a vertex table that marks nodes as either languages or contexts.
  language_nodes <- unique(edges$source)
  context_nodes <- unique(edges$target)
  vertices <- data.frame(
    name = c(language_nodes, context_nodes),
    node_type = c(
      rep("Language", length(language_nodes)),
      rep("Context", length(context_nodes))
    ),
    stringsAsFactors = FALSE
  )

  # Build the bipartite-style graph from the edge and vertex tables.
  context_graph <- igraph::graph_from_data_frame(
    edges,
    directed = FALSE,
    vertices = vertices
  )

  # Place language nodes on the left and context nodes on the right.
  layout <- matrix(0, nrow = igraph::vcount(context_graph), ncol = 2)
  node_names <- igraph::V(context_graph)$name
  language_index <- node_names %in% language_nodes
  context_index <- node_names %in% context_nodes
  layout[language_index, 1] <- 0
  layout[context_index, 1] <- 1
  layout[language_index, 2] <- seq(0, 1, length.out = sum(language_index))
  layout[context_index, 2] <- seq(0, 1, length.out = sum(context_index))

  # Keep nodes compact because this plot uses a dense two-column layout.
  vertex_size <- ifelse(igraph::V(context_graph)$node_type == "Context", 8, 4)

  # Use distinct colors for language and context nodes.
  vertex_color <- ifelse(
    igraph::V(context_graph)$node_type == "Context",
    "#f2994a",
    "#2f80ed"
  )

  # Move labels outside the nodes to keep the two-column plot readable.
  label_degree <- ifelse(
    igraph::V(context_graph)$node_type == "Context",
    0,
    pi
  )
  label_distance <- ifelse(
    igraph::V(context_graph)$node_type == "Context",
    0.7,
    0.9
  )

  # Scale edge thickness by fit score.
  edge_width <- 0.8 + (igraph::E(context_graph)$weight / 5) * 3

  # When an output path is provided, open a PNG device before plotting.
  if (!is.null(output_path)) {
    dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
    png(output_path, width = 1500, height = 1000)
    on.exit(dev.off(), add = TRUE)
  }

  # Use margins that leave room for the title and labels.
  old_par <- par(mar = c(1, 1, 4, 1))
  on.exit(par(old_par), add = TRUE)

  # Draw the context network with curved edges to reduce overlap.
  plot(
    context_graph,
    layout = layout,
    vertex.color = vertex_color,
    vertex.frame.color = "#111827",
    vertex.label.color = "#111827",
    vertex.label.cex = 0.78,
    vertex.label.degree = label_degree,
    vertex.label.dist = label_distance,
    vertex.size = vertex_size,
    edge.color = "#9ca3af",
    edge.curved = 0.18,
    edge.width = edge_width,
    rescale = FALSE,
    xlim = c(-0.25, 1.25),
    ylim = c(-0.03, 1.03),
    main = paste0(
      "Languages Connected to Strong-Fit Contexts (score >= ",
      threshold,
      ")"
    )
  )

  # Add a tiny legend explaining the two node types.
  legend(
    "bottomleft",
    legend = c("Language", "Context"),
    col = c("#2f80ed", "#f2994a"),
    pch = 19,
    pt.cex = c(1, 1.5),
    cex = 0.8,
    bty = "n"
  )

  # Return the output path invisibly so the function can be reused in scripts.
  invisible(output_path)
}
