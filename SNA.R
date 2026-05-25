# Programming Language Network Analysis starter project

# Load the custom functions stored in the R/ folder.
# This keeps the main script short and easier to read.
source("R/network_helpers.R")

# This project models programming languages as a network.
# Each language is a node, and each relationship is an edge.

# Important learning note:
# An exhaustive map of every language in the world would be very large.
# This starter dataset is curated so it is easy to understand and expand.

# Read the programming language data.
# This gives each language extra information such as family and paradigm.
languages <- read_language_list("data/programming_languages.csv")

# Read relationships between languages.
# Edges can mean influence, interoperability, shared ecosystem, or domain overlap.
relationships <- read_language_relationships("data/language_relationships.csv")

# Read language fit scores across software development contexts.
# Scores run from 0 to 5, where 5 means the language is a strong fit.
context_fit <- read_context_fit("data/context_fit.csv")

# Check that all files reference the same set of language names.
# This catches typos before the graph is created.
validate_language_data(languages, relationships, context_fit)

# Convert the relationship table into an igraph network object.
# directed = FALSE keeps the map focused on shared connections.
language_network <- build_language_network(
  relationships,
  languages = languages,
  directed = FALSE
)

# Print basic information about the whole language network.
# This helps you understand the size and density of the graph.
cat("\nLanguage network summary\n")
summary_table <- network_summary(language_network)
print(summary_table)

# Print measurements for each programming language in the network.
# Connections count related languages; strength uses the relationship weights.
cat("\nLanguage measures, sorted by relationship strength\n")
measures <- language_measures(language_network)
print(measures[order(-measures$relationship_strength), ])

# Print practical language/context recommendations.
# This helps compare where languages serve well or less directly.
cat("\nContext recommendations\n")
recommendations <- context_recommendations(context_fit)
print(recommendations)

# Translate the graph and context scores into practical questions.
# This connects the analysis to software development decisions.
cat("\nLanguage insights\n")
insights <- language_insights(language_network, measures, context_fit)
print(insights)

# Save the analysis tables as CSV files.
# You can open these files in Excel or use them in another R script.
saved_files <- save_analysis_outputs(
  measures,
  insights,
  recommendations,
  output_dir = "output"
)

# Create a network plot of relationships between languages.
# The image is written to the output/ folder.
plot_language_network(
  language_network,
  output_path = "output/language_relationship_network.png"
)

# Create a heatmap of language fit across software development contexts.
# This plot shows strong and weak fits at a glance.
plot_context_heatmap(
  context_fit,
  output_path = "output/context_fit_heatmap.png"
)

# Create a network connecting languages to their strongest contexts.
# This plot highlights practical intersections between languages and use cases.
plot_language_context_network(
  context_fit,
  threshold = 4,
  output_path = "output/language_context_network.png"
)

# Let the user know where the generated files were saved.
cat("\nFiles saved\n")
cat("- Relationship network: output/language_relationship_network.png\n")
cat("- Context heatmap: output/context_fit_heatmap.png\n")
cat("- Language/context network: output/language_context_network.png\n")
cat("- Measures:", saved_files["measures"], "\n")
cat("- Insights:", saved_files["insights"], "\n")
cat("- Recommendations:", saved_files["recommendations"], "\n")
