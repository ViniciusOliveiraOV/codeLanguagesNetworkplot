# Networkplot

A small R project for learning network analysis with `igraph`.

The practical example is a programming language landscape. Each language is a
node, and each connection represents influence, interoperability, shared
ecosystem, workflow overlap, or domain overlap.

This is not an exhaustive list of every programming language in the world.
It is a curated starter dataset designed so you can learn R, understand the
network structure, and expand the data over time.

## How To Run

In PowerShell, first move into the project folder.
Replace `C:\path\to\networkplot` with the folder where you cloned or saved this
project:

```powershell
cd "C:\path\to\networkplot"
```

Then run this command exactly, including the first `&`:

```powershell
& "C:\Program Files\R\R-4.6.0\bin\R.exe" --vanilla -f SNA.R
```

In PowerShell, the `&` is required because the R path is inside quotes. Without
it, PowerShell treats the path as text and then fails when it sees `--vanilla`.

If you already have R on your system `PATH`, you can also use the shorter
`Rscript` command from inside the project folder:

```powershell
Rscript SNA.R
```

Or open `SNA.R` in VS Code and run the file.

The script will:

1. Read programming languages from `data/programming_languages.csv`.
2. Read language relationships from `data/language_relationships.csv`.
3. Read context fit scores from `data/context_fit.csv`.
4. Build a programming language network.
5. Print network measures and practical insights.
6. Save CSV results and three plots to the `output/` folder.

## How To See The Visual Plots

After running `SNA.R`, open the output folder:

```powershell
explorer .\output
```

Then double-click these image files:

```text
language_relationship_network.png
context_fit_heatmap.png
language_context_network.png
```

You can also open one directly from PowerShell:

```powershell
Invoke-Item .\output\language_relationship_network.png
Invoke-Item .\output\context_fit_heatmap.png
Invoke-Item .\output\language_context_network.png
```

## Project Structure

```text
networkplot/
  SNA.R                 Main script to run
  R/
    network_helpers.R   Reusable functions
  data/
    programming_languages.csv  Language attributes
    language_relationships.csv Language-to-language relationships
    context_fit.csv            Scores by software development context
  output/
    language_relationship_network.png  Generated when the script runs
    context_fit_heatmap.png            Generated when the script runs
    language_context_network.png       Generated when the script runs
    language_measures.csv              Generated when the script runs
    language_insights.csv              Generated when the script runs
    context_recommendations.csv        Generated when the script runs
```

## Practical Questions This Can Answer

1. Which languages are most connected to other languages?
2. Which languages bridge different ecosystems?
3. Which languages are strong fits for each software development context?
4. Which contexts have many good language options?
5. Which contexts require more careful language selection?
6. Which languages overlap in purpose but differ in philosophy or ecosystem?

## Ideas For Expansion

1. Add more languages to `data/programming_languages.csv`.
2. Add more relationships to `data/language_relationships.csv`.
3. Add new contexts to `data/context_fit.csv`, such as AI engineering or security.
4. Split relationship types into separate plots.
5. Create a Shiny app so you can filter by context or language family.
6. Compare language ecosystems over time by adding a year or decade column.
