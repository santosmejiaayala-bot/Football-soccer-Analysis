# FIFA World Cup Explorer

## Overview

An interactive R Shiny application for exploring FIFA World Cup history at three levels: tournament/team performance, player performance, and individual match rosters.

## Features

- **Team performance:** compare goals, goal differential, and wins across tournaments with an interactive heatmap and selectable team/year comparisons.
- **Player analysis:** explore tournament scoring arcs for high-scoring players and inspect event counts by player and event type.
- **Match explorer:** select a match, inspect its roster, optionally filter to starters, and distinguish goal scorers from other players.

## Data

The app reads three CSV files from the project directory:

- `WorldCups.csv` — tournament-level summaries.
- `WorldCupMatches.csv` — match-level information and scores.
- `WorldCupPlayers.csv` — player roster and event information.

Keep the source and attribution information associated with the original data files when redistributing this project.

## Run locally

Install R, then install the packages used by the application:

```r
install.packages(c("tidyverse", "shiny", "plotly", "shinythemes"))
```

Open the project directory in RStudio and run:

```r
shiny::runApp()
```

The app expects the three CSV files to remain in the same directory as `app.R`.

## Implementation notes

The application uses Shiny reactive inputs and outputs, dplyr/tidyr data transformations, ggplot2 graphics, and Plotly for interactive exploration. Event parsing uses the codes present in the supplied CSV: `G` (goal), `W` (own goal), `P` (scored penalty), `MP` (missed penalty), `Y` (yellow card), `R` (red card), `RSY` (second-yellow dismissal), and `I`/`IH` and `O`/`OH` (substitutions, including half-time changes). The parser matches complete code-and-minute tokens, so one event type is not mistakenly counted as another.

## Limitations and possible extensions

- The app is descriptive and exploratory; it does not estimate causal effects or predict future tournament outcomes.
- Historical team names and event coding can vary across source records. Standardization decisions should be documented when making substantive comparisons.
- Useful extensions include automated data checks, tests for event parsing, and a hosted Shiny deployment.

## Files

- `app.R` — Shiny user interface, data processing, and server logic.
- `WorldCups.csv`, `WorldCupMatches.csv`, `WorldCupPlayers.csv` — project data.
