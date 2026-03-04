# Consumer Research Toolkit

An R package for automating quantitative consumer research reporting, 
including weighted statistical summaries, multiple chart types, and HTML report generation.

## Features

- Weighted categorical summaries with filtering and custom ordering
- Automated generation of bar, pie, stacked, and rating charts
- HTML and TXT report generation
- Sankey diagram data preparation
- Open response and visit feedback summarization

## Main Functions

| Function | Description |
|---|---|
| `generate_graphs()` | Main function to automate multiple chart generation from a config list |
| `summarize_categorical_pct()` | Weighted percentage summaries by category |
| `summarize_visit_feedback()` | Visit feedback aggregation |
| `summarize_open_response()` | Open-ended response summarization |
| `bar_chart()` | Weighted bar chart generation |
| `pie_chart()` | Pie chart generation |
| `rating_plot()` | Positive/negative rating visualization |

## Example Usage
```r
config <- list(
  list(
    data = my_data,
    data_type = "pct",
    plot_type = "bar",
    col_name = "category",
    output_path = "outputs/"
  )
)

generate_graphs(config, interactive = FALSE)
```

## Built With

R · Tidyverse · ggplot2 · plotly · rlang · purrr
