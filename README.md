# Descriptive-Statistics-Calculator
A Shiny app for descriptive statistics in event selection

## Features

- **Flexible import** - one or two Excel files (.xlsx/.xls); merge them on any matching columns (left, inner, or full join)
- **QC filtering** - keep only rows passing QC flags, or blank individual values per variable when its flag fails
- **Group-wise summaries** - mean, SD, SEM, min, max, and n for any numeric variable across any combination of factors
- **Variable splitting** - split one variable by a factor (e.g. defoliation by insect) into separate columns
- **Bar plots** - means with SE/SD error bars, grouped by any factors, with optional raw data points
- **Export** - download summary tables as CSV and plots as PNG

## Quick start

```r
# Install dependencies (first time only)
install.packages(c("shiny", "bslib", "readxl", "dplyr", "tidyr", "ggplot2", "DT"))

# Run
shiny::runGitHub("Descriptive-Statistics-Calculator", "Jiangyutong1203")
