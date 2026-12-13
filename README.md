
<!-- README.md is generated from README.Rmd. Please edit that file -->

# cellviability <img src="man/figures/logo.png" width="175" height="200" align="right"/>

<!-- badges: start -->

<a
href="https://github.com/yen-kim/cellviability/actions/workflows/R-CMD-check.yaml"
target="_blank"><img
src="https://github.com/yen-kim/cellviability/actions/workflows/R-CMD-check.yaml/badge.svg"
alt="R-CMD-check" /></a>
<a href="https://lifecycle.r-lib.org/articles/stages.html#experimental"
target="_blank"><img
src="https://img.shields.io/badge/lifecycle-experimental-orange.svg"
alt="Lifecycle: experimental" /></a>
<a href="https://doi.org/10.5281/zenodo.21808255" target="_blank"><img
src="https://zenodo.org/badge/DOI/10.5281/zenodo.21820265.svg"
alt="DOI" /></a> <!-- badges: end -->

An R toolkit for analyzing cell viability experiments, including
dose-response modelling, IC50 estimation, statistical testing, data
visualization, and drug combination synergy analysis.

`cellviability` is designed to facilitate the analysis of cell-based
drug screening experiments. The package provides functions for fitting
dose-response models, estimating IC50 values, visualizing regression
curves, comparing treatment groups, and evaluating drug synergy using
commonly used pharmacological models.

## Features

- Fit four-parameter log-logistic (4PL) dose-response models
- Estimate IC50 values for single and multiple samples
- Generate publication-ready dose-response plots
- Compare cell viability across treatment groups
- Calculate global and pairwise p-values
- Add IC50 and p-value annotations to plots
- Evaluate drug-combination synergy (using ZIP, HSA, Bliss, Loewe)

## Installation

To get the latest in-development features, install the development
version from GitHub:

``` r
if (!requireNamespace("devtools", quietly = TRUE)) {
  install.packages("devtools")
}

devtools::install_github("yen-kim/cellviability")
```

This package is also accessible for download via Zenodo at
<a href="https://doi.org/10.5281/zenodo.21808255"
target="_blank">https://doi.org/10.5281/zenodo.21808255</a>.

## Main Functions

### Dose-Response Modelling

- `get_fitting_model_single()`
  - Fits a four-parameter log-logistic (LL.4) model.
  - Estimates IC50 values.
  - Returns fitted curve predictions and prediction tables for
    visualization.
- `get_fitting_model_multiple()`
  - Fits multiple LL.4 models simultaneously.
  - Calculates IC50 values for all samples.
  - Returns fitted curve predictions and prediction tables for
    visualization.

### Visualization

- `draw_linear_regression()`: Generates dose-response plots for a single
  sample.
- `draw_linear_regression_multiple()`: Generates dose-response plots for
  multiple samples.
- `add_IC50()`: Adds IC50 reference lines and labels to plots.
- `add_pvalue()`: Adds pairwise p-value annotations to plots.

### Statistical Testing

- `get_pvalue()`
  - Performs ANOVA or Kruskal-Wallis testing.
  - Performs pairwise comparisons between groups.
  - Returns global and pairwise p-values.

### Drug Synergy Analysis

- `get_synergistic()`
  - Calculates synergy scores using:
    - ZIP
    - HSA
    - Bliss
    - Loewe
  - Generates heatmaps, contour plots, and surface plots.

## Included Example Datasets

The package includes synthetic datasets for demonstration and testing:

| Dataset                     | Description                       |
|-----------------------------|-----------------------------------|
| sample_df_single            | Single-drug dose-response dataset |
| sample_df_multiple          | Multi-drug dose-response dataset  |
| sample_df_synergy           | Two-drug combination matrix       |
| sample_fit_single_results   | Example fitting results           |
| sample_fit_multiple_results | Example fitting results           |
| sample_plot_single          | Example ggplot object             |
| sample_plot_multiple        | Example ggplot object             |
| sample_pvalue_multiple      | Example p-value analysis          |

## Example Workflow

### Single Dose-Response Analysis

``` r
library(cellviability)

data("sample_df_single")

fit_res <- get_fitting_model_single(
  sample_df_single,
  output = "both"
)

fit_res$ic50
```

### Visualize the Dose-Response Curve

``` r
plot_single <- draw_linear_regression(
  data = sample_df_single,
  predictions = fit_res$predictions
)

plot_single
```

### Add IC50

``` r
plot_single <- add_IC50(
  plot = plot_single,
  ic50 = fit_res$ic50
)

plot_single
```

### Multiple Dose-Response Analysis

``` r
data("sample_df_multiple")

fit_multi <- get_fitting_model_multiple(
  sample_df_multiple,
  output = "both"
)
```

### Plot Multiple Dose-Response Curves

``` r
plot_multi <- draw_linear_regression_multiple(
  data = sample_df_multiple,
  predictions = fit_multi$predictions
)

plot_multi
```

### Statistical Comparison Between Samples

``` r
pvals <- get_pvalue(
  sample_df_multiple,
  method = "anova"
)

pvals$global
pvals$pairwise
```

### Add Pairwise P-values to a Plot

``` r
plot_multi <- add_pvalue(
  plot = plot_multi,
  pvals = pvals$pairwise
)

plot_multi
```

### Drug Synergy Analysis

``` r
data("sample_df_synergy")

synergy_res <- get_synergistic(
  sample_df_synergy,
  model = "ZIP",
  plot = "heatmap"
)
```

View the results:

``` r
head(synergy_res$data)
```

Display the heatmap:

``` r
synergy_res$plot_zip
```

## Citation

If you use `cellviability` in your research, please cite:

> Nguyen, Y. T.-K., Le-Huynh, T.-L., & Theilgaard-Monch, K. (2026).
> cellviability: Tools for Cell Viability Analysis. \[Computer
> software\]. Zenodo. <a href="https://doi.org/10.5281/zenodo.21808255"
> target="_blank">https://doi.org/10.5281/zenodo.21808255</a>

## License

MIT License.

## Acknowledgements

This R package was produced with support from the
<a href="https://www.ku.dk/en" target="_blank">Copenhagen University</a>
through the
<a href="https://discover.ku.dk" target="_blank">DISCOVER PhD
program</a>.
