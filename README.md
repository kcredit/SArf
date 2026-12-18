# SArf: Spatial Autoregressive Random Forest

[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![R](https://img.shields.io/badge/R-%3E%3D%204.0.0-blue.svg)](https://www.r-project.org/)

## Overview

SArf implements a **Spatial Autoregressive Random Forest** methodology that treats random forests as flexible spatial autoregressive (SAR) models. The package provides:

- 🗺️ **Spatial cross-validation** with within-fold spatial lags and a choice of methods (blocks with a buffer, leave-ball-out, Hilbert, k-means)
- 📊 **Model comparison** framework (RF vs OLS/SAR/SEM/SAC)
- 📈 **Variable importance** with bootstrap confidence intervals
- 🎯 **ALE plots** showing non-linear relationships with uncertainty
- 🌍 **Interactive maps** for visualizing spatial patterns
- ✅ **Complete workflow** from Moran's I test to publication-ready outputs

## Installation

```r
# Install from GitHub
# install.packages("devtools")
devtools::install_github("kcredit/SArf")
```

## Quick Start

```r
library(SArf)
library(sf)

# Load data (included with package)
data_path <- system.file("extdata", "model_data.shp", package = "SArf")
data <- st_read(data_path)

# Run complete spatial analysis
results <- SArf(
  formula = HRI_gaus_p ~ In22_ED + NoAuto_p + POPD + log_dist + ov60 + nonIrish,
  data = data,
  k_neighbors = 10,
  n_folds = 3,
  n_bootstrap = 5,
  cv_method = "block",   # or "lbo", "hilbert", "kmeans"
  block_range = 3000     # metres, for this dataset
)

# View results
print(results)
results$model_comparison
results$fold_plots            # Folds that were actually used
results$importance_plot
results$ale_plots
results$leaflet_map

# View FULL spatial model results (coefficients, p-values, etc.)
show_models(results)           # All models
show_models(results, "sar")    # Just SAR model
summary(results$sar_model)     # Alternative way

# Save outputs
dir.create("output", showWarnings = FALSE)
ggsave("output/importance_plot.png", results$importance_plot)
write.csv(results$model_comparison, "output/model_comparison.csv")
```

## Choosing a Cross-Validation Method

`cv_method` sets how training and test data are separated, and `buffer` sets the
exclusion distance: training observations within this distance of any test
observation are dropped.

| `cv_method` | How it works | Default `buffer` | When to use it |
|---|---|---|---|
| `"block"` (default) | Contiguous blocks from `blockCV` | Median distance to the `k_neighbors`-th nearest neighbour | Predicting places with no observed outcomes nearby, for medium or large datasets |
| `"lbo"` | Leave-ball-out: each observation is predicted on its own | Same as above | Same question as above, for small datasets or with `lbo_sample` |
| `"hilbert"` | Test folds spread evenly over the study area | 0 | Filling gaps between nearby observations |
| `"kmeans"` | k-means clusters of the coordinates | 0 | Predicting a whole unobserved district |

- Accuracy can differ a lot between methods, so report the method and buffer with your results.
- `"lbo"` fits one forest per test observation. Set `lbo_sample` (e.g. 500) to test a random sample.
- `buffer` and `block_range` are in the units of the data's CRS. Use a local projected CRS
  in metres. Distances in Web Mercator (EPSG:3857) are not true metres.
- `plot(results, which = "folds")` maps the folds that were actually used.

## Origin & Real-World Application

**SArf was developed as part of the Health Rating Index project for Dublin, Ireland.**

This package emerged from research analyzing environmental health burdens and benefits across 3,000+ small areas in Dublin. The methodology and package were created to properly handle spatial autocorrelation in health-environment relationships while capturing non-linear effects that traditional spatial econometric models miss.

**📊 Full Project:** [Health Rating Index for Dublin](https://github.com/kcredit/health-rating-index)
- Complete analysis code
- Full datasets (air quality, noise, accessibility, deprivation)
- Reproducible workflow
- Publication materials

**📖 Publication:** Credit, K., Kaur, D., and Eccles, E. (2026). "Analysing urban inequalities in environment and health at the neighbourhood scale in Dublin through a new open-access 'Health Rating Index'." *Wellbeing, Space and Society*, 10, 100356. DOI: [10.1016/j.wss.2026.100356](https://doi.org/10.1016/j.wss.2026.100356)

The sample data included with this package (`dublin_sample.shp`) is a subset of 100 small areas from the full Dublin analysis, allowing users to quickly test the package and understand the methodology.

## Citation

If you use SArf in your research, please cite:

```bibtex
@software{sarf2026,
  title = {SArf: Spatial Autoregressive Random Forest},
  author = {Credit, Kevin},
  year = {2026},
  url = {https://github.com/kcredit/SArf}
}
```

And if applicable, the methodological paper:

```bibtex
@article{credit2026health,
  title = {Analysing urban inequalities in environment and health at the neighbourhood scale in Dublin through a new open-access 'Health Rating Index'},
  author = {Credit, Kevin and Kaur, Damanpreet and Eccles, Emma},
  journal = {Wellbeing, Space and Society},
  volume = {10},
  pages = {100356},
  year = {2026},
  doi = {10.1016/j.wss.2026.100356}
}
```

## Documentation

- [Quick Reference](QUICK_REFERENCE.md)
- [Getting Started Vignette](vignettes/getting-started.Rmd)
- [Package Summary](PACKAGE_SUMMARY.md)
- [Changelog](CHANGELOG.md)

## License

MIT License - see [LICENSE](LICENSE) file.

## Troubleshooting

**ggplot2 conflict?** If you see errors about "Incompatible methods" or "non-numeric argument to binary operator":

```r
# Restart R, then load in this order:
library(sf)
library(dplyr)
library(SArf)
```

See [TROUBLESHOOTING_GGPLOT2.md](../TROUBLESHOOTING_GGPLOT2.md) for detailed solutions.

## AI Assistance Disclosure

This repository and code was developed with assistance from [Claude Code](https://claude.ai/claude-code). All AI-generated code was reviewed, tested, and validated by the author, who takes full responsibility for the accuracy and reproducibility of all computational results.

## Contact

Kevin Credit - kevin.credit@mu.ie - Maynooth University
