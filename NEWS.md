# SArf 0.2.0

## Bug fix that changes results

* Block cross-validation never used the `blockCV` folds. `SArf()` read `folds_ids`
  instead of `folds_list`, so its validity check always failed and it silently fell back
  to k-means clusters. The block map that `blockCV` drew did not show the folds that were
  used. Results from earlier versions come from k-means folds and should be rerun.

## New features

* `cv_method`: choose between `"block"` (default), `"lbo"` (leave-ball-out), `"hilbert"`
  and `"kmeans"`.
* `buffer`: training observations within this distance of a test observation are dropped.
  On by default for `"block"` and `"lbo"`. Set `cv_method = "kmeans"` to get results
  comparable to earlier versions.
* `lbo_sample`: test a random sample of observations with leave-ball-out.
* Folds are redrawn in every iteration instead of being fixed, so intervals also reflect
  differences between fold assignments. Accuracy by iteration is in
  `results$spatial_cv_results$metrics$by_iteration`.
* `results$fold_plots` and `plot(results, which = "folds")` map the folds that were used.

## Other changes

* k-means is no longer used automatically for datasets over 5,000 observations, and a
  failure to create folds is now an error instead of a silent fallback.
* Longitude/latitude data are projected to the local UTM zone instead of Web Mercator, so
  distances are in true metres.
* `results$spatial_cv_results$predictions` only holds test predictions. Training indices
  are in `results$spatial_cv_results$folds`.
* The pipe is now imported, so `dplyr` no longer has to be attached.
* Added unit tests.
* Requires blockCV 4.0-0 or later. Earlier versions draw different random blocks, so
  results would not match those reported with this version.

# SArf 1.0.0

## Initial Release

First public release of SArf package.

### Features

* Spatial autoregressive random forest implementation
* Spatial cross-validation with block CV
* Bootstrap confidence intervals on importance and ALE plots
* Automatic comparison to spatial econometric models (OLS, SAR, SEM, SAC)
* Interactive leaflet maps with viridis color scheme
* Complete documentation and vignettes
* Direct access to spatial model objects

### Functions

* `SArf()` - Main function for complete spatial RF analysis
* `print.SArf()` - Print method showing best spatial model summary
* `summary.SArf()` - Detailed summary with all metrics
* `plot.SArf()` - Visualization options

### Documentation

* Getting started vignette
* Health-environment example vignette
* Quick reference guide
* Complete package documentation

### Dependencies

* ranger (≥ 0.12.0)
* sf (≥ 1.0.0)
* spdep (≥ 1.2.0)
* spatialreg (≥ 1.2.0)
* blockCV (≥ 3.0.0)
* ggplot2 (≥ 3.4.0)
* dplyr (≥ 1.0.0)
* tidyr (≥ 1.2.0)
* leaflet (≥ 2.1.0)
* ALEPlot (≥ 1.1.0)
* htmltools (≥ 0.5.0)

### Notes

* Tested on R ≥ 4.0.0
* Works on Windows, macOS, and Linux
* Memory efficient for datasets up to 5000 observations
* Sample larger datasets for optimal performance
