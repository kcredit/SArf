#' Spatial Cross-Validation Random Forest with Within-Fold Spatial Lag
#'
#' @param formula Model formula
#' @param data Spatial data
#' @param spatial_weights Spatial weights listw object
#' @param coords Optional coordinate matrix if data is not an sf object
#' @param n_folds Number of CV folds (ignored for cv_method = "lbo")
#' @param n_bootstrap Number of iterations. Folds are redrawn in each one.
#' @param cv_method "block", "lbo", "hilbert" or "kmeans" (see SArf())
#' @param buffer Exclusion distance around test observations. NULL = automatic
#'   for "block" and "lbo", 0 for "hilbert" and "kmeans" (see SArf())
#' @param lbo_sample Number of test observations per iteration for "lbo"
#' @param block_range Block size for cv_method = "block"
#' @param num_trees Number of trees in RF
#' @param mtry Number of variables to split on
#' @param seed Random seed
#' @param verbose Print progress
#'
#' @return List with CV results
#' @keywords internal
spatial_cv_rf <- function(formula, data, spatial_weights, coords = NULL,
                          n_folds = 5, n_bootstrap = 20,
                          cv_method = c("block", "lbo", "hilbert", "kmeans"),
                          buffer = NULL, lbo_sample = NULL,
                          block_range = 1000, num_trees = 500,
                          mtry = NULL, seed = 1111, verbose = TRUE) {

  cv_method <- match.arg(cv_method)
  start_time <- Sys.time()
  set.seed(seed)

  n_obs <- nrow(data)
  response_var <- all.vars(formula)[1]
  k_neighbors <- round(mean(sapply(spatial_weights$neighbours, length)))
  formula_with_lag <- stats::update(formula, ~ . + spatial_lag)

  xy <- cv_coords(data, coords)
  crs <- if (inherits(data, "sf") && !isTRUE(sf::st_is_longlat(data))) sf::st_crs(data) else NA
  model_df <- if (inherits(data, "sf")) sf::st_drop_geometry(data) else as.data.frame(data)
  y <- model_df[[response_var]]

  # Buffer distance
  if (is.null(buffer)) {
    buffer <- if (cv_method %in% c("block", "lbo")) default_buffer(xy, k_neighbors) else 0
    if (verbose && buffer > 0) {
      cat(sprintf("  Buffer set to %.0f (median distance to the %dth nearest neighbour)\n",
                  buffer, k_neighbors))
    }
  }
  if (!is.numeric(buffer) || length(buffer) != 1 || is.na(buffer) || buffer < 0) {
    stop("buffer must be a single non-negative number")
  }

  if (verbose) {
    cat("  Dataset size:", n_obs, "observations\n")
    cat("  CV method:", cv_method, "| buffer:", round(buffer), "\n")
  }

  all_predictions <- list()
  all_importances <- list()
  all_models <- list()
  fold_list <- vector("list", n_bootstrap)
  counter <- 0L

  if (verbose) cat("  Running spatial cross-validation...\n")

  for (iter in seq_len(n_bootstrap)) {
    # Folds are redrawn in every iteration, so results do not hinge on one draw
    cv <- make_cv_folds(xy, cv_method, n_folds, buffer, block_range,
                        lbo_sample, crs, seed = seed + iter - 1)
    fold_list[[iter]] <- cv
    sizes <- vapply(cv$folds, function(f) length(f$train), integer(1))
    if (min(sizes) <= k_neighbors) {
      stop("The buffer leaves only ", min(sizes), " training observations in a fold, ",
           "but k_neighbors = ", k_neighbors, ". Use a smaller buffer or block_range, ",
           "or cv_method = \"lbo\".")
    }
    if (iter == 1 && min(sizes) < 0.25 * n_obs) {
      warning("The buffer leaves less than 25% of the data for training in at least ",
              "one fold. Consider a smaller buffer or cv_method = \"lbo\".")
    }
    if (verbose && iter == 1) {
      if (cv_method == "lbo") {
        cat(sprintf("    %d test observations, %.0f training observations on average\n",
                    length(cv$folds), mean(sizes)))
      } else {
        for (f in seq_along(cv$folds)) {
          cat(sprintf("    Fold %d: %d train, %d test, %d dropped\n", f, sizes[f],
                      length(cv$folds[[f]]$test), length(cv$folds[[f]]$dropped)))
        }
      }
    }
    if (verbose && (iter == 1 || iter %% 5 == 0)) {
      cat("    Iteration", iter, "of", n_bootstrap, "\n")
    }

    for (fold in seq_along(cv$folds)) {
      train_idx <- cv$folds[[fold]]$train
      test_idx <- cv$folds[[fold]]$test
      train_xy <- xy[train_idx, , drop = FALSE]
      train_df <- model_df[train_idx, , drop = FALSE]
      test_df <- model_df[test_idx, , drop = FALSE]

      # Training lag: k nearest OTHER training observations
      train_lw <- suppressWarnings(spdep::nb2listw(
        spdep::knn2nb(spdep::knearneigh(train_xy, k = k_neighbors)), style = "W"))
      train_df$spatial_lag <- spdep::lag.listw(train_lw, y[train_idx])

      # Test lag: k nearest training observations only
      test_df$spatial_lag <- vapply(test_idx, function(i) {
        d2 <- (train_xy[, 1] - xy[i, 1])^2 + (train_xy[, 2] - xy[i, 2])^2
        mean(y[train_idx][order(d2)[seq_len(k_neighbors)]])
      }, numeric(1))

      # LBO fits one forest per test observation. They are nearly identical, so
      # only the first n_folds of each iteration are kept for importance and ALE.
      keep <- cv_method != "lbo" || fold <= n_folds
      rf_model <- ranger::ranger(
        formula = formula_with_lag, data = train_df, num.trees = num_trees,
        mtry = mtry, importance = if (keep) "permutation" else "none",
        seed = seed + iter * 10 + fold, verbose = FALSE
      )

      counter <- counter + 1L
      all_predictions[[counter]] <- data.frame(
        cv_iter = counter, fold = fold, iteration = iter, row_id = test_idx,
        prediction = stats::predict(rf_model, data = test_df)$predictions,
        observed = y[test_idx], spatial_lag = test_df$spatial_lag,
        n_train = length(train_idx), in_training = FALSE
      )
      if (keep) {
        all_importances[[length(all_importances) + 1L]] <- rf_model$variable.importance
        all_models[[length(all_models) + 1L]] <- list(
          model = rf_model, train_data = train_df, fold = fold, iteration = iter)
      }
    }
  }

  predictions_df <- dplyr::bind_rows(all_predictions)

  # Metrics use out-of-sample predictions only, averaged over iterations
  by_row <- split(predictions_df, predictions_df$row_id)
  predictions_summary <- data.frame(
    row_id = as.integer(names(by_row)),
    pred_mean = vapply(by_row, function(d) mean(d$prediction), numeric(1)),
    pred_sd = vapply(by_row, function(d) stats::sd(d$prediction), numeric(1)),
    observed = vapply(by_row, function(d) d$observed[1], numeric(1)),
    row.names = NULL
  )
  rmse <- sqrt(mean((predictions_summary$pred_mean - predictions_summary$observed)^2))
  r2 <- stats::cor(predictions_summary$pred_mean, predictions_summary$observed)^2

  # Accuracy of each iteration, which shows how much results depend on the folds
  by_iteration <- do.call(rbind, lapply(split(predictions_df, predictions_df$iteration),
    function(d) data.frame(iteration = d$iteration[1],
      rmse = sqrt(mean((d$prediction - d$observed)^2)),
      r2 = stats::cor(d$prediction, d$observed)^2)))

  # Moran's I on residuals (weights are rebuilt if only a sample was tested)
  residuals <- predictions_summary$pred_mean - predictions_summary$observed
  resid_weights <- if (nrow(predictions_summary) == n_obs) spatial_weights else
    suppressWarnings(create_spatial_weights(
      data = NULL, coords = xy[predictions_summary$row_id, , drop = FALSE],
      k_neighbors = min(k_neighbors, nrow(predictions_summary) - 1)))
  moran_resid <- spdep::moran.test(residuals, resid_weights, zero.policy = TRUE)
  elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))

  if (verbose) {
    cat("  Spatial CV Results:\n")
    cat("    RMSE:", round(rmse, 4), "\n")
    cat("    R\u00b2:", round(r2, 4), "\n")
    if (n_bootstrap > 1) {
      cat(sprintf("    R\u00b2 by iteration: %.3f to %.3f\n",
                  min(by_iteration$r2), max(by_iteration$r2)))
    }
    cat("    Moran's I (residuals):", round(moran_resid$estimate[1], 4),
        "( p =", format.pval(moran_resid$p.value), ")\n")
  }

  list(
    predictions = predictions_df,
    predictions_summary = predictions_summary,
    importances = all_importances,
    models = all_models,
    metrics = list(rmse = rmse, r2 = r2, morans_i = moran_resid$estimate[1],
                   morans_p = moran_resid$p.value, by_iteration = by_iteration),
    cv_method = cv_method,
    buffer = buffer,
    elapsed = elapsed,
    folds = fold_list,
    fold_plots = plot_cv_folds(data, xy, fold_list[[1]], cv_method, buffer)
  )
}
