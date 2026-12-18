set.seed(1)
n <- 400
xy <- cbind(runif(n, 0, 10000), runif(n, 0, 10000))
pts <- sf::st_as_sf(data.frame(x1 = rnorm(n), x2 = rnorm(n), E = xy[, 1], N = xy[, 2]),
                    coords = c("E", "N"), crs = 2157)
pts$y <- pts$x1 + sin(xy[, 1] / 2000) + rnorm(n, sd = 0.3)
lw <- SArf:::create_spatial_weights(pts, k_neighbors = 8)
run <- function(...) suppressWarnings(SArf:::spatial_cv_rf(
  y ~ x1 + x2, pts, lw, n_bootstrap = 2, num_trees = 50, verbose = FALSE, ...))

test_that("block CV uses the blockCV folds and not the k-means fallback", {
  cv <- SArf:::make_cv_folds(xy, "block", 5, 0, 2000, crs = sf::st_crs(2157), seed = 7)
  sb <- blockCV::cv_spatial(pts, k = 5, size = 2000, selection = "random", iteration = 50,
                            seed = 7, biomod2 = FALSE, plot = FALSE, report = FALSE,
                            progress = FALSE)
  expect_equal(cv$fold_id, sb$folds_ids)
})

test_that("no training observation lies within the buffer, for any method", {
  for (m in c("block", "lbo", "hilbert", "kmeans")) {
    b <- if (m == "hilbert") 200 else 800
    cv <- SArf:::make_cv_folds(xy, m, 5, b, 2000, lbo_sample = 30,
                               crs = sf::st_crs(2157), seed = 1)
    for (f in cv$folds) {
      d <- sqrt(outer(xy[f$test, 1], xy[f$train, 1], "-")^2 +
                outer(xy[f$test, 2], xy[f$train, 2], "-")^2)
      expect_gt(min(d), b)
      expect_length(intersect(f$train, f$test), 0)
      expect_equal(sort(c(f$train, f$test, f$dropped)), seq_len(n))
    }
  }
})

test_that("spatial lags only use training outcomes", {
  r <- run(cv_method = "block", buffer = 500, block_range = 2000)
  p <- r$predictions[1, ]
  tr <- r$folds[[p$iteration]]$folds[[p$fold]]$train
  d <- sqrt((xy[tr, 1] - xy[p$row_id, 1])^2 + (xy[tr, 2] - xy[p$row_id, 2])^2)
  expect_equal(p$spatial_lag, mean(pts$y[tr][order(d)[1:8]]))
})

test_that("folds are redrawn, every observation is tested and results reproduce", {
  a <- run(cv_method = "block", block_range = 2000)
  b <- run(cv_method = "block", block_range = 2000)
  expect_false(identical(a$folds[[1]]$fold_id, a$folds[[2]]$fold_id))
  expect_equal(nrow(a$predictions_summary), n)
  expect_equal(a$metrics$r2, b$metrics$r2)
  expect_gt(a$buffer, 0)
  expect_equal(run(cv_method = "hilbert")$buffer, 0)
})

test_that("lbo tests single observations", {
  r <- run(cv_method = "lbo", lbo_sample = 20)
  expect_equal(nrow(r$predictions), 40)
  expect_length(r$models, 10)
})
