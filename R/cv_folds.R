#' Coordinates used for distances (projected, in metres)
#'
#' @param data sf object or data.frame
#' @param coords Optional coordinate matrix (used when data is not an sf object)
#' @return Numeric matrix with two columns
#' @keywords internal
cv_coords <- function(data, coords = NULL) {
  if (!inherits(data, "sf")) {
    if (is.null(coords)) stop("coords must be provided if data is not an sf object")
    return(as.matrix(coords)[, 1:2, drop = FALSE])
  }
  geom <- sf::st_geometry(data)
  if (isTRUE(sf::st_is_longlat(geom))) {
    # UTM zone of the study area: unlike Web Mercator, distances are in true metres
    ctr <- suppressWarnings(sf::st_coordinates(sf::st_centroid(sf::st_as_sfc(sf::st_bbox(geom)))))
    zone <- floor((ctr[1] + 180) / 6) %% 60 + 1
    geom <- sf::st_transform(geom, (if (ctr[2] >= 0) 32600 else 32700) + zone)
  }
  unname(suppressWarnings(sf::st_coordinates(sf::st_centroid(geom)))[, 1:2, drop = FALSE])
}


#' Default buffer distance: median distance to the k-th nearest neighbour
#'
#' @param coords Coordinate matrix
#' @param k Number of neighbours used for the spatial lag
#' @return Distance in the units of coords
#' @keywords internal
default_buffer <- function(coords, k) {
  k <- min(k, nrow(coords) - 1)
  nn <- suppressWarnings(spdep::knearneigh(coords, k = k))$nn[, k]
  stats::median(sqrt(rowSums((coords - coords[nn, , drop = FALSE])^2)))
}


#' Position of each observation along a Hilbert space-filling curve
#'
#' @param coords Coordinate matrix
#' @param bits Resolution of the curve (2^bits cells per side)
#' @return Integer rank of each observation along the curve
#' @keywords internal
hilbert_rank <- function(coords, bits = 12L) {
  side <- 2^bits
  span <- max(apply(coords, 2, function(z) diff(range(z))))
  if (span == 0) span <- 1
  x <- floor((coords[, 1] - min(coords[, 1])) / span * (side - 1))
  y <- floor((coords[, 2] - min(coords[, 2])) / span * (side - 1))
  d <- numeric(length(x))
  s <- side / 2
  while (s >= 1) {
    rx <- (x %/% s) %% 2
    ry <- (y %/% s) %% 2
    d <- d + s^2 * ifelse(rx == 1, ifelse(ry == 1, 2, 3), ry)
    flip <- ry == 0 & rx == 1
    x[flip] <- side - 1 - x[flip]
    y[flip] <- side - 1 - y[flip]
    swap <- ry == 0
    tmp <- x[swap]
    x[swap] <- y[swap]
    y[swap] <- tmp
    s <- s / 2
  }
  rank(d, ties.method = "first")
}


#' Create the training and test sets for one cross-validation iteration
#'
#' @param coords Coordinate matrix (projected)
#' @param cv_method One of "block", "lbo", "hilbert" or "kmeans"
#' @param n_folds Number of folds (ignored for "lbo")
#' @param buffer Exclusion distance: training observations within this distance
#'   of any test observation are dropped
#' @param block_range Block size, passed to blockCV::cv_spatial()
#' @param lbo_sample Number of test observations for "lbo" (NULL = all)
#' @param crs Coordinate reference system of coords, passed to blockCV
#' @param seed Random seed for this iteration
#' @return List with folds (each with train, test and dropped indices),
#'   fold_id and, for "block", the block polygons
#' @keywords internal
make_cv_folds <- function(coords, cv_method, n_folds, buffer, block_range,
                          lbo_sample = NULL, crs = NA, seed = 1111) {
  set.seed(seed)
  n <- nrow(coords)
  blocks <- NULL

  if (cv_method == "lbo") {
    test_ids <- if (is.null(lbo_sample) || lbo_sample >= n) seq_len(n) else
      sort(sample.int(n, lbo_sample))
    fold_id <- rep(NA_integer_, n)
    fold_id[test_ids] <- seq_along(test_ids)
    test_sets <- as.list(test_ids)
  } else {
    fold_id <- switch(cv_method,
      block = {
        pts <- sf::st_as_sf(data.frame(x = coords[, 1], y = coords[, 2]),
                            coords = c("x", "y"), crs = crs)
        sb <- suppressMessages(suppressWarnings(blockCV::cv_spatial(
          x = pts, k = n_folds, size = block_range, selection = "random",
          iteration = 50, seed = seed, biomod2 = FALSE,
          plot = FALSE, report = FALSE, progress = FALSE)))
        blocks <- sb$blocks
        sb$folds_ids
      },
      # systematic sample along the curve, with a random start
      hilbert = (hilbert_rank(coords) + sample.int(n_folds, 1)) %% n_folds + 1,
      kmeans = stats::kmeans(coords, centers = n_folds, nstart = 10)$cluster
    )
    if (length(fold_id) != n || anyNA(fold_id) ||
        length(unique(fold_id)) != n_folds) {
      stop("cv_method = \"", cv_method, "\" could not assign every observation to ",
           n_folds, " folds. Try a smaller block_range or fewer folds.")
    }
    test_sets <- lapply(seq_len(n_folds), function(f) which(fold_id == f))
  }

  folds <- lapply(test_sets, function(test) {
    dropped <- integer(0)
    if (buffer > 0) {
      near <- rep(FALSE, n)
      for (i in test) {
        near <- near | (coords[, 1] - coords[i, 1])^2 +
          (coords[, 2] - coords[i, 2])^2 <= buffer^2
      }
      near[test] <- FALSE
      dropped <- which(near)
    }
    list(train = setdiff(seq_len(n), c(test, dropped)), test = test,
         dropped = dropped)
  })

  list(folds = folds, fold_id = fold_id, blocks = blocks)
}


#' Map of the folds actually used in the first iteration
#'
#' @param data sf object or data.frame
#' @param coords Coordinate matrix
#' @param cv One element of the folds returned by spatial_cv_rf()
#' @param cv_method Cross-validation method
#' @param buffer Exclusion distance
#' @return ggplot object
#' @keywords internal
plot_cv_folds <- function(data, coords, cv, cv_method, buffer) {
  n <- nrow(coords)
  is_lbo <- cv_method == "lbo"
  # For LBO, show the test observation closest to the centre of the study area
  show <- 1L
  if (is_lbo) {
    tests <- vapply(cv$folds, function(f) f$test[1], integer(1))
    mid <- apply(coords, 2, stats::median)
    show <- which.min(colSums((t(coords[tests, , drop = FALSE]) - mid)^2))
  }
  f1 <- cv$folds[[show]]
  role <- rep("Training", n)
  role[f1$dropped] <- "Dropped (buffer)"
  role[f1$test] <- "Test"
  role <- factor(role, levels = c("Test", "Dropped (buffer)", "Training"))

  pal_role <- c("Test" = "#c0392b", "Dropped (buffer)" = "#f2d16b",
                "Training" = "#a8d8ea")
  base <- ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(legend.position = "bottom",
                   plot.title = ggplot2::element_text(face = "bold"))
  is_sf <- inherits(data, "sf")
  draw <- function(value, name) {
    if (is_sf) {
      d <- sf::st_sf(value = value, geometry = sf::st_geometry(data))
      polygonal <- any(grepl("POLYGON", sf::st_geometry_type(d)))
      ggplot2::ggplot(d) + (if (polygonal)
        ggplot2::geom_sf(ggplot2::aes(fill = value), colour = "white", linewidth = 0.03) else
        ggplot2::geom_sf(ggplot2::aes(fill = value), shape = 21, colour = "white")) +
        ggplot2::labs(fill = name) + base
    } else {
      ggplot2::ggplot(data.frame(x = coords[, 1], y = coords[, 2], value = value)) +
        ggplot2::geom_point(ggplot2::aes(x, y, fill = value), shape = 21,
                            colour = "white", size = 2) +
        ggplot2::coord_equal() + ggplot2::labs(fill = name) + base
    }
  }

  p_role <- draw(role, NULL) +
    ggplot2::scale_fill_manual(values = pal_role, drop = FALSE) +
    ggplot2::labs(title = if (is_lbo) "One leave-ball-out iteration" else "Fold 1",
                  subtitle = sprintf("test %d; dropped %d; training %d",
                    length(f1$test), length(f1$dropped), length(f1$train)))
  if (is_lbo) return(list(folds = NULL, example = p_role))

  p_folds <- draw(factor(cv$fold_id), "Fold") +
    ggplot2::scale_fill_brewer(palette = "Set2") +
    ggplot2::labs(title = "Fold assignment")
  list(folds = p_folds, example = p_role)
}
