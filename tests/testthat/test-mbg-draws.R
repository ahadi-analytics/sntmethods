# Intervals for areas must come from the area's own draws. Averaging pixel
# bounds makes them far too wide, and more so the larger the area.

.skip_unless_spatial <- function() {
  testthat::skip_if_not_installed("terra")
  testthat::skip_if_not_installed("sf")
}

# 4 x 4 pixels in two districts of eight pixels each, one pixel missing
.mock_draws <- function(n_draws = 400) {
  grid <- terra::rast(
    nrows = 4, ncols = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 4,
    crs = "EPSG:4326", vals = 1:16
  )
  grid[1] <- NA
  square <- function(x0, x1) {
    sf::st_polygon(list(rbind(
      c(x0, 0), c(x1, 0), c(x1, 4), c(x0, 4), c(x0, 0)
    )))
  }
  polygons <- sf::st_sf(
    adm0 = "A", adm1 = "B", adm2 = c("West", "East"),
    geometry = sf::st_sfc(square(0, 2), square(2, 4), crs = 4326)
  )
  set.seed(1)
  list(
    grid = grid,
    polygons = polygons,
    draws = matrix(stats::runif(15 * n_draws), nrow = 15)
  )
}

test_that(".aggregate_draws averages the right pixels in each draw", {
  .skip_unless_spatial()
  m <- .mock_draws()
  cells <- setdiff(1:16, 1)
  west <- ((cells - 1) %% 4) < 2
  out <- .aggregate_draws(m$draws, m$grid, m$polygons)
  expect_equal(out[1, ], colMeans(m$draws[west, ]))
  expect_equal(out[2, ], colMeans(m$draws[!west, ]))

  # row means equal the means that terra gives for the mean raster
  means <- m$grid
  means[cells] <- rowMeans(m$draws)
  expect_equal(
    rowMeans(out),
    terra::extract(means, m$polygons, fun = mean, na.rm = TRUE)[[2]]
  )
})

test_that(".aggregate_draws applies weights and handles empty areas", {
  .skip_unless_spatial()
  m <- .mock_draws()
  weights <- terra::setValues(m$grid, c(rep(c(1, 3, 0, 0), 4)))
  cells <- setdiff(1:16, 1)
  column <- (cells - 1) %% 4
  w <- c(1, 3, 0, 0)[column + 1]
  out <- .aggregate_draws(m$draws, m$grid, m$polygons, weights)
  # the missing pixel has weight 1, which stays in the denominator as it does
  # for the point estimate
  expect_equal(out[1, ], colSums(m$draws * w) / (sum(w) + 1))
  expect_true(all(is.na(out[2, ])))
  expect_true(all(is.na(.draws_interval(out)[2, ])))
  expect_error(.aggregate_draws(m$draws[-1, ], m$grid, m$polygons), "match")
})

test_that("group intervals use the draws, not the average of the bounds", {
  set.seed(2)
  draws <- matrix(stats::runif(20 * 2000, 10, 30), nrow = 20)
  bounds <- .draws_interval(draws)
  weight <- 1:20
  got <- .group_interval(
    draws, 1:20, rowMeans(draws), weight, bounds[, 1], bounds[, 2]
  )
  want <- stats::quantile(
    colSums(draws * weight) / sum(weight), c(0.025, 0.975), names = FALSE
  )
  expect_equal(got, want)
  expect_lt(diff(got), 0.5 * mean(bounds[, 2] - bounds[, 1]))

  # areas without an estimate are left out; unknown weights count equally
  point <- rowMeans(draws)
  point[3] <- NA
  draws[3, ] <- NA
  expect_false(anyNA(
    .group_interval(draws, 1:20, point, weight, bounds[, 1], bounds[, 2])
  ))
  expect_equal(
    .group_interval(draws, 1:2, point[1:2], c(NA, NA), 0, 0),
    stats::quantile(colMeans(draws[1:2, ]), c(0.025, 0.975), names = FALSE)
  )
})

test_that("without draws, group intervals are NA unless the value is fixed", {
  expect_equal(.group_interval(NULL, 1:2, c(0, 0), c(1, 1), c(0, 0), c(0, 0)),
               c(0, 0))
  expect_true(all(is.na(
    .group_interval(NULL, 1:2, c(5, 6), c(1, 1), c(1, 1), c(9, 9))
  )))
})

test_that("area means and their draws use the same population weights", {
  .skip_unless_spatial()
  m <- .mock_draws()
  cells <- setdiff(1:16, 1)
  means <- m$grid
  means[cells] <- rowMeans(m$draws)
  # West: population in its second column three times the first. East: none.
  pop <- terra::setValues(m$grid, rep(c(1, 3, 0, 0), 4))
  weights <- .population_weights(pop, means)
  column <- (cells - 1) %% 4
  w <- c(1, 3, 0, 0)[column + 1]

  got <- .areal_mean(means, m$polygons, weights)
  # the pixel without a prediction has no weight
  expect_equal(got[1], sum(rowMeans(m$draws) * w) / sum(w))
  # no population: plain average
  expect_equal(got[2], mean(m$draws[column > 1, ]))
  draws <- .areal_draws(m$draws, m$grid, m$polygons, weights)
  expect_equal(rowMeans(draws), got)

  # without weights, every pixel counts equally
  expect_null(.population_weights(NULL, means))
  expect_equal(
    .areal_mean(means, m$polygons),
    terra::extract(means, m$polygons, fun = mean, na.rm = TRUE)[[2]]
  )

  # population on a larger grid is lined up with the predictions
  expect_equal(
    terra::values(.population_weights(terra::extend(pop, 2), means)),
    terra::values(weights)
  )
})

# ---- Final dataset and derived indicators ----------------------------------

.mock_estimates <- function(name, draws, polygons, pop = c(100, 300)) {
  bounds <- .draws_interval(draws)
  est <- sf::st_drop_geometry(polygons)
  est[[paste0(name, "_mean")]] <- rowMeans(draws)
  est[[paste0(name, "_lower")]] <- bounds[, 1]
  est[[paste0(name, "_upper")]] <- bounds[, 2]
  est[[paste0(name, "_pop")]] <- pop
  est
}

.mock_dataset <- function(estimates, draws, polygons, method = "all") {
  .build_final_dataset(
    adm2_sf = polygons, mbg_estimates = estimates, cluster_data = NULL,
    survey_year = 2022, country_iso3 = "AAA", country_iso2 = "AA",
    csb_priority_method = method, mbg_draws = draws
  )
}

test_that("regional and national rows use draws from every district", {
  .skip_unless_spatial()
  m <- .mock_draws()
  set.seed(3)
  draws <- matrix(stats::runif(2 * 500, 10, 30), nrow = 2)
  est <- .mock_estimates("pfpr_rdt", draws, m$polygons)
  out <- .mock_dataset(list(pfpr_rdt = est), list(pfpr_rdt = draws), m$polygons)
  want <- stats::quantile(
    colSums(draws * c(0.25, 0.75)), c(0.025, 0.975), names = FALSE
  )
  for (level in c("adm0", "adm1")) {
    expect_equal(c(out[[level]]$ci_l, out[[level]]$ci_u), want)
    expect_equal(out[[level]]$point, sum(rowMeans(draws) * c(0.25, 0.75)))
  }
  expect_equal(out$adm2$ci_l, est$pfpr_rdt_lower)
  expect_false(any(grepl("draw_row|interval", unlist(lapply(out, names)))))

  # never fall back to averaging the bounds
  out <- suppressMessages(
    .mock_dataset(list(pfpr_rdt = est), list(), m$polygons)
  )
  expect_true(is.na(out$adm0$ci_l) && is.na(out$adm0$ci_u))
})

test_that("rescaled care-seeking sectors keep draws and estimates together", {
  .skip_unless_spatial()
  m <- .mock_draws()
  set.seed(4)
  sector <- function(lo, hi) matrix(stats::runif(800, lo, hi), nrow = 2)
  draws <- list(
    csb_public = sector(30, 50), csb_private = sector(10, 30),
    csb_none = sector(30, 60), csb_any = sector(40, 70)
  )
  est <- lapply(stats::setNames(nm = names(draws)), function(nm) {
    .mock_estimates(nm, draws[[nm]], m$polygons)
  })
  out <- suppressMessages(
    .mock_dataset(est, draws, m$polygons, method = "public")
  )$adm0
  row <- function(nm) out[out$indicator_code == nm, ]
  for (nm in names(draws)) {
    expect_true(row(nm)$ci_l < row(nm)$point && row(nm)$point < row(nm)$ci_u)
  }
  expect_equal(row("csb_any")$ci_l, 100 - row("csb_none")$ci_u)
  expect_equal(row("csb_any")$ci_u, 100 - row("csb_none")$ci_l)
})

test_that("derived indicators get their interval from the product of draws", {
  .skip_unless_spatial()
  m <- .mock_draws()
  out <- tempfile("mbg")
  dir.create(out)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  set.seed(5)
  paths <- lapply(c(csb_any = 0.6, act_am = 0.5), function(value) {
    files <- as.list(file.path(out, paste0(value, c("m", "l", "u"), ".tif")))
    names(files) <- c("mean", "lower", "upper")
    for (i in 1:3) {
      terra::writeRaster(
        terra::ifel(is.na(m$grid), NA, value + c(0, -0.2, 0.2)[i]), files[[i]]
      )
    }
    files
  })
  draws <- list(
    csb_any = matrix(stats::rnorm(800, 60, 2), nrow = 2),
    act_am = matrix(stats::rnorm(800, 50, 2), nrow = 2)
  )
  run <- function(draws, cache = FALSE, ...) {
    suppressMessages(.compute_derived_rasters(
      raster_paths = paths, primary_sf = m$polygons,
      output_dirs = list(rasters = out), country_iso3 = "AAA",
      survey_year = 2022, survey_type = "DHS", cache = cache,
      mbg_draws = draws, ...
    ))
  }
  first <- run(draws)
  est <- first$mbg_estimates$eff_cm_any
  expect_equal(est$eff_cm_any_mean, c(30, 30), tolerance = 1e-6)
  expect_true(all(est$eff_cm_any_lower > 25 & est$eff_cm_any_lower < 30))
  expect_true(all(est$eff_cm_any_upper < 35 & est$eff_cm_any_upper > 30))
  expect_equal(
    rowMeans(first$mbg_draws$eff_cm_any), est$eff_cm_any_mean, tolerance = 1e-6
  )
  expect_equal(run(draws, cache = TRUE)$mbg_estimates$eff_cm_any, est)
  expect_true(all(is.na(run(list())$mbg_estimates$eff_cm_any$eff_cm_any_lower)))

  # weighted by population unless switched off, also from the cache
  care <- terra::rast(paths$csb_any$mean) * 1
  care[terra::colFromCell(care, 1:16) == 2] <- 0.2
  care <- terra::mask(care, m$grid)
  terra::writeRaster(care, paths$csb_any$mean, overwrite = TRUE)
  pop <- terra::setValues(m$grid, rep(c(3, 1, 1, 1), 4))
  west <- function(...) {
    run(draws, pop_rast = pop, ...)$mbg_estimates$eff_cm_any$eff_cm_any_mean[1]
  }
  # three pixels at 30% with weight 3, four at 10% with weight 1
  weighted <- (3 * 3 * 30 + 4 * 10) / (3 * 3 + 4)
  expect_equal(west(), weighted, tolerance = 1e-6)
  expect_equal(west(cache = TRUE), weighted, tolerance = 1e-6)
  expect_equal(
    west(population_weighted = FALSE), (3 * 30 + 4 * 10) / 7, tolerance = 1e-6
  )
})
