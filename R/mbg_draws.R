# Intervals for areas from posterior draws
#
# An interval for a district, region or country has to be calculated from the
# area's own draws: average the pixels within each draw first, then take the
# 2.5% and 97.5% quantiles. Averaging the pixels' lower and upper bounds instead
# assumes every pixel is at its extreme in the same draw, which makes the
# interval far too wide, and more so the larger the area.


#' Average posterior draws over polygons
#'
#' Uses the same pixels as `terra::extract(raster, polygons)`, so the row means
#' of the result equal the areal means of the mean raster.
#'
#' @param draws Matrix, one row per non-missing pixel of `id_raster` in cell
#'   order, one column per draw.
#' @param id_raster SpatRaster that defines the pixels.
#' @param polygons sf object.
#' @param weights Optional SpatRaster of weights on the grid of `id_raster`.
#'   NULL gives an unweighted mean.
#' @return Matrix with one row per polygon and one column per draw. Polygons
#'   without pixels, or without any weight, are NA.
#' @noRd
.aggregate_draws <- function(draws, id_raster, polygons, weights = NULL) {
  has_pixel <- !is.na(terra::values(id_raster, mat = FALSE))
  if (!is.matrix(draws) || nrow(draws) != sum(has_pixel)) {
    cli::cli_abort(
      "Posterior draws do not match the prediction grid."
    )
  }
  draw_row <- rep(NA_real_, length(has_pixel))
  draw_row[has_pixel] <- seq_len(sum(has_pixel))
  grid <- terra::setValues(terra::rast(id_raster), draw_row)
  names(grid) <- "draw_row"
  pixels <- terra::extract(grid, polygons)
  pixels$weight <- if (is.null(weights)) {
    as.numeric(!is.na(pixels$draw_row))
  } else {
    terra::extract(weights, polygons)[[2]]
  }
  pixels <- pixels[!is.na(pixels$weight), ]

  out <- matrix(NA_real_, nrow = nrow(polygons), ncol = ncol(draws))
  for (px in split(pixels, pixels$ID)) {
    total <- sum(px$weight)
    px <- px[!is.na(px$draw_row), ]
    if (nrow(px) == 0 || total <= 0) next
    out[px$ID[1], ] <-
      crossprod(px$weight, draws[px$draw_row, , drop = FALSE]) / total
  }
  out
}


#' Population weights on the grid of a prediction raster
#'
#' Pixels without a prediction get no weight.
#'
#' @param population SpatRaster of population, or NULL for no weights.
#' @param prediction SpatRaster that defines the grid and its missing pixels.
#' @return SpatRaster, or NULL if `population` is NULL.
#' @noRd
.population_weights <- function(population, prediction) {
  if (is.null(population)) return(NULL)
  same_size <- isTRUE(all.equal(
    terra::res(population), terra::res(prediction)
  ))
  population |>
    terra::resample(prediction, method = if (same_size) "near" else "bilinear") |>
    terra::mask(prediction)
}


#' Mean of a raster over polygons, weighted if weights are given
#'
#' Polygons without any weight, such as districts with no recorded population,
#' get the unweighted mean.
#'
#' @param raster SpatRaster to average.
#' @param polygons sf object.
#' @param weights SpatRaster from `.population_weights()`, or NULL.
#' @return Numeric vector, one value per polygon.
#' @noRd
.areal_mean <- function(raster, polygons, weights = NULL) {
  over <- function(x, fun) {
    terra::extract(x, polygons, fun = fun, na.rm = TRUE)[[2]]
  }
  plain <- over(raster, mean)
  if (is.null(weights)) return(plain)
  total <- over(weights, sum)
  ifelse(
    is.na(total) | total <= 0, plain, over(raster * weights, sum) / total
  )
}


#' Draws that belong to `.areal_mean()`
#'
#' @inheritParams .aggregate_draws
#' @noRd
.areal_draws <- function(draws, id_raster, polygons, weights = NULL) {
  out <- .aggregate_draws(draws, id_raster, polygons, weights)
  empty <- is.na(out[, 1])
  if (!is.null(weights) && any(empty)) {
    out[empty, ] <- .aggregate_draws(
      draws, id_raster, polygons[empty, ]
    )
  }
  out
}


#' 95% interval of each row of a draws matrix
#'
#' @return Matrix with columns `lower` and `upper`. Rows with missing draws
#'   are NA.
#' @noRd
.draws_interval <- function(draws) {
  out <- matrix(
    NA_real_, nrow(draws), 2, dimnames = list(NULL, c("lower", "upper"))
  )
  ok <- stats::complete.cases(draws)
  if (any(ok)) {
    out[ok, ] <- t(apply(
      draws[ok, , drop = FALSE], 1, stats::quantile,
      probs = c(0.025, 0.975), names = FALSE
    ))
  }
  out
}


#' Check that saved area draws belong to a set of area means
#'
#' Catches draws saved for other polygons, weights or model fits.
#' @noRd
.draws_match <- function(draws, means, tolerance = 1e-4) {
  if (!is.matrix(draws) || nrow(draws) != length(means)) return(FALSE)
  draw_means <- rowMeans(draws)
  identical(is.na(draw_means), is.na(means)) &&
    all(abs(draw_means - means) <= tolerance, na.rm = TRUE)
}


#' Interval for a group of areas, such as the districts of a region
#'
#' @param draws Matrix of area draws, or NULL if there are none.
#' @param rows Rows of `draws` that belong to the group.
#' @param point,weight Estimate and weight of each area. As for the point
#'   estimate, areas are weighted equally if no weight is known.
#' @param ci_l,ci_u Bounds of each area, used only without draws.
#' @return Numeric vector: lower, upper. NA without draws, unless every area
#'   has the same fixed value (zero-filled indicators).
#' @noRd
.group_interval <- function(draws, rows, point, weight, ci_l, ci_u) {
  if (is.null(draws)) {
    fixed <- unique(c(point, ci_l, ci_u))
    return(if (length(fixed) == 1) rep(fixed, 2) else c(NA_real_, NA_real_))
  }
  use <- !is.na(point) & !is.na(weight)
  if (!any(use)) {
    use <- !is.na(point)
    weight <- rep(1, length(point))
  }
  if (!any(use) || sum(weight[use]) <= 0) return(c(NA_real_, NA_real_))
  w <- weight[use] / sum(weight[use])
  group <- crossprod(w, draws[rows[use], , drop = FALSE])
  as.numeric(.draws_interval(group))
}
