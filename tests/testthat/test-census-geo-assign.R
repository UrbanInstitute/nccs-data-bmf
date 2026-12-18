# Finding the census area that contains a point (R/census_geo_assign.R):
# Census boundaries keep their published coordinates, and the two ways of
# asking "which area holds this point" give the same answer.

testthat::skip_if_not_installed("sf")

source(here::here("R", "census_geo_assign.R"))

# Two unit squares side by side, sharing the edge at longitude 1, then one
# rectangle that covers both.
three_areas <- function(crs) {

  left_square  <- sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0))))
  right_square <- sf::st_polygon(list(rbind(c(1, 0), c(2, 0), c(2, 1), c(1, 1), c(1, 0))))

  cover        <- sf::st_polygon(list(rbind(c(0, 0), c(2, 0), c(2, 1), c(0, 1), c(0, 0))))

  areas <- sf::st_sf(
    GEOID    = c("left", "right", "cover"),
    geometry = sf::st_sfc(left_square, right_square, cover, crs = crs)
  )

  return(areas)

}

test_that("Census boundaries are labelled WGS 84 without moving any vertex", {

  nad83_areas <- three_areas(crs = 4269)

  wgs84_areas <- label_census_boundaries_as_wgs84(nad83_areas)

  expect_true(sf::st_crs(wgs84_areas) == sf::st_crs(4326))
  expect_identical(sf::st_coordinates(wgs84_areas), sf::st_coordinates(nad83_areas))

})

test_that("boundaries that are not NAD 83 stop the build", {

  web_mercator_areas <- three_areas(crs = 3857)

  expect_error(label_census_boundaries_as_wgs84(web_mercator_areas), "NAD 83")

})

test_that("asking each area for its points gives the same area per point as asking each point", {

  sf::sf_use_s2(FALSE)
  areas <- three_areas(crs = 4326)

  # Inside the left square, inside the right square, on their shared edge
  # (inside the cover only), outside everything. A point inside two areas
  # gets the one listed first.
  points_sf <- sf::st_as_sf(
    data.frame(geo_lon = c(0.5, 1.5, 1, 5), geo_lat = c(0.5, 0.5, 0.5, 5)),
    coords = c("geo_lon", "geo_lat"),
    crs    = 4326
  )

  asked_per_point <- first_polygon_index(suppressMessages(sf::st_within(points_sf, areas)))
  asked_per_area  <- first_polygon_index_by_point(
    suppressMessages(sf::st_contains(areas, points_sf)),
    point_count = nrow(points_sf)
  )

  expect_identical(asked_per_area, asked_per_point)
  expect_identical(asked_per_area, c(1L, 2L, 3L, NA_integer_))

})
