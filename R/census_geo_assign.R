# ============================================================================
# census_geo_assign.R
#
# Point-in-polygon assignment of census geography to coordinates: given the
# longitude and latitude of an address, find the census block, ZIP Code
# Tabulation Area or congressional district whose boundary contains it. Used
# by scripts/build_address_geo_resolved_crosswalk.R (ADR 0051, one point per
# distinct historical address) and scripts/build_census_geo_resolved_crosswalk.R
# (ADR 0045, one point per organization). Needs sf and tigris; TIGER/Line boundary files are downloaded
# through tigris and cached.
#
# Blocks are published one file per state, so block assignment runs state by
# state. ZIP Code Tabulation Areas and congressional districts are each
# published as one national file, so those two run once over every point.
#
# Coordinates are longitude and latitude, and the Census draws block
# boundaries as straight lines between such vertices, so the containment
# tests run in planar (flat) mode: sf_use_s2(FALSE), set by the calling
# script. sf::st_within() uses a spatial index, so each point is tested only
# against nearby polygons.
#
# The Census publishes its boundaries in NAD 83 and the geocoder returns
# points in WGS 84. The two differ by less than 1 meter in the United States,
# and how a conversion between them moves a vertex depends on the version of
# the PROJ library installed. So the boundaries are not converted: they keep
# the coordinates the Census published and are only labelled WGS 84 (see
# label_census_boundaries_as_wgs84()). The same point then gets the same
# block on every computer.
# ============================================================================

#' Label Census boundaries as WGS 84 without moving them.
#'
#' Stops when the boundaries are not in NAD 83, because only for NAD 83 is
#' "same coordinates, new label" a difference of less than 1 meter.
#'
#' @param boundaries sf object of Census boundaries as tigris returns them
#'   (NAD 83, EPSG 4269).
#' @return The same sf object with every coordinate unchanged and its
#'   coordinate system set to WGS 84 (EPSG 4326), the coordinate
#'   system of the geocoder's points.
#' @details This function does not call sf::st_transform(). Depending on the
#'   PROJ version, that call shifts the boundaries by up to 1 meter in some
#'   states. In the December 2026 build the shift moved 3,141 organizations
#'   with unchanged coordinates to a neighbouring block. sf warns that
#'   replacing a coordinate system does not move the data; the function
#'   silences that warning because not moving the data is the intent.
label_census_boundaries_as_wgs84 <- function(boundaries) {

  is_nad83 <- sf::st_crs(boundaries) == sf::st_crs(4269)

  if (!isTRUE(is_nad83)) {
    stop("Census boundaries are not in NAD 83 (EPSG 4269), so they cannot be labelled WGS 84 without moving them.")
  }

  wgs84_boundaries <- suppressWarnings(sf::st_set_crs(boundaries, 4326))

  return(wgs84_boundaries)

}

#' Turn the mapping library's answer into one area per point.
#'
#' sf::st_within(points, polygons) answers with a list for every point: the
#' row numbers of the polygons that contain it. A list cannot go into a
#' column, so this function turns each list into one row number.
#'
#' The polygons are the rows of a Census boundary table from tigris: one row
#' per block, ZIP Code Tabulation Area or congressional district, holding the
#' area's identifier and its outline.
#'
#' The row number is how a point gets its block, ZIP Code Tabulation Area or
#' district. The caller reads the identifier in that row of the table and
#' writes it to the output. For example, a point in the District of Columbia
#' falls inside row 3,012 of the District's block table; the block code in
#' row 3,012, such as 110010062021003, becomes the point's block_geoid_2020.
#' The row number itself is never saved, and it means nothing in another
#' table: row 3,012 of another state's table is a different block.
#'
#' Census areas do not overlap, so the list for a point has:
#' - one row number, for nearly every point: the function returns it;
#' - no row number, for a point outside every area (for example in water) or
#'   exactly on a boundary line: the function returns NA;
#' - two or more row numbers only if a Census file had overlapping areas,
#'   which is not expected: the function returns the first, in the row order
#'   of the Census file, and does not report it.
#'
#' @param hits List of integer vectors, one per point: the output of
#'   sf::st_within(points, polygons).
#' @return Integer vector, one per point: the row number of the containing
#'   polygon in the Census boundary table, or NA when no polygon contains the
#'   point.
first_polygon_index <- function(hits) {

  first_index_or_missing <- function(polygon_indices) {

    if (length(polygon_indices) == 0L) {

      first_index <- NA_integer_

    } else {

      first_index <- polygon_indices[[1]]

    }

    return(first_index)

  }

  polygon_index <- purrr::map_int(hits, first_index_or_missing)

  return(polygon_index)

}

#' Turn the mapping library's answer into one area per point, when the
#' question was asked from the areas' side.
#'
#' Returns exactly what first_polygon_index() returns for the same points and
#' polygons; read that function for what the row number means and for the
#' three cases. The difference is the question put to the library.
#' sf::st_contains(polygons, points) answers with a list for every polygon:
#' the row numbers of the points inside it. That is much faster when there
#' are few, large polygons and millions of points (congressional districts).
#' This function turns those lists back into one polygon row number per point.
#'
#' @param contains_hits List of integer vectors, one per polygon: the output
#'   of sf::st_contains(polygons, points), the row numbers of the points each
#'   polygon contains.
#' @param point_count Integer: the number of points.
#' @return Integer vector, one per point: the row number of the containing
#'   polygon in the Census boundary table, or NA when no polygon contains the
#'   point.
first_polygon_index_by_point <- function(contains_hits, point_count) {

  # One entry per (polygon, point) pair, in polygon order.
  polygon_of_pair <- rep(seq_along(contains_hits), lengths(contains_hits))
  point_of_pair   <- unlist(contains_hits)

  # A point inside two polygons keeps the first polygon.
  is_first_pair_of_point <- !duplicated(point_of_pair)

  polygon_index <- rep(NA_integer_, point_count)
  polygon_index[point_of_pair[is_first_pair_of_point]] <- polygon_of_pair[is_first_pair_of_point]

  return(polygon_index)

}

#' Census block for each point of one state, under one boundary year.
#'
#' Downloads (or reads from the tigris cache) the state's block boundaries
#' for the given year and finds the block containing each point.
#'
#' @param state_points Tibble or data frame, one row per point, all in one
#'   state, with numeric columns geo_lon and geo_lat (WGS 84 degrees). Other
#'   columns are ignored.
#' @param state_fips Character: the state's 2-digit FIPS code, for example
#'   "11" for the District of Columbia.
#' @param tiger_year Integer: the TIGER/Line boundary year, 2020L or 2010L.
#' @return Character vector aligned to the rows of `state_points`: the
#'   15-digit block GEOID, or NA for a point outside every block of the state.
#' @details The "assumes that they are planar" message from sf is silenced on
#'   purpose: planar is the intended mode here (see the file header).
assign_blocks_for_state <- function(state_points, state_fips, tiger_year) {

  geoid_column <- if (tiger_year == 2020L) "GEOID20" else "GEOID10"

  blocks <- tigris::blocks(state = state_fips, year = tiger_year, progress_bar = FALSE) |>
    label_census_boundaries_as_wgs84() |>
    dplyr::select(dplyr::all_of(geoid_column))

  points_sf <- sf::st_as_sf(
    state_points,
    coords = c("geo_lon", "geo_lat"),
    crs    = 4326,
    remove = FALSE
  )

  hits <- suppressMessages(sf::st_within(points_sf, blocks))

  # The row number of the block containing each point picks that block's
  # code out of the block table.
  block_geoids <- blocks[[geoid_column]][first_polygon_index(hits)]

  return(block_geoids)

}

#' 2020 ZIP Code Tabulation Area for each point.
#'
#' The Census publishes ZIP Code Tabulation Areas as one national file, so
#' this runs once over every point (unlike blocks, which are per state).
#'
#' @param points_sf sf object of points (WGS 84, EPSG 4326), one row per
#'   point: the output of sf::st_as_sf() on the longitude and latitude.
#' @return Character vector aligned to the rows of `points_sf`: the 5-digit
#'   ZIP Code Tabulation Area, or NA for a point outside every area.
assign_zcta_2020 <- function(points_sf) {

  zcta <- tigris::zctas(year = 2020L, progress_bar = FALSE) |>
    label_census_boundaries_as_wgs84() |>
    dplyr::select(ZCTA5CE20)

  hits <- suppressMessages(sf::st_within(points_sf, zcta))

  # The row number of the area containing each point picks that area's
  # code out of the table.
  zcta_codes <- zcta$ZCTA5CE20[first_polygon_index(hits)]

  return(zcta_codes)

}

#' Congressional district for each point.
#'
#' The Census publishes congressional districts as one national file, so this
#' runs once over every point (unlike blocks, which are per state). The file
#' also says which Congress its districts belong to (119 for TIGER 2024),
#' which is returned so the caller can check it.
#'
#' @param points_sf sf object of points (WGS 84, EPSG 4326), one row per
#'   point: the output of sf::st_as_sf() on the longitude and latitude.
#' @param cd_tiger_year Integer: the TIGER/Line year of the district file,
#'   for example 2024L.
#' @return list(district = character vector aligned to the rows of
#'   `points_sf`, the 4-digit district GEOID (2-digit state FIPS + 2-digit
#'   district number) or NA; congress_session = integer, the Congress the
#'   districts belong to).
assign_congressional_districts <- function(points_sf, cd_tiger_year) {

  districts <- tigris::congressional_districts(year = cd_tiger_year, progress_bar = FALSE) |>
    label_census_boundaries_as_wgs84()

  congress_session <- as.integer(unique(districts$CDSESSN)[[1]])

  district_geoids <- dplyr::select(districts, GEOID)

  # Asked from the districts' side: about 440 large districts against
  # millions of points is much faster this way, with the same answer.
  points_in_district <- suppressMessages(sf::st_contains(district_geoids, points_sf))

  district_index <- first_polygon_index_by_point(points_in_district, point_count = nrow(points_sf))

  # The row number of the district containing each point picks that
  # district's code out of the district table.
  district_for_point <- district_geoids$GEOID[district_index]

  return(list(
    district         = district_for_point,
    congress_session = congress_session
  ))

}
