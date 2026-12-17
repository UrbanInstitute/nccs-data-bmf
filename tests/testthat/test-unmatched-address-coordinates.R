# The geocoder gives an address it cannot match the status "U" and the
# coordinates 0, 0. Those must not be published as a location.

source(here::here("R", "utils", "logging.R"))
source(here::here("R", "geocoder_working_files.R"))
source(here::here("R", "quality", "geocoding_checks.R"))
source(here::here("R", "address_history_geocoding.R"))
source(here::here("R", "unified_geocoding.R"), local = TRUE)

# The real function is in R/config.R, which needs a lookup file that is not in
# the repository. The data dictionary plays no part in these tests.
generate_data_dictionary <- function(merged_table) {

  return(tibble::tibble(column_name = names(merged_table)))

}

# Write the files the Unified BMF merge reads: one matched address, one the
# geocoder could not match, and one organization with no address.
write_merge_inputs <- function(run_dir, unmatched_status = "U") {

  unified_path <- file.path(run_dir, "bmf_unified.parquet")

  dir.create(file.path(run_dir, "input"))
  dir.create(file.path(run_dir, "output"))

  arrow::write_parquet(
    tibble::tibble(
      ein           = c("01-0000001", "01-0000002", "01-0000003"),
      org_addr_full = c("1 MAIN ST, DENVER, CO 80202", "LONDON, UNITED KINGDOM", NA)
    ),
    unified_path
  )

  arrow::write_parquet(
    tibble::tibble(
      ein_all            = c("01-0000001", "01-0000002"),
      org_addr_full      = c("1 MAIN ST, DENVER, CO 80202", "LONDON, UNITED KINGDOM"),
      representative_ein = c("01-0000001", "01-0000002")
    ),
    file.path(run_dir, "input", "bmf_unified_geocoder_addr_lookup.parquet")
  )

  data.table::fwrite(
    tibble::tibble(
      ein       = c("01-0000001", "01-0000002"),
      f_address = c("1 MAIN ST, DENVER, CO 80202", "LONDON, UNITED KINGDOM"),
      Latitude  = c("39.75", "0.0"),
      Longitude = c("-104.99", "0.0"),
      Score     = c("100", "0.0"),
      Status    = c("M", unmatched_status)
    ),
    file.path(run_dir, "output", "bmf_unified_geocoder_batch_01_geocoded.csv")
  )

  return(unified_path)

}

test_that("the Unified BMF merge leaves an unmatched address without coordinates", {

  run_dir      <- withr::local_tempdir()
  unified_path <- write_merge_inputs(run_dir)

  merge_result <- merge_unified_geocoded_results(unified_path, run_dir, s3_upload = FALSE)
  merged       <- arrow::read_parquet(merge_result$parquet)

  expect_equal(merged$geo_lat, c(39.75, NA, NA))
  expect_equal(merged$geo_lon, c(-104.99, NA, NA))
  expect_equal(merged$geo_is_geocoded, c(TRUE, FALSE, NA))
  expect_equal(merged$geo_status, c("M", "U", NA))
  expect_equal(merge_result$matched, 1)

})

test_that("the Unified BMF merge stops when 0, 0 comes back as a match", {

  run_dir      <- withr::local_tempdir()
  unified_path <- write_merge_inputs(run_dir, unmatched_status = "M")

  expect_error(
    merge_unified_geocoded_results(unified_path, run_dir, s3_upload = FALSE),
    "1 address.*latitude 0, longitude 0"
  )

})

test_that("the address history reader leaves an unmatched address without coordinates", {

  run_dir <- withr::local_tempdir()
  write_merge_inputs(run_dir)

  geocodes <- read_address_history_geocodes(run_dir)

  expect_equal(geocodes$geo_lat[geocodes$f_address == "LONDON, UNITED KINGDOM"], NA_real_)
  expect_equal(geocodes$geo_lon[geocodes$f_address == "LONDON, UNITED KINGDOM"], NA_real_)
  expect_equal(geocodes$geo_lat[geocodes$f_address != "LONDON, UNITED KINGDOM"], 39.75)

})

test_that("only coordinates of unmatched addresses are blanked", {

  expect_equal(
    blank_unmatched_coordinate(c(39.75, 0, 12.5, 41), c("M", "U", NA, "T")),
    c(39.75, NA, 12.5, 41)
  )

})

test_that("a point on the equator or the prime meridian is accepted", {

  expect_silent(stop_if_zero_coordinates(c(0, 51.48, NA), c(32.5, 0, NA)))
  expect_error(stop_if_zero_coordinates(c(0, 39.75), c(0, -104.99)), "1 address")

})
