# The merge of geocoder results into the Unified BMF.
#
# - The geocoder gives an address it cannot match the status "U" and the
#   coordinates 0, 0. Those must not be published as a location.
# - The build makes the web page version of its quality report and sends it to
#   latest/ with the data, so the two always describe the same build.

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

# Stand-ins, so the tests need no Quarto and no AWS.
BMF_S3_BUCKET                   <- "test"
BMF_S3_UNIFIED_GEOCODING_PREFIX <- "geocoding/unified-bmf/"
BMF_S3_MASTER_GEOCODING_PREFIX  <- "geocoding/bmf-master/"

write_manifest <- function(...) {

  return(NULL)

}

uploaded_keys <- character()

upload_to_s3 <- function(local_file, s3_key) {

  uploaded_keys <<- c(uploaded_keys, s3_key)

  return(TRUE)

}

# Writes the template name and the count of rows with coordinates. A test sets
# page_can_be_made to FALSE to act as a machine without Quarto.
page_can_be_made <- TRUE

render_master_quality_report <- function(report, output_path, template_name) {

  if (page_can_be_made) {

    writeLines(c(template_name, report$rows_with_lat_lon), output_path)

  }

  return(invisible(NULL))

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

test_that("the report page is made from this build and sent to latest/ only", {

  run_dir       <- withr::local_tempdir()
  unified_path  <- write_merge_inputs(run_dir)
  page_path     <- file.path(run_dir, "merged", "bmf_unified_geocoded_quality_report.html")
  uploaded_keys <<- character()

  merge_unified_geocoded_results(unified_path, run_dir, s3_upload = TRUE)

  expect_equal(readLines(page_path), c("geocoded_quality_report_template.qmd", "1"))
  expect_equal(
    grep("html$", uploaded_keys, value = TRUE),
    "geocoding/unified-bmf/latest/bmf_unified_geocoded_quality_report.html"
  )

})

test_that("the merge uploads only to the current geocoded folder", {

  run_dir       <- withr::local_tempdir()
  unified_path  <- write_merge_inputs(run_dir)
  uploaded_keys <<- character()

  merge_unified_geocoded_results(unified_path, run_dir, s3_upload = TRUE)

  expect_gt(length(uploaded_keys), 0)
  expect_true(all(startsWith(uploaded_keys, "geocoding/unified-bmf/")))

})

test_that("nothing is uploaded when the report page cannot be made", {

  run_dir          <- withr::local_tempdir()
  unified_path     <- write_merge_inputs(run_dir)
  page_path        <- file.path(run_dir, "merged", "bmf_unified_geocoded_quality_report.html")
  uploaded_keys    <<- character()
  page_can_be_made <<- FALSE
  withr::defer(page_can_be_made <<- TRUE)

  # A page left over from an earlier build must not be sent as this one's.
  dir.create(dirname(page_path))
  writeLines("earlier build", page_path)

  expect_error(
    merge_unified_geocoded_results(unified_path, run_dir, s3_upload = TRUE),
    "report page"
  )
  expect_length(uploaded_keys, 0)

})
