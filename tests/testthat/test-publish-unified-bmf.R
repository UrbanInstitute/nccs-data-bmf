# The Unified BMF publisher writes one build to three folders: the dated
# folder, latest/ and the main folder. In each, the build record
# (_manifest.json) goes up last.

# config.R is not sourced: it loads the lookup workbook. The tests pass the
# bucket name and the uploader that config.R would supply.
source(here::here("R", "manifest.R"))
source(here::here("R", "publish_unified_bmf.R"))

write_fake_build <- function(folder) {
  build_files <- list(
    parquet = file.path(folder, "bmf_unified.parquet"),
    csv = file.path(folder, "bmf_unified.csv"),
    dictionary = file.path(folder, "bmf_unified_data_dictionary.csv"),
    manifest = file.path(folder, "_manifest.json"),
    quality_report = file.path(folder, "bmf_unified_quality_report.json"),
    quality_report_page = file.path(folder, "bmf_unified_quality_report.html")
  )

  purrr::iwalk(build_files, function(path, content) writeLines(content, path))

  return(build_files)
}

no_build_record_yet <- function(s3_key, bucket) {
  return(NULL)
}

build_record_with_parquet_hash <- function(parquet_hash) {
  read_record <- function(s3_key, bucket) {
    return(list(files = list(bmf_unified.parquet = list(sha256 = parquet_hash))))
  }

  return(read_record)
}

# Publishes a fake build, keeps the S3 keys in the order they were sent, and
# fails on the key named in `failing_key`.
publish_fake_build <- function(build_files,
                               failing_key = "",
                               build_record_reader = no_build_record_yet) {
  sent_keys <- character()

  record_upload <- function(local_file, s3_key, bucket) {
    sent_keys <<- c(sent_keys, s3_key)

    return(s3_key != failing_key)
  }

  error_message <- tryCatch(
    {
      publish_unified_bmf(
        build_files,
        vintage = "2026_12",
        s3_prefix = "unified/bmf/",
        bucket = "none",
        uploader = record_upload,
        existing_manifest_reader = build_record_reader
      )
      ""
    },
    error = conditionMessage
  )

  return(list(sent_keys = sent_keys, error_message = error_message))
}

dated_folder_keys <- paste0(
  "unified/bmf/v2026_12/",
  c("bmf_unified.parquet", "bmf_unified_data_dictionary.csv",
    "bmf_unified_quality_report.json", "_manifest.json")
)

full_folder_file_names <- c(
  "bmf_unified.parquet", "bmf_unified.csv", "bmf_unified_data_dictionary.csv",
  "bmf_unified_quality_report.json", "bmf_unified_quality_report.html",
  "_manifest.json"
)

test_that("one build goes to the dated folder, latest/ and the main folder", {
  published <- publish_fake_build(write_fake_build(withr::local_tempdir()))

  expect_equal(published$error_message, "")
  expect_equal(
    published$sent_keys,
    c(dated_folder_keys,
      paste0("unified/bmf/latest/", full_folder_file_names),
      paste0("unified/bmf/", full_folder_file_names))
  )
})

test_that("a failed upload stops the publish before that folder's build record", {
  published <- publish_fake_build(
    write_fake_build(withr::local_tempdir()),
    failing_key = "unified/bmf/latest/bmf_unified.csv"
  )

  expect_match(published$error_message, "s3://none/unified/bmf/latest/bmf_unified.csv", fixed = TRUE)
  expect_equal(
    published$sent_keys,
    c(dated_folder_keys, "unified/bmf/latest/bmf_unified.parquet", "unified/bmf/latest/bmf_unified.csv")
  )
})

test_that("a published dated folder is never replaced with different data", {
  published <- publish_fake_build(
    write_fake_build(withr::local_tempdir()),
    build_record_reader = build_record_with_parquet_hash("hash of another build")
  )

  expect_match(published$error_message, "s3://none/unified/bmf/v2026_12/", fixed = TRUE)
  expect_equal(published$sent_keys, character())
})

test_that("the same build can be published again after an interruption", {
  build_files <- write_fake_build(withr::local_tempdir())
  same_hash <- digest::digest(file = build_files$parquet, algo = "sha256")

  published <- publish_fake_build(
    build_files,
    build_record_reader = build_record_with_parquet_hash(same_hash)
  )

  expect_equal(published$error_message, "")
  expect_length(published$sent_keys, 16)
})

test_that("a build without the quality report page still publishes", {
  build_files <- write_fake_build(withr::local_tempdir())
  file.remove(build_files$quality_report_page)

  published <- publish_fake_build(build_files)

  expect_equal(published$error_message, "")
  expect_false(any(endsWith(published$sent_keys, ".html")))
  expect_length(published$sent_keys, 14)
})

test_that("a build with a required file missing sends nothing", {
  build_files <- write_fake_build(withr::local_tempdir())
  file.remove(build_files$manifest)

  published <- publish_fake_build(build_files)

  expect_match(published$error_message, "_manifest.json", fixed = TRUE)
  expect_equal(published$sent_keys, character())
})
