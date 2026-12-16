# ============================================================================
# publish_unified_bmf.R
#
# Sends one finished Unified BMF build to S3. The build goes to three folders:
#
#   unified/bmf/v{YYYY_MM}/  the dated folder: kept for good, never replaced
#                            with another build (ADR 0042)
#   unified/bmf/latest/      a copy of the newest build
#   unified/bmf/             the main folder: the older address of the newest
#                            build
#
# The dated folder leaves out the CSV and the quality report page, to save
# space (ADR 0042 Decision A). The other two hold every file.
#
# The build record is the file _manifest.json (ADR 0014). It goes up last in
# each folder, so a folder that has one holds a complete build.
#
# Needs R/manifest.R, and upload_to_s3() from R/config.R.
# ============================================================================

#' Publish one Unified BMF build to its three S3 folders
#'
#' @param build_files Named list of local paths: `parquet`, `csv`,
#'   `dictionary`, `manifest`, `quality_report` (JSON) and
#'   `quality_report_page` (HTML).
#' @param vintage The build's year and month, as `YYYY_MM`.
#' @param s3_prefix Key prefix of the main folder, ending in `/`.
#' @param bucket S3 bucket.
#' @param uploader Function that uploads one file and returns `TRUE` when it
#'   worked. The tests pass their own.
#' @param existing_manifest_reader Function that reads the build record already
#'   on S3, or returns `NULL` when there is none. The tests pass their own.
#' @return Invisibly, the S3 keys sent, in order.
#' @details Stops before sending anything when a required file is missing, or
#'   when the dated folder already holds a different build. Stops at the first
#'   upload that fails. After a failed upload, call it again with the same
#'   files: the folders end up the same as after one clean run.
publish_unified_bmf <- function(build_files,
                                vintage,
                                s3_prefix,
                                bucket = BMF_S3_BUCKET,
                                uploader = upload_to_s3,
                                existing_manifest_reader = read_existing_manifest) {
  # The page is left out when Quarto is not installed, so it is optional.
  if (!file.exists(build_files$quality_report_page)) {
    build_files$quality_report_page <- NULL
  }

  stop_if_file_missing(build_files)

  dated_folder <- paste0(s3_prefix, "v", vintage, "/")

  stop_if_dated_folder_holds_another_build(
    dated_folder,
    build_files$parquet,
    bucket,
    existing_manifest_reader
  )

  dated_folder_files <- build_files[c("parquet", "dictionary", "quality_report", "manifest")]

  file_kinds_without_record <- setdiff(names(build_files), "manifest")

  all_files_record_last <- build_files[c(file_kinds_without_record, "manifest")]

  dated_keys <- send_files_to_folder(dated_folder_files, dated_folder, bucket, uploader)

  latest_keys <- send_files_to_folder(all_files_record_last, paste0(s3_prefix, "latest/"), bucket, uploader)

  main_keys <- send_files_to_folder(all_files_record_last, s3_prefix, bucket, uploader)

  return(invisible(c(dated_keys, latest_keys, main_keys)))
}

#' Stop when a file of the build is not on disk
#'
#' @param build_files Named list of local paths.
#' @return Invisibly, `NULL`.
#' @details Names every missing file in the message.
stop_if_file_missing <- function(build_files) {
  local_paths <- unlist(build_files)

  missing_paths <- local_paths[!file.exists(local_paths)]

  if (length(missing_paths) > 0) {
    stop("The build is not complete. Missing: ", paste(missing_paths, collapse = ", "))
  }

  return(invisible(NULL))
}

#' Stop when the dated folder already holds a different build
#'
#' @param dated_folder Key prefix of the dated folder, ending in `/`.
#' @param parquet_path Local path of this build's parquet file.
#' @param bucket S3 bucket.
#' @param existing_manifest_reader Function that reads the build record on S3.
#' @return Invisibly, `NULL`.
#' @details Compares the parquet file's sha256 with the one in the folder's
#'   build record. A folder without a build record was never finished, so it
#'   may be written again.
stop_if_dated_folder_holds_another_build <- function(dated_folder,
                                                     parquet_path,
                                                     bucket,
                                                     existing_manifest_reader) {
  published_record <- existing_manifest_reader(paste0(dated_folder, "_manifest.json"), bucket)

  if (is.null(published_record)) {
    return(invisible(NULL))
  }

  parquet_hash <- digest::digest(file = parquet_path, algo = "sha256")

  is_same_build <- manifest_unchanged(published_record, basename(parquet_path), parquet_hash)

  if (!is_same_build) {
    stop(sprintf(
      "s3://%s/%s already holds a different build, and a dated folder is never replaced (ADR 0042). Nothing was sent.",
      bucket, dated_folder
    ))
  }

  return(invisible(NULL))
}

#' Send files to one S3 folder, in the order given
#'
#' @param local_files Named list of local paths.
#' @param folder Key prefix, ending in `/`.
#' @param bucket S3 bucket.
#' @param uploader Function that uploads one file and returns `TRUE` when it
#'   worked.
#' @return The S3 keys sent, in order.
#' @details Stops at the first upload that fails.
send_files_to_folder <- function(local_files, folder, bucket, uploader) {
  local_paths <- unlist(local_files)

  s3_keys <- paste0(folder, basename(local_paths))

  purrr::walk2(local_paths, s3_keys, send_one_file, bucket = bucket, uploader = uploader)

  return(s3_keys)
}

#' Send one file, and stop when the upload fails
#'
#' @param local_path Local path of the file.
#' @param s3_key S3 key to write.
#' @param bucket S3 bucket.
#' @param uploader Function that uploads one file and returns `TRUE` when it
#'   worked.
#' @return Invisibly, `NULL`.
#' @details `upload_to_s3()` returns `FALSE` on a failure and does not stop by
#'   itself.
send_one_file <- function(local_path, s3_key, bucket, uploader) {
  upload_worked <- uploader(local_path, s3_key, bucket = bucket)

  if (!isTRUE(upload_worked)) {
    stop(sprintf("Upload failed for s3://%s/%s. Nothing after it was sent.", bucket, s3_key))
  }

  return(invisible(NULL))
}
