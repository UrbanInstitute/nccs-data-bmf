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
# each folder. So a dated folder that has one holds a complete build. The other
# two folders already have the record of the build before. If an upload to them
# fails, they hold files of both builds until the publish is run again.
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
#' @param build_record_reader Function that reads the build record already on
#'   S3, or returns `NULL` when there is none. The tests pass their own.
#' @return Invisibly, the S3 keys sent, in order.
#' @details Stops before sending anything when a required file is missing, or
#'   when the dated folder already holds a different build. Leaves a finished
#'   dated folder as it is. Stops at the first upload that fails. After a
#'   failed upload, call it again with the same files: the folders end up the
#'   same as after one clean run.
publish_unified_bmf <- function(build_files,
                                vintage,
                                s3_prefix,
                                bucket = BMF_S3_BUCKET,
                                uploader = upload_to_s3,
                                build_record_reader = read_published_build_record) {
  # The page is left out when Quarto is not installed, so it is optional.
  if (!file.exists(build_files$quality_report_page)) {
    build_files$quality_report_page <- NULL
  }

  stop_if_file_missing(build_files)

  dated_folder <- paste0(s3_prefix, "v", vintage, "/")

  dated_folder_is_finished <- is_dated_folder_finished(
    dated_folder,
    build_files$parquet,
    bucket,
    build_record_reader
  )

  file_kinds_without_record <- setdiff(names(build_files), "manifest")

  all_files_record_last <- build_files[c(file_kinds_without_record, "manifest")]

  dated_keys <- character()

  if (!dated_folder_is_finished) {
    dated_folder_files <- select_dated_folder_files(build_files)

    dated_keys <- send_files_to_folder(dated_folder_files, dated_folder, bucket, uploader)
  }

  latest_keys <- send_files_to_folder(all_files_record_last, paste0(s3_prefix, "latest/"), bucket, uploader)

  main_keys <- send_files_to_folder(all_files_record_last, s3_prefix, bucket, uploader)

  return(invisible(c(dated_keys, latest_keys, main_keys)))
}

#' Choose the files for the dated folder, with a build record that matches them
#'
#' @param build_files Named list of local paths.
#' @return Named list of local paths, the build record last.
#' @details The build's own record also lists the CSV, which the dated folder
#'   leaves out. So this writes a second record without it, in a temporary
#'   folder.
select_dated_folder_files <- function(build_files) {
  build_record <- jsonlite::read_json(build_files$manifest)

  build_record$files[[basename(build_files$csv)]] <- NULL

  record_folder <- tempfile("dated_folder_record_")

  dir.create(record_folder)

  dated_record_path <- file.path(record_folder, "_manifest.json")

  jsonlite::write_json(build_record, dated_record_path, pretty = TRUE, auto_unbox = TRUE)

  dated_folder_files <- build_files[c("parquet", "dictionary", "quality_report")]

  dated_folder_files$manifest <- dated_record_path

  return(dated_folder_files)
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

#' Does the dated folder already hold this whole build?
#'
#' @param dated_folder Key prefix of the dated folder, ending in `/`.
#' @param parquet_path Local path of this build's parquet file.
#' @param bucket S3 bucket.
#' @param build_record_reader Function that reads the build record on S3.
#' @return `TRUE` when the folder holds this build, `FALSE` when the folder was
#'   never finished.
#' @details Stops when the folder holds a different build. Compares the parquet
#'   file's sha256 with the one in the folder's build record.
is_dated_folder_finished <- function(dated_folder, parquet_path, bucket, build_record_reader) {
  published_record <- build_record_reader(paste0(dated_folder, "_manifest.json"), bucket)

  if (is.null(published_record)) {
    return(FALSE)
  }

  parquet_hash <- digest::digest(file = parquet_path, algo = "sha256")

  is_same_build <- manifest_unchanged(published_record, basename(parquet_path), parquet_hash)

  if (!is_same_build) {
    stop(sprintf(
      "s3://%s/%s already holds a different build, and a dated folder is never replaced (ADR 0042). Nothing was sent.",
      bucket, dated_folder
    ))
  }

  return(TRUE)
}

#' Read the build record of a folder on S3
#'
#' @param s3_key S3 key of the build record.
#' @param bucket S3 bucket.
#' @param key_lister Function that lists the S3 keys starting with `s3_key`.
#'   The tests pass their own.
#' @param manifest_reader Function that reads one build record. The tests pass
#'   their own.
#' @return The build record as a list, or `NULL` when S3 has none.
#' @details `read_existing_manifest()` returns `NULL` both when there is no
#'   record and when the read failed. This function lists the key first, so a
#'   failed read stops the publish and is not taken for an empty folder.
read_published_build_record <- function(s3_key,
                                        bucket,
                                        key_lister = list_s3_keys,
                                        manifest_reader = read_existing_manifest) {
  keys_on_s3 <- key_lister(s3_key, bucket)

  if (!s3_key %in% keys_on_s3) {
    return(NULL)
  }

  build_record <- manifest_reader(s3_key, bucket)

  if (is.null(build_record)) {
    stop(sprintf("Could not read the build record s3://%s/%s. Nothing was sent.", bucket, s3_key))
  }

  return(build_record)
}

#' List the S3 keys that start with a given text
#'
#' @param key_start The start of the keys.
#' @param bucket S3 bucket.
#' @return The keys, or an empty character vector when there are none.
#' @details Stops when S3 refuses the request or cannot be reached.
list_s3_keys <- function(key_start, bucket) {
  s3_objects <- aws.s3::get_bucket(bucket = bucket, prefix = key_start)

  s3_keys <- purrr::map_chr(s3_objects, "Key")

  return(unname(s3_keys))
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
