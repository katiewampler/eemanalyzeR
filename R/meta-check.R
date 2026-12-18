# NOTE: These might need to be more robust to weird inputs from the user. Worth checking
# a few more edge cases? Can do after we publish package

#' Run tests to validate metadata
#'
#' Runs a series of checks to identify missing or malformed metadata and
#' corrects issues when possible. Ensures that column formats conform to
#' expectations.
#'
#' @param meta A `data.frame` containing sample metadata.
#'
#' @return
#' A corrected metadata `data.frame` with formatting issues resolved where
#' possible.
#'
#' @examples
#' metadata <- meta_read(system.file("extdata", package = "eemanalyzeR"))
#' metadata <- eemanalyzeR::meta_check(metadata)
#'
#' @export
#' @md
#'
#' @seealso [meta_read()]
meta_check <- function(meta) {
  help_msg <- "\nsee help(eemanalyzeR::metadata) for more info"

  # Rename columns with old names  -------------------------------------------
  meta <- dplyr::rename(
    meta,
    dplyr::any_of(c(
      sample_name = "description",
      sample_id = "data_identifier"
    ))
  )

  # Required columns ---------------------------------------------------------
  req_cols <- c(
    "sample_id",
    "replicate_no",
    "integration_time_s",
    "RSU_area_1s",
    "dilution"
  )
  missing_cols <- setdiff(req_cols, colnames(meta))
  if (length(missing_cols) > 0) {
    stop(
      "metadata is missing required column(s): ",
      paste(missing_cols, collapse = ", ")
    )
  }

  # Coerce types -------------------------------------------------------------
  meta <- meta |>
    dplyr::mutate(
      dplyr::across(
        dplyr::any_of(c(
          "integration_time_s",
          "RSU_area_1s",
          "dilution",
          "DOC_mg_L"
        )),
        as.numeric
      ),
      dplyr::across(
        dplyr::any_of(c("analysis_date", "collect_date")),
        \(x) {
          lubridate::parse_date_time(
            x,
            tz = Sys.timezone(),
            orders = c("ymd", "mdy")
          )
        }
      )
    )

  # Errors for missing or invalid values -----------------------------------
  if (anyNA(meta$sample_id) || !is.character(meta$sample_id)) {
    stop(
      "metadata missing or invalid sample_id for one or more samples,",
      help_msg
    )
  }

  unique_id <- paste(
    meta$sample_id,
    meta$replicate_no,
    meta$integration_time_s,
    sep = "_"
  )
  dups <- unique(unique_id[duplicated(unique_id)])
  if (length(dups) > 0) {
    stop(
      "duplicate samples found with the same sample_id, replicate_no, and integration time:\n",
      paste(dups, collapse = "\n"),
      "\nif they are indeed duplicates, please use 'replicate_no' to note this by using 1,2,3..."
    )
  }

  if (anyNA(meta$RSU_area_1s) || !is.numeric(meta$RSU_area_1s)) {
    stop("metadata missing or invalid values for RSU adjust area,", help_msg)
  }
  if (anyNA(meta$integration_time_s) || !is.numeric(meta$integration_time_s)) {
    stop("metadata missing or invalid values for integration_time_s,", help_msg)
  }

  # Fill defaults (with warnings) --------------------------------------------
  bad_dilution <- is.na(meta$dilution) | meta$dilution == 0
  if (any(bad_dilution)) {
    meta$dilution[bad_dilution] <- 1
    warning(
      "dilutions were missing or set to 0. assuming a value of 1 for 'dilution' which indicates no dilution"
    )
  }

  missing_rep <- is.na(meta$replicate_no)
  if (any(missing_rep)) {
    meta$replicate_no[missing_rep] <- 1
    warning(
      "replicate numbers were missing. assuming a value of 1 for 'replicate_no' which indicates no replicates"
    )
  }

  # Optional sample_type check -----------------------------------------------
  if (
    "sample_type" %in%
      colnames(meta) &&
      !all(grepl("sample|sblank|check", meta$sample_type))
  ) {
    warning(
      "sample_type column not properly specified. It should contain values 'sample', 'sblank', or 'check'.\n",
      "eemanalyzeR will attempt to assign blanks from filenames"
    )
  }

  meta
}
