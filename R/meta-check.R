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


# NOTE: These might need to be more robust to weird inputs from the user. Worth checking
# a few more edge cases? Can do after we publish package
meta_check <- function(meta){
  #identify if old meta columns data_identifier and description exist and rename
  meta <- meta %>% rename(any_of(c(sample_name = "description", sample_id = "data_identifier")))

  #check required columns are there
  req_cols <- c("sample_id", "replicate_no", "integration_time_s", "RSU_area_1s",
                "dilution")
  missing_cols <- setdiff(req_cols, colnames(meta))
  if(length(missing_cols) > 0) {
    stop("metadata is missing required column(s): ", paste(missing_cols, collapse = ", "))
  }

  #ensure integration time and RSU adjust area (and DOC/dilution are numeric)
  meta <- meta %>% dplyr::mutate(dplyr::across(dplyr::any_of(c("integration_time_s","RSU_area_1s", "dilution", "DOC_mg_L")), as.numeric))

  #ensure dates are dates
  conv_dates <- unlist(lapply(meta, class))
  meta <- meta %>% dplyr::mutate(dplyr::across(dplyr::any_of(c("analysis_date", "collect_date")), \(x) lubridate::parse_date_time(x, tz=Sys.timezone(), orders=c("ymd", "mdy"))))

  #ensure sample_id isn't missing data
  if(any(is.na(meta$sample_id) | is.character(meta$sample_id) == F)){
    stop("metadata missing sample_id for one or more samples, \nsee help(eemanalyzeR::metadata) for more info")
  }

  #make sure there aren't any duplicated samples
  unique_ID <- paste(meta$sample_id, meta$replicate_no, meta$integration_time_s, sep="_")
  if(any(duplicated(unique_ID))){
    stop("duplicate samples found with the same sample_id, replicate_no, and integration time:\n", paste(unique(unique_ID[duplicated(unique_ID)]), collapse="\n"), "\nif they are indeed duplicates, please use 'replicate_no' to note this by using 1,2,3...")
  }

  #ensure RSU_area_1s isn't missing data
  if(any(is.na(meta$RSU_area_1s) | is.numeric(meta$RSU_area_1s) == F)){
    stop("metadata missing values for RSU adjust area, \nsee help(eemanalyzeR::metadata) for more info")
  }

  #check dilution isn't missing or 0, if it is assume it's 1 with a warning
  if(any(meta$dilution == 0 | is.na(meta$dilution))){
    meta$dilution[meta$dilution == 0 | is.na(meta$dilution)] <- 1
    warning("dilutions were missing or set to 0. assuming a value of 1 for 'dilution' which indicates no dilution")
  }

  #check replicate numbers aren't missing, if it is assume it's 1 with a warning
  if(any(is.na(meta$replicate_no))){
    meta$replicate_no[is.na(meta$replicate_no)] <- 1
    warning("replicate numbers were missing. assuming a value of 1 for 'replicate_no' which indicates no replicates")
  }

  #ensure run_type is either sampleQ or manual (might not matter anymore??)
  # if(!all(grepl("sampleQ|manual", meta$run_type, ))){
  #   stop("'run_type' must be either 'sampleQ' or 'manual'")
  # }

  # Check sample_type is properly flagged
  if("sample_type" %in% colnames(meta)){
    if(!all(grepl("sample|sblank|check", meta$sample_type))) {
      warning("sample_type column not properly specified. It should contain values 'sample', 'sblank', or 'check'.\neemanalyzeR will attempt to assign blanks from filenames")
    }
  }



  return(meta)
}
