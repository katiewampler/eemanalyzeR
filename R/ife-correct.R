#' Perform inner-filter correction on EEM data
#'
#' Wrapper around [eemR::eem_inner_filter_effect()] that supports the
#' augmented `eemlist` structure used in this package.
#' Unlike the base function, this version automatically trims EEM
#' wavelengths to match the available absorbance data instead of returning
#' an error.
#'
#' @details
#' Inner-filter correction requires linking each EEM to its corresponding
#' absorbance spectrum. This function uses the metadata `name` field to pair
#' samples, so **metadata must be added** beforehand using
#' [add_metadata()].
#'
#' @param eemlist An `eemlist` object.
#' @param abslist An `abslist` object.
#' @param cuvle Cuvette (path) length in cm.
#' @param arg_names Optional list of arguments passed from
#'   higher-level functions for README generation.
#'
#' @return
#' An `eemlist` with inner-filter–corrected EEMs.
#'
#' @md
#' @export
#'
#' @source
#' Massicotte P. (2019). *eemR: Tools for Pre-Processing
#' Emission-Excitation-Matrix (EEM) Fluorescence Data.* R package version
#' 1.0.1. <https://CRAN.R-project.org/package=eemR>
#'
#' @examples
#' eemlist <- add_metadata(metadata, example_eems)
#' eemlist <- add_blanks(eemlist, subset_type(eemlist, "iblank")) #removes blanks so eems match abs
#' abslist <- add_metadata(metadata, example_abs)
#' ife_corrected_eem <- ife_correct(eemlist, abslist)

ife_correct <- function(eemlist, abslist, cuvle=1, arg_names=NULL){
  if(!any(.meta_added(eemlist), .meta_added(abslist))){
    stop("metadata must be added to eemlist and abslist to link samples. \nPlease add metadata using 'add_metadata' function")
  }

  correct_eem_for_ife <- function(
    eem,
    abs,
    cuvle = 1
  ) {

    #internal function from eemR, added here to maintain stability
    is_between <- function (x, a, b) {x >= a & x <= b }

    # Make sure we're just dealing with eems and abs not eemlist and abslist
    stopifnot(.is_eem(eem), .is_abs(abs))

    # Check the samples match
    stopifnot("Sample IDs do not match" = get_sample_info(eem, "sample_id") == get_sample_info(abs, "sample_id"))

    # Don't ife correct if they have been dilution corrected already
    stopifnot("Samples have already been dilution corrected, please do IFE correction first" = !attr(eem, "is_dil_corrected") & !attr(abs, "is_dil_corrected") )

    # Don't ife correct if they have been ife corrected already
    stopifnot("Samples have already been inner filter corrected, please do not run again" = !attr(eem, "is_ife_corrected"))
  
    # Clip the eem if necessary
    abs_wl <- abs$data[,1]
    ex <- eem$ex
    em <- eem$em
    ex_rm <- ex[!(ex  >= min(abs_wl) & ex <= max(abs_wl))]
    em_rm <- em[!(em >= min(abs_wl) & em <= max(abs_wl))]

    if(length(ex_rm) >0|length(em_rm) >0){
      eem <- eemR::eem_cut(eem, ex_rm, em_rm, exact = TRUE)
      
      ex_range <- ifelse(length(ex_rm)>0, paste0(range(ex_rm), collapse=" - "),"")
      em_range <- ifelse(length(em_rm)>0, paste0(range(em_rm), collapse=" - "),"")

      args <- list(excitation = ex_range, emission=em_range)

      .write_readme_line(paste0("   warning: removed the following wavelengths in EEM's to match absorbance data wavelengths\n\texcitation: ",
                         ex_range, "\n\temission: ", em_range, "\n"), "eem_ife_corrected", NULL, append=TRUE)
    }

    # Double-check the sample wavelengths overlap
    if (!all(is_between(range(eem$em), min(abs_wl), max(abs_wl)))) {
        stop("absorbance wavelengths are not in the range of\n         emission wavelengths",
             call. = FALSE)
      }
      
    if (!all(is_between(range(eem$ex), min(abs_wl), max(abs_wl)))) {
        stop("absorbance wavelengths are not in the range of\n         excitation wavelengths",
             call. = FALSE)
      }

    
    # Create a function that gets an absorbance from a given wavelength
    # Use splinefun for prediction since Excitation and Emission Wavelengths
    # may not exactly match absorbance wavelengths.
    abs_at_wl <- stats::splinefun(abs_wl, abs$data[,2])

    # Matrix of summed absorbances at EX and EM wavelengths
    ex_abs <- abs_at_wl(eem$ex)
    em_abs <- abs_at_wl(eem$em)
    sum_absorbance <- outer(em_abs, ex_abs, FUN = "+") / cuvle

    # Warn if any of sum_absorbance > 1.5
    warn_threshold <- 1.5
    max_abs <- max(sum_absorbance)
    if (max_abs > warn_threshold) {
      dilution_suggestion <- ceiling(max_abs / warn_threshold)
      abs_warn <- warning(eem$sample, ": Total absorbance is > 1.5 (Atotal = ", max_abs,
          ")\n", "A ", dilution_suggestion, "-fold dilution is recommended.\n",
          sep = "")
      abs_warn
      .write_readme_line(paste(c("   warning: ", abs_warn), collapse=""), "eem_ife_corrected", NULL, append=TRUE)
    }

    # Check the matrix sizes match and correct the eems
    stopifnot(all(dim(sum_absorbance) == dim(eem$x)))
    ife_correct_multipliers <- 10^(sum_absorbance / 2)
    eem$x <- eem$x * ife_correct_multipliers
    attr(eem, "is_ife_corrected") <- TRUE

    return(eem)
  }
  
  #collect arguments for readme, and to put into the following functions
  if(is.null(arg_names)){
    args <- list(cuvle = cuvle)
  } else {
    args <- arg_names
  }

  res <- Map(
    correct_eem_for_ife,
    eem = eemlist,
    abs = abslist,
    cuvle = cuvle
  )
  
  #write processing to readme
  .write_readme_line("data was corrected for inner filter effects via 'ife_correct' function", "eem_ife_corrected", args)

  class(res) <- "eemlist"
  return(res)
}