# Tests for meta checking function
test_that("missing columns are caught", {
  meta <- suppressMessages(meta_read(system.file(
    "extdata",
    package = "eemanalyzeR"
  )))

  #check for missing columns
  expect_error(
    meta_check(meta[, -which(colnames(meta) == "sample_id")]),
    "missing required column"
  )
  expect_error(
    meta_check(meta[, -which(colnames(meta) == "replicate_no")]),
    "missing required column"
  )
  expect_error(
    meta_check(meta[, -which(colnames(meta) == "integration_time_s")]),
    "missing required column"
  )
  #  expect_error(meta_check(meta[,-which(colnames(meta) == "run_type")]), "missing required column")
  expect_error(
    meta_check(meta[, -which(colnames(meta) == "RSU_area_1s")]),
    "missing required column"
  )
  expect_error(
    meta_check(meta[, -which(colnames(meta) == "dilution")]),
    "missing required column"
  )
})

test_that("columns are made correct type", {
  meta <- suppressMessages(meta_read(system.file(
    "extdata",
    package = "eemanalyzeR"
  )))
  meta <- meta %>%
    dplyr::mutate(dplyr::across(
      dplyr::any_of(c(
        "integration_time_s",
        "RSU_area_1s",
        "dilution",
        "DOC_mg_L"
      )),
      as.character
    ))
  meta <- meta_check(meta)
  #check that columns are converted to numeric
  expect_true(is.numeric(meta$integration_time_s))
  expect_true(is.numeric(meta$RSU_area_1s))
  expect_true(is.numeric(meta$dilution))
  expect_true(is.numeric(meta$DOC_mg_L))

  expect_s3_class(meta$analysis_date, "POSIXct") #dates are converted to dates
})

test_that("missing data identifiers are caught", {
  meta <- suppressMessages(meta_read(system.file(
    "extdata",
    package = "eemanalyzeR"
  )))

  #if one is missing
  meta$sample_id[-2] <- NA
  expect_error(
    meta_check(meta),
    "missing or invalid sample_id for one or more samples"
  )

  #if all are missing
  meta$sample_id <- NA
  expect_error(
    meta_check(meta),
    "missing or invalid sample_id for one or more samples"
  )
})

test_that("missing rsu area is caught", {
  meta <- suppressMessages(meta_read(system.file(
    "extdata",
    package = "eemanalyzeR"
  )))

  #if one is missing
  meta$RSU_area_1s[-2] <- NA
  expect_error(
    meta_check(meta),
    "missing or invalid values for RSU adjust area"
  )

  #if all are missing
  meta$RSU_area_1s <- NA
  expect_error(
    meta_check(meta),
    "missing or invalid values for RSU adjust area"
  )
})

test_that("missing integration time is caught", {
  meta <- suppressMessages(meta_read(system.file(
    "extdata",
    package = "eemanalyzeR"
  )))

  #if one is missing
  meta$integration_time_s[2] <- NA
  expect_error(
    meta_check(meta),
    "missing or invalid values for integration_time_s"
  )

  #if all are missing
  meta$integration_time_s <- NA
  expect_error(
    meta_check(meta),
    "missing or invalid values for integration_time_s"
  )

  #if values are not numeric
  meta$integration_time_s <- "not_a_number"
  expect_error(
    suppressWarnings(meta_check(meta)),
    "missing or invalid values for integration_time_s"
  )
})

test_that("duplicated ID's are caught", {
  meta <- suppressMessages(meta_read(system.file(
    "extdata",
    package = "eemanalyzeR"
  )))
  meta <- rbind(meta, meta[1, ])

  expect_error(
    meta_check(meta),
    "duplicate samples found with the same sample_id"
  )
})

test_that("dilutions get corrected", {
  meta <- suppressMessages(meta_read(system.file(
    "extdata",
    package = "eemanalyzeR"
  )))

  meta$dilution <- 0
  expect_warning(
    col <- meta_check(meta)$dilution,
    "dilutions were missing or set to 0"
  )
  expect_equal(col, c(1, 1, 1, 1))

  meta$dilution <- NA
  expect_warning(
    col <- meta_check(meta)$dilution,
    "dilutions were missing or set to 0"
  )
  expect_equal(col, c(1, 1, 1, 1))
})

test_that("replicate numbers get corrected", {
  meta <- suppressMessages(meta_read(system.file(
    "extdata",
    package = "eemanalyzeR"
  )))

  meta$replicate_no <- NA
  expect_warning(
    col <- meta_check(meta)$replicate_no,
    "replicate numbers were missing"
  )
  expect_equal(col, c(1, 1, 1, 1))
})
