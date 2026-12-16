test_that("ife corrections are performed", {
  expect_error(ife_correct(example_eems, example_abs), "metadata must be added to eemlist and abslist to link samples")

  eemlist <- add_metadata(metadata,example_eems)
  eemlist <- add_blanks(eemlist, subset_type(eemlist, "iblank")) #removes blanks so eems match abs
  abslist <- add_metadata(metadata, example_abs)
  correct_eem <- ife_correct(eemlist, abslist)

  #ensure corrections are marked as true
  expect_true(all(sapply(correct_eem, attr, "is_ife_corrected")))

  #ensure eem is returned with all it's things
  expect_equal(length(eemlist)[[1]], length(correct_eem)[[1]])

  #ensure eem is ife corrected
  eemlist <- eemR::eem_cut(eemlist, 801:1000, 801:1000, exact=F) #cut to same as ife
  expect_false(.eem_equal(eemlist[[3]]$x, correct_eem[[3]]$x))

  expect_s3_class(correct_eem, "eemlist")

  #ensure correction isn't applied twice
  expect_error(ife_correct(ife_correct(eemlist, abslist), abslist), "Samples have already been inner filter corrected, please do not run again")

  })

