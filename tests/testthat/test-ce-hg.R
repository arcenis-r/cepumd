test_that("'year' accepts only valid years", {
  expect_error(
    ce_hg(1990, "interview"),
    paste(
      "This function can only convert hierarchical grouping files from 1997",
      "onward."
    )
  )
})

test_that("'survey' accepts only valid HG types", {
  expect_error(
    ce_hg(2007, "inter"),
    "'survey' must be one of interview, diary, or integrated"
  )
})

test_that("ce_hg results ouputs data frame", {
  expect_s3_class(
    ce_hg(2015, "integrated", hg_zip_path = "../testdata/stubs.zip"),
    "data.frame"
  )
})

test_that("ce_hg has correct columns", {
  expect_true(
    all(
      c("level", "title", "ucc", "factor") %in%
        names(ce_hg(2012, "diary", hg_zip_path = "../testdata/stubs.zip"))
    )
  )
})

test_that("ce_hg collapses multi-line titles into a single row", {
  hg_inter_21 <- ce_hg(
    2021,
    "interview",
    hg_zip_path = "../testdata/stubs.zip"
  )
  ucc_240214 <- hg_inter_21[hg_inter_21$ucc == "240214", ]

  expect_equal(nrow(ucc_240214), 1)
  expect_equal(
    ucc_240214$title,
    paste(
      "Materials for plastering, paneling, roofing, gutters, downspouts,",
      "siding, windows, doors, screens, and awnings"
    )
  )
})
