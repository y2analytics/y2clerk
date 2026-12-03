test_that("unwrap_conjoint() only strips conjoint_df objects", {
  df <- tibble::tibble(a = 1:3)
  expect_identical(unwrap_conjoint(df), df)

  fake <- structure(df, class = c("conjoint_df", "collected_df", class(df)))
  expect_s3_class(unwrap_conjoint(fake), class(df))
})
