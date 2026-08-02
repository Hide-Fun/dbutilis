test_that("GenBank XML parsing is identical through purrr sequential and parallel paths", {
  skip_if_not_installed("carrier", minimum_version = "0.3.0")
  skip_if_not_installed("mirai", minimum_version = "2.5.1")

  fixture_dir <- normalizePath(test_path("fixtures"), mustWork = TRUE)
  expect_output(
    sequential <- db_parse_gbxml(
      fixture_dir,
      .gbseq = "all",
      .parallel = FALSE,
      .progress = FALSE
    ),
    "parse 1 xml files"
  )
  expect_output(
    parallel_fallback <- db_parse_gbxml(
      fixture_dir,
      .gbseq = "all",
      .parallel = TRUE,
      .progress = FALSE
    ),
    "parse 1 xml files"
  )

  expect_equal(parallel_fallback, sequential)
  expect_equal(
    sequential[[1]][["GBSeq_primary-accession"]][[1]],
    "AB000001"
  )
})

test_that("legacy workers argument does not start daemons", {
  skip_if_not_installed("carrier", minimum_version = "0.3.0")
  skip_if_not_installed("mirai", minimum_version = "2.5.1")

  expect_warning(
    expect_output(
      result <- db_parse_gbxml(
        normalizePath(test_path("fixtures"), mustWork = TRUE),
        .gbseq = "all",
        .workers = 2,
        .progress = FALSE
      ),
      "parse 1 xml files"
    ),
    "deprecated"
  )
  expect_length(result, 1L)
})

test_that("parallel controls reject ambiguous values", {
  fixture_dir <- normalizePath(test_path("fixtures"), mustWork = TRUE)

  expect_error(
    db_parse_gbxml(fixture_dir, .parallel = 1, .progress = FALSE),
    "TRUE or FALSE"
  )
  expect_error(
    db_parse_gbxml(fixture_dir, .workers = 1.5, .progress = FALSE),
    "positive integer"
  )
})
