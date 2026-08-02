test_that("legacy accession helpers use the bundled prefix table", {
  old_options <- options(lifecycle_verbosity = "quiet")
  on.exit(options(old_options), add = TRUE)
  expect_output(
    selected <- db_select_acc(
      c("AB074653", "EZ123456", "prefixAB074653suffix"),
      .type = "Direct submissions"
    ),
    "filtered data: 1"
  )
  expect_identical(selected, "AB074653")
  expect_error(db_select_acc("AB074653", .type = "not-a-type"), "Unknown")

  counts <- db_classify_acc(c("AB074653", "EZ123456", "not_an_accession"))
  expect_equal(counts$len[counts$type == "Direct submissions"], 1)
  expect_equal(counts$len[counts$type == "TSA"], 1)
  expect_equal(counts$len[counts$type == "others"], 1)
})

test_that("legacy classifiers are soft-deprecated canonical wrappers", {
  lifecycle::expect_deprecated(
    db_classify_acc("AB074653"),
    "db_classify_acc"
  )
  lifecycle::expect_deprecated(
    capture.output(db_select_acc("AB074653", "Direct submissions")),
    "db_select_acc"
  )
  old_options <- options(lifecycle_verbosity = "quiet")
  on.exit(options(old_options), add = TRUE)

  counts <- db_classify_acc(
    c("ab074653.1", "EZ123456", "not_an_accession")
  )
  output <- capture.output(
    selected <- db_select_acc(
      c("ab074653.1", "EZ123456"),
      "Direct submissions"
    )
  )

  expect_equal(counts$len[counts$type == "Direct submissions"], 1)
  expect_equal(counts$len[counts$type == "TSA"], 1)
  expect_equal(counts$len[counts$type == "others"], 1)
  expect_equal(selected, "ab074653.1")
  expect_match(output, "raw data")
  expect_true("db_classify_accession" %in% all.names(body(db_classify_acc)))
  expect_true("db_classify_accession" %in% all.names(body(db_select_acc)))
})

test_that("progress mapping helpers delegate to purrr's official API", {
  expect_true(utils::packageVersion("purrr") >= "1.1.0")
  expect_equal(
    promap(
      stats::setNames(1:3, c("a", "b", "c")),
      `+`,
      2,
      .progress = FALSE
    ),
    list(a = 3, b = 4, c = 5)
  )
  expect_identical(
    promap2_chr(1:2, c("a", "b"), function(x, y, prefix) {
      paste0(prefix, x, y)
    }, prefix = "id-", .progress = FALSE),
    c("id-1a", "id-2b")
  )

  implementation <- c(
    deparse(body(promap)),
    deparse(body(promap2_chr))
  )
  expect_false(any(grepl("purrr:::", implementation, fixed = TRUE)))
  expect_false(any(grepl(".Call", implementation, fixed = TRUE)))
  expect_false(any(grepl("progressr", implementation, fixed = TRUE)))
})

test_that("progress wrappers preserve purrr in_parallel functions", {
  skip_if_not_installed("carrier", minimum_version = "0.3.0")
  skip_if_not_installed("mirai", minimum_version = "2.5.1")

  mapper <- purrr::in_parallel(\(x) x * 2)
  expect_equal(
    promap(1:3, mapper, .progress = FALSE),
    list(2, 4, 6)
  )

  mapper2 <- purrr::in_parallel(\(x, y) paste0(x, y))
  expect_identical(
    promap2_chr(1:2, c("a", "b"), mapper2, .progress = FALSE),
    c("1a", "2b")
  )
})

test_that("XML parsing never manages mirai daemons inside the package", {
  calls <- all.names(body(db_parse_gbxml), functions = TRUE)
  expect_true("in_parallel" %in% calls)
  expect_false("daemons" %in% calls)
  expect_false("plan" %in% calls)
})
