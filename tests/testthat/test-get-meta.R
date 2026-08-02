test_that("metadata retrieval succeeds and resumes complete batches", {
  dest <- file.path(tempdir(), paste0("meta-", Sys.getpid()))
  if (dir.exists(dest)) unlink(dest, recursive = TRUE)
  dir.create(dest, recursive = TRUE)
  calls <- 0L

  local_mocked_bindings(
    dbutilis_fetch_ncbi_batch = function(url, destination, timeout) {
      calls <<- calls + 1L
      ids <- sub("^.*id=([^&]+).*$", "\\1", url)
      ids <- strsplit(utils::URLdecode(ids), ",", fixed = TRUE)[[1]]
      body <- paste0(
        "<GBSeq><GBSeq_primary-accession>",
        sub("[.][0-9]+$", "", ids),
        "</GBSeq_primary-accession></GBSeq>",
        collapse = ""
      )
      writeLines(paste0("<?xml version='1.0'?><GBSet>", body, "</GBSet>"), destination)
      list(status_code = 200L)
    },
    .package = "dbutilis"
  )

  first <- db_get_meta(
    c("AB000001", "AB000002", "AB000003"),
    dest,
    .n_max = 2,
    .sleep = 0,
    .try_max = 0
  )
  expect_equal(first$status, c("succeed", "succeed"))
  expect_equal(calls, 2L)
  expect_true(file.exists(file.path(dest, "metadata_status.tsv")))

  second <- db_get_meta(
    c("AB000001", "AB000002", "AB000003"),
    dest,
    .n_max = 2,
    .sleep = 0,
    .try_max = 0
  )
  expect_equal(second$attempts, c(0L, 0L))
  expect_equal(calls, 2L)
})

test_that("complete XML with missing records is retained as partial", {
  dest <- file.path(tempdir(), paste0("meta-partial-", Sys.getpid()))
  if (dir.exists(dest)) unlink(dest, recursive = TRUE)
  dir.create(dest, recursive = TRUE)

  local_mocked_bindings(
    dbutilis_fetch_ncbi_batch = function(url, destination, timeout) {
      writeLines(
        paste0(
          "<?xml version='1.0'?><GBSet><GBSeq><GBSeq_primary-accession>",
          "AB000001</GBSeq_primary-accession></GBSeq></GBSet>"
        ),
        destination
      )
      list(status_code = 200L)
    },
    .package = "dbutilis"
  )

  result <- db_get_meta(
    c("AB000001.1", "AB000002.1"), dest, .n_max = 2, .sleep = 0, .try_max = 0
  )
  expect_equal(result$status, "partial")
  expect_equal(result$returned_count, 1L)
  expect_equal(result$missing_accessions, "AB000002")
  expect_true(file.exists(file.path(dest, "000001.xml")))
})

test_that("metadata retrieval leaves failed batches explicit", {
  dest <- file.path(tempdir(), paste0("meta-fail-", Sys.getpid()))
  if (dir.exists(dest)) unlink(dest, recursive = TRUE)
  dir.create(dest, recursive = TRUE)

  local_mocked_bindings(
    dbutilis_fetch_ncbi_batch = function(url, destination, timeout) {
      writeLines("<GBSet>", destination)
      list(status_code = 200L)
    },
    .package = "dbutilis"
  )

  result <- db_get_meta(
    "AB000001", dest, .n_max = 1, .sleep = 0, .try_max = 1
  )
  expect_equal(result$status, "fault")
  expect_equal(result$attempts, 2L)
  expect_match(result$error, "Incomplete")
  expect_equal(result$accession_ids, "AB000001")
  expect_equal(result$missing_accessions, "AB000001")
  expect_false(file.exists(file.path(dest, "000001.xml")))
})
