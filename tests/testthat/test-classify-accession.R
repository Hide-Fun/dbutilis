test_that("accession classifier is conservative and row preserving", {
  x <- db_classify_accession(c(
    "AB074653.1", "NM_000001.2", "NC_000001.11", "AAAA01000001.1",
    "EZ123456", "", NA
  ))

  expect_equal(nrow(x), 7)
  expect_equal(x$accession[[1]], "AB074653")
  expect_equal(x$version[[1]], "1")
  expect_equal(x$format_class[[1]], "traditional_insdc")
  expect_true(x$needs_metadata[[1]])
  expect_equal(x$prefilter_action[[2]], "exclude")
  expect_equal(x$format_class[[2]], "refseq_transcript")
  expect_equal(x$format_class[[3]], "refseq_genomic")
  expect_equal(x$format_class[[4]], "wgs_tsa_tls_project")
  expect_equal(x$prefilter_action[[4]], "exclude")
  expect_equal(x$format_class[[5]], "tsa")
  expect_equal(x$format_class[6:7], c("invalid", "invalid"))
})

test_that("patterns do not match inside unrelated strings", {
  x <- db_classify_accession(c("prefixNM_000001suffix", "AB074653extra"))
  expect_equal(x$format_class, c("unknown", "unknown"))
})

test_that("classifier explicitly loads the bundled prefix table", {
  expect_silent(prefixes <- dbutilis:::dbutilis_accession_prefix_table())
  expect_s3_class(prefixes, "data.frame")
  expect_true(all(c("Prefix", "Type", "Database") %in% names(prefixes)))
  expect_gt(nrow(prefixes), 0L)
})
