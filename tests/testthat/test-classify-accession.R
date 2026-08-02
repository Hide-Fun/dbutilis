test_that("accession classifier is conservative and row preserving", {
  x <- db_classify_accession(c(
    "AB074653.1", "NM_000001.2", "NC_000001.11", "AAAA01000001.1",
    "EZ123456", "", NA
  ))

  expect_equal(nrow(x), 7)
  expect_equal(x$accession[[1]], "AB074653")
  expect_equal(x$version[[1]], "1")
  expect_equal(x$format_class[[1]], "traditional_insdc")
  expect_equal(x$insdc_type[[1]], "Direct submissions")
  expect_equal(x$prefix_database[[1]], "DDBJ")
  expect_true(x$needs_metadata[[1]])
  expect_equal(x$prefilter_action[[2]], "exclude")
  expect_equal(x$format_class[[2]], "refseq_transcript")
  expect_equal(x$format_class[[3]], "refseq_genomic")
  expect_equal(x$format_class[[4]], "wgs_tsa_tls_project")
  expect_equal(x$prefilter_action[[4]], "exclude")
  expect_equal(x$format_class[[5]], "tsa")
  expect_equal(x$insdc_type[[5]], "TSA")
  expect_equal(x$prefix_database[[5]], "NCBI")
  expect_equal(x$format_class[6:7], c("invalid", "invalid"))
  expect_equal(x$insdc_type[[4]], "WGS")
  expect_true(all(is.na(x$insdc_type[c(2:3, 6:7)])))
})

test_that("patterns do not match inside unrelated strings", {
  x <- db_classify_accession(c("prefixNM_000001suffix", "AB074653extra"))
  expect_equal(x$format_class, c("unknown", "unknown"))
})

test_that("canonical classifier owns legacy prefix classification", {
  x <- db_classify_accession(c("ab074653.1", "EZ123456", "not_an_accession"))

  expect_equal(
    x$insdc_type,
    c("Direct submissions", "TSA", NA_character_)
  )
  expect_equal(x$accession, c("AB074653", "EZ123456", "NOT_AN_ACCESSION"))
  expect_true("db_match_accession_prefix" %in% all.names(body(db_classify_accession)))
})

test_that("classifier explicitly loads the bundled RDS registry", {
  expect_silent(prefixes <- dbutilis:::dbutilis_accession_prefix_table())
  expect_s3_class(prefixes, "data.frame")
  expect_true(all(c(
    "accession_prefix", "sequence_type", "insdc_partner",
    "accession_pattern", "rule_active"
  ) %in% names(prefixes)))
  expect_gt(nrow(prefixes), 0L)
})

test_that("official exact prefixes take precedence over broad ranges", {
  x <- db_classify_accession(c(
    "SRA123456", "SRA12345", "PV123456", "PL123456", "EO123456"
  ))

  expect_equal(x$insdc_type[1:4], c(
    "SRA submissions", "protein", "Direct submissions", "Patent"
  ))
  expect_equal(x$format_class[1:4], c(
    "project_identifier", "protein", "traditional_insdc",
    "traditional_non_direct"
  ))
  expect_equal(x$prefilter_action[1:4], c(
    "exclude", "exclude", "needs_metadata", "exclude"
  ))
  expect_equal(x$format_class[[5]], "traditional_insdc_unallocated")
  expect_true(x$needs_metadata[[5]])
})
