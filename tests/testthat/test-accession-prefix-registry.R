registry_html <- paste0(
  "<html><head><meta name='modified' content='2024-01-18T20:26:25Z'/></head>",
  "<body><div id='maincontent'><table><tbody>",
  "<tr><td>Accession Prefix</td><td>INSDC Partner</td>",
  "<td>Sequence Type</td><td>Accession Format</td></tr>",
  "<tr><td>AB</td><td>DDBJ</td><td>Direct submissions</td><td>2+6</td></tr>",
  "<tr><td>AAA-AZZ</td><td>NCBI</td><td>protein</td>",
  "<td>3+5 and 3+7</td></tr>",
  "<tr><td>EO</td><td>NCBI</td><td>not used</td><td></td></tr>",
  "</tbody></table></div></body></html>"
)

test_that("bundled registry is a pinned and auditable RDS", {
  manifest <- db_accession_prefix_registry("manifest")
  source <- db_accession_prefix_registry("source_table")
  rules <- db_accession_prefix_registry("rules")

  expect_identical(manifest$schema_version, 1L)
  expect_identical(manifest$record_count, 476L)
  expect_match(manifest$source_url, "ncbi[.]nlm[.]nih[.]gov")
  expect_match(manifest$normalized_sha256, "^[0-9a-f]{64}$")
  expect_equal(nrow(source), 476L)
  expect_equal(nrow(rules), 476L)
  expect_equal(sum(!rules$rule_active), 2L)
  expect_setequal(
    rules$accession_prefix[!rules$rule_active],
    c("EO", "GI")
  )
  expect_false(any(grepl("[.]html$", list.files(
    ".", recursive = TRUE, all.files = TRUE
  ))))
})

test_that("NCBI HTML is normalized in memory and rules compile", {
  parsed <- dbutilis:::dbutilis_parse_ncbi_accession_prefix_html(registry_html)
  rules <- dbutilis:::dbutilis_compile_accession_rules(parsed$source_table)

  expect_identical(parsed$source_modified, "2024-01-18T20:26:25Z")
  expect_equal(nrow(parsed$source_table), 3L)
  expect_equal(rules$accession_pattern[rules$accession_prefix == "AB"],
               "^AB[0-9]{6}$")
  expect_equal(rules$accession_pattern[rules$accession_prefix == "AAA-AZZ"],
               "^A[A-Z]{2}(?:[0-9]{5}|[0-9]{7})$")
  expect_false(rules$rule_active[rules$accession_prefix == "EO"])
  expect_equal(
    rules$compile_reason[rules$accession_prefix == "EO"],
    "source_accession_format_missing"
  )
})

test_that("explicit updater writes only validated RDS content", {
  target_dir <- file.path(tempdir(), paste0("registry-", Sys.getpid()))
  dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(target_dir, "acc_table.rds")
  fetch <- function(url) charToRaw(registry_html)

  first <- dbutilis:::dbutilis_update_accession_prefix_registry(
    .path = path,
    .fetch = fetch
  )
  expect_true(first$updated)
  expect_true(file.exists(path))
  expect_false(any(grepl("[.]html$", list.files(target_dir))))
  expect_equal(readRDS(path)$manifest$record_count, 3L)

  second <- dbutilis:::dbutilis_update_accession_prefix_registry(
    .path = path,
    .fetch = fetch
  )
  expect_false(second$updated)

  before <- readBin(path, what = "raw", n = file.info(path)$size)
  expect_error(
    dbutilis:::dbutilis_update_accession_prefix_registry(
      .path = path,
      .fetch = function(url) charToRaw("<html></html>")
    ),
    "not found"
  )
  after <- readBin(path, what = "raw", n = file.info(path)$size)
  expect_identical(after, before)
})

test_that("source validation rejects silent schema drift", {
  parsed <- dbutilis:::dbutilis_parse_ncbi_accession_prefix_html(registry_html)
  duplicated <- dplyr::bind_rows(
    parsed$source_table,
    parsed$source_table[1, ]
  )
  expect_error(
    dbutilis:::dbutilis_compile_accession_rules(duplicated),
    "duplicated prefix"
  )
  expect_error(
    dbutilis:::dbutilis_parse_ncbi_accession_prefix_html(
      sub("Accession Format", "Unexpected", registry_html, fixed = TRUE)
    ),
    "Unexpected"
  )
})
