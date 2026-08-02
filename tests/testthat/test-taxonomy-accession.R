test_that("name predicate is anchored, kingdom-bound, and auditable", {
  tax_path <- file.path(tempdir(), "rankedlineage_2026-01-28.parquet")
  write_taxonomy_fixture(tax_path)

  result <- db_resolve_taxonomy_predicate(
    .db_path_tax = tax_path,
    .kingdom = "Fungi",
    .tax_name_regex = "^uncultured(?:\\s|$)",
    .snapshot = "2026-01-28",
    .rule_id = "fungi_uncultured_v1"
  )

  expect_equal(result$tax_id, 3)
  expect_equal(result$rule_id, "fungi_uncultured_v1")
  expect_equal(result$snapshot, "2026-01-28")
})

test_that("focal ranked taxid can include descendants", {
  tax_path <- file.path(tempdir(), "rankedlineage_2026-01-28.parquet")
  nodes_path <- file.path(tempdir(), "nodes_2026-01-28.parquet")
  write_taxonomy_fixture(tax_path)
  write_nodes_fixture(nodes_path)

  result <- db_resolve_taxonomy_predicate(
    .db_path_tax = tax_path,
    .kingdom = "Fungi",
    .taxid = 2,
    .include_descendants = TRUE,
    .db_path_nodes = nodes_path,
    .snapshot = "2026-01-28",
    .rule_id = "target_2"
  )

  expect_equal(result$tax_id, c(2, 3, 4))
})

test_that("snapshot mismatches fail before selection", {
  tax_path <- file.path(tempdir(), "rankedlineage_2025-03-21.parquet")
  write_taxonomy_fixture(tax_path)

  expect_error(
    db_resolve_taxonomy_predicate(
      .db_path_tax = tax_path,
      .tax_name_regex = "^uncultured",
      .snapshot = "2026-01-28",
      .rule_id = "x"
    ),
    "does not contain requested snapshot"
  )
})

test_that("accession conversion filters with Arrow and preserves provenance", {
  acc_path <- file.path(tempdir(), "acc2taxid_2026-01-28.parquet")
  write_accession_fixture(acc_path)

  result <- db_convert_taxid2acc_table(
    .taxid = c(3, 88),
    .db_path = acc_path,
    .source_snapshot = "2026-01-28",
    .rule_id = "fungi_uncultured_v1"
  )

  expect_equal(nrow(result), 1)
  expect_equal(result$accession, "AB074653")
  expect_equal(result$accession_version, "AB074653.1")
  expect_equal(attr(result, "missing_taxids"), 88)
})

