test_that("legacy accession helpers use the bundled prefix table", {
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

test_that("progress mapping helpers use public purrr behavior", {
  expect_equal(promap(1:3, `+`, 2), list(3, 4, 5))
  expect_identical(
    promap2_chr(1:2, c("a", "b"), function(x, y, prefix) {
      paste0(prefix, x, y)
    }, prefix = "id-"),
    c("id-1a", "id-2b")
  )
})
