write_taxonomy_fixture <- function(path) {
  arrow::write_parquet(
    tibble::tibble(
      tax_id = c(1, 2, 3, 4),
      tax_name = c("Fungi", "Ceratobasidiaceae", "uncultured fungus", "cultured fungus"),
      species = NA_character_,
      genus = NA_character_,
      family = c(NA, NA, "Ceratobasidiaceae", "Ceratobasidiaceae"),
      order = c(NA, "Cantharellales", "Cantharellales", "Cantharellales"),
      class = c(NA, "Agaricomycetes", "Agaricomycetes", "Agaricomycetes"),
      phylum = c(NA, "Basidiomycota", "Basidiomycota", "Basidiomycota"),
      kingdom = c("Fungi", "Fungi", "Fungi", "Fungi"),
      superkingdom = "Eukaryota"
    ),
    path
  )
}

write_nodes_fixture <- function(path) {
  arrow::write_parquet(
    tibble::tibble(tax_id = c(1, 2, 3, 4), rank = c("kingdom", "family", "no rank", "no rank")),
    path
  )
}

write_accession_fixture <- function(path) {
  arrow::write_parquet(
    tibble::tibble(
      accession = c("AB074653", "AB074653", "GQ000001", "ZZ000001"),
      accession.version = c("AB074653.1", "AB074653.1", "GQ000001.2", "ZZ000001.1"),
      taxid = c(3L, 3L, 4L, 99L),
      gi = c(1, 1, 2, 3)
    ),
    path
  )
}

