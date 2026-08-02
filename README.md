# dbutilis: create database from GenBank


## Create database from GenBank

This package implement these functions:

`db_set_analysis()`: set directories for analysis.

`db_set_taxdmp()`: download taxdmp files (taxid of NCBI Taxonomy) from
NCBI.

`db_set_acc2taxid()`: download taxid list of accession ids from NCBI.

`db_convert_taxon2acc()`: convert taxon name to accession ids (taxon
name -\> taxid -\> accession id). This function internally use
`db_convert_taxon2taxid()` and `db_convert_taxid2acc()`.

`db_divide_acc()`: classify accession ids (use direct submission only).

`db_get_meta()`: get metadata as XML format by accession ids.

`db_get_fasta()`: get sequences as fasta format by accession ids.

`db_parse_xml()`: parse XML metadata to CSV format.

`db_extract_ITS()`: extract ITS sequences by ITSx.

`db_construct_blastdb()`: construct BLASTDB.

`db_resolve_taxonomy_predicate()`: resolve a pinned taxonomy predicate
or target taxid to an auditable taxid manifest.

`db_convert_taxid2acc_table()`: filter large accession2taxid Parquet
datasets with Arrow and retain accession versions, taxids, and source
provenance.

`db_classify_accession()`: classify accession syntax before retrieval. A
traditional INSDC accession is deliberately marked `needs_metadata`,
because its identifier alone cannot distinguish genomic DNA from mRNA
reliably. `db_classify_acc()` and `db_select_acc()` are soft-deprecated
compatibility wrappers; new code should aggregate or filter the
canonical row-level result.

`db_accession_prefix_registry()`: inspect the normalized NCBI
accession-prefix source table, compiled rules, or provenance manifest
bundled in `inst/extdata/acc_table.rds`. The classifier never downloads
this registry at runtime. Package developers refresh it explicitly with
`Rscript data-raw/update_ncbi_accession_prefix.R`; the source HTML is
parsed in memory and is not saved in the repository. Direct
`data(acc_table)` use is no longer supported; use this accessor instead.

Progress-aware mapping delegates to purrr’s `.progress` API. Parallel
mapping uses `purrr::in_parallel()` with mirai daemons configured by the
calling workflow; dbutilis never starts or resets daemons internally.

## Example

``` r
# install & load packages,
remotes::install_github("Hide-Fun/dbutilis", auth_token = "<parsonal access token>")
install.packages(c("arrow", "tidyverse"))
library(dbutilis)
library(arrow)
library(readr)

# set taxon name.
taxon <- "Psathyrella"
kingdom <- "Fungi"

# set working directory.
db_set_analysis()

# set taxonomy and accession database.
db_set_taxdmp(.db_dir = "db", .override = TRUE)
db_set_acc2taxid(.db_dir = "db", .override = TRUE)

# convret taxon name to accession id.
acc_raw <- db_convert_taxon2acc(
  .taxon = taxon,
  .target_rank = genus,
  .db_path_tax = "db/rankedlineage_2022-07-04.parquet",
  .db_path_acc = "db/acc2taxid_gb_2022-07-04.parquet",
  .check_kingdom = "Fungi",
  .lower_taxon = TRUE
)

sink("accession/raw_acc.txt")
acc_raw
sink()

# select "Direct submissions".
acc_cleaned <- db_divide_acc(
  .acc = acc_raw,
  .type = "Direct submissions"
)

sink("accession/acc_cleaned.txt")
acc_cleaned
sink()

# get metadata.
db_get_meta(
  .acc = acc_cleaned,
  .dest_dir = "metadata/",
  .n_max = 150,
  .sleep = .2,
  .try_max = 3
)

# Parse XML to CSV. The calling workflow owns daemon lifecycle.
mirai::daemons(10)
parsed <- db_parse_gbxml(
  .target_dir = "metadata",
  .gbseq = "all",
  .parallel = TRUE,
  .progress = "GenBank XML"
)
mirai::daemons(0)

parsed <- dplyr::bind_rows(parsed)
write_parquet(parsed, "formatted/parsed.parquet")
# convert to fasta.
fas <- table_to_fasta(.data = parsed, .otu = `GBSeq_primary-accession`, .seq = GBSeq_sequence)
write_tsv(fas, "formatted/parsed.fasta", col_names = F)

# extract ITS sequences.
seq_extract <- db_extract_ITS(
  .raw_fasta = "formatted/parsed.fasta",
  .marker_region = "full", # full ITS.
  .save_dir = "ITSx",
  .type = "full",
  .nthread = 10
)

# save.
write_tsv(table_to_fasta(seq_extract, otu, sequence), "blastdb/blastdb.fasta", col_names = F)

# construct BLASATDB.
db_construct_blastdb(.seq_path = "blastdb/extracted.fasta",
                     .save_dir = "blastdb/")
```
