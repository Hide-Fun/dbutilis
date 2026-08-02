#' Resolve a reproducible taxonomy predicate to taxon IDs
#'
#' Resolve either a taxon-name regular expression or a focal taxon ID against
#' a pinned NCBI ranked-lineage snapshot.  The returned table records the
#' predicate and snapshot so downstream accession manifests remain auditable.
#'
#' @param .db_path_tax Path to a rankedlineage Parquet file.
#' @param .kingdom Optional kingdom constraint.
#' @param .tax_name_regex Anchored regular expression applied to `tax_name`.
#' @param .taxid Optional focal taxon ID. Exactly one of `.tax_name_regex` and
#'   `.taxid` must be supplied.
#' @param .include_descendants Include descendants of `.taxid`. This requires
#'   `.db_path_nodes` and a focal rank represented in rankedlineage.
#' @param .db_path_nodes Path to a nodes Parquet file from the same snapshot.
#' @param .snapshot Snapshot date such as `2026-01-28`.
#' @param .rule_id Stable identifier for the selection rule.
#'
#' @return A tibble containing selected taxon IDs, ranked lineage, and
#'   provenance fields.
#' @export
db_resolve_taxonomy_predicate <- function(
    .db_path_tax,
    .kingdom = NULL,
    .tax_name_regex = NULL,
    .taxid = NULL,
    .include_descendants = FALSE,
    .db_path_nodes = NULL,
    .snapshot,
    .rule_id) {
  if (missing(.snapshot) || length(.snapshot) != 1L || is.na(.snapshot) || !nzchar(.snapshot)) {
    stop("`.snapshot` must be one non-empty date string.", call. = FALSE)
  }
  if (missing(.rule_id) || length(.rule_id) != 1L || is.na(.rule_id) || !nzchar(.rule_id)) {
    stop("`.rule_id` must be one non-empty string.", call. = FALSE)
  }

  has_regex <- !is.null(.tax_name_regex)
  has_taxid <- !is.null(.taxid)
  if (identical(has_regex, has_taxid)) {
    stop("Supply exactly one of `.tax_name_regex` and `.taxid`.", call. = FALSE)
  }

  tax_path <- dbutilis_snapshot_path(.db_path_tax, .snapshot, "taxonomy")
  taxonomy_dataset <- arrow::open_dataset(tax_path)
  kingdom_column <- rlang::sym("kingdom")
  if (!is.null(.kingdom)) {
    taxonomy <- taxonomy_dataset %>%
      dplyr::filter(!!kingdom_column == .kingdom) %>%
      dplyr::collect()
  } else {
    taxonomy <- taxonomy_dataset %>% dplyr::collect()
  }
  required <- c(
    "tax_id", "tax_name", "species", "genus", "family", "order",
    "class", "phylum", "kingdom", "superkingdom"
  )
  dbutilis_require_columns(taxonomy, required, "rankedlineage")

  if (!is.null(.kingdom)) {
    if (length(.kingdom) != 1L || is.na(.kingdom) || !nzchar(.kingdom)) {
      stop("`.kingdom` must be NULL or one non-empty string.", call. = FALSE)
    }
    kingdom_keep <- rep(TRUE, nrow(taxonomy))
  } else {
    kingdom_keep <- rep(TRUE, nrow(taxonomy))
  }

  if (has_regex) {
    if (length(.tax_name_regex) != 1L || is.na(.tax_name_regex) || !nzchar(.tax_name_regex)) {
      stop("`.tax_name_regex` must be one non-empty regular expression.", call. = FALSE)
    }
    name_keep <- tryCatch(
      grepl(.tax_name_regex, taxonomy$tax_name, perl = TRUE),
      error = function(e) stop("Invalid `.tax_name_regex`: ", conditionMessage(e), call. = FALSE)
    )
    keep <- kingdom_keep & !is.na(taxonomy$tax_name) & name_keep
    predicate <- paste0("tax_name =~ /", .tax_name_regex, "/")
  } else {
    focal_taxid <- suppressWarnings(as.numeric(.taxid))
    if (length(focal_taxid) != 1L || is.na(focal_taxid)) {
      stop("`.taxid` must be one numeric taxon ID.", call. = FALSE)
    }
    focal <- taxonomy[taxonomy$tax_id == focal_taxid, , drop = FALSE]
    if (nrow(focal) != 1L) {
      stop("Focal taxid was not found exactly once in rankedlineage: ", .taxid, call. = FALSE)
    }
    keep <- taxonomy$tax_id == focal_taxid
    predicate <- paste0("tax_id == ", focal_taxid)

    if (isTRUE(.include_descendants)) {
      if (is.null(.db_path_nodes)) {
        stop("`.db_path_nodes` is required when `.include_descendants = TRUE`.", call. = FALSE)
      }
      nodes_path <- dbutilis_snapshot_path(.db_path_nodes, .snapshot, "nodes")
      tax_id_column <- rlang::sym("tax_id")
      nodes <- arrow::open_dataset(nodes_path) %>%
        dplyr::filter(!!tax_id_column == focal_taxid) %>%
        dplyr::select(dplyr::all_of(c("tax_id", "rank"))) %>%
        dplyr::collect()
      if (nrow(nodes) != 1L) {
        stop("Focal taxid was not found exactly once in nodes: ", .taxid, call. = FALSE)
      }
      focal_rank <- nodes$rank[[1L]]
      lineage_ranks <- c("species", "genus", "family", "order", "class", "phylum", "kingdom")
      if (!focal_rank %in% lineage_ranks) {
        stop(
          "Descendant resolution is unavailable for rank `", focal_rank,
          "`; supply an explicit name predicate or taxid lineage table.",
          call. = FALSE
        )
      }
      descendant_keep <- !is.na(taxonomy[[focal_rank]]) &
        taxonomy[[focal_rank]] == focal$tax_name[[1L]]
      keep <- keep | descendant_keep
      predicate <- paste0(predicate, " OR ", focal_rank, " == ", focal$tax_name[[1L]])
    }
    keep <- keep & kingdom_keep
  }

  selected <- taxonomy[keep, required, drop = FALSE]
  selected$snapshot <- as.character(.snapshot)
  selected$rule_id <- as.character(.rule_id)
  selected$predicate <- predicate
  selected <- selected[order(selected$tax_id), , drop = FALSE]
  rownames(selected) <- NULL
  tibble::as_tibble(selected)
}
