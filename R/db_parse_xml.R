#' Parse GenBank XML files
#'
#' File-level progress and scheduling are delegated to purrr. For parallel
#' parsing, the caller starts [mirai::daemons()] and sets `.parallel = TRUE`.
#' The package deliberately does not create or reset daemons.
#'
#' @param .target_dir Directory containing GenBank XML files.
#' @param .gbseq Parse option: `"all"`, `"non_seq"`, or `"manual"`.
#' @param .workers Deprecated compatibility argument. It no longer starts
#'   workers. A value greater than one only enables `.parallel`; callers must
#'   configure mirai daemons themselves.
#' @param .parallel Use [purrr::in_parallel()] for file-level parsing. Without
#'   active mirai daemons purrr falls back to sequential execution.
#' @param .progress Passed unchanged to [purrr::map()].
#' @return A list containing one parsed table per XML file.
#' @export
db_parse_gbxml <- function(
    .target_dir,
    .gbseq = c("all", "non_seq", "manual"),
    .workers = NULL,
    .parallel = FALSE,
    .progress = "GenBank XML") {
  .gbseq <- match.arg(.gbseq)
  if (!is.null(.workers)) {
    if (!is.numeric(.workers) ||
        length(.workers) != 1L ||
        is.na(.workers) ||
        !is.finite(.workers) ||
        .workers < 1 ||
        .workers != as.integer(.workers)) {
      stop("`.workers` must be NULL or one positive integer.", call. = FALSE)
    }
    warning(
      "`.workers` is deprecated and no longer starts worker processes; ",
      "call `mirai::daemons()` in the workflow before this function.",
      call. = FALSE
    )
    .parallel <- isTRUE(.parallel) || .workers > 1
  }
  if (!is.logical(.parallel) || length(.parallel) != 1L || is.na(.parallel)) {
    stop("`.parallel` must be TRUE or FALSE.", call. = FALSE)
  }

  cat(cli::col_br_blue(cli::style_bold("parse XML to csv.\n")))
  target_dir <- if (fs::is_absolute_path(.target_dir)) {
    .target_dir
  } else {
    here::here(.target_dir)
  }
  xml_path <- fs::dir_ls(target_dir, glob = "*.xml")
  cat(cli::col_br_blue(cli::style_bold(glue::glue("parse {len} xml files.\n",  len = length(xml_path)))))

  parser <- if (isTRUE(.parallel)) {
    purrr::in_parallel(
      \(path) dbutilis::db_parse_gbxml_file(path, gbseq),
      gbseq = .gbseq
    )
  } else {
    \(path) db_parse_gbxml_file(path, .gbseq)
  }
  purrr::map(xml_path, parser, .progress = .progress)
}

#' Parse one GenBank XML file
#'
#' This single-file entry point is exported so a fresh function passed to
#' [purrr::in_parallel()] can call it with an explicit package namespace.
#'
#' @param .path Path to one GenBank XML file.
#' @param .gbseq Parse option: `"all"`, `"non_seq"`, or `"manual"`.
#' @return A parsed tibble.
#' @export
db_parse_gbxml_file <- function(
    .path,
    .gbseq = c("all", "non_seq", "manual")) {
  .gbseq <- match.arg(.gbseq)
  xml <- xml2::read_xml(.path)
  parse_gbxml(.xml = xml, .gbseq = .gbseq)
}

parse_gbxml <- function(.xml, .gbseq = c("all", "non_seq", "manual")) {
  .gbseq <- match.arg(.gbseq)
  # get xml size.
  size <- xml2::xml_length(.xml)
  # get children.
  list <- xml2::as_list(.xml)
  # split xml.
  # each GBSeq stored in list.
  gbseq_list <- purrr::map(seq_len(size), \(i) SplitGBset(.list = list, .num = i))
  feature_table_list <- purrr::map(gbseq_list, purrr::pluck, "GBSeq_feature-table", "GBFeature", "GBFeature_quals")
  other_seqids_list <- purrr::map(gbseq_list, purrr::pluck, "GBSeq_other-seqids")
  references_list <- purrr::map(gbseq_list, purrr::pluck, "GBSeq_references", "GBReference")

  # parse gbseq_list.
  if(.gbseq == "all") {
    lev_gbeq <- list("GBSeq_locus",
                     "GBSeq_length",
                     "GBSeq_strandedness",
                     "GBSeq_moltype",
                     "GBSeq_topology",
                     "GBSeq_division",
                     "GBSeq_update-date",
                     "GBSeq_create-date",
                     "GBSeq_definition",
                     "GBSeq_primary-accession",
                     "GBSeq_accession-version",
                     "GBSeq_source",
                     "GBSeq_organism",
                     "GBSeq_taxonomy",
                     "GBSeq_sequence")
  } else if(.gbseq == "non_seq") {
    lev_gbeq <- list("GBSeq_locus",
                     "GBSeq_length",
                     "GBSeq_strandedness",
                     "GBSeq_moltype",
                     "GBSeq_topology",
                     "GBSeq_division",
                     "GBSeq_update-date",
                     "GBSeq_create-date",
                     "GBSeq_definition",
                     "GBSeq_primary-accession",
                     "GBSeq_accession-version",
                     "GBSeq_source",
                     "GBSeq_organism",
                     "GBSeq_taxonomy")
  } else if(.gbseq == "manual") {
    stop("not implemented now")
  }
  # get lev_gbseq.
  repl_gbseq <- PatColnames(.x = lev_gbeq)
  gbseq <- purrr::map(gbseq_list, MapGetValue, .names = lev_gbeq) %>%
    purrr::list_rbind() %>%
    dplyr::rename_with(stringr::str_replace_all,
                       .cols = dplyr::everything(),
                       pattern = repl_gbseq)

  # parse references_list.
  lev_ref <- list("GBReference_title",
                  "GBReference_journal")
  repl_ref <- PatColnames(.x = lev_ref)
  references <- purrr::map(references_list, MapGetValue, .names = lev_ref) %>%
    purrr::list_rbind() %>%
    dplyr::rename_with(stringr::str_replace_all,
                       .cols = dplyr::everything(),
                       pattern = repl_ref)

  # parse feature_table_list.
  feature_table <- feature_table_list %>%
    tibble::enframe(name = "id") %>%
    tidyr::unnest(cols = dplyr::all_of("value")) %>%
    dplyr::mutate(name = names(.data$value)) %>%
    dplyr::mutate(name2 = purrr::map(.data$value, names),
                  value2 = purrr::map(.data$value, unlist)) %>%
    tidyr::unnest(cols = dplyr::all_of(c("name2", "value2"))) %>%
    tidyr::pivot_wider(names_from = "name2", values_from = "value2") %>%
    dplyr::mutate(GBQualifier_value = dplyr::if_else(
      is.na(.data$GBQualifier_value),
      .data$GBQualifier_name,
      .data$GBQualifier_value
    )) %>%
    dplyr::select(dplyr::all_of(c(
      "id", "GBQualifier_name", "GBQualifier_value"
    ))) %>%
    tidyr::pivot_wider(names_from = "GBQualifier_name", values_from = "GBQualifier_value")

  # parse other_seqids_list.
  other_seqids <- other_seqids_list %>%
    tibble::enframe(name = "id") %>%
    dplyr::mutate(value2 = purrr::map(.data$value, unlist),
                  value2 = purrr::map(.data$value2, paste0, collapse = "_")) %>%
    tibble::add_column(name2 = "GBSeqid") %>%
    tidyr::unnest(cols = dplyr::all_of(c("name2", "value2"))) %>%
    dplyr::select(dplyr::all_of(c("id", "name2", "value2"))) %>%
    tidyr::pivot_wider(names_from = "name2", values_from = "value2") %>%
    dplyr::select(-dplyr::all_of("id"))

  # check row number.
  if(nrow(gbseq) != size | nrow(references) != size | nrow(feature_table) != size | nrow(other_seqids) != size) {
    stop("row number is not correct")
  }
  # bind all data.
  rlt <- dplyr::bind_cols(
    gbseq, other_seqids, references, feature_table
  ) %>%
    dplyr::mutate(
      dplyr::across(dplyr::where(is.list), as.character),
      dplyr::across(
        dplyr::where(is.character),
        \(x) stringr::str_replace(x, "NULL", NA_character_)
      )
    )
  return(rlt)
}

# split by GBSet.
SplitGBset <- function(.list, .num) {
  rlt <- .list$GBSet[.num]
  rlt <- purrr::flatten(rlt)
  return(rlt)
}

# get xml text value.
GetValue <- function(.list, .name) {
  rlt <- unlist(.list[[.name]])
  if(is.null(rlt)) {
    rlt <- NA
  }
  return(rlt)
}

# multiple name.
MapGetValue <- function( .list, .names, .f = GetValue) {
  values <- purrr::map(.names, GetValue, .list = .list)
  suppressMessages(dplyr::bind_cols(values))
}

# make colname pattern.
PatColnames <- function(.x) {
  len <- length(.x)
  colname <- paste0("...", rev(1:len))
  rlang::set_names(nm = colname,
                   x = rev(unlist(.x)))
}
