#' Convert fasta to table.
#'
#' converting fasta format file to table that have two rows including  otu and sequence.
#' @param .fasta fasta format files.
#' @param .col_name Name of the input column, as a string or bare name.
#' @export
fasta_to_table = function(.fasta, .col_name = "X1") {
  col_name <- rlang::ensym(.col_name)
  # rowname to column.
  df <- .fasta %>%
    tibble::rownames_to_column("rowname") %>%
    dplyr::mutate(rowname = readr::parse_integer(.data$rowname))
  # select otu rows and sequence rows.
  otu <-  df %>%
    dplyr::filter(.data$rowname %% 2 != 0 ) %>%
    dplyr::rename(otu = !!col_name) %>%
    dplyr::mutate(otu = stringr::str_remove(.data$otu, ">")) %>%
    dplyr::select(dplyr::all_of("otu"))
  sequence <- df %>%
    dplyr::filter(.data$rowname %% 2 == 0) %>%
    dplyr::rename(sequence = !!col_name) %>%
    dplyr::select(dplyr::all_of("sequence"))
  # bind cols of otu and sequence.
  rlt <- dplyr::bind_cols(otu, sequence)
  return(rlt)
}
