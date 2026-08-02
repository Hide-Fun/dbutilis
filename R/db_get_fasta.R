#' Get sequences as fasta format
#'
#' @param .acc accession ids.
#' @param .dest_dir save path.
#' @param .n_max maximum number of chunks.
#' @param .sleep sleep time.
#' @param .try_max number of trials.
#' @param .progress Passed unchanged to [purrr::map2_chr()]. Downloads remain
#'   sequential so NCBI rate limiting is controlled by `.sleep`.
#' @export
db_get_fasta <- function(
    .acc,
    .dest_dir,
    .n_max,
    .sleep,
    .try_max = NULL,
    .progress = "NCBI FASTA") {
  acc <- .acc
  # if dose not exist, create save directory.
  if(fs::dir_exists(here::here(.dest_dir)) == FALSE) {
    fs::dir_create(here::here(.dest_dir))
  }
  # split accession ids.
  acc_list <- split(acc, ceiling(seq_along(acc)/.n_max))
  # accession id
  .ids <- purrr::map(acc_list, paste0, collapse = ",")
  # set query.
  base_url <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/efetch.fcgi?db=nucleotide&id={.ids}&rettype=fasta&retmode=text"
  use_urls <- unlist(purrr::map(base_url, ~glue::glue(.x, .ids = .ids)))
  path_list <- unlist(purrr::map(1:length(use_urls), ~paste0(.dest_dir, "/", .x, ".fasta")))
  # download.
  res <- purrr::map2_chr(
    use_urls,
    path_list,
    function(url, path) curl_download2(url, path, .sleep = .sleep),
    .progress = .progress
  )
  # trials.
  if(!is.null(.try_max)) {
    # make empty list.
    res_list <- vector(mode = "list", length = .try_max + 1)
    res_list[[1]] <- res
    for (i in 1:.try_max) {
      if(length(which(res_list[[i]] == "fault")) != 0) {
        # update queries.
        use_urls <- use_urls[which(res_list[[i]] == "fault")]
        path_list <- path_list[which(res_list[[i]] == "fault")]
        res_list[[i + 1]] <- purrr::map2_chr(
          use_urls,
          path_list,
          function(url, path) curl_download2(url, path, .sleep = .sleep),
          .progress = .progress
        )
        res <- res_list[[i + 1]]
      } else {
        res <- res_list[[i]]
        use_urls <- use_urls[which(res_list[[i]] == "fault")]
        path_list <- path_list[which(res_list[[i]] == "fault")]
        cat(cli::col_br_blue(cli::style_bold("All data are successfully retreived.\n")))
        break
      }
    }
  }
  return(tibble2(result = res, use_urls = use_urls, path_list = path_list))
}
