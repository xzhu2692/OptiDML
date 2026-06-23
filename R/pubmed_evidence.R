#' PubMed evidence API
#'
#' Query PubMed E-utilities for literature evidence.
#'
#' @param query Search query.
#' @param retmax Maximum records.
#'
#' @return Data frame.
#' @export

pubmed_evidence <- function(query, retmax = 10){

    base <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi"

    url <- paste0(
        base,
        "?db=pubmed&retmode=json&retmax=",
        retmax,
        "&term=",
        utils::URLencode(query, reserved = TRUE)
    )

    txt <- tryCatch(
        readLines(url, warn = FALSE),
        error = function(e) NULL
    )

    if(is.null(txt)){
        return(data.frame(
            query = query,
            pmid = NA_character_,
            status = "PubMed query failed"
        ))
    }

    raw <- paste(txt, collapse = "")

    ids <- regmatches(
        raw,
        gregexpr('"[0-9]{5,}"', raw)
    )[[1]]

    ids <- gsub('"', "", ids)

    data.frame(
        query = query,
        pmid = unique(ids),
        status = "retrieved",
        stringsAsFactors = FALSE
    )
}
