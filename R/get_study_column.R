#' Get Study Column
#'
#' Find study column by ID.
#'
#' @param data Data frame.
#' @param study_id Study identifier.
#'
#' @return Column name.
#'
#' @export

get_study_column <- function(
    data,
    study_id
){

  cols <- names(data)[
    grepl(
      study_id,
      names(data),
      ignore.case = TRUE
    )
  ]

  if(length(cols) == 0){

    stop(
      paste(
        "No matching column found:",
        study_id
      )
    )

  }

  cols[1]

}
