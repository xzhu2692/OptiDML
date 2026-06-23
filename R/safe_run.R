#' Safe run wrapper
#'
#' @param expr Expression.
#'
#' @return Result or error object.
#' @export

safe_run <- function(expr){

    tryCatch(
        expr,
        error = function(e){
            list(
                error = TRUE,
                message = conditionMessage(e)
            )
        }
    )
}
