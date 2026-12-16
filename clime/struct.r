#' Instantiate structure
#' 
#' This is an attempt to implemet Rust-style `struct`
#' but in R
#'
#' @return A list
#'
#' @export
struct = function(...) {
    members = list(...)
    if (length(members) > 0 && (is.null(names(members)) || any(names(members) == ""))) {
        stop("Every struct field needs a name")
    }
    members
}
