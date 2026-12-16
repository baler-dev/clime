box::use(
    rlang[enexprs]
)

#' Enumeration of choices
#' 
#' To write all choices in CLI apps, it should be either
#' all names or has a structure
#' 
#' @export
enum = function(...) {
    env = parent.frame()    
    # exprs = enexprs(...)
    exprs = as.list(substitute(...()))

    labels = names(exprs)
    if (is.null(labels)) {
        labels = rep("", length(exprs))
    }

    bare = labels == ""
    if (!all(vapply(exprs[bare], is.name, logical(1)))) {
        stop("A variant without fields must be a plain name")
    }

    labels[bare] = vapply(exprs[bare], deparse, character(1))
    if (anyDuplicated(labels) > 0) {
        stop("Duplicate variant: ", labels[anyDuplicated(labels)])
    }

    members = lapply(seq_along(exprs), function(i) {
        if (bare[i]) list() else eval(exprs[[i]], env)
    })

    variants = Map(function(label, member) new_class(label, properties = member), labels, members)
    list(variants = variants)
}
