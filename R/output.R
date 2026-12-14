.shape <- function(y) {
    list(type = typeof(y), class = class(y), length = length(y),
         dim = dim(y), names = names(y), levels = levels(y))
}

.select <- function(e, raw) {
    first <- !length(e$r$output_schema)
    code <- if (first) "ERR_OUTPUT_TARGET" else "ERR_OUTPUT_SCHEMA"
    target <- e$target
    y <- if (is.function(target))
        tryCatch(target(raw), error = function(err) .abort(code, conditionMessage(err)))
        else raw
    schema <- list(raw = .shape(raw), selected = .shape(y))
    if (!first) .require(identical(schema$raw, e$r$output_schema$raw) &&
                         identical(schema$selected, e$r$output_schema$selected), code,
                         "Keep output names, types and shape stable.")
    if (!is.null(dim(y))) .abort(code, "Provide a selector for tabular or array output.")
    scalar <- is.atomic(y) && length(y) == 1L && is.null(names(y))
    if (scalar && (is.character(y) || is.factor(y))) {
        .require(is.character(target) && length(target) == 1L && !is.na(target),
                 code, "Specify a target class.")
        .require(!is.na(y), "ERR_NONFINITE", "Return a nonmissing class.")
        schema$indicator <- target
        e$class_value <- as.character(y)
        y <- list(value = as.character(y) == target)
    } else if (scalar) {
        .require(is.null(target) || identical(target, "value") || is.function(target), code, "Remove scalar target name.")
        y <- list(value = y)
    } else {
        .require(length(y) > 0L && .named(y), code,
                 "Return named scalar fields or provide a selector.")
        if (!is.function(target) && !is.null(target)) {
            .require(is.character(target) && length(target) && !anyDuplicated(target) &&
                     all(target %in% names(y)), code, "Select from ",
                     paste(names(y), collapse = ", "), ".")
            y <- y[target]
        }
    }
    schema$fields <- lapply(y, .shape)
    if (!first) .require(identical(schema, e$r$output_schema), code,
                         "Keep selected output types and shape stable.")
    out <- vapply(y, function(v) {
        .require(!is.object(v) && is.null(dim(v)) && length(v) == 1L &&
                 (is.numeric(v) || is.logical(v)), code, "Select numeric or logical fields from ",
                 paste(names(y), collapse = ", "), ".")
        .require(is.finite(v), "ERR_NONFINITE", "Return finite values.")
        as.numeric(v)
    }, 0)
    if (first) e$r$output_schema <- schema
    out
}
