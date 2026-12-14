.named <- function(x) {
    length(x) == 0L || (!is.null(names(x)) && !anyNA(names(x)) &&
                         all(nzchar(names(x))) && !anyDuplicated(names(x)))
}

# Convert one language-neutral path segment to a validated R index.
.index <- function(i, n, labels = NULL) {
    if (is.character(i) && length(i) == 1L && !is.na(i) && nzchar(i) &&
        sum(labels == i, na.rm = TRUE) == 1L) return(match(i, labels))
    .require(.whole(i, 0) && i < n, "ERR_UNSUPPORTED_INPUT",
             "Use unique names or in-range zero-based indices.")
    i + 1L
}

.path <- function(z, path, value, resolve = FALSE) {
    if (resolve && !length(path)) return(numeric())
    if (!length(path)) return(if (missing(value)) z else value)
    .require(is.atomic(z) || is.list(z), "ERR_UNSUPPORTED_INPUT",
             "Provide an adapter for this object.")
    if (is.array(z)) {
        d <- dim(z)
        .require(length(path) == length(d), "ERR_UNSUPPORTED_INPUT",
                 "Specify one index per array dimension.")
        indices <- vapply(seq_along(d), function(j)
            .index(path[[j]], d[j], dimnames(z)[[j]]), 0)
        i <- 1 + sum((indices - 1) * cumprod(c(1, d[-length(d)])))
        path <- list()
    } else {
        i <- .index(path[[1L]], length(z), names(z))
        path <- path[-1L]
    }
    if (resolve) return(c(as.double(i), .path(z[[i]], path, resolve = TRUE)))
    if (missing(value)) return(.path(z[[i]], path))
    child <- .path(z[[i]], path, value)
    if (is.null(child)) z[i] <- list(NULL) else z[[i]] <- child
    z
}

.bind <- function(f, x, mode) {
    .require(is.function(f), "ERR_AMBIGUOUS_CALL", "Supply a function.")
    .require(is.character(mode) && length(mode) == 1L &&
             mode %in% c("single", "named", "positional", "auto"),
             "ERR_AMBIGUOUS_CALL", "Select single, named or positional.")
    if (mode == "single") return(mode)
    .require(is.list(x) && !is.data.frame(x) &&
             (if (mode == "positional") is.null(names(x)) else .named(x)),
             "ERR_AMBIGUOUS_CALL", "Supply named arguments or set call_mode.")
    if (!is.primitive(f)) {
        form <- formals(f)
        args <- names(form)
        supplied <- if (mode == "positional") {
            idx <- seq_along(args) < match("...", args, length(args) + 1L)
            args[idx][seq_len(length(x))]
        } else names(x)
        required <- args[vapply(form, identical, logical(1), quote(expr = ))]
        .require(all(setdiff(required, "...") %in% supplied) &&
                 ("..." %in% args || all(supplied %in% args)),
                 "ERR_AMBIGUOUS_CALL", "Check argument names or use call_mode = 'single'.")
    }
    if (mode == "auto") "named" else mode
}

.prepare <- function(e, f, x, reference = NULL, background = NULL, weights = NULL,
                     call_mode = "auto", features = NULL, adapter = NULL, fixed = NULL,
                     groups = NULL, domain = NULL, constraint = NULL) {
    mode <- .bind(f, x, call_mode)
    e$x <- x
    e$f <- if (mode == "single") function(z) f(z) else
        function(z) do.call(f, z, quote = TRUE)
    e$r$metadata$call_mode <- mode
    if (is.null(features)) {
        if (mode == "single" && (is.array(x) || is.data.frame(x) || !is.atomic(x)))
            .abort("ERR_UNSUPPORTED_INPUT", "Select feature paths for this object.")
        if (mode == "single" && length(x) == 1L) features <- list(value = list())
        else if (mode == "named") features <- stats::setNames(as.list(names(x)), names(x))
        else features <- stats::setNames(as.list(seq_along(x) - 1L),
                                         as.character(seq_along(x) - 1L))
    }
    .require(is.list(features) && .named(features), "ERR_DOMAIN",
             "Give features unique names.")
    features <- lapply(features, function(path) unname(lapply(as.list(path), function(seg) {
        if (.whole(seg, 0)) as.integer(seg)
        else {
            .require(is.character(seg) && length(seg) == 1L && !is.na(seg) && nzchar(seg),
                     "ERR_UNSUPPORTED_INPUT", "Use name or zero-based index segments.")
            seg
        }
    })))
    # A name and a numeric index can point to the same field.
    resolved <- if (is.null(adapter))
        lapply(features, function(path) .path(x, path, resolve = TRUE)) else features
    for (i in seq_along(resolved)) {
        path <- resolved[[i]]
        for (j in seq_len(i - 1L)) {
            other <- resolved[[j]]
            k <- seq_len(min(length(path), length(other)))
            .require(!identical(path[k], other[k]), "ERR_DOMAIN",
                     "Use disjoint feature paths.")
        }
    }
    if (is.null(adapter)) adapter <- list(get = .path, set = .path)
    .require(is.function(adapter$get) && is.function(adapter$set),
             "ERR_UNSUPPORTED_INPUT", "Supply get and set functions.")
    e$features <- features
    e$get <- function(z, id) adapter$get(z, features[[id]])
    e$set <- function(z, id, value) {
        z <- adapter$set(z, features[[id]], value)
        .require(identical(e$get(z, id), value), "ERR_UNSUPPORTED_INPUT",
                 "The feature path is not reversible for ", id, ".")
        z
    }
    .require(is.null(reference) || is.null(background), "ERR_DOMAIN",
             "Supply either reference or background.")
    if (is.data.frame(background)) {
        .require(mode == "named", "ERR_DOMAIN", "A background table needs named arguments.")
        background <- lapply(seq_len(nrow(background)), function(i)
            lapply(background, function(col) col[i]))
    }
    .require(is.null(background) || (is.list(background) && length(background) > 0),
             "ERR_DOMAIN", "Supply nonempty background cases.")
    .require(is.null(weights) || !is.null(background), "ERR_DOMAIN",
             "Supply weights with background cases.")
    e$refs <- if (!is.null(reference)) list(reference) else background
    e$weights <- .weights(weights, length(e$refs))
    e$r$reference <- list(kind = if (!is.null(reference)) "fixed" else
                              if (!is.null(background)) "background" else "none",
                          weights = e$weights)
    .require(is.null(constraint) || is.function(constraint), "ERR_CONSTRAINT",
             "Supply a constraint function.")
    e$constraint <- constraint
    if (length(e$refs))
        e$r$assumptions <- c(e$r$assumptions,
            "Fixed fields come from x. Reference hybrids may break dependencies.")
    .domain(e, domain, fixed, groups)
}

.weights <- function(w, n) {
    if (is.null(w)) w <- rep(1, n)
    .require(is.numeric(w) && is.null(dim(w)) && length(w) == n && all(w >= 0) &&
             is.finite(sum(w)) && (!n || sum(w) > 0), "ERR_DOMAIN",
             "Supply nonnegative finite weights with positive sum.")
    w / sum(w)
}

.valid <- function(e, z) {
    if (is.null(e$constraint)) return(TRUE)
    ans <- tryCatch(e$constraint(z), error = function(err)
                    .abort("ERR_CONSTRAINT", conditionMessage(err)))
    .require(is.logical(ans) && length(ans) == 1L && !is.na(ans),
             "ERR_CONSTRAINT", "Return one logical value from constraint.")
    isTRUE(ans)
}
