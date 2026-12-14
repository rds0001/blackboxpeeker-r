plot.blackboxpeek <- function(x, table = "attributions", target = NULL, ...) {
    tab <- as_table(x, table)
    if (!nrow(tab)) stop("Select a nonempty result table.")
    if (is.null(target)) {
        if (length(x$targets) != 1L) stop("Choose one target.")
        target <- x$targets[1L]
    }
    if (!is.character(target) || length(target) != 1L || !(target %in% tab$target_id))
        stop("Choose one available target.")
    tab <- tab[tab$target_id == target, , drop = FALSE]
    if (table == "profiles" && x$methods$profile$quantitative &&
        !is.list(tab$candidate)) {
        plot(tab$candidate, tab$value, type = "b", xlab = tab$feature_id[1L],
             ylab = target, ...)
    } else {
        labels <- switch(table,
            scenarios = tab$index,
            profiles = vapply(tab$candidate, function(v)
                paste(as.character(v), collapse = ", "), ""),
            local_surrogate = tab$term,
            interactions = paste(tab$feature_a, tab$feature_b),
            jumps = paste(tab$lower, tab$upper),
            sensitivity = if ("candidate" %in% names(tab)) as.character(tab$candidate)
                          else tab$feature_id,
            tab$feature_id)
        y <- switch(table,
            local_surrogate = tab$coefficient,
            jumps = tab$delta,
            sensitivity = if ("delta" %in% names(tab)) tab$delta else tab$derivative,
            tab$value)
        ok <- is.finite(y)
        if (!any(ok)) stop("Choose a table with finite observations.")
        graphics::barplot(y[ok], names.arg = labels[ok], ylab = paste(target, table), ...)
    }
    invisible(tab)
}
