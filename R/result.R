.abort <- function(code, ...) {
    message <- paste0(...)
    stop(structure(list(message = message, call = NULL, code = code),
                   class = c("peek_error", "error", "condition")))
}

.require <- function(test, code, ...) {
    if (!isTRUE(test)) .abort(code, ...)
}

.note <- function(e, code, message) {
    e$r$diagnostics <- c(e$r$diagnostics, list(list(code = code, message = message)))
}

.result <- function() {
    r <- list(schema_version = "1", status = "ERROR", input_schema = list(),
              output_schema = list(), targets = character(), values = numeric(),
              reference = list(kind = "none"), methods = list(), diagnostics = list(),
              assumptions = "Use trusted, reproducible functions without side effects.",
              limits = "Findings apply to the specified cases, without causal guarantees.",
              evaluation_stats = list(calls = 0L, cache_hits = 0L, rejected = 0L),
              design = list(), metadata = list(version = "0.1.0"))
    for (name in .tables) r[[name]] <- data.frame()
    r$attributions <- data.frame(target_id = character(), feature_id = character(),
                                 value = numeric(), baseline = numeric(),
                                 estimate_kind = character(), se = numeric())
    structure(r, class = "blackboxpeek")
}

.tables <- c("attributions", "local_surrogate", "scenarios", "profiles", "jumps",
             "sensitivity", "interactions", "importance")

as_table <- function(result, table = "attributions") {
    stopifnot(inherits(result, "blackboxpeek"), length(table) == 1L, table %in% .tables)
    result[[table]]
}

summary.blackboxpeek <- function(object, ...) {
    s <- object$evaluation_stats
    lines <- c(paste("blackboxpeeker", object$status, "reference", object$reference$kind),
               paste("Evaluated", s$calls, "of", s$budget, "cases, cache hits", s$cache_hits))
    for (id in names(object$values)) {
        lines <- c(lines, paste(id, "=", signif(object$values[[id]], 7)))
        a <- object$attributions
        if (nrow(a)) {
            a <- a[a$target_id == id, ]
            lines <- c(lines, paste("Baseline", signif(a$baseline[1], 7), a$estimate_kind[1]),
                       sprintf("  %s %+.7g", a$feature_id, a$value))
        }
    }
    info <- object$methods$lime
    if (!is.null(info$rank)) {
        lines <- c(lines, paste("Local design rank", info$rank, "of", info$columns,
                                "with", info$n_train, "training and", info$n_holdout,
                                "holdout cases"))
        for (id in names(info$rmse))
            lines <- c(lines, paste(id, "holdout RMSE", signif(info$rmse[[id]], 5),
                                    "R2", signif(info$r2[[id]], 5)))
    }
    for (name in c("profiles", "scenarios", "sensitivity", "interactions", "importance")) {
        tab <- object[[name]]
        if (nrow(tab)) lines <- c(lines, paste(nrow(tab), "rows in", name))
    }
    for (name in names(object$methods)) {
        info <- object$methods[[name]]
        if (length(info$coverage)) lines <- c(lines, paste(name, "coverage", info$coverage))
    }
    paste(c(lines, object$assumptions, object$limits,
            vapply(object$diagnostics, function(d) paste(d$code, d$message), "")),
          collapse = "\n")
}

print.blackboxpeek <- function(x, ...) {
    cat(summary(x), "\n", sep = "")
    invisible(x)
}

as_record <- function(result) {
    stopifnot(inherits(result, "blackboxpeek"))
    encode <- function(z) {
        if (is.null(z)) return(NULL)
        if (is.factor(z) || inherits(z, c("Date", "POSIXct", "difftime")))
            return(as.character(z))
        if (is.matrix(z)) return(lapply(seq_len(nrow(z)), function(i) encode(z[i, ])))
        if (is.list(z)) return(lapply(z, encode))
        if (!is.atomic(z)) stop("Record contains an unsupported R object.")
        if (!is.null(names(z))) return(lapply(as.list(z), encode))
        if (is.numeric(z)) z[!is.finite(z)] <- NA_real_
        z
    }
    encode(unclass(result))
}
