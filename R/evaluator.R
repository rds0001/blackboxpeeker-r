.remaining <- function(e) e$r$evaluation_stats$budget - e$r$evaluation_stats$calls

# Memoization uses typed serialized bytes of plain calls only. No deserialization.
.cacheable <- function(x) {
    if (is.null(x)) return(TRUE)
    if (is.object(x) && !inherits(x, c("factor", "Date", "difftime", "POSIXct", "data.frame")))
        return(FALSE)
    if (!is.atomic(x) && !is.list(x)) return(FALSE)
    if (is.list(x) && !all(vapply(x, .cacheable, logical(1)))) return(FALSE)
    all(vapply(attributes(x), .cacheable, logical(1)))
}

.key <- function(z) {
    k <- serialize(z, NULL)
    if (length(k) <= 2400L) paste(as.integer(k), collapse = ".")
}

.invoke <- function(e, cases) {
    n <- length(cases)
    .require(.remaining(e) >= n, "ERR_BUDGET", "Increase budget for complete cases.")
    .require(proc.time()[3L] <= e$deadline, "ERR_BUDGET", "Increase time_limit.")
    e$r$evaluation_stats$calls <- e$r$evaluation_stats$calls + n
    idx <- e$r$evaluation_stats$calls - n + seq_len(n)
    e$log[idx] <- "ERR_EVALUATION"
    raw <- tryCatch(if (is.null(e$batch)) list(e$f(cases[[1L]])) else e$batch(cases),
                    error = function(err) .abort("ERR_EVALUATION", conditionMessage(err)))
    e$log[idx] <- "ERR_OUTPUT_SCHEMA"
    .require(is.list(raw) && !is.data.frame(raw) && length(raw) == n,
             "ERR_OUTPUT_SCHEMA", "Return one raw list element per batch case.")
    lapply(seq_len(n), function(i) {
        v <- tryCatch(.select(e, raw[[i]]), peek_error = function(err) {
            e$log[idx[i]] <- err$code
            stop(err)
        })
        e$log[idx[i]] <- "OK"
        v
    })
}

.evaluate <- function(e, cases, fresh = FALSE) {
    n <- length(cases)
    out <- vector("list", n)
    keys <- vector("list", n)
    pending <- integer()
    for (i in seq_along(cases)) {
        z <- cases[[i]]
        .require(.valid(e, z), "ERR_DOMAIN", "Case violates constraint.")
        key <- if (e$cache) .key(z)
        if (!fresh && !is.null(key) && !is.null(e$memo[[key]])) {
            e$r$evaluation_stats$cache_hits <- e$r$evaluation_stats$cache_hits + 1L
            out[[i]] <- e$memo[[key]]
            next
        }
        if (!is.null(e$batch)) {
            pending <- c(pending, i)
            keys[i] <- list(key)
        } else {
            out[[i]] <- .invoke(e, list(z))[[1L]]
            if (!is.null(key)) e$memo[[key]] <- out[[i]]
        }
    }
    if (length(pending)) {
        out[pending] <- .invoke(e, cases[pending])
        for (i in pending) if (!is.null(keys[[i]])) e$memo[[keys[[i]]]] <- out[[i]]
    }
    out
}
