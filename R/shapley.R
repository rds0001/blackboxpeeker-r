.coalition <- function(e, present) {
    if (length(present) == length(e$players)) return(e$r$values)
    absent <- setdiff(names(e$players), present)
    cases <- lapply(e$refs, function(b) {
        z <- e$x
        for (id in unlist(e$players[absent], use.names = FALSE)) {
            z <- e$set(z, id, e$get(b, id))
        }
        .require(.valid(e, z), "ERR_INVALID_COALITION",
                 "Invalid hybrid. Group dependent features or change reference.")
        z
    })
    vals <- .evaluate(e, cases)
    Reduce("+", Map("*", vals, e$weights))
}

.exact <- function(e, ids, baseline, phi) {
    p <- length(ids)
    if (!p) return(phi)
    # The integer mask is zero-based, R vectors start at position one.
    masks <- seq_len(2^p) - 1L
    bits <- 2^(seq_len(p) - 1L)
    values <- lapply(masks, function(mask)
        if (mask == 0L) baseline else .coalition(e, ids[bitwAnd(mask, bits) > 0]))
    for (mask in masks) {
        missing <- which(bitwAnd(mask, bits) == 0)
        for (j in missing) {
            difference <- values[[mask + bits[j] + 1L]] - values[[mask + 1L]]
            phi[j, ] <- phi[j, ] + difference / (p * choose(p - 1L, p - length(missing)))
        }
    }
    phi
}

.shap <- function(e, mode = "auto", n_permutations = 32L) {
    .require(length(e$refs) > 0, "ERR_NO_REFERENCE", "Provide a reference or background.")
    .require(mode %in% c("exact", "auto", "permutation") && .whole(n_permutations),
             "ERR_DOMAIN", "Choose mode and positive permutation count.")
    ids <- names(e$players)
    p <- length(ids)
    b <- length(e$refs)
    targets <- e$r$targets
    paths <- e$design$permutations
    iid <- is.null(paths)
    if (!iid) {
        .require(mode != "exact" && is.list(paths), "ERR_DOMAIN",
                 "Use permutation mode with a list of orders.")
        paths <- lapply(paths, unlist, use.names = FALSE)
        .require(all(vapply(paths, function(order) length(order) == p &&
                            setequal(order, ids), logical(1))),
                 "ERR_INSUFFICIENT_DESIGN", "Supply complete feature permutations.")
        n_permutations <- length(paths)
    }
    cost <- (2^p - 1) * b
    exact <- !p || mode == "exact" ||
        (mode == "auto" && iid && p <= 8L && cost <= .remaining(e))
    phi <- matrix(0, p, length(targets), dimnames = list(ids, targets))
    se <- phi + NA_real_
    info <- list(status = "OK", estimate_kind = if (exact) "exact" else "sampled")
    if (exact) {
        .require(cost <= .remaining(e), "ERR_BUDGET", "Increase budget for complete coalitions.")
        baseline <- .coalition(e, character())
        phi <- .exact(e, ids, baseline, phi)
    } else {
        .require(n_permutations >= 2L, "ERR_INSUFFICIENT_DESIGN",
                 "Use at least two permutations.")
        # A coalition's game value is shared across paths irrespective of call caching.
        costs <- new.env(parent = emptyenv())
        costs[["grand"]] <- e$r$values
        if (iid) .seed(e)
        m2 <- phi
        complete <- 0L
        for (i in seq_len(n_permutations)) {
            order <- if (iid) sample(ids, p) else paths[[i]]
            labels <- match(order, ids)
            keys <- c("empty", vapply(seq_len(p - 1L), function(j)
                paste(sort(labels[seq_len(j)]), collapse = ","), ""), "grand")
            unseen <- vapply(keys, function(k) is.null(costs[[k]]), logical(1))
            if (sum(unseen) * b > .remaining(e)) break
            if (unseen[1L]) costs[["empty"]] <- .coalition(e, character())
            path <- phi
            baseline <- previous <- costs[["empty"]]
            for (j in seq_len(p)) {
                key <- keys[j + 1L]
                if (unseen[j + 1L]) costs[[key]] <- .coalition(e, order[seq_len(j)])
                current <- costs[[key]]
                path[order[j], ] <- current - previous
                previous <- current
            }
            e$r$design$permutations[[i]] <- order
            info$path_contributions[[i]] <- path
            delta <- path - phi
            phi <- phi + delta / i
            m2 <- m2 + delta * (path - phi)
            complete <- i
        }
        .require(complete >= 2L, "ERR_BUDGET",
                 "Increase budget for at least two complete paths.")
        info$n_permutations <- complete
        if (iid) {
            info$variance <- m2 / (complete - 1L)
            se <- sqrt(info$variance / complete)
        } else info$se_reason <- "Supplied paths need not be independent."
        if (complete < n_permutations) {
            info$status <- "PARTIAL"
            .note(e, "WARN_PARTIAL_COVERAGE", "Budget limited complete permutation paths.")
        }
    }
    .require(all(is.finite(phi)) && all(is.finite(e$r$values - baseline - colSums(phi))),
             "ERR_NONFINITE", "Rescale extreme outputs.")
    if (p) e$r$attributions <- data.frame(
        target_id = rep(targets, each = p), feature_id = rep(ids, length(targets)),
        value = as.vector(phi), baseline = rep(unname(baseline), each = p),
        estimate_kind = info$estimate_kind, se = as.vector(se))
    info$residual <- e$r$values - baseline - colSums(phi)
    if (any(abs(info$residual) > 1e-9 + 1e-8 * pmax(abs(e$r$values), abs(baseline))))
        .note(e, "WARN_UNSTABLE", "Check additivity residual and output scaling.")
    e$r$reference$baseline <- baseline
    e$r$methods$shapley <- info
}
