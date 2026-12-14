.local_states <- function(e) {
    active <- list()
    for (key in names(e$players)) {
        s <- e$r$input_schema[[key]]
        states <- if (is.null(s)) .grid(e, key) else if (length(s$choices)) s$choices
        else if (is.null(s$interval)) list(s$origin) else {
            u <- .support(s)
            if (diff(u) <= 0) list(s$origin)
            else if (!is.null(s$step) && diff(u) <= 512) {
                lapply(seq(u[1L], u[2L]), function(i) .native(s, s$anchor + s$step * i))
            }
        }
        if (!is.null(states) && length(states) < 2L) {
            .note(e, "WARN_PARTIAL_COVERAGE", paste("Held fixed. Supply scale or states for", key))
            next
        }
        if (!is.null(s) && s$provenance$scale == "heuristic")
            .note(e, "WARN_HEURISTIC_DOMAIN", paste("Using a local heuristic for", key))
        active[key] <- list(states)
    }
    .require(length(active) > 0L, "ERR_INSUFFICIENT_DESIGN",
             "No local variation. Supply scales, levels or group states.")
    active
}

.draw <- function(e, active) {
    changes <- list()
    for (key in names(active)) {
        states <- active[[key]]
        s <- e$r$input_schema[[key]]
        if (length(states)) value <- states[[sample.int(length(states), 1L)]]
        else {
            u <- .support(s)
            if (is.null(s$step)) v <- stats::runif(1L, u[1L], u[2L])
            else v <- s$anchor + s$step * (u[1L] + sample.int(diff(u) + 1, 1L) - 1)
            value <- .native(s, v)
        }
        changes[[key]] <- value
    }
    .change(e, changes)
}

.project <- function(e, active, case) {
    changes <- list()
    for (key in names(e$players)) {
        v <- .player(e, key, case)
        if (!(key %in% names(active))) {
            .require(identical(v, .player(e, key)), "ERR_DOMAIN",
                     "Supply a scale or states for ", key, ".")
        } else {
            if (is.null(e$r$input_schema[[key]]))
                .require(.inset(v, active[[key]]), "ERR_DOMAIN", "Unknown group state.")
            changes[[key]] <- v
        }
    }
    z <- .change(e, changes)
    .require(.valid(e, z), "ERR_DOMAIN", "Replay case violates constraint.")
    z
}

.local_design <- function(e, active, n_train, n_holdout) {
    info <- list(attempts = 0L, rejected = 0L, duplicates = 0L, acceptance = 1)
    if (any(c("train", "holdout") %in% names(e$design))) {
        .require(is.list(e$design$train) && is.list(e$design$holdout),
                 "ERR_INSUFFICIENT_DESIGN", "Provide both train and holdout calls.")
        train <- lapply(e$design$train, function(z) .project(e, active, z))
        test <- lapply(e$design$holdout, function(z) .project(e, active, z))
        .require(!anyDuplicated(c(train, test)),
                 "ERR_INSUFFICIENT_DESIGN", "Use distinct training and holdout cases.")
        info$attempts <- length(train) + length(test)
    } else {
        .seed(e)
        requested <- as.double(n_train) + n_holdout
        size <- min(requested, .remaining(e))
        capacity <- prod(ifelse(lengths(active) > 0L, lengths(active), size + 1))
        rows <- list(e$x)
        while (length(rows) < min(size, capacity) && info$attempts < min(20 * size, 20000)) {
            info$attempts <- info$attempts + 1L
            candidate <- .draw(e, active)
            if (!.valid(e, candidate)) info$rejected <- info$rejected + 1L
            else if (.inset(candidate, rows)) info$duplicates <- info$duplicates + 1L
            else rows[[length(rows) + 1L]] <- candidate
        }
        e$r$evaluation_stats$rejected <- e$r$evaluation_stats$rejected + info$rejected
        info$acceptance <- 1 - info$rejected / max(1, info$attempts)
        if (info$rejected > 0L)
            e$r$assumptions <- c(e$r$assumptions, "Sampling was restricted to feasible cases.")
        if (size < requested && capacity > size)
            .note(e, "WARN_PARTIAL_COVERAGE", "Budget reduced the local sample.")
        terms <- 1 + sum(vapply(names(active), function(key) {
            s <- e$r$input_schema[[key]]
            if (!is.null(s) && s$type %in% .quant) 1 else length(active[[key]]) - 1
        }, 0))
        n <- min(length(rows), n_train, max(terms, round(length(rows) * n_train / requested)))
        train <- rows[seq_len(n)]
        test <- rows[-seq_len(n)]
    }
    info$n_train <- length(train)
    info$n_holdout <- length(test)
    list(info = info, train = train, holdout = test)
}

.term <- function(key, term, encoding, scale = 1, ref = NULL, level = NULL) {
    data.frame(feature_id = key, term = term, encoding = encoding, scale = scale,
               reference = I(list(ref)), level = I(list(level)))
}

.encode <- function(e, active, rows, width) {
    terms <- .term(NA_character_, "(Intercept)", "intercept")
    x <- matrix(1, length(rows), 1L)
    distance <- numeric(length(rows))
    for (key in names(active)) {
        states <- active[[key]]
        d <- 0
        for (id in e$players[[key]]) {
            s <- e$r$input_schema[[id]]
            delta <- vapply(rows, function(z) {
                value <- e$get(z, id)
                if (s$type %in% .quant && !is.null(s$scale))
                    (as.numeric(value) - as.numeric(s$origin)) / s$scale
                else as.numeric(!identical(value, s$origin))
            }, 0)
            d <- pmax(d, abs(delta))
        }
        distance <- distance + d^2
        origin <- .player(e, key)
        s <- e$r$input_schema[[key]]
        if (!is.null(s) && s$type %in% .quant) {
            x <- cbind(x, delta)
            terms <- rbind(terms, .term(key, key, "scaled", s$scale, origin))
        } else for (state in states) if (!identical(state, origin)) {
            indicator <- vapply(rows, function(z) identical(.player(e, key, z), state), TRUE)
            x <- cbind(x, indicator)
            name <- paste0(key, "=", paste(as.character(state), collapse = ","))
            terms <- rbind(terms, .term(key, name, "contrast", 1, origin, state))
        }
    }
    list(x = x, terms = terms, w = exp(-distance / length(active) / width^2))
}

.local_fit <- function(e, active, ridge, width, n_train, n_holdout) {
    split <- .local_design(e, active, n_train, n_holdout)
    info <- split$info
    info$ridge <- ridge
    info$width <- width
    n <- info$n_train
    e$r$methods$lime <- info
    .require(n >= 2L, "ERR_INSUFFICIENT_DESIGN", "Supply more feasible training calls.")
    rows <- c(split$train, split$holdout)
    encoded <- .encode(e, active, rows, width)
    idx <- seq_len(n)
    wt <- encoded$w[idx]
    .require(is.finite(sum(wt)) && sum(wt) > 0, "ERR_INSUFFICIENT_DESIGN",
             "Increase width or rescale the design.")
    wt <- wt / sum(wt)
    a <- encoded$x[idx, , drop = FALSE] * sqrt(wt)
    k <- ncol(a)
    singular <- svd(a, nu = 0, nv = 0)$d
    info$rank <- sum(singular > max(dim(a)) * max(singular) * .Machine$double.eps)
    info$columns <- k
    info$n_eff <- 1 / sum(wt^2)
    info$condition <- max(singular) / min(singular)
    constant <- apply(encoded$x[idx, , drop = FALSE], 2, function(v) diff(range(v)) == 0)
    constant[1L] <- FALSE
    info$unidentified <- encoded$terms$term[constant]
    e$r$methods$lime <- info
    if (info$rank < k || any(constant) || info$condition > 1e8)
        .note(e, "WARN_UNSTABLE", "Check design rank, variation and scales.")
    .require(n >= k && !any(constant) && (info$rank == k || ridge > 0),
             "ERR_INSUFFICIENT_DESIGN", "Supply a larger or more varied design.")
    info$status <- if (info$rank == k) "OK" else "PARTIAL"
    y <- do.call(rbind, .evaluate(e, rows))
    b <- y[idx, , drop = FALSE] * sqrt(wt)
    # Normalize weights first. The intercept is absent from the ridge penalty.
    if (ridge > 0) {
        a <- rbind(a, sqrt(ridge) * diag(k)[-1L, , drop = FALSE])
        b <- rbind(b, matrix(0, k - 1L, ncol(y)))
    }
    fit <- svd(a)
    beta <- fit$v %*% (crossprod(fit$u, b) / fit$d)
    .require(all(is.finite(beta)), "ERR_NONFINITE", "Rescale inputs and outputs.")
    info$observed <- e$r$values
    info$at_x <- stats::setNames(beta[1L, ], e$r$targets)
    info$rmse <- info$r2 <- info$observed * NA_real_
    wt <- encoded$w[-idx]
    if (sum(wt > 0) < 2L || length(unique(split$holdout)) < 2L) {
        info$holdout_status <- "insufficient_holdout"
        info$status <- "PARTIAL"
        .note(e, "WARN_PARTIAL_COVERAGE",
              "insufficient_holdout. Supply at least two distinct held-out cases.")
    } else {
        info$holdout_status <- "ok"
        pred <- encoded$x[-idx, , drop = FALSE] %*% beta
        wt <- wt / sum(wt)
        for (j in seq_len(ncol(y))) {
            obs <- y[-idx, j]
            info$rmse[j] <- sqrt(sum(wt * (obs - pred[, j])^2))
            variance <- sum(wt * (obs - sum(wt * obs))^2)
            if (diff(range(obs)) == 0 || variance == 0)
                info$r2_reason[[e$r$targets[j]]] <- "constant_holdout"
            else {
                info$r2[j] <- 1 - info$rmse[j]^2 / variance
                if (info$r2[j] < 0.8) .note(e, "WARN_LOW_FIDELITY",
                    paste("Inspect residuals or narrow the domain for", e$r$targets[j]))
            }
        }
    }
    tab <- encoded$terms[rep(seq_len(k), ncol(y)), , drop = FALSE]
    tab$target_id <- rep(e$r$targets, each = k)
    tab$coefficient <- as.vector(beta)
    tab$fidelity <- rep(unname(info$r2), each = k)
    list(info = info, table = tab, design = split[c("train", "holdout")])
}

.lime <- function(e, ridge = 1e-8, width = 1, n_train = 64L, n_holdout = 16L,
                  repeats = 1L) {
    .require(.number(ridge) && ridge >= 0 && .number(width) && width > 0 &&
             .whole(n_train) && .whole(n_holdout) && .whole(repeats) &&
             (repeats == 1L || is.null(e$design$train)), "ERR_DOMAIN",
             "Check ridge, width and sizes. Use one fit per replay.")
    e$r$assumptions <- c(e$r$assumptions,
        "Local coefficients depend on scale and neighborhood. Indicator fits may leave [0,1].")
    active <- .local_states(e)
    fits <- lapply(seq_len(repeats), function(i)
        .local_fit(e, active, ridge, width, n_train, n_holdout))
    info <- fits[[1L]]$info
    tab <- fits[[1L]]$table
    if (repeats > 1L) {
        coeff <- do.call(cbind, lapply(fits, function(part) part$table$coefficient))
        tab$sd <- apply(coeff, 1, stats::sd)
        info$ranks <- vapply(fits, function(part) part$info$rank, 0)
        info$repeat_designs <- lapply(fits[-1L], function(part) part$design)
        if (any(vapply(fits, function(part) part$info$status == "PARTIAL", TRUE)))
            info$status <- "PARTIAL"
    }
    e$r$design <- c(e$r$design, fits[[1L]]$design)
    e$r$local_surrogate <- tab
    e$r$methods$lime <- info
}
