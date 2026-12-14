.player <- function(e, key, z = e$x) {
    .require(is.character(key) && length(key) == 1L && key %in% names(e$players),
             "ERR_DOMAIN", "Select an active feature or group.")
    members <- e$players[[key]]
    if (identical(members, key)) return(e$get(z, key))
    stats::setNames(lapply(members, function(id) e$get(z, id)), members)
}

.native <- function(s, u) {
    switch(s$type, integer = as.integer(u), time = structure(u, class = class(s$origin),
           tzone = attr(s$origin, "tzone")), date = structure(u, class = "Date"),
           duration = structure(u, class = "difftime", units = s$units), u)
}

.grid <- function(e, key) {
    origin <- .player(e, key)
    s <- e$r$input_schema[[key]]
    if (is.null(s)) return(unique(c(list(origin), lapply(e$refs, function(z)
        .player(e, key, z)))))
    if (length(s$choices)) return(s$choices)
    if (is.null(s$interval)) return(list(origin))
    if (s$provenance$scale == "heuristic")
        .note(e, "WARN_HEURISTIC_DOMAIN", paste("Supply bounds or scale for", key))
    u <- .support(s)
    vals <- seq(u[1], u[2], length.out = 5L)
    if (!is.null(s$step)) vals <- s$anchor + round(vals) * s$step
    lapply(unique(vals), function(v) .native(s, v))
}

.support <- function(s) {
    if (is.null(s$step)) return(s$interval)
    limits <- (s$interval - s$anchor) / s$step
    c(ceiling(limits[1]), floor(limits[2]))
}

.scenarios <- function(e, changes, goal = NULL) {
    .require(is.list(changes) && length(changes) > 0L &&
             (is.null(goal) || is.function(goal)), "ERR_DOMAIN",
             "Supply a list of changes and an optional goal function.")
    if (!is.null(names(changes))) changes <- list(changes)
    valid <- rep(TRUE, length(changes))
    cases <- lapply(seq_along(changes), function(i) {
        tryCatch({
            z <- .change(e, changes[[i]])
            .require(.valid(e, z), "ERR_DOMAIN", "Candidate violates constraint.")
            z
        }, peek_error = function(err) {
            if (err$code != "ERR_DOMAIN") stop(err)
            .note(e, err$code, paste("Candidate", i - 1L, conditionMessage(err)))
            valid[i] <<- FALSE
            NULL
        })
    })
    values <- vector("list", length(cases))
    values[valid] <- .evaluate(e, cases[valid])
    rows <- lapply(seq_along(cases), function(i) {
        fields <- character()
        if (valid[i]) {
            v <- values[[i]]
            fields <- names(Filter(function(id)
                !identical(e$get(cases[[i]], id), e$get(e$x, id)),
                stats::setNames(names(e$features), names(e$features))))
        } else v <- e$r$values * NA_real_
        matched <- if (!is.null(goal) && valid[i]) vapply(v, function(y) {
            ok <- goal(y)
            .require(.flag(ok), "ERR_DOMAIN", "Return one logical from goal.")
            ok
        }, TRUE) else NA
        data.frame(index = i - 1L, target_id = e$r$targets,
                   feature_id = paste(fields, collapse = ", "),
                   candidate = I(rep(list(changes[[i]]), length(v))),
                   changed = I(rep(list(fields), length(v))),
                   value = unname(v), delta = unname(v - e$r$values),
                   match = unname(matched), status = if (valid[i]) "OK" else "ERR_DOMAIN")
    })
    do.call(rbind, rows)
}

.cover <- function(tab) {
    ok <- tab$status == "OK"
    list(status = if (all(ok)) "OK" else if (any(ok)) "PARTIAL" else "ERROR",
         coverage = mean(ok))
}

.what <- function(e, changes, goal = NULL) {
    e$r$scenarios <- .scenarios(e, changes, goal)
    e$r$methods$what_if <- .cover(e$r$scenarios)
}

.profile <- function(e, feature = NULL, grid = NULL, threshold_delta = NULL) {
    if (is.null(feature)) feature <- names(e$players)[1L]
    origin <- .player(e, feature)
    s <- e$r$input_schema[[feature]]
    quantitative <- !is.null(s) && s$type %in% .quant
    if (is.null(grid)) grid <- .grid(e, feature)
    grid <- lapply(grid, function(v) if (is.null(s)) v else .restore(s, v))
    if (!.inset(origin, grid)) grid <- c(grid, list(origin))
    grid <- unique(grid)
    if (quantitative && all(vapply(grid, function(v) .accept(s, v) || .number(v), TRUE)))
        grid <- grid[order(vapply(grid, as.numeric, 0))]
    .require(is.null(threshold_delta) || (quantitative && .number(threshold_delta) &&
             threshold_delta > 0), "ERR_DOMAIN", "Set positive threshold_delta on numeric grid.")
    changes <- lapply(grid, function(v) stats::setNames(list(v), feature))
    tab <- .scenarios(e, changes)
    tab$feature_id <- feature
    if (all(vapply(grid, function(v) identical(class(v), class(origin)) &&
                   !is.list(v) && length(v) == 1L, TRUE)))
        tab$candidate <- do.call(c, grid)[tab$index + 1L]
    else tab$candidate <- I(grid[tab$index + 1L])
    e$r$profiles <- tab
    e$r$methods$profile <- c(.cover(tab), list(quantitative = quantitative))
    if (length(grid) < 2L) {
        e$r$methods$profile$status <- "NOT_APPLICABLE"
        .note(e, "ERR_INSUFFICIENT_DESIGN", "Supply a grid with alternatives.")
    }
    if (!is.null(threshold_delta)) for (id in e$r$targets) {
        data <- tab[tab$target_id == id, ]
        delta <- diff(data$value)
        for (i in which(abs(delta) >= threshold_delta)) {
            a <- as.numeric(grid[[i]])
            b <- as.numeric(grid[[i + 1L]])
            e$r$jumps <- rbind(e$r$jumps, data.frame(target_id = id, feature_id = feature,
                lower = a, upper = b, width = b - a, delta = delta[i]))
        }
    }
}

.sensitivity <- function(e, feature, h = NULL) {
    origin <- .player(e, feature)
    s <- e$r$input_schema[[feature]]
    if (is.null(s) || s$type != "continuous") {
        .require(is.null(h) || (!is.null(s) && s$type == "integer" && .whole(h)),
                 "ERR_DOMAIN", "Use integer steps or a grid of alternatives.")
        grid <- if (!is.null(h)) as.double(origin) + c(-h, h)
        .profile(e, feature, grid)
        tab <- e$r$profiles[lengths(e$r$profiles$changed) > 0 |
                             e$r$profiles$status != "OK", , drop = FALSE]
        if (!nrow(tab)) .abort("ERR_INSUFFICIENT_DESIGN", "Supply alternatives.")
        tab$side <- "contrast"
        tab$derivative <- tab$elasticity <- NA_real_
        tab$elasticity_status <- "NOT_APPLICABLE"
        e$r$sensitivity <- tab
        e$r$methods$sensitivity <- .cover(tab)
        e$r$methods$profile <- NULL
        return(invisible(NULL))
    }
    .require(.number(h) && h > 0 && origin + h > origin && origin - h < origin,
             "ERR_DOMAIN", "Supply a positive representable step h.")
    points <- origin + c(-h, h)
    legal <- vapply(points, function(v) .accept(s, v) &&
                    .valid(e, e$set(e$x, feature, v)), TRUE)
    .require(any(legal), "ERR_DOMAIN", "Choose a feasible step h.")
    values <- rep(list(e$r$values), 2L)
    values[legal] <- .evaluate(e, lapply(points[legal], function(v) e$set(e$x, feature, v)))
    slope <- (values[[2L]] - values[[1L]]) / (sum(legal) * h)
    valid <- origin != 0 & e$r$values != 0
    elasticity <- ifelse(valid, origin / e$r$values * slope, NA_real_)
    side <- if (all(legal)) "central" else if (legal[1]) "backward" else "forward"
    if (all(legal)) {
        left <- e$r$values - values[[1L]]
        right <- values[[2L]] - e$r$values
        if (any(abs(left - right) > pmax(abs(left), abs(right))))
            .note(e, "WARN_UNSTABLE", "One-sided changes disagree. Inspect a finer profile.")
    }
    e$r$sensitivity <- data.frame(target_id = e$r$targets, feature_id = feature,
        derivative = unname(slope), h = h, side = side, elasticity = unname(elasticity),
        elasticity_status = ifelse(unname(valid), "OK", "NOT_APPLICABLE"))
    e$r$methods$sensitivity <- list(status = "OK")
}

.interact <- function(e, alternatives) {
    keys <- names(alternatives)
    .require(length(keys) == 2L && .named(alternatives) &&
             all(keys %in% names(e$players)), "ERR_DOMAIN", "Choose two disjoint players.")
    cases <- lapply(list(alternatives[1], alternatives[2], alternatives),
                    function(a) .change(e, a))
    .require(all(vapply(cases, function(z) .valid(e, z), TRUE)),
             "ERR_DOMAIN", "Select feasible pair alternatives.")
    vals <- .evaluate(e, cases)
    interaction <- vals[[3]] - vals[[1]] - vals[[2]] + e$r$values
    e$r$interactions <- data.frame(target_id = e$r$targets, feature_a = keys[1],
        feature_b = keys[2], value = unname(interaction))
    e$r$design$alternatives <- alternatives
    e$r$methods$interactions <- list(status = "OK")
}

.aggregate_cases <- function(e, f, reference, background, weights, call_mode, features,
                             adapter, fixed, groups, domain, constraint, cache, repeat_check,
                             tolerance, target, batch, seed, design, cases, target_weights,
                             mode = "auto", n_permutations = 32L) {
    .require(is.list(cases) && length(cases) > 0L && !is.data.frame(cases),
             "ERR_DOMAIN", "Provide a list of target calls.")
    mass <- .weights(target_weights, length(cases))
    covered <- 0L
    e$r$design$target_weights <- mass
    for (i in seq_along(cases)) {
        seconds <- e$deadline - proc.time()[3L]
        if (.remaining(e) < 1L || seconds <= 0) {
            .note(e, "ERR_BUDGET", "Increase budget for remaining target cases.")
            break
        }
        part <- shapley(f, cases[[i]], reference, background = background, weights = weights,
                        call_mode = call_mode, features = features, adapter = adapter,
                        fixed = fixed, groups = groups, domain = domain, constraint = constraint,
                        cache = cache, repeat_check = repeat_check, tolerance = tolerance,
                        target = target, batch = batch, seed = seed, design = design,
                        budget = .remaining(e), time_limit = if (is.finite(seconds)) seconds,
                        mode = mode, n_permutations = n_permutations)
        for (field in c("calls", "cache_hits", "rejected"))
            e$r$evaluation_stats[[field]] <- e$r$evaluation_stats[[field]] +
                part$evaluation_stats[[field]]
        e$log <- c(e$log, part$evaluation_stats$log)
        e$r$diagnostics <- c(e$r$diagnostics, part$diagnostics)
        e$r$design$cases[[i]] <- list(status = part$status, values = part$values,
            attributions = part$attributions, design = part$design, weight = mass[i])
        if (part$status != "OK") next
        tab <- part$attributions
        if (!covered) {
            for (field in c("input_schema", "output_schema", "targets", "reference",
                            "assumptions")) e$r[[field]] <- part[[field]]
            e$r$metadata$players <- part$metadata$players
            result <- tab[, c("target_id", "feature_id", "value"), drop = FALSE]
            result$value <- abs(tab$value) * mass[i]
        } else {
            .require(identical(e$r$reference$baseline, part$reference$baseline) &&
                     identical(e$r$metadata$players, part$metadata$players),
                     "ERR_DOMAIN", "Supply common players and a common baseline.")
            .require(identical(result$target_id, tab$target_id) &&
                     identical(result$feature_id, tab$feature_id) &&
                     identical(e$r$output_schema, part$output_schema), "ERR_OUTPUT_SCHEMA",
                     "Use consistent targets and feature IDs across cases.")
            result$value <- result$value + abs(tab$value) * mass[i]
        }
        covered <- covered + 1L
    }
    if (covered == length(cases)) e$r$importance <- result
    else .note(e, "WARN_PARTIAL_COVERAGE", "Incomplete cases. No aggregate reported.")
    e$r$methods$importance <- list(coverage = covered, total = length(cases),
        status = if (!covered) "ERROR" else if (covered < length(cases))
            "PARTIAL" else "OK")
}
