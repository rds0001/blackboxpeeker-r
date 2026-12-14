peek <- function(f, x, reference = NULL, ..., method = "auto") {
    .run(f, x, reference = reference, method = method, ...)
}

inspect_inputs <- function(f, x, ...) .run(f, x, method = "inspect", ...)

shapley <- function(f, x, reference = NULL, ..., mode = "auto", n_permutations = 32L) {
    .run(f, x, reference = reference, method = "shapley", ...,
         mode = mode, n_permutations = n_permutations)
}

local_surrogate <- function(f, x, ..., ridge = 1e-8, width = 1, n_train = 64L,
                            n_holdout = 16L, repeats = 1L) {
    .run(f, x, method = "lime", ..., ridge = ridge, width = width,
         n_train = n_train, n_holdout = n_holdout, repeats = repeats)
}

what_if <- function(f, x, changes, ..., goal = NULL) {
    .run(f, x, method = "what_if", ..., changes = changes, goal = goal)
}

profile <- function(f, x, feature, grid = NULL, ..., threshold_delta = NULL) {
    .run(f, x, method = "profile", ..., feature = feature, grid = grid,
         threshold_delta = threshold_delta)
}

sensitivity <- function(f, x, feature, h = NULL, ...) {
    .run(f, x, method = "sensitivity", ..., feature = feature, h = h)
}

interactions <- function(f, x, alternatives, ...) {
    .run(f, x, method = "interactions", ..., alternatives = alternatives)
}

importance <- function(f, cases, reference = NULL, ..., target_weights = NULL) {
    .run(f, x = NULL, method = "importance", reference = reference, ...,
         cases = cases, target_weights = target_weights)
}

.start <- function(e, x, repeat_check, tolerance) {
    e$r$values <- .evaluate(e, list(x), TRUE)[[1L]]
    e$r$targets <- names(e$r$values)
    original <- e$class_value
    if (repeat_check) {
        second <- .evaluate(e, list(x), TRUE)[[1L]]
        delta <- abs(e$r$values - second)
        categorical <- vapply(e$r$output_schema$fields,
                              function(field) field$type == "logical", logical(1))
        .require(identical(original, e$class_value) && !any(delta[categorical] > 0) &&
                 all(delta <= tolerance), "ERR_NONDETERMINISTIC",
                 "Check repeatability at x or use a deterministic wrapper.")
        e$r$evaluation_stats$repeatability <- "passed"
    }
}

.run <- function(f, x, method, ..., reference = NULL, background = NULL, weights = NULL,
                 call_mode = "auto", features = NULL, adapter = NULL, fixed = NULL,
                 groups = NULL, domain = NULL, constraint = NULL, budget = 1024L,
                 cache = TRUE, repeat_check = TRUE, tolerance = 0, target = NULL,
                 batch = NULL, time_limit = NULL, seed = 0L, design = NULL) {
    e <- new.env(parent = emptyenv())
    e$r <- .result()
    e$r$evaluation_stats$budget <- budget
    e$r$evaluation_stats$repeatability <- "unchecked"
    e$log <- character()
    e$memo <- new.env(parent = emptyenv())
    e$cache <- cache
    e$target <- target
    e$batch <- batch
    e$design <- design
    e$r$metadata$seed <- seed
    e$seeded <- FALSE
    report <- function(err) {
        code <- if (inherits(err, "peek_error")) err$code else "ERR_DOMAIN"
        .note(e, code, conditionMessage(err))
        key <- if (is.character(method) && length(method) == 1L && !is.na(method) &&
                   nzchar(method)) method else "request"
        e$r$methods[[key]]$status <- "ERROR"
        e$r$methods[[key]]$code <- code
    }
    # Isolate random designs even if a callback signals an error.
    rng_store <- globalenv()
    existed <- exists(".Random.seed", envir = rng_store, inherits = FALSE)
    if (existed) state <- rng_store[[".Random.seed"]]
    on.exit({
        if (existed && !identical(state, rng_store[[".Random.seed"]]))
            rng_store[[".Random.seed"]] <- state
        else if (!existed && exists(".Random.seed", envir = rng_store, inherits = FALSE))
            rm(".Random.seed", envir = rng_store)
    })
    tryCatch({
        .require(.whole(budget) && .whole(seed, 0) && .flag(cache) &&
                 .flag(repeat_check) && .number(tolerance) && tolerance >= 0 &&
                 (is.null(batch) || is.function(batch)) &&
                 (is.null(time_limit) || (.number(time_limit) && time_limit > 0)),
                 "ERR_DOMAIN", "Check budget, seed, tolerance, time_limit, batch and flags.")
        e$deadline <- if (is.null(time_limit)) Inf else proc.time()[3L] + time_limit
        args <- list(...)
        .require(.named(args), "ERR_DOMAIN", "Use named method options.")
        .require(is.character(method) && length(method) == 1L && !is.na(method),
                 "ERR_DOMAIN", "Specify one method.")
        if (method == "importance") {
            .aggregate_cases(e, f, reference, background, weights, call_mode, features,
                             adapter, fixed, groups, domain, constraint, cache, repeat_check,
                             tolerance, target, batch, seed, design, ...)
        } else {
            .prepare(e, f, x, reference, background, weights, call_mode, features,
                     adapter, fixed, groups, domain, constraint)
            if (method == "auto") method <- if (length(e$refs)) "shapley" else "lime"
            allowed <- switch(method, shapley = "permutations", lime = c("train","holdout"),
                              both = c("permutations","train","holdout"), character())
            .require(is.null(design) || (is.list(design) && .named(design) &&
                     all(names(design) %in% allowed)), "ERR_DOMAIN",
                     "Supply a design that matches the selected method.")
            plans <- list(inspect = NULL, shapley = .shap, lime = .lime,
                          what_if = .what, profile = .profile, sensitivity = .sensitivity,
                          interactions = .interact)
            chosen <- if (method == "both") c("shapley", "lime") else method
            options <- unlist(lapply(plans[chosen], function(fn)
                if (is.function(fn)) setdiff(names(formals(fn)), "e")))
            .require(all(chosen %in% names(plans)) && all(names(args) %in% options),
                     "ERR_DOMAIN", "Check method and its named options.")
            if (method != "inspect") .start(e, x, repeat_check, tolerance)
            for (method in chosen) {
                if (method == "inspect") {
                    e$r$methods$inspect <- list(status = "OK")
                    next
                }
                fn <- plans[[method]]
                params <- args[names(args) %in% names(formals(fn))]
                tryCatch(do.call(fn, c(list(e), params), quote = TRUE), error = report)
            }
        }
        status <- vapply(e$r$methods, function(m) m$status, "")
        e$r$status <- if (all(status == "OK")) "OK" else if
            (any(status %in% c("OK", "PARTIAL"))) "PARTIAL" else "ERROR"
    }, error = report)
    e$r$evaluation_stats$log <- e$log
    e$r
}


.seed <- function(e) {
    if (!e$seeded) {
        set.seed(e$r$metadata$seed)
        e$seeded <- TRUE
    }
}
