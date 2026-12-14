.number <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)
.whole <- function(x, lower = 1L) .number(x) && x >= lower &&
    x <= .Machine$integer.max && x == floor(x)
.flag <- function(x) is.logical(x) && length(x) == 1L && !is.na(x)
.inset <- function(x, choices) any(vapply(choices, identical, logical(1), x))
.quant <- c("continuous", "integer", "date", "time", "duration")
.temporal <- c("date", "time", "duration")

.kind <- function(v) {
    if (length(v) != 1L || !is.atomic(v) || !is.null(dim(v)) || is.na(v))
        return("fixed")
    if (is.factor(v)) return(if (is.ordered(v)) "ordinal" else "nominal")
    if (inherits(v, "Date")) return("date")
    if (inherits(v, "POSIXct")) return("time")
    if (inherits(v, "difftime")) return("duration")
    if (is.object(v) || (is.numeric(v) && !is.finite(v))) return("fixed")
    switch(typeof(v), double = "continuous", integer = "integer",
           logical = "boolean", character = "nominal", "fixed")
}

.restore <- function(s, value) {
    origin <- s$origin
    if (is.factor(origin) && is.character(value)) {
        .require(value %in% levels(origin), "ERR_DOMAIN", "Unknown factor level.")
        value <- factor(value, levels = levels(origin), ordered = is.ordered(origin))
    }
    if (is.integer(origin) && !is.object(origin) && is.double(value) &&
        !is.object(value) && .whole(value, -.Machine$integer.max)) value <- as.integer(value)
    if (is.double(origin) && !is.object(origin) && is.integer(value) &&
        !is.object(value)) value <- as.double(value)
    value
}

.accept <- function(s, v) {
    if (s$fixed) return(identical(s$origin, v))
    if (length(v) != 1L || !identical(class(v), class(s$origin)) ||
        !identical(typeof(v), typeof(s$origin)) || is.na(v) ||
        !identical(levels(v), levels(s$origin))) return(FALSE)
    if (s$type %in% .temporal &&
        (!identical(attr(v, "tzone"), attr(s$origin, "tzone")) ||
         !identical(attr(v, "units"), attr(s$origin, "units")))) return(FALSE)
    if (s$type %in% c(.quant, "discrete_numeric")) {
        u <- as.numeric(v)
        if (!is.finite(u) || u < s$lower || u > s$upper) return(FALSE)
        if (!is.null(s$step)) {
            k <- (u - s$anchor) / s$step
            if (!is.finite(k) || abs(k - round(k)) > 1e-8) return(FALSE)
        }
    }
    !s$restricted || .inset(v, s$choices)
}

.spec <- function(e, id, d, fixed) {
    v <- e$get(e$x, id)
    native <- .kind(v)
    .require(is.null(d) || (is.list(d) && .named(d) &&
             all(names(d) %in% c("type","min","max","levels","values","ordered",
                                 "step","scale","fixed","group","units"))),
             "ERR_DOMAIN", "Check domain options for ", id, ".")
    type <- native
    if (!is.null(d$ordered)) .require(.flag(d$ordered), "ERR_DOMAIN", "Check ordered.")
    if (!is.null(d$values) && type %in% c("continuous", "integer")) type <- "discrete_numeric"
    if (isTRUE(d$ordered) && native == "nominal") type <- "ordinal"
    if (!is.null(d$type)) type <- d$type
    .require(length(type) == 1L && (type %in% c(native, "fixed") ||
             (type == "ordinal" && native == "nominal") ||
             (type == "discrete_numeric" && native %in% c("continuous", "integer"))),
             "ERR_DOMAIN", "Incompatible type for ", id, ".")
    .require(is.null(d$fixed) || .flag(d$fixed), "ERR_DOMAIN", "Check fixed flag.")
    fixed <- fixed || isTRUE(d$fixed) || type == "fixed"
    if (type %in% .temporal) {
        units <- switch(type, date = "days", time = "seconds", duration = attr(v,"units"))
        if (is.null(d$units) || is.null(d$step)) fixed <- TRUE
        else .require(identical(units, d$units) &&
                      (type != "time" || (length(attr(v,"tzone")) == 1L &&
                                          nzchar(attr(v,"tzone")))) &&
                      (type != "date" || .whole(d$step)),
                      "ERR_DOMAIN", "Check units, step and time zone for ", id, ".")
    }
    numeric_type <- native %in% .quant
    for (b in list(d$min, d$max)) {
        if (!is.null(b)) .require(numeric_type && length(b) == 1L &&
            ((native %in% .temporal && identical(class(v), class(b))) || .number(b)) &&
            is.finite(as.numeric(b)), "ERR_DOMAIN", "Check bounds for ", id, ".")
    }
    lower <- if (is.null(d$min)) -Inf else as.numeric(d$min)
    upper <- if (is.null(d$max)) Inf else as.numeric(d$max)
    step <- d$step
    if (!is.null(step)) .require(numeric_type && .number(step) && step > 0 &&
                                (native != "integer" || .whole(step)),
                                "ERR_DOMAIN", "Invalid step for ", id, ".")
    if (native == "integer" && is.null(step)) step <- 1
    if (!is.null(d$scale)) .require(numeric_type && .number(d$scale) && d$scale > 0,
                                    "ERR_DOMAIN", "Provide a positive scale for ", id, ".")
    s <- list(type = type, native = class(v), origin = v, path = e$features[[id]],
              fixed = fixed, lower = lower, upper = upper, units = d$units,
              step = step, anchor = if (is.finite(lower)) lower else if (numeric_type)
                  as.numeric(v) else NULL, scale = d$scale,
              provenance = list(type = if (is.null(d$type) && type == native)
                                    "declared_type" else "explicit",
                                scale = if (is.null(d$scale)) "unknown" else "explicit",
                                bounds = if (is.finite(lower) || is.finite(upper))
                                    "explicit" else "unknown", levels = "unknown"))
    if (fixed && native == "fixed") return(s)
    observed <- if (fixed) list(v) else
        c(list(v), lapply(e$refs, function(z) e$get(z, id)))
    .require(is.null(d$values) || is.null(d$levels), "ERR_DOMAIN",
             "Supply values or levels, not both.")
    choices <- if (is.null(d$values)) d$levels else d$values
    .require(is.null(d$levels) || type %in% c("ordinal", "nominal", "boolean"),
             "ERR_DOMAIN", "Use values for numeric features.")
    if (is.null(choices) && is.factor(v)) {
        choices <- levels(v)
        s$provenance$levels <- "declared_type"
    } else if (is.null(choices) && native == "boolean") {
        choices <- c(FALSE, TRUE)
        s$provenance$levels <- "declared_type"
    } else if (!is.null(choices)) s$provenance$levels <- "explicit"
    .require(!is.null(choices) || !(type %in% c("ordinal", "discrete_numeric")),
             "ERR_DOMAIN", "Supply the permitted values for ", id, ".")
    s$restricted <- !is.null(choices)
    if (s$restricted) {
        s$choices <- lapply(choices, function(z) .restore(s, z))
        .require(length(choices) > 0L && !anyDuplicated(s$choices), "ERR_DOMAIN",
                 "Check values for ", id, ".")
    } else if (type == "nominal") {
        s$choices <- unique(observed)
        s$provenance$levels <- "observed"
        if (length(s$choices) == 1L) .note(e, "WARN_UNKNOWN_LEVELS",
                                           paste("Supply levels for", id))
    }
    if (!fixed) for (value in c(observed, s$choices)) {
        .require(.accept(s, value), "ERR_DOMAIN", "Invalid type or domain for ", id, ".")
    }
    if (type %in% .quant && !fixed) {
        limits <- range(vapply(observed, as.numeric, 0))
        span <- diff(limits)
        if (is.null(s$scale) && span > 0) {
            s$scale <- span
            s$provenance$scale <- "observed"
        }
        if (is.null(s$scale) && is.finite(upper - lower) && upper > lower) {
            s$scale <- upper - lower
            s$provenance$scale <- "explicit"
        }
        if (is.null(s$scale) && type %in% .temporal) {
            s$scale <- step
            s$provenance$scale <- "explicit"
        }
        if (is.null(s$scale) && as.numeric(v) != 0) {
            s$scale <- max(0.1 * abs(as.numeric(v)), if (is.null(step)) 0 else step)
            s$provenance$scale <- "heuristic"
        }
        if (!is.null(s$scale)) {
            s$interval <- c(max(lower, as.numeric(v) - s$scale),
                            min(upper, as.numeric(v) + s$scale))
            if (span > 0 && is.null(d$min) && is.null(d$max) && is.null(d$scale))
                s$interval <- limits
        }
    }
    s
}

.domain <- function(e, domain, fixed, groups) {
    ids <- names(e$features)
    .require((is.null(domain) || (is.list(domain) && .named(domain))) &&
             all(c(names(domain), fixed) %in% ids), "ERR_DOMAIN", "Check feature names.")
    .require(is.null(groups) || (is.list(groups) && .named(groups)),
             "ERR_DOMAIN", "Use named groups.")
    for (id in ids) {
        spec <- .spec(e, id, domain[[id]], id %in% fixed)
        e$r$input_schema[[id]] <- spec
        g <- domain[[id]]$group
        if (!is.null(g)) groups[[g]] <- c(groups[[g]], id)
    }
    active <- ids[!vapply(e$r$input_schema, function(s) s$fixed, logical(1))]
    grouped <- unlist(groups, use.names = FALSE)
    .require(!anyDuplicated(grouped) && all(grouped %in% active) &&
             all(lengths(groups) > 0L) && !any(names(groups) %in% ids),
             "ERR_DOMAIN", "Use disjoint groups of active features and unique IDs.")
    e$players <- list()
    for (id in active) {
        if (id %in% grouped) {
            key <- names(groups)[vapply(groups, function(g) id %in% g, logical(1))]
            e$players[[key]] <- unlist(groups[[key]], use.names = FALSE)
        } else e$players[[id]] <- id
    }
    e$r$metadata$players <- e$players
    e$cache <- e$cache && .cacheable(e$x) && !any(vapply(e$r$input_schema, function(s)
        .kind(s$origin) == "fixed", logical(1)))
}

.change <- function(e, change) {
    .require(is.list(change) && .named(change) &&
             all(names(change) %in% c(names(e$players), names(e$features))),
             "ERR_DOMAIN", "Use named feature changes.")
    z <- e$x
    for (key in names(e$players)) {
        members <- e$players[[key]]
        if (key %in% names(change) && !identical(members, key)) {
            record <- change[[key]]
            .require(.named(record) && setequal(names(record), members) &&
                     !any(members %in% names(change)), "ERR_DOMAIN",
                     "Supply each group as one complete record.")
            change <- c(change[names(change) != key], record)
        }
        .require(!any(members %in% names(change)) || all(members %in% names(change)),
                 "ERR_DOMAIN", "Change group members together.")
    }
    for (id in names(change)) {
        s <- e$r$input_schema[[id]]
        v <- .restore(s, change[[id]])
        .require(.accept(s, v), "ERR_DOMAIN", "Invalid alternative for ", id, ".")
        if (!s$fixed) z <- e$set(z, id, v)
    }
    z
}
