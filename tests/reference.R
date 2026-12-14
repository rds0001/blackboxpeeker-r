# Analytical checks through the public package interface.
library(blackboxpeeker)

codes <- function(r) vapply(r$diagnostics, function(d) d$code, "")

failed <- function(r, code) {
    stopifnot(r$status == "ERROR", code %in% codes(r), nrow(r$attributions) == 0L)
}

near <- function(actual, expected) {
    stopifnot(length(actual) == length(expected), all(is.finite(actual)),
              all(abs(actual - expected) <= 1e-9 + 1e-8 * pmax(abs(actual), abs(expected))))
}

explain <- function(r, baseline, value, effects, target = "value", kind = "exact") {
    stopifnot(r$status == "OK")
    near(r$reference$baseline[[target]], baseline)
    near(r$values[[target]], value)
    near(r$methods$shapley$residual[[target]], 0)
    a <- as_table(r)
    a <- a[a$target_id == target, , drop = FALSE]
    stopifnot(nrow(a) == length(effects), setequal(a$feature_id, names(effects)))
    if (length(effects)) {
        near(a$value, effects[a$feature_id])
        near(a$baseline, rep(baseline, nrow(a)))
        stopifnot(all(a$estimate_kind == kind), all(is.na(a$se)))
    }
}

# T01. The two independent changes add 20 and 10.
cost <- function(qty, delivery) 100 + 2 * qty + 10 * (delivery == "express")
order_x <- list(qty = 20L, delivery = "express")
base_x <- list(qty = 10L, delivery = "standard")
r <- peek(cost, order_x, reference = base_x)
explain(r, 120, 150, c(qty = 20, delivery = 10))
stopifnot(r$schema_version == "1", as_record(r)$status == "OK")
s <- what_if(cost, order_x, changes = list(list(delivery = "standard")))
stopifnot(s$status == "OK", s$scenarios$value == 140, s$scenarios$delta == -10)

# T02. Both players are essential, so each earns half the product.
product <- function(a, b) a * b
end <- list(a = 2, b = 3)
origin <- list(a = 0, b = 0)
explain(peek(product, end, reference = origin), 0, 6, c(a = 3, b = 3))
r <- interactions(product, origin, alternatives = end)
stopifnot(r$status == "OK", nrow(r$interactions) == 1L, r$interactions$value == 6)
blocked <- interactions(product, origin, alternatives = end,
                        constraint = function(z) z$a * z$b == 0)
stopifnot(blocked$status != "OK", all(is.na(blocked$interactions$value)))

# T03. Splitting one weight among duplicates preserves empirical mass.
add <- function(a, b) a + 2 * b
x <- list(a = 4, b = 3)
bg <- list(list(a = 0, b = 1), list(a = 2, b = 0))
explain(peek(add, x, background = bg, weights = c(1, 3)),
        2, 10, c(a = 2.5, b = 5.5))
explain(peek(add, x, background = c(bg, bg[2]), weights = c(2, 3, 3)),
        2, 10, c(a = 2.5, b = 5.5))
failed(peek(add, x, background = bg, weights = c(-1, 2)), "ERR_DOMAIN")

# T04. The player entering second receives 6 on each path.
set.seed(349L)
before <- .Random.seed
paths <- list(c("a", "b"), c("b", "a"))
r <- shapley(product, end, reference = origin, mode = "permutation",
             design = list(permutations = paths))
explain(r, 0, 6, c(a = 3, b = 3), kind = "sampled")
contributions <- r$methods$shapley$path_contributions
near(contributions[[1L]][c("a", "b"), "value"], c(0, 6))
near(contributions[[2L]][c("a", "b"), "value"], c(6, 0))
g <- shapley(product, end, reference = origin, mode = "permutation",
             seed = 7L, n_permutations = 16L)
stopifnot(g$status == "OK", length(g$attributions$se) == 2L,
          all(g$attributions$se >= 0), identical(before, .Random.seed))
near(sum(g$attributions$value), 6)

# T05. A class label becomes an indicator only with an explicit target.
decide <- function(amount, eligible) {
    if (amount >= 10 && eligible) "approved" else "denied"
}
r <- peek(decide, list(amount = 10L, eligible = TRUE),
          reference = list(amount = 5L, eligible = FALSE), target = "approved")
stopifnot(length(r$values) == 1L)
explain(r, 0, 1, c(amount = 0.5, eligible = 0.5), names(r$values))

# T06-T07. Both endpoints obey the constraint, neither singleton does.
allocation <- function(a, b) {
    stopifnot(a + b == 1)
    2 * a + 5 * b
}
one <- function(z) z$a + z$b == 1
x <- list(a = 1, b = 0)
ref <- list(a = 0, b = 1)
for (mode in c("exact", "permutation")) {
    failed(shapley(allocation, x, ref, mode = mode, constraint = one),
           "ERR_INVALID_COALITION")
}
explain(peek(allocation, x, ref, groups = list(allocation = c("a", "b")),
             constraint = one), 5, 2, c(allocation = -3))
failed(peek(allocation, x, ref, groups = list(g = c("a", "b"), h = "b"),
            constraint = one), "ERR_DOMAIN")

# T08. Two targets and one target have the same actual call count.
multiple <- function(a, b) {
    seen <<- c(seen, paste(a, b))
    list(total = a + 2 * b, accepted = a >= 2)
}
for (targets in list("total", c("total", "accepted"))) {
    seen <- character()
    r <- peek(multiple, end, reference = list(a = 0, b = 1), target = targets)
    explain(r, 2, 8, c(a = 2, b = 4), "total")
    if ("accepted" %in% targets) explain(r, 0, 1, c(a = 1, b = 0), "accepted")
    stopifnot(length(seen) == 5L, r$evaluation_stats$calls == 5L,
              identical(seen[1:2], c("2 3", "2 3")),
              setequal(seen[3:5], c("0 1", "2 1", "0 3")))
}

# T09. Null players, no players, signed constants and symmetry.
f <- function(a, b) 5 + 2 * a
x <- list(a = 4, b = 9)
ref <- list(a = 1, b = 2)
explain(peek(f, x, ref), 7, 13, c(a = 6, b = 0))
explain(peek(f, x, ref, fixed = c("a", "b")), 13, 13, numeric())
explain(peek(function(a, b) -2, x, ref), -2, -2, c(a = 0, b = 0))
explain(peek(function(a, b) a != b, list(a = TRUE, b = TRUE),
             list(a = FALSE, b = FALSE)), 0, 0, c(a = 0, b = 0))

# T10. Unknown categories do not supply a reference or invent levels.
seen <- character()
tariff <- function(tariff) {
    seen <<- c(seen, tariff)
    if (tariff == "basic") 5 else 8
}
r <- shapley(tariff, list(tariff = "basic"))
failed(r, "ERR_NO_REFERENCE")
stopifnot("WARN_UNKNOWN_LEVELS" %in% codes(r), all(seen == "basic"))

# T11-T12. The two original calls cannot be replaced by cache hits.
count <- 0L
counted <- function(a, b, c) {
    count <<- count + 1L
    a + b + c
}
r <- shapley(counted, list(a = 1, b = 2, c = 3), list(a = 0, b = 0, c = 0),
             budget = 2L, mode = "exact", cache = FALSE)
failed(r, "ERR_BUDGET")
stopifnot(count == 2L, r$evaluation_stats$calls == 2L)
changing <- function(a) {
    count <<- count + 1L
    count %% 2L
}
failed(peek(changing, list(a = 1)), "ERR_NONDETERMINISTIC")

# T13. Negative outcomes are valid. Invalid responses have distinct codes.
check_error <- function(fun, code) {
    failed(peek(fun, list(a = 1), list(a = 0)), code)
}
check_error(function(a) NaN, "ERR_NONFINITE")
check_error(function(a) stop("failure"), "ERR_EVALUATION")
check_error(function(a) if (a == 1) list(a = 1) else list(b = 1), "ERR_OUTPUT_SCHEMA")
check_error(function(a) "denied", "ERR_OUTPUT_TARGET")

# T14. Only explicitly selected fields vary.
calls <- 0L
loan <- function(record) {
    calls <<- calls + 1L
    stopifnot(identical(record$flags, c(TRUE, FALSE)), record$loan$id == "L1")
    record$loan$amount
}
x <- list(loan = list(amount = 100, id = "L1"), flags = c(TRUE, FALSE))
ref <- x
ref$loan$amount <- 60
paths <- list(amount = list("loan", "amount"))
r <- inspect_inputs(loan, x, call_mode = "single", features = paths)
stopifnot(r$status == "OK", calls == 0L)
explain(peek(loan, x, ref, call_mode = "single", features = paths),
        60, 100, c(amount = 40))
stopifnot(x$loan$amount == 100, ref$loan$amount == 60)
failed(peek(loan, x), "ERR_AMBIGUOUS_CALL")

cell <- function(m) {
    stopifnot(identical(dim(m), c(2L, 2L)), is.integer(m), m[2, 1] == 3L)
    m[1, 2]
}
arr <- matrix(c(1L, 3L, 7L, 4L), 2L)
ref <- arr
ref[1, 2] <- 2L
r <- peek(cell, arr, ref, call_mode = "single", features = list(q = list(0L, 1L)))
explain(r, 2, 7, c(q = 5))
stopifnot(arr[1, 2] == 7L, ref[1, 2] == 2L)
df <- data.frame(id = c("X", "Y"), value = c(91, 4))
ref <- df
ref$value[2] <- 1
read_row <- function(df) {
    stopifnot(is.data.frame(df), identical(df$id, c("X", "Y")), df$value[1] == 91)
    df$value[2]
}
r <- peek(read_row, df, ref, call_mode = "single",
          features = list("m\u00b2" = list("value", 1L)))
explain(r, 1, 4, c("m\u00b2" = 3))
r <- peek(function(a, b = 4) a + b, list(2), list(1), call_mode = "positional")
stopifnot(r$status == "OK", r$values[["value"]] == 6, r$attributions$value == 1)
tier <- function(t) ordered(t, levels = c("A", "B"))
score_tier <- function(t) {
    stopifnot(is.ordered(t), identical(levels(t), c("A", "B")))
    as.numeric(t == "B")
}
explain(peek(score_tier, list(t = tier("B")), list(t = tier("A"))), 0, 1, c(t = 1))
leap <- as.Date("2024-02-28")
r <- peek(function(d) as.numeric(d - leap), list(d = as.Date("2024-03-01")),
          list(d = leap), domain = list(d = list(units = "days", step = 1)))
explain(r, 0, 2, c(d = 2))

# T15. Missing values keep distinct native representations.
read_flag <- function(flag, field, nan, missing_value, number) {
    stopifnot(is.null(field), is.nan(nan), identical(missing_value, NA_real_),
              is.integer(number), is.logical(flag))
    as.integer(flag)
}
x <- list(flag = TRUE, field = NULL, nan = NaN, missing_value = NA_real_, number = 1L)
ref <- x
ref$flag <- FALSE
fixed <- names(x)[-1]
explain(peek(read_flag, x, ref, fixed = fixed), 0, 1, c(flag = 1))
ref$flag <- 0L
invalid <- peek(read_flag, x, ref, fixed = fixed)
stopifnot(invalid$status == "ERROR", nrow(invalid$attributions) == 0L)

# T16. Batch rows, including two repeat checks, consume the budget.
sizes <- integer()
scalar <- function(a) stop("Unexpected scalar retry")
batch <- function(cases) {
    sizes <<- c(sizes, length(cases))
    lapply(cases, function(z) z$a + 1)
}
changes <- lapply(1:3, function(a) list(a = a))
run_batch <- function(changes, fun) {
    what_if(scalar, list(a = 0L), changes, cache = FALSE, budget = 4L, batch = fun)
}
r <- run_batch(changes[1:2], batch)
stopifnot(r$status == "OK", sum(sizes) == 4L, 2L %in% sizes, r$evaluation_stats$calls == 4L)
near(r$scenarios$value, c(2, 3))
sizes <- integer()
r <- run_batch(changes, batch)
stopifnot(r$status != "OK", "ERR_BUDGET" %in% codes(r), !3L %in% sizes, sum(sizes) <= 4L)
failed(run_batch(changes, function(cases) list()), "ERR_OUTPUT_SCHEMA")

# T17. The unique full-rank affine model has coefficients 11, 6 and 7.
row_case <- function(qty, tariff) list(qty = qty, tariff = tariff)
design <- list(train = list(row_case(2, "A"), row_case(4, "A"), row_case(2, "B"),
                            row_case(0, "B")),
               holdout = list(row_case(0, "A"), row_case(4, "B")))
domain <- list(qty = list(type = "continuous", min = 0, max = 4, scale = 2),
               tariff = list(type = "nominal", levels = c("A", "B")))
affine <- function(qty, tariff) 5 + 3 * qty + 7 * (tariff == "B")
fit <- function(fun, split) {
    local_surrogate(fun, row_case(2, "A"), design = split, domain = domain,
                    width = 1, ridge = 0)
}
r <- fit(affine, design)
stopifnot(r$status == "OK", nrow(r$attributions) == 0L)
near(r$local_surrogate$coefficient, c(11, 6, 7))
near(r$methods$lime$rmse[["value"]], 0)
near(r$methods$lime$r2[["value"]], 1)
constant <- fit(function(qty, tariff) 2, design)
stopifnot(is.na(constant$methods$lime$r2[["value"]]))
near(constant$methods$lime$rmse[["value"]], 0)
design$holdout <- design$train[1:2]
leaked <- fit(affine, design)
stopifnot(leaked$status != "OK", length(leaked$diagnostics) > 0)

# T18. Symmetric squared inputs force a zero slope and poor extrapolation.
rows <- function(xs) lapply(xs, function(a) list(a = a))
r <- local_surrogate(function(a) a * a, list(a = 0), width = 3, ridge = 0,
                     domain = list(a = list(min = -3, max = 3, scale = 1)),
                     design = list(train = rows(c(-1, 0, 1)), holdout = rows(c(-3, -2, 2, 3))))
w <- exp(-1 / 9)
near(r$local_surrogate$coefficient, c(2 * w / (1 + 2 * w), 0))
stopifnot(r$methods$lime$r2[["value"]] < 0, "WARN_LOW_FIDELITY" %in% codes(r),
          nrow(r$attributions) == 0L)

# T19. A jump is bracketed only by the two observed neighbors.
step_response <- function(x) if (x < 60) 20 else 50
r <- profile(step_response, list(x = 59), feature = "x", grid = c(58, 59, 60, 61),
             threshold_delta = 20)
near(r$profiles$value, c(20, 20, 50, 50))
stopifnot(nrow(r$jumps) == 1L, r$jumps$lower == 59, r$jumps$upper == 60, r$jumps$delta == 30)

bad <- profile(step_response, list(x = 59), feature = "x", grid = c(57, 60),
               domain = list(x = list(min = 58)))
stopifnot(bad$status == "PARTIAL", "ERR_DOMAIN" %in% codes(bad),
          is.na(bad$profiles$value[1]), bad$profiles$status[1] != "OK")

# T20. At zero only the forward difference applies.
slope <- function(x) {
    sensitivity(function(x) x * x, list(x = x), feature = "x", h = 0.5,
                domain = list(x = list(min = 0, max = 3)))$sensitivity
}
s <- slope(2)
stopifnot(nrow(s) == 1L, s$derivative == 4, s$elasticity == 2,
          s$side == "central", s$elasticity_status == "OK")
s <- slope(0)
stopifnot(nrow(s) == 1L, s$derivative == 0.5, is.na(s$elasticity),
          s$side == "forward", s$elasticity_status == "NOT_APPLICABLE")

# T21. The first of three candidates alone satisfies the goal.
changes <- list(base_x, list(qty = 15L, delivery = "express"),
                list(qty = 30L, delivery = "standard"))
r <- what_if(cost, order_x, changes, goal = function(value) value <= 135)
near(r$scenarios$value, c(120, 140, 160))
near(r$scenarios$index[r$scenarios$match], 0)

contrast <- sensitivity(cost, order_x, "delivery",
                        domain = list(delivery = list(levels = c("express", "standard"))))
stopifnot(contrast$status == "OK", all(is.na(contrast$sensitivity$derivative)))
near(contrast$sensitivity$delta[contrast$sensitivity$candidate == "standard"], -10)

# T22. Absolute values are taken before applying target weights.
score <- function(a, b) a - 2 * b
cases <- list(list(a = 2, b = 1), list(a = 4, b = 3))
r <- importance(score, cases, reference = origin, target_weights = c(1, 3))
stopifnot(r$status == "OK")
near(r$importance$value[match(c("a", "b"), r$importance$feature_id)], c(3.5, 5))
missing_case <- importance(score, cases, reference = origin, target_weights = c(1, 3),
                           constraint = function(z) z$a <= 2)
stopifnot(missing_case$status == "PARTIAL", nrow(missing_case$importance) == 0L,
          r$methods$importance$coverage == 2L,
          missing_case$methods$importance$coverage == 1L)
