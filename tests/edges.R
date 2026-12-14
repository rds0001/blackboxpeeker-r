library(blackboxpeeker)

has <- function(r, code) any(vapply(r$diagnostics, function(d) d$code == code, TRUE))
square <- function(a) a * a
x <- list(a = 2)
ref <- list(a = 1)

# Missing bindings are detected without forcing a default or making a call.
bad <- inspect_inputs(function(a, b) a + b, x)
stopifnot(has(bad, "ERR_AMBIGUOUS_CALL"), bad$evaluation_stats$calls == 0L)
stopifnot(inspect_inputs(function(a, b = stop("unused")) a, x)$status == "OK")
paths <- list(x = list(0L), y = list(0))
stopifnot(has(inspect_inputs(identity, 2:3, features = paths, call_mode = "single"),
              "ERR_DOMAIN"))
alias <- inspect_inputs(identity, list(a = 5), call_mode = "single",
                        features = list(named = list("a"), indexed = list(0L)))
stopifnot(has(alias, "ERR_DOMAIN"))
r <- peek(function(v) sum(v), 1:3, 0:2, call_mode = "single")
stopifnot(r$status == "OK", all(r$attributions$value == 1))

# Cache hits count separately. A constraint callback error is distinct from rejection.
w <- what_if(square, x, list(x, ref, ref))
stopifnot(w$evaluation_stats$calls == 3L, w$evaluation_stats$cache_hits == 2L)
w <- what_if(square, x, list(ref, x), constraint = function(z) z$a > 1)
stopifnot(w$status == "PARTIAL", is.na(w$scenarios$value[1L]))
stopifnot(has(peek(square, x, ref, constraint = function(z) NA), "ERR_CONSTRAINT"))
stopifnot(has(peek(square, x, ref, domain = list(a = list(type = "integer"))),
              "ERR_DOMAIN"))
r <- peek(square, x, ref, method = "both", budget = 3L)
stopifnot(r$status == "PARTIAL", r$attributions$value == 3)
r <- peek(square, x, ref, target = "value")
stopifnot(r$status == "OK", r$attributions$value == 3)

# Two identical complete paths require only two coalition evaluations.
r <- shapley(function(a, b) a * b, list(a = 2, b = 3), list(a = 0, b = 0),
             budget = 4L, cache = FALSE,
             design = list(permutations = list(c("a","b"), c("a","b"))))
stopifnot(r$status == "OK", r$evaluation_stats$calls == 4L,
          all(r$attributions$value == c(0, 6)))

# The native discrete domain yields contrasts, with insufficient independent holdout.
d <- list(a = list(values = c(1, 2, 4)))
r <- local_surrogate(square, x, domain = d)
stopifnot(r$status == "PARTIAL", r$methods$lime$holdout_status == "insufficient_holdout")
r <- sensitivity(square, x, "a", domain = d)
stopifnot(nrow(r$sensitivity) == 2L, all(is.na(r$sensitivity$derivative)))
r <- sensitivity(square, list(a = 2L), "a", h = 1L)
stopifnot(nrow(r$sensitivity) == 2L, all(r$sensitivity$delta == c(-3, 5)))

# Replay under rank deficiency, a narrow feasible region and failed random calls.
set.seed(13)
before <- .Random.seed
same <- lapply(1:4, function(i) list(a = i + 0, b = i + 0))
r <- local_surrogate(function(a, b) a + b, same[[2L]], ridge = 0,
                     design = list(train = same, holdout = list()))
stopifnot(has(r, "WARN_UNSTABLE"), has(r, "ERR_INSUFFICIENT_DESIGN"))
r <- local_surrogate(square, x, n_train = 3L, n_holdout = 2L,
                     constraint = function(z) z$a == 2)
stopifnot(has(r, "ERR_INSUFFICIENT_DESIGN"), r$evaluation_stats$rejected == 100)
r <- local_surrogate(function(a) if (a == 2) a else stop("failed"), x,
                     n_train = 4L, n_holdout = 2L)
stopifnot(has(r, "ERR_EVALUATION"), identical(before, .Random.seed))
fit <- local_surrogate(square, x, n_train = 8L, n_holdout = 4L, repeats = 2L)
stopifnot(fit$status == "OK", all(is.finite(fit$local_surrogate$sd)))
replay <- local_surrogate(square, x, design = fit$design)
stopifnot(identical(fit$local_surrogate$coefficient, replay$local_surrogate$coefficient))
invalid <- importance(function(a, k) a + k, list(list(a = 1, k = 1), list(a = 2, k = 2)),
                      reference = list(a = 0, k = 1), fixed = "k")
stopifnot(invalid$status == "ERROR", nrow(invalid$importance) == 0L)

# Optional schema fields remain named and NULL across R versions.
exported <- as_record(peek(function(a, flag) a, list(a = 2, flag = NULL),
                           list(a = 1, flag = NULL)))
stopifnot(exported$status == "OK", "origin" %in% names(exported$input_schema$flag),
          is.null(exported$input_schema$flag$origin))
