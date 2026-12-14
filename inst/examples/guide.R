library(blackboxpeeker)

cost <- function(qty, delivery) {
  100 + 2 * qty + if (delivery == "express") 10 else 0
}
x <- list(qty = 20L, delivery = "express")
ref <- list(qty = 10L, delivery = "standard")
space <- list(qty = list(type = "integer", min = 1L, max = 50L),
              delivery = list(levels = c("standard", "express")))

# E05. One portfolio argument, three selected fields. Paths start at zero.
portfolio <- function(amount, rate, fee) {
  list(loan = list(amount = amount, id = "L1"), rates = matrix(c(1, rate), 1),
       fees = data.frame(charge = c(fee, 4)))
}
invoice <- function(record) {
  stopifnot(record$loan$id == "L1")
  record$loan$amount * record$rates[1, 2] + record$fees$charge[1]
}
fields <- list(principal = list("loan", "amount"), rate = list("rates", 0L, 1L),
               fee = list("fees", "charge", 0L))
bill <- peek(invoice, portfolio(100, 2, 3), portfolio(60, 1, 1),
             call_mode = "single", features = fields)
stopifnot(bill$status == "OK", bill$values[["value"]] == 203,
          sum(as_table(bill)$value) == 142)
pos <- peek(function(a, b) a - b, list(5, 2), list(1, 1), call_mode = "positional")
stopifnot(pos$values[["value"]] == 3)

# An adapter returns a rebuilt copy of a custom object.
box <- function(size) structure(list(size = size), class = "box")
adapter <- list(get = function(obj, path) obj[[path[[1L]]]],
                set = function(obj, path, value) {
                  obj[[path[[1L]]]] <- value
                  obj
                })
b <- peek(function(b) b$size, box(3), box(1), call_mode = "single",
          features = list(size = list("size")), adapter = adapter)
stopifnot(b$attributions$value == 2)

# E06. Both targets use the same evaluation series.
order_info <- function(qty, delivery) {
  list(total = cost(qty, delivery), accepted = qty <= 15L)
}
both <- peek(order_info, x, ref, target = c("total", "accepted"))
stopifnot(all(both$values == c(150, 0)), both$evaluation_stats$calls == 5)
decision <- peek(function(qty) if (qty <= 15L) "yes" else "no",
                 list(qty = 20L), list(qty = 10L), target = "yes")
stopifnot(decision$attributions$value == -1) # Change in class indicator.
calc <- function(a) structure(list(curve = c(a, a*a)), class = "CalcResult")
curve <- peek(calc, list(a = 3), list(a = 2), target = function(out) out$curve[2])
stopifnot(curve$values[["value"]] == 9)

# E07. Direct changes, candidate matches, profiles and sensitivity.
choices <- list(list(delivery = "standard"), list(qty = 10L), list(qty = 30L))
w <- what_if(cost, x, choices, domain = space, goal = function(y) y <= 135)
stopifnot(w$scenarios$delta[1] == -10, w$scenarios$index[w$scenarios$match] == 1)
num <- blackboxpeeker::profile(cost, x, "qty", c(10L, 15L, 20L), domain = space)
cat_profile <- blackboxpeeker::profile(cost, x, "delivery",
                                      c("standard", "express"), domain = space)
stopifnot(nrow(num$profiles) == 3, nrow(cat_profile$profiles) == 2)
jump <- blackboxpeeker::profile(function(a) if (a < 60) 20 else 50,
                                list(a = 59), "a", 58:61, threshold_delta = 20)
stopifnot(jump$jumps$delta == 30)
s <- sensitivity(function(a) a*a, list(a = 2), "a", h = 0.5)
stopifnot(s$sensitivity$derivative == 4, s$sensitivity$elasticity == 2)
product <- function(a, b) a*b
zero <- list(a = 0, b = 0)
point <- list(a = 2, b = 3)
joint <- interactions(product, zero, point)
stopifnot(joint$interactions$value == 6)
cases <- list(x, list(qty = 15L, delivery = "standard"))
imp <- importance(cost, cases, ref, target_weights = c(1, 3))
stopifnot(sum(imp$importance$value) == 15)
result <- peek(cost, x, ref)
cat(summary(result), "\n")
print(as_table(result))
stopifnot(as_record(result)$status == "OK")
# A null device keeps the example file-free. Omit these device calls to view.
grDevices::pdf(NULL)
plot(result)
plot(num, "profiles")
plot(cat_profile, "profiles")
grDevices::dev.off()

# E08. Diagnose failures before using any numbers.
has_code <- function(run, code) {
  any(vapply(run$diagnostics, function(d) identical(d$code, code), logical(1)))
}
unstable <- local({
  count <- 0L
  function(a) {
    count <<- count + 1L
    count
  }
})
stopifnot(has_code(peek(unstable, list(a = 1)), "ERR_NONDETERMINISTIC"))
# Use a repeatable function and declare levels for local sampling.
stopifnot(has_code(inspect_inputs(cost, x), "WARN_UNKNOWN_LEVELS"),
          !has_code(inspect_inputs(cost, x, domain = space), "WARN_UNKNOWN_LEVELS"),
          has_code(shapley(cost, x, ref, budget = 2, mode = "exact"), "ERR_BUDGET"),
          shapley(cost, x, ref, budget = 5, mode = "exact")$status == "OK")
mixed <- function(a) list(amount = a, label = "regular")
stopifnot(has_code(peek(mixed, list(a = 2), list(a = 1)), "ERR_OUTPUT_TARGET"),
          peek(mixed, list(a = 2), list(a = 1), target = "amount")$status == "OK")

# The Python guide uses these exact orders and local design.
paths <- list(permutations = list(c("a", "b"), c("b", "a")))
p <- shapley(product, point, zero, mode = "permutation", design = paths)
stopifnot(all(p$attributions$value == c(3, 3)))
rows <- function(a) lapply(a, function(v) list(a = v))
split_cases <- list(train = rows(c(0, 1, 2)), holdout = rows(c(0.5, 1.5)))
fit <- local_surrogate(function(a) 2*a + 1, list(a = 1), ridge = 0,
                       design = split_cases,
                       domain = list(a = list(scale = 1, min = 0, max = 2)))
stopifnot(abs(fit$methods$lime$r2[["value"]] - 1) < 1e-10)
