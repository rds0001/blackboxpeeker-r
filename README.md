# blackboxpeeker

[![R package checks](https://github.com/rds0001/blackboxpeeker-r/actions/workflows/check.yml/badge.svg?branch=main)](https://github.com/rds0001/blackboxpeeker-r/actions/workflows/check.yml)

**Why did today's quote go up by 30?** Give `peek` the pricing function and two calls. It can attribute 20 to the larger order and 10 to faster delivery. With only one call, it can instead explore how the price behaves nearby.

blackboxpeeker is a type-aware, model-agnostic function explainer for reproducible calculations, business rules and prediction functions. It inspects arguments, builds valid comparisons and reports what it evaluated. No training data, fitted model or manual dummy coding is required.

| Question | Function | What to read |
| --- | --- | --- |
| What can vary? | `inspect_inputs` | Types, paths, levels and where the information came from |
| What explains a difference? | `peek`, `shapley` | Signed Shapley values relative to a reference or weighted background |
| What approximates the function nearby? | `local_surrogate` | LIME-style linear coefficients, coverage and held-out accuracy |
| Which of my scenarios meets a goal? | `what_if` | Actual outputs, changes and predicate matches |
| Where does the response change? | `profile`, `sensitivity` | Tested values, observed jump brackets, slopes, elasticity or category contrasts |
| Does changing two inputs together matter? | `interactions` | Four-call finite contrast at specified alternatives |
| Which inputs contributed most across my cases? | `importance` | Weighted mean absolute Shapley values per output |

## Install the R package

From a local source checkout, run `R CMD INSTALL .` with R 4.1 or later. The package uses base R, stats and graphics. Local checks used R 4.1.2 on Linux.

## Explain a change

```r
library(blackboxpeeker)
cost <- function(qty, delivery) {
  100 + 2 * qty + if (delivery == "express") 10 else 0
}
x <- list(qty = 20L, delivery = "express")
ref <- list(qty = 10L, delivery = "standard")
r <- peek(cost, x = x, reference = ref)
print(r)
as_table(r)
```

The baseline is **120**, the quote is **150**, and the contributions sum to the full difference. Quantity adds `2 × (20 − 10) = 20`. Express delivery adds 10. The residual is zero. The two delivery labels come from the supplied calls.

## Start with one call

Without a reference, `peek` fits a local surrogate if it can find enough distinct inputs.

```r
local <- peek(function(x) x*x, x = list(x = 3.0))
local$values
local$methods$lime
```

The square is 9 at 3. Here the local scale is a heuristic 10% of the input magnitude. Check the holdout error before using the fitted slope. At zero, give a scale or bounds. A single category label supplies no alternatives.

## Compare with several calls

Use complete calls from a relevant comparison set. The following three orders have equal weight.

```r
background <- data.frame(qty = c(5L, 15L, 10L),
                         delivery = c("standard", "express", "standard"))
empirical <- peek(cost, x, background = background)
print(empirical)

# Declared factor levels survive the calls.
shipping <- function(delivery) {
  stopifnot(is.factor(delivery))
  if (delivery == "express") 10 else 0
}
labels <- c("standard", "express")
fees <- peek(shipping, list(delivery = factor("express", levels = labels)),
             list(delivery = factor("standard", levels = labels)))
stopifnot(fees$attributions$value == 10)
```

The baseline is 370/3. Quantity contributes 20 and delivery contributes 20/3. Supply `weights` to change the empirical distribution. A coalition takes all its missing fields from the same background row. Inserting the other fields from the current call can break dependencies.

## Make the domain explicit

Fit a local model within allowed quantities and labels. Then examine a rule that limits express orders to ten units.

```r
space <- list(qty = list(type = "integer", min = 1L, max = 50L),
              delivery = list(type = "nominal", levels = c("standard", "express")))
fit <- peek(cost, x, domain = space, method = "lime", seed = 7L)
fit$methods$lime

allowed <- function(z) z$delivery != "express" || z$qty <= 10L
small <- list(qty = 10L, delivery = "express")
large <- list(qty = 20L, delivery = "standard")
blocked <- peek(cost, small, large, constraint = allowed)
blocked$diagnostics
grouped <- peek(cost, small, large, constraint = allowed,
                groups = list(order = c("qty", "delivery")))
as_table(grouped)
```

The separate swaps would include a forbidden order of 20 express units. The first explanation reports `ERR_INVALID_COALITION`. Moving both fields together yields a single contribution of −10 for the order. The group changes the question and prevents attributing separate amounts to its members.

## How to read an explanation

- **Attribution.** Automatic Shapley mode enumerates up to eight features or disjoint groups when the budget permits. Larger games use complete random permutations. A sampled result can have a zero additivity residual. Only independent random paths support the reported standard errors. The comparison is marginal, with no conditional distribution inferred.
- **Local fit.** Numeric inputs are centered and scaled. Categorical and ordered alternatives use contrasts against the current level. Distance weights favor nearby calls. Check rank, effective sample size, holdout RMSE and R². A small finite domain can leave no independent validation cases. A coefficient describes the local fit, while a Shapley value allocates a baseline difference.
- **Direct tests.** A profile holds other fields fixed. A jump bracket covers two tested neighbors. A pair contrast describes just the chosen changes. A goal filters supplied candidates. These results cannot establish causation, find an unrestricted optimum or guarantee behavior outside the tested cases.

## Inputs, outputs and safeguards

Use a named list, positional arguments or a whole object with `call_mode = "single"`. Select nested fields, matrix and data frame cells with zero-based paths or supply a custom adapter. Inputs can be double, integer, logical, character, factor, ordered, discrete numeric, temporal with declared steps and units, or fixed. Unselected fields keep their values from `x`.

Use `target` for a field, several named outputs, a class label or an output selector. Each call supplies all selected fields together. Boolean and class indicators take values zero and one. They carry no probability interpretation.

Use trusted functions and callbacks that can run repeatedly without mutating inputs or external state. Code runs in your session. Two original evaluations check repeatability by default. This check can miss hidden state. The default budget of 1,024 cases includes checks, failures and explicit batch rows. Eligible calls are cached within a run. A time limit is checked between calls.

Inspect `status`, `diagnostics`, `assumptions` and `evaluation_stats` before reading a table. `PARTIAL` means some evidence is usable with limitations. `ERROR` means the requested explanation failed. Share explicit permutation orders or separate training and holdout calls for replay. A seed alone cannot synchronize R and Python.

## Examples and help

Open `?blackboxpeeker::peek` for options and `?blackboxpeeker::as_table` for results. Use `plot(r)` for contributions and `plot(p, "profiles")` for a profile result. To run examples of portfolio inputs, adapters, multiple targets, direct analyses, graphics, failures and replay, use `source(system.file("examples", "guide.R", package = "blackboxpeeker"))`. Use `blackboxpeeker::profile` to distinguish it from the generic in stats.

## Methods and citation

The native implementations draw on [Lundberg and Lee (2017)](https://arxiv.org/abs/1705.07874) for Shapley explanations and [Ribeiro, Singh and Guestrin (2016)](https://arxiv.org/abs/1602.04938) for local surrogates. They use neither the SHAP nor LIME software packages.

Cite RiskDataScience GmbH (2026), *blackboxpeeker 0.1.0 for R*. Apache License 2.0. Maintained by Dr. Dimitrios Geromichalos. Report issues to <riskdatascience@web.de> with a small synthetic example and the package version.

[Examples](https://github.com/rds0001/blackboxpeeker-r/blob/main/inst/examples/guide.R) · [API reference](https://github.com/rds0001/blackboxpeeker-r/tree/main/man) · [Issues](https://github.com/rds0001/blackboxpeeker-r/issues) · [License](https://github.com/rds0001/blackboxpeeker-r/blob/main/LICENSE) · [Python package](https://github.com/rds0001/blackboxpeeker-python)
