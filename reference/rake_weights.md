# Create raking weights

Computes weights so that the weighted marginal distributions of
categorical variables in `data` match known population margins. The
function uses iterative proportional fitting (raking). Use it to adjust
a sample for differences between sample and population in, for example,
age group or gender.

## Usage

``` r
rake_weights(
  data,
  targets,
  weights = NULL,
  max_iterations = 100,
  tolerance = 1e-06,
  verbose = TRUE
)
```

## Arguments

- data:

  A data frame.

- targets:

  A named list. Each element is named after a column of `data` and holds
  the population margin of that column as a named numeric vector. The
  names must match the levels of the column. Values are proportions or
  counts. They are rescaled to proportions, so they must sum to a
  positive number.

- weights:

  Optional starting weights, either a numeric vector of length
  `nrow(data)` or the name of a column in `data`. If `NULL` (default),
  all cases start with weight 1.

- max_iterations:

  Maximum number of raking cycles.

- tolerance:

  The algorithm stops when the largest absolute difference between the
  weighted and the target proportions is below this value.

- verbose:

  Toggle warnings.

## Value

A numeric vector of weights with length `nrow(data)`. The weights have
mean 1 across complete rows. A row receives `NA` if a raking variable or
its starting weight is missing.

## Details

Each cycle scales the weights within the levels of one variable so that
the weighted proportions of that variable equal the target proportions,
and then moves to the next variable. Each level with a positive target
needs at least one complete case with a positive starting weight. The
function raises an error if this condition fails. It warns if the
algorithm does not converge.

## References

Deming, W. E., & Stephan, F. F. (1940). On a least squares adjustment of
a sampled frequency table when the expected marginal totals are known.
*The Annals of Mathematical Statistics*, 11(4), 427-444.

## Examples

``` r
d <- data.frame(
  gender = c("f", "f", "f", "m", "m", "f", "m", "f"),
  age = c("young", "old", "old", "young", "old", "young", "old", "old")
)
w <- rake_weights(
  d,
  targets = list(
    gender = c(f = 0.5, m = 0.5),
    age = c(young = 0.4, old = 0.6)
  )
)
w
#> [1] 0.8689107 0.7540597 0.7540597 1.4621786 1.2689105 0.8689107 1.2689105
#> [8] 0.7540597
tapply(w, d$gender, sum) / sum(w)
#>         f         m 
#> 0.5000001 0.4999999 
tapply(w, d$age, sum) / sum(w)
#>   old young 
#>   0.6   0.4 
```
