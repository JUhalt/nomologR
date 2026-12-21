# Plot power by sample size

Plot power by sample size

## Usage

``` r
# S3 method for class 'nomo_power'
plot(x, type = c("power"), ...)
```

## Arguments

- x:

  A `nomo_power` object from
  [`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md)
  or
  [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md).

- type:

  Plot type. `"power"`, the only one, draws power against the sample
  size.

- ...:

  Unused.

## Value

A `ggplot2` object. For
[`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md),
the power curve of the RMSEA test from 10 cases upwards, with a dashed
line at the target power, a dotted line at the smallest N that reaches
it, and the sample sizes the object holds marked on the curve. For
[`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md),
one panel per parameter in `focus`, with a dashed line at power .80; an
N at which the references of Muthén and Muthén (2002) are not all met is
drawn with the review shape.

## Examples

``` r
model <- nomo_model(list(A = paste0("a", 1:4), B = paste0("b", 1:4)))
p <- plot(nomo_power_rmsea(model), type = "power")
#> lavaan NOTE:  
#>    The sample_cov argument appears to be a correlation matrix (all variances 
#>    are 1), but the correlation= argument was not specified. If the intention 
#>    is to analyze a correlation matrix, use correlation = TRUE. To analyze it 
#>    as a covariance matrix (and to remove this note), set correlation = FALSE 
#>    explicitly.

# \donttest{
population <- "
  A =~ 0.7*a1 + 0.7*a2 + 0.6*a3 + 0.5*a4
  B =~ 0.7*b1 + 0.6*b2 + 0.6*b3 + 0.5*b4
  A ~~ 0.3*B
"
# Two replications per N only show the plot; estimating power takes
# hundreds (see ?nomo_power_simulate).
quick <- nomo_power_simulate(population, n = c(100, 200), reps = 2,
                             focus = "A~~B", seed = 2026)
p <- plot(quick, type = "power")
# }
```
