# A Bayesian CFA beside maximum likelihood

`nomo_bayes_cfa()` refits a confirmatory factor model with `blavaan`
(Merkle et al., 2021) under three sets of priors and shows the posterior
estimates beside the maximum likelihood (ML) estimates, with the
diagnostics that say whether the sampling can be trusted. Given
[`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md),
it also gives the posterior probability that each predicted factor
correlation lies in its region.

## Usage

``` r
nomo_bayes_cfa(
  fit,
  hypotheses = NULL,
  chains = 3L,
  burnin = 1000L,
  sample = 1000L,
  seed = NULL,
  ppp = FALSE,
  cores = getOption("mc.cores", 1L)
)
```

## Arguments

- fit:

  A
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  object, or a `lavaan` fit.

- hypotheses:

  Optional
  [`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md)
  object. Associations between two factors of the model are evaluated.

- chains:

  Chains per prior set, at least 3 (Kruschke, 2021).

- burnin, sample:

  Warm-up and kept draws per chain, each at least 100.

- seed:

  Optional integer seed, passed to Stan, for a reproducible result. The
  session's random-number state is restored afterwards.

- ppp:

  Compute the posterior predictive p-value? Default `FALSE`, because it
  takes much longer than the fit.

- cores:

  Chains run at once. Default `getOption("mc.cores", 1L)`.

## Value

A `nomo_bayes_cfa` object. The fields to read are:

- `estimates`: one row per standardized loading and factor correlation
  and per estimate: `"ML"`, then each prior set. Every row names its
  parameter (`lhs`, `op`, `rhs`, `kind`, and `fixed`, whether the model
  fixes it). `estimate` is the ML estimate or the posterior median, with
  `lower` and `upper` the 95% confidence or equal-tailed credible
  interval.

- `sensitivity`: each parameter's posterior median under each prior set,
  `shift`, the range of the medians across the sets that converged
  (missing when fewer than two did), and `flagged` when it is over .10.

- `diagnostics`: for each prior set, the largest R-hat, the smallest
  effective sample size, the divergent transitions, `converged`, the
  seconds the fit took, and the posterior predictive p-value with `ppp`.

- `priors`: each prior of each set, with its reason.

- `hypotheses`: with `hypotheses`, one row per hypothesis: its region,
  the ML estimate and interval, and the posterior probability of the
  region under each prior set, or why it was not evaluated.

`n`, `chains`, `burnin`, `sample`, `seed` (`NA` without one),
`versions`, and `decision_log` record how the result was made.
[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
returns each table; its default `type` is `"estimates"`.
[`print()`](https://rdrr.io/r/base/print.html) shows the estimates,
diagnostics, and probabilities;
[`summary()`](https://rdrr.io/r/base/summary.html) adds the intervals
and the priors. The other fields may change between releases and are not
part of the stable interface (see
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)).

## Details

**Experimental.** This function is experimental. Its arguments and
output may change during 1.x without a deprecation period. Any change
will be described in NEWS; see the package help page,
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md),
for the stability policy.

**Why three sets of priors.** No default prior is best for every model
and sample, and in small samples the choice changes the estimates (van
Erp et al., 2018). Every run therefore uses three sets and shows how far
each standardized loading and factor correlation moves between them; a
change of more than .10 is flagged. The sets are:

- *default*: `blavaan`'s own priors. Loadings normal(0, 10), residual
  standard deviations gamma(1, .5), and factor correlations beta(1, 1)
  on the interval from -1 to 1.

- *wider*: ten times the default spread, loadings normal(0, 100) and
  residual standard deviations gamma(1, .05). This is as near as
  `blavaan` allows to the vague priors van Erp et al. compared.

- *narrower*: scaled to the items. With `s` the largest item standard
  deviation, loadings normal(0, `s`) and residual standard deviations
  gamma(1, 1/`s`), and factor correlations beta(2, 2), which keeps them
  away from -1 and 1. With factor variances of 1 no loading can exceed
  its item's standard deviation, so this prior still covers every
  admissible loading. It uses the item standard deviations, not the
  estimates.

Normal priors are given by their standard deviation, as `blavaan` takes
them.

**The model refitted.** The model is refitted with every factor variance
fixed at 1. A fit that set a factor's scale another way, with one fixed
loading, is refitted with that loading free, which gives the same
standardized solution. Loadings and factor covariances fixed at 0, as
`orthogonal = TRUE` fixes them, are kept. A model the refit could not
carry is refused with the reason: one with parameter labels or
constraints, with a factor covariance fixed at another value, or with a
factor whose scale is set more than once, for example by two fixed
loadings.

**Convergence.** Each set runs `chains` chains. A fit with any R-hat
above 1.05 or any divergent transition is marked as not converged, and
its estimates are not used for the flags or the probabilities. Intervals
are 95% equal-tailed intervals of the posterior.

**Hypotheses.** For each association between two factors of the model,
`A <-> B` on the standardized scale, the share of posterior draws inside
the predicted region is the posterior probability of the region under
each prior set. It is shown beside the ML estimate and its confidence
interval, and never replaces them. No probability is called high enough:
state the one you require before seeing the results (Kruschke, 2021).
Directed paths need the structural model of
[`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
and are not evaluated here, and a
[`negligible()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md)
prediction without a region has no probability.

**Posterior predictive p-value.** With `ppp = TRUE` each fit also gives
the posterior predictive p-value, which can take several minutes. It
does not behave like a p-value, and no cutoff for it has a theoretical
basis (Muthén & Asparouhov, 2012).

**Sample size.** At N = 75 and above, van Erp et al. (2018) found ML as
good as or better than every Bayesian estimate in their model, so close
agreement between the two is expected there and is not added evidence.

**What it covers.** Models for continuous items in one group with
complete data, in which every observed variable is an item of a factor.
Other models are refused with the reason. `blavaan` and `rstan` must be
installed, with lavaan 0.7-1 or later.

A progress bar counts the prior sets.
`options(nomologR.progress = FALSE)` turns bars off; **Progress bars**
in
[nomologR-package](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
says when a bar is shown.

## References

Depaoli, S., & van de Schoot, R. (2017). Improving transparency and
replication in Bayesian statistics: The WAMBS-Checklist. *Psychological
Methods, 22*(2), 240-261.
[doi:10.1037/met0000065](https://doi.org/10.1037/met0000065)

Kruschke, J. K. (2021). Bayesian analysis reporting guidelines. *Nature
Human Behaviour, 5*(10), 1282-1291.
[doi:10.1038/s41562-021-01177-7](https://doi.org/10.1038/s41562-021-01177-7)

Merkle, E. C., Fitzsimmons, E., Uanhoro, J., & Goodrich, B. (2021).
Efficient Bayesian structural equation modeling in Stan. *Journal of
Statistical Software, 100*(6), 1-22.
[doi:10.18637/jss.v100.i06](https://doi.org/10.18637/jss.v100.i06)

Muthén, B., & Asparouhov, T. (2012). Bayesian structural equation
modeling: A more flexible representation of substantive theory.
*Psychological Methods, 17*(3), 313-335.
[doi:10.1037/a0026802](https://doi.org/10.1037/a0026802)

van Erp, S., Mulder, J., & Oberski, D. L. (2018). Prior sensitivity
analysis in default Bayesian structural equation modeling.
*Psychological Methods, 23*(2), 363-388.
[doi:10.1037/met0000162](https://doi.org/10.1037/met0000162)

## See also

[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
for the ML fit;
[`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md)
for the regions.

Other confirmatory measurement model:
[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
[`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md),
[`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md),
[`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md),
[`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md),
[`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md),
[`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md),
[`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md),
[`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md),
[`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)

## Examples

``` r
# \donttest{
if (requireNamespace("blavaan", quietly = TRUE)) {
  model <- nomo_model(list(A = paste0("a", 1:4), B = paste0("b", 1:4)))
  fit <- nomo_cfa(model, nomo_demo_continuous)
  h <- nomo_hypotheses("A <-> B" = positive(min = .30))
  # Few draws keep the example short; use the defaults for results you report.
  bayes <- nomo_bayes_cfa(fit, hypotheses = h, burnin = 200, sample = 200,
                          seed = 2026)
  bayes
}
#> <nomo_bayes_cfa> Bayesian CFA beside maximum likelihood
#> Merkle et al. (2021).
#> N: 473 | Chains: 3 | Draws per chain: 200 after 200 warm-up | Seed: 2026
#> 
#> Convergence
#>   Priors    Largest R-hat  Smallest ESS  Divergent  Converged
#>   Default           1.004           380          0  yes
#>   Wider             1.001           575          0  yes
#>   Narrower          1.007           467          0  yes
#> 
#> Standardized estimates
#>   Parameter    ML  Default  Wider  Narrower
#>   A=~a1      0.78     0.78   0.78      0.78
#>   A=~a2      0.73     0.74   0.74      0.73
#>   A=~a3      0.68     0.68   0.68      0.68
#>   A=~a4      0.75     0.75   0.75      0.75
#>   B=~b1      0.79     0.80   0.80      0.79
#>   B=~b2      0.70     0.70   0.70      0.70
#>   B=~b3      0.76     0.76   0.76      0.75
#>   B=~b4      0.62     0.62   0.63      0.62
#>   A~~B       0.45     0.44   0.45      0.44
#>   Posterior medians under each prior set. No estimate moves by more than .10
#>   between prior sets.
#> 
#> Posterior probability of each predicted region
#>   ID  Relation  Region  ML [95% CI]     Default  Wider  Narrower
#>   H1  A <-> B   >= .30  .45 [.35, .54]    > .99  > .99     > .99
#> 
#> The priors change what the estimates are; compare them before reporting one. A
#> posterior probability is not a test, and the probability you require is yours
#> to state in advance.
#> 
#> See summary(x) for the intervals and the priors and nomo_table(x, "priors")
#> for every prior and its reason.
# }
```
