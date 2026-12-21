# Plot nomological-network evidence

Every plot marks status the same way: a filled circle for no flag, an
open circle for review, a filled square for concern, and a cross where
nothing could be decided, with a legend whenever a flag is drawn. Post
hoc hypotheses are labeled as such.

## Usage

``` r
# S3 method for class 'nomo_network'
plot(x, type = c("effects", "concordance", "fit", "replication"), ...)
```

## Arguments

- x:

  A `nomo_network` object.

- type:

  Plot type: `"effects"`, `"concordance"`, `"fit"`, or `"replication"`.

- ...:

  Unused.

## Value

A `ggplot2` object.

## Examples

``` r
model <- "Agency =~ ag1 + ag2 + ag3 + ag4\nPersistence =~ pe1 + pe2 + pe3 + pe4"
h <- nomo_hypotheses("Agency -> Persistence" = positive(min = .20))
net <- nomo_network(model, data = nomo_demo_network, hypotheses = h)
p <- plot(net, type = "effects")
p <- plot(net, type = "concordance")
p <- plot(net, type = "fit")

# \donttest{
# The replication plot needs a validation sample.
s <- nomo_split(nomo_demo_network, validation_prop = 0.5, seed = 2026)
net_split <- nomo_network(model, data = s, hypotheses = h)
p <- plot(net_split, type = "replication")
# }
```
