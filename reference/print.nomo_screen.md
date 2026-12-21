# Print a nomo_screen object

[`print()`](https://rdrr.io/r/base/print.html) shows the counts of cases
and items by data condition, how many items are flagged, how many items
entered the correlation diagnostics, and how many decision-log entries
are flagged, followed by any suggestion to declare scales, any review of
the item selection, and any values that look like missing-value codes;
[`summary.nomo_screen()`](https://juhalt.github.io/nomologR/reference/summary.nomo_screen.md)
shows each item's review. The item flags count items, as the summary
does, and the flagged entries count decision-log rows.

## Usage

``` r
# S3 method for class 'nomo_screen'
print(x, digits = NULL, ...)
```

## Arguments

- x:

  A `nomo_screen` object.

- digits:

  Changes nothing here: [`print()`](https://rdrr.io/r/base/print.html)
  shows counts, and a value given is answered with a message.
  [`summary.nomo_screen()`](https://juhalt.github.io/nomologR/reference/summary.nomo_screen.md)
  shows each item's statistics. See
  [printing](https://juhalt.github.io/nomologR/reference/printing.md).

- ...:

  Additional arguments, currently ignored.

## Value

`x`, invisibly.
