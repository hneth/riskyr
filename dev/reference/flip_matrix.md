# Rearrange a 2x2 matrix by transposing or swapping rows/columns.

`flip_matrix` rearranges a 2x2 matrix (or table) `mx` by (optionally)
transposing its dimensions and/or swapping (i.e., reversing the order
of) its rows and/or its columns.

## Usage

``` r
flip_matrix(mx, transpose = FALSE, swap_rows = FALSE, swap_cols = FALSE)
```

## Arguments

- mx:

  A 2x2 matrix or table.

- transpose:

  Boolean: Transpose `mx` (i.e., swap its rows and columns)? Default:
  `transpose = FALSE`.

- swap_rows:

  Boolean: Swap (reverse the order of) the 2 rows of `mx`? Default:
  `swap_rows = FALSE`.

- swap_cols:

  Boolean: Swap (reverse the order of) the 2 columns of `mx`? Default:
  `swap_cols = FALSE`.

## Value

A rearranged 2x2 matrix or table (preserving dimension names).

## Details

`flip_matrix` is a helper for getting a 2x2 contingency table into the
layout expected by
[`riskyr`](https://hneth.github.io/riskyr/dev/reference/riskyr.md) when
creating a scenario from a matrix: columns as condition (with the `TRUE`
condition on the left) and rows as decision (with the positive decision
on top).

Operations are applied in the following order: `transpose`, then
`swap_rows`, then `swap_cols`.

## See also

[`is_matrix`](https://hneth.github.io/riskyr/dev/reference/is_matrix.md)
verifies a 2x2 matrix;
[`riskyr`](https://hneth.github.io/riskyr/dev/reference/riskyr.md)
creates a riskyr scenario (e.g., from a 2x2 matrix).

Other utility functions:
[`as_pb()`](https://hneth.github.io/riskyr/dev/reference/as_pb.md),
[`as_pc()`](https://hneth.github.io/riskyr/dev/reference/as_pc.md),
[`plot.box()`](https://hneth.github.io/riskyr/dev/reference/plot.box.md),
[`print.box()`](https://hneth.github.io/riskyr/dev/reference/print.box.md)

## Examples

``` r
mx <- as.table(matrix(1:4, nrow = 2, byrow = FALSE,  # column-wise
                      dimnames = list(dec = c("pos", "neg"),
                                      cond = c("true", "false"))))
flip_matrix(mx, transpose = TRUE)  # swap dimensions (x / y)
#>        dec
#> cond    pos neg
#>   true    1   2
#>   false   3   4
flip_matrix(mx, swap_rows = TRUE)  # swap rows  (horizontal)
#>      cond
#> dec   true false
#>   neg    2     4
#>   pos    1     3
flip_matrix(mx, swap_cols = TRUE)  # swap columns (vertical)
#>      cond
#> dec   false true
#>   pos     3    1
#>   neg     4    2
```
