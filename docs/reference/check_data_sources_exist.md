# Stop when a GNA data source id does not exist

The GNA Verifier ignores an unknown data source id and answers that no
name matches. The list of data sources is a network call (cached once
per session): when it cannot be fetched, the check is skipped.

## Usage

``` r
check_data_sources_exist(data_sources, call = parent.frame())
```

## Arguments

- data_sources:

  (integer/character) The GNA data source id(s) passed to
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md).

- call:

  Environment used in the error message.

## Value

Invisibly `NULL`, called for its error.

## Author

Adrien Taudiere
