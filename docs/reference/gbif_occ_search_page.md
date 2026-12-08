# Default \`fetch_page\`: one \`occ_search\` page for a single taxon key

Default \`fetch_page\`: one \`occ_search\` page for a single taxon key

## Usage

``` r
gbif_occ_search_page(
  taxon_key,
  limit,
  start,
  time_to_sleep = 0.3,
  country = NULL,
  geometry = NULL,
  cols = c("decimalLongitude", "decimalLatitude", "countryCode", "year", "gbifID")
)
```

## Arguments

- taxon_key:

  A GBIF usage key.

- limit:

  (numeric) Page size.

- start:

  (numeric) Offset of the first record of the page.

- time_to_sleep:

  (numeric) Seconds to sleep before the call (GBIF rate-limiting
  courtesy delay).

- country:

  (character or \`NULL\`) ISO 3166-1 alpha-2 country codes used as a
  server-side filter.

- geometry:

  (character or \`NULL\`) WKT polygon used as a server-side spatial
  filter.

- cols:

  (character) Occurrence columns to keep, when available.

## Value

A tibble with \`decimalLongitude\`, \`decimalLatitude\` and, when
available, \`countryCode\`, \`year\` and \`gbifID\`.

## Author

Adrien Taudiere
