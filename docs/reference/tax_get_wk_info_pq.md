# Retrieve information about taxa from wikipedia

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

Retrieve information about taxa from wikipedia.

## Usage

``` r
tax_get_wk_info_pq(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  add_to_phyloseq = NULL,
  col_prefix = NULL,
  overwrite = FALSE,
  verbose = TRUE,
  languages_pages = NULL,
  time_to_sleep = 0.3,
  summarize_function_length = "mean",
  summarize_function_views = "sum",
  n_days = 30,
  start_date = NULL,
  end_date = NULL,
  discard_genus_alone = identical(taxonomic_rank, "currentCanonicalSimple"),
  discard_NA = TRUE
)
```

## Arguments

- physeq:

  (optional) A phyloseq object. Either `physeq` or `taxnames` must be
  provided, but not both.

- taxnames:

  (optional) A character vector of taxonomic names.

- taxonomic_rank:

  (Character, default = "currentCanonicalSimple") The column(s) present
  in the @tax_table slot of the phyloseq object. Can be a vector of two
  columns (e.g. the c("Genus", "Species")).

- add_to_phyloseq:

  (logical, default TRUE when physeq is provided, FALSE when taxnames is
  provided) If TRUE, a new phyloseq object is returned with new columns
  in the tax_table. Automatically set to TRUE when a phyloseq object is
  provided and FALSE when taxnames is provided. Cannot be TRUE if
  `taxnames` is provided.

- col_prefix:

  A character string to be added as a prefix to the new columns names
  added to the tax_table slot of the phyloseq object (default: NULL).

- overwrite:

  (logical, default `FALSE`) What to do when a new column already exists
  in the `tax_table`, for instance when the function is run a second
  time on its own result. If `FALSE`, the function stops; if `TRUE`, the
  existing columns are replaced. A `col_prefix` adds the new columns
  under other names instead.

- verbose:

  (logical, default TRUE) If TRUE, prompt some messages.

- languages_pages:

  (Character vector or NULL, default NULL) If not NULL, only the
  languages present in this vector will be queried. The language codes
  are the two- or three-letter codes defined by ISO 639-1. For example,
  c("en", "fr", "de") will query only the English, French and German
  Wikipedia pages. If NULL (default), all languages will be queried. See
  https://en.wikipedia.org/wiki/List_of_Wikipedias for the list of
  language codes. Note that some taxa may not have pages in the
  specified languages. In this case, the function will return NA for
  these taxa.

- time_to_sleep:

  (numeric, default 0.3) Time to sleep between two calls to wikipedia
  API.

- summarize_function_length:

  A function to summarize the page length across languages. Default is
  "mean".

- summarize_function_views:

  A function to summarize the page views across languages. Default is
  "sum".

- n_days:

  (numeric, default 30) Number of days to consider for the page views.

- start_date:

  The start date for the page views. If NULL (default), the start date
  is set to 'n_days' before the end date. Passed to
  [`tax_get_wk_pages_info()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_pages_info.md).

- end_date:

  The end date for the page views. If NULL (default), the end date is
  set to yesterday's date. Passed to
  [`tax_get_wk_pages_info()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_pages_info.md).

- discard_genus_alone:

  (logical, default `TRUE` when
  `taxonomic_rank == "currentCanonicalSimple"`). Passed to
  [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md).

- discard_NA:

  (logical, default `TRUE`). Passed to
  [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md).

## Value

Either a tibble (if add_to_phyloseq = FALSE) or a new phyloseq object,
if add_to_phyloseq = TRUE, with new column(s) in the tax_table. The
tibble contains the following columns:

- `lang`: Number of languages in which the taxon has a wikipedia page

- `page_length`: Mean length of the wikipedia pages (in characters)

- `page_views`: Total number of page views over the last 'n_days' days
  (`NA` when a page-view request fails, e.g. when the API throttles it)

- `taxon_id`: Wikidata taxon identifier (e.g. "Q10723171" for Stereum
  ostrea)

- `taxa_name`: Taxonomic name used to query wikipedia

## Details

This is a very brut/raw approach of the notion of cultural keystone
species (see Mattalia et al. 2025, https://doi.org/10.1002/pan3.10653
for a review of the concept). Taxa with only genus name are discarded.

## See also

[`tax_get_wk_lang()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_lang.md),
[`tax_get_wk_pages_info()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_pages_info.md),
[`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md)

## Examples

``` r
if (FALSE) { # \dontrun{
data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini, data_sources = 210)

wk_info <- tax_get_wk_info_pq(subset_taxa_pq(
  data_fungi_mini_cleanNames,
  taxa_sums(data_fungi_mini_cleanNames@otu_table) > 20000
))

data_fungi_mini_cleanNames_wk_info <-
  tax_get_wk_info_pq(data_fungi_mini_cleanNames)

subset_taxa(data_fungi_mini_cleanNames_wk_info, !is.na(page_views)) |>
  tax_table() |>
  as.data.frame() |>
  distinct(currentCanonicalSimple, .keep_all = TRUE) |>
  ggplot(
    aes(
      x = log10(as.numeric(page_views) + 1),
      y = forcats::fct_reorder(currentCanonicalSimple, as.numeric(page_views)),
      col = Order
    )
  ) +
  geom_segment(aes(
    x = 0, xend = log10(as.numeric(page_views) + 1),
    y = currentCanonicalSimple, yend = currentCanonicalSimple
  ), linewidth = 0.4) +
  geom_point(aes(size = as.numeric(page_length)), shape = 15) +
  geom_text(aes(label = lang), size = 2, color = "black") +
  xlab("Page views log-10 transformed. Number denoted the number of language in #' wikipedia.
      Shape size is proportional to mean page lenght in wikipedia.") +
  ylab("")
} # }
```
