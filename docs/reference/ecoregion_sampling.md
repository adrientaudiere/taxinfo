# Saturation early-stop machinery for ecoregion profiling

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

Internal helpers behind the `saturation` parameter of
[`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md),
[`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md)
and
[`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md).
Occurrences are fetched from GBIF in batches and, after each batch, the
points are mapped to WWF/TNC ecoregions. As soon as a taxon's *ecoregion
set* stops growing for `patience` consecutive batches (and at least
`min_points` points were fetched), fetching stops: the ecoregion profile
of the taxon has stabilised, so the remaining GBIF records add no
information for these functions and are not downloaded.

The stopping rule is a pure state machine
([`ecoregion_saturation_step()`](https://adrientaudiere.github.io/taxinfo/reference/ecoregion_saturation_step.md))
over sets of grouping keys; the paging loop
([`ecoregion_saturation_fetch()`](https://adrientaudiere.github.io/taxinfo/reference/ecoregion_saturation_fetch.md))
accepts injected `fetch_page` / `key_fun` / `gbif_taxa` arguments so
that both layers can be tested without network access or the ecoregion
shapefile.
