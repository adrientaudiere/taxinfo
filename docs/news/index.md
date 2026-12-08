# Changelog

## taxinfo 0.5.0 (Development version)

### Breaking changes

- Functions that add columns to the `tax_table`
  ([`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md),
  [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md),
  [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md),
  [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md),
  [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md),
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
  [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md),
  [`tax_faprotax_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_faprotax_pq.md),
  [`tax_metatraits_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_metatraits_pq.md),
  [`tax_spores_size_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_spores_size_pq.md),
  [`tax_spores_volume_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_spores_volume_pq.md),
  [`tax_funendo_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_funendo_pq.md),
  [`tax_bactotraits_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_bactotraits_pq.md),
  [`tax_bioshifts_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_bioshifts_pq.md),
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md),
  [`tax_retroblast_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_retroblast_pq.md),
  [`fungal_traits_guilds()`](https://adrientaudiere.github.io/taxinfo/reference/fungal_traits_guilds.md)
  and
  [`cluster_sbc()`](https://adrientaudiere.github.io/taxinfo/reference/cluster_sbc.md))
  follow a single rule and gain an `overwrite` argument: they stop when
  a new column already exists, for instance on a second run on their own
  result, where they used to warn and add a prefix, add a suffix or
  duplicate the column, depending on the function. Pass
  `overwrite = TRUE` to replace the existing columns, or a column prefix
  to keep both.
- The GBIF functions
  ([`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md),
  [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md),
  [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md),
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md),
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md),
  [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
  [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md),
  [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
  [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  and
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md))
  gain a `gbif_higherrank` argument (default `FALSE`, recommended) and
  leave out a name that GBIF only matches at a higher rank (e.g. the
  genus of an unknown species): this name gets `NA` instead of the
  values of the higher-rank taxon, and a message lists the names left
  out
  ([`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md)
  stops for such a name). Set `gbif_higherrank = TRUE` to keep these
  names as before.
- [`cluster_sbc()`](https://adrientaudiere.github.io/taxinfo/reference/cluster_sbc.md)
  loses its `allow_multiple_taxa` argument, which was never used: remove
  it from the call.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  and
  [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md)
  return one row per submitted name: a name for which the GNA Verifier
  returns nothing, or that `clean_problematic_chars = TRUE` removed,
  gets a row of `NA` instead of being left out, and
  `tax_oa_pq(count_only = FALSE)` gives `n_doi = 0` and `NA` in the
  other columns for a name without any work in OpenAlex, where it
  returned no row.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  now uses `clean_problematic_chars = TRUE` by default: the names
  holding characters matched by `problematic_chars` (e.g. `#`) are no
  longer sent to the GNA Verifier, where they made the batch query fail,
  and get `NA`, with a warning listing them. With a phyloseq object, the
  `tax_table` keeps these names, where `TRUE` used to replace them with
  `NA`. Set `clean_problematic_chars = FALSE` to send them as before.
- [`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md)
  gains an `n_occur` argument (default `1000`) and fetches at most that
  many occurrences per taxon with a direct GBIF search (about one second
  per 100 occurrences), where a widespread taxon used to take more than
  ten minutes whatever `occ_samp`. Arguments passed to
  [`gbif.range::get_gbif()`](https://8ginette8.github.io/gbif.range/reference/get_gbif.html)
  through `...` (`occ_samp`, `grain`…) are ignored with a warning: pass
  `n_occur = Inf` for the former complete fetch. A message says when the
  map shows a sample, and that hexagon counts then describe it.
- [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md)
  gains a `sampling` argument and by default (`"points"`) sends one GBIF
  request per taxon and per ecoregion of the test points, restricted to
  the bounding box of that ecoregion: a widespread taxon is no longer
  reported absent because the first GBIF records come from other
  countries, and a warning tells when an absence is not certain.
  `taxon_ecoregions` then only describes the occurrences fetched around
  these ecoregions, and `saturation = TRUE` needs `sampling = "first"`,
  which gives the former behaviour. The function also gains `method`
  (the download methods are now available and recommended) and
  `country`, and checks the coordinates before any GBIF request.
- [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md)
  with `method = "elevatr"` now fetches the coordinates with a direct
  GBIF search capped at `n_coor_alt` occurrences per taxon (1000 when
  `n_coor_alt` is `NULL`), so it no longer needs GBIF credentials nor
  downloads every occurrence of a widespread taxon before sampling. The
  first records returned by GBIF are not a random sample:
  `n_coor_alt = Inf` keeps the former complete fetch through the
  Download API.
- [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md)
  no longer accepts `...`, which was ignored: an argument it does not
  know now stops with `unused argument`.

### Changes

- Functions that add columns to the `tax_table`
  ([`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md),
  [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md),
  [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md),
  [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md),
  [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md),
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
  [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md),
  [`tax_faprotax_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_faprotax_pq.md),
  [`tax_metatraits_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_metatraits_pq.md),
  [`tax_spores_size_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_spores_size_pq.md),
  [`tax_spores_volume_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_spores_volume_pq.md),
  [`tax_funendo_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_funendo_pq.md),
  [`tax_bactotraits_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_bactotraits_pq.md),
  [`tax_bioshifts_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_bioshifts_pq.md),
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md),
  [`tax_retroblast_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_retroblast_pq.md),
  [`fungal_traits_guilds()`](https://adrientaudiere.github.io/taxinfo/reference/fungal_traits_guilds.md)
  and
  [`cluster_sbc()`](https://adrientaudiere.github.io/taxinfo/reference/cluster_sbc.md))
  follow a single rule and gain an `overwrite` argument: they stop when
  a new column already exists, for instance on a second run on their own
  result, where they used to warn and add a prefix, add a suffix or
  duplicate the column, depending on the function. Pass
  `overwrite = TRUE` to replace the existing columns, or a column prefix
  to keep both.
- The GBIF functions
  ([`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md),
  [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md),
  [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md),
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md),
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md),
  [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
  [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md),
  [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
  [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  and
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md))
  gain a `gbif_higherrank` argument (default `FALSE`, recommended) and
  leave out a name that GBIF only matches at a higher rank (e.g. the
  genus of an unknown species): this name gets `NA` instead of the
  values of the higher-rank taxon, and a message lists the names left
  out
  ([`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md)
  stops for such a name). Set `gbif_higherrank = TRUE` to keep these
  names as before.
- The GBIF functions
  ([`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md),
  [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md),
  [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md),
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md),
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md),
  [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
  [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md),
  [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
  [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  and
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md))
  gain a `gbif_kingdom` argument (default `NULL`) sent to GBIF with
  every name, to match a name shared by taxa of several kingdoms:
  *Clavulina rugosa* matches nothing without `gbif_kingdom = "Fungi"`.
- The GBIF functions
  ([`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md),
  [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md),
  [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md),
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md),
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md),
  [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
  [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md),
  [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
  [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  and
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md))
  give a name that GBIF matches at a higher rank because of homonyms
  (same name, different authors) its only accepted homonym when the
  other homonyms are synonyms, with a message, whatever the value of
  `gbif_higherrank`: *Tremella mesenterica* got the occurrences of the
  whole Basidiomycota phylum with `gbif_higherrank = TRUE` and `NA` with
  `FALSE`, as *Tremella mesenterica* Retz. is a synonym of *Auricularia*
  species in the COL Extended Release; it now gets *Tremella
  mesenterica* (Schaeff.) Pers.
- The GBIF functions
  ([`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md),
  [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md),
  [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md),
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md),
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md),
  [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
  [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md),
  [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
  [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  and
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md))
  keep the names that GBIF matches as a spelling variant (`matchType`
  `"VARIANT"`, e.g. *Gautiera citrina* for *Gautieria citrina*), which
  got `NA`, and list every pair (queried name, GBIF name) in a message.
  After
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md),
  these are mostly spelling differences between the GNA data source and
  the GBIF checklist. No confidence threshold is applied: neither the
  GBIF confidence nor the edit distance tells them from another species
  with a close name.
- [`cluster_sbc()`](https://adrientaudiere.github.io/taxinfo/reference/cluster_sbc.md)
  keeps the clustering reached at `max_d`, as documented, for a
  taxonomic name whose taxa are still spread over several clusters at
  that distance, instead of failing with a `dimnames` error.
- [`cluster_sbc()`](https://adrientaudiere.github.io/taxinfo/reference/cluster_sbc.md)
  loses its `allow_multiple_taxa` argument, which was never used: remove
  it from the call.
- [`cluster_sbc()`](https://adrientaudiere.github.io/taxinfo/reference/cluster_sbc.md)
  names the second column of `d_per_taxnames` `n_taxa`, as documented,
  when no taxonomic name has several taxa (it was `n_sbc`).
- [`cluster_sbc()`](https://adrientaudiere.github.io/taxinfo/reference/cluster_sbc.md),
  [`intra_taxnames_dist()`](https://adrientaudiere.github.io/taxinfo/reference/intra_taxnames_dist.md),
  [`select_taxa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/select_taxa_pq.md),
  [`tax_get_wk_lang()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_lang.md),
  [`tax_get_wk_pages_info()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_pages_info.md),
  [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md)
  and
  [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md)
  stop with a message naming the cause for a rank absent from the
  `tax_table`, `max_d` below 1, a missing `refseq` slot, missing
  `taxnames`, several Wikidata identifiers, missing arguments, an empty
  file, several coordinates and an object that is not a phyloseq object,
  respectively.
- [`fungal_traits_guilds()`](https://adrientaudiere.github.io/taxinfo/reference/fungal_traits_guilds.md)
  skips the FUNGuild annotation with a warning when its server cannot be
  reached, where it failed offline with a curl error.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  accepts duplicated and `NA` names in `taxnames` (the tibble holds one
  row per distinct name) and no longer fails when the GNA Verifier
  returns fewer rows than names submitted, which also broke the default
  call of
  [`tax_bioshifts_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_bioshifts_pq.md).
  A call where every name is `NA` now stops with an explicit message.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  and
  [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md)
  return one row per submitted name: a name for which the GNA Verifier
  returns nothing, or that `clean_problematic_chars = TRUE` removed,
  gets a row of `NA` instead of being left out, and
  `tax_oa_pq(count_only = FALSE)` gives `n_doi = 0` and `NA` in the
  other columns for a name without any work in OpenAlex, where it
  returned no row.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  and the other functions taking `taxnames` stop when `taxnames` is not
  a character vector.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  explains in its warnings what happens to the names holding characters
  matched by `problematic_chars`: with `clean_problematic_chars = TRUE`
  (default) they are not sent and get `NA`; with `FALSE` the batch query
  can fail and the names are then verified one at a time.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  no longer fails with `object 'authorship' not found` when none of the
  verified names has an authorship (e.g. a single genus, an unknown
  name, or a phyloseq object assigned at the genus level): the
  authorship columns and `namePublishedInYear` are then filled with
  `NA`.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  now uses `clean_problematic_chars = TRUE` by default: the names
  holding characters matched by `problematic_chars` (e.g. `#`) are no
  longer sent to the GNA Verifier, where they made the batch query fail,
  and get `NA`, with a warning listing them. With a phyloseq object, the
  `tax_table` keeps these names, where `TRUE` used to replace them with
  `NA`. Set `clean_problematic_chars = FALSE` to send them as before.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  stops for a `data_sources` id that is not a GNA data source, which the
  GNA Verifier silently answered with no match. The list of data sources
  is fetched once per session, and the check is skipped when it cannot
  be fetched.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  stops with a message naming the likely cause (no internet connection,
  or the GNA Verifier is down) when no query gets an answer, where it
  returned `NA` for every name, which made
  [`fungal_traits_guilds()`](https://adrientaudiere.github.io/taxinfo/reference/fungal_traits_guilds.md)
  fail offline with `Column submittedName doesn't exist`.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  with `force_recompute = TRUE` also replaces the `namePublishedInYear`,
  `authorship`, `bracketauthorship` and `scientificNameAuthorship`
  columns of a previous run, which came back with a `gna_` prefix.
- [`idest_colors()`](https://adrientaudiere.github.io/taxinfo/reference/idest_colors.md),
  [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md),
  [`tax_get_wk_pages_info()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_pages_info.md)
  and
  [`tax_spores_volume_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_spores_volume_pq.md)
  stop with a message naming the cause for `n` below 1, an `end_date`
  before `start_date` or only one of the two dates (checked before any
  request), and a `kingdom_rank` absent from the `tax_table`,
  respectively.
- [`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md)
  gains an `n_occur` argument (default `1000`) and fetches at most that
  many occurrences per taxon with a direct GBIF search (about one second
  per 100 occurrences), where a widespread taxon used to take more than
  ten minutes whatever `occ_samp`. Arguments passed to
  [`gbif.range::get_gbif()`](https://8ginette8.github.io/gbif.range/reference/get_gbif.html)
  through `...` (`occ_samp`, `grain`…) are ignored with a warning: pass
  `n_occur = Inf` for the former complete fetch. A message says when the
  map shows a sample, and that hexagon counts then describe it.
- [`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md)
  with `countries` no longer fails with
  `the geometry column is not valid` when sf is not attached:
  [`library(sf)`](https://r-spatial.github.io/sf/) is no longer needed
  before the call.
- [`points_to_ecoregions()`](https://adrientaudiere.github.io/taxinfo/reference/points_to_ecoregions.md)
  returns an empty tibble without warning for empty coordinate vectors.
- [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md)
  and
  [`plot_range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md)
  compute ranges again with gbif.range \>= 1.9:
  [`gbif.range::get_range()`](https://8ginette8.github.io/gbif.range/reference/get_range.html)
  is called with its current arguments (`ecoreg`, `ecoreg_name`,
  `format`). When a range cannot be computed, the message now reports
  the reason given by gbif.range instead of always stating that
  occurrence data are missing.
- [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md)
  crops the maps with `crop_plot = TRUE` whatever the value of
  `remove_legend`: the crop was skipped with `remove_legend = FALSE`.
- [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md)
  gives the number of georeferenced GBIF records of each taxon before
  the fetch and warns above 10,000 records, where the fetch takes
  several minutes whatever `occ_samp` (documented as applied per tile).
  The ecoregion layer is read from the per-user cache shared with the
  other ecoregion functions instead of being downloaded again at each
  session, and gbif.range \>= 1.9.2 is required.
- [`scale_fill_idest_c()`](https://adrientaudiere.github.io/taxinfo/reference/scale_fill_idest_c.md)
  returns a fill scale: it returned a colour scale, which left the fill
  of the plot unchanged.
- [`select_taxa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/select_taxa_pq.md)
  no longer emits the phyloseq warning
  `prune_taxa attempted to reduce tree to 1 or fewer tips` when a single
  taxon is selected on an object with a tree; a message says that the
  tree is dropped.
- [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md)
  gains a `sampling` argument and by default (`"points"`) sends one GBIF
  request per taxon and per ecoregion of the test points, restricted to
  the bounding box of that ecoregion: a widespread taxon is no longer
  reported absent because the first GBIF records come from other
  countries, and a warning tells when an absence is not certain.
  `taxon_ecoregions` then only describes the occurrences fetched around
  these ecoregions, and `saturation = TRUE` needs `sampling = "first"`,
  which gives the former behaviour. The function also gains `method`
  (the download methods are now available and recommended) and
  `country`, and checks the coordinates before any GBIF request.
- [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md),
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md),
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md),
  [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md),
  [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md)
  and
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  with `clean_coord = TRUE` remove the outliers found by
  [`CoordinateCleaner::clean_coordinates()`](https://ropensci.github.io/CoordinateCleaner/reference/clean_coordinates.html)
  from the taxon they belong to: with several taxa, they were removed at
  the same row numbers of the whole table, so that a taxon with few
  records could lose all of them and the result depended on the order of
  the rows (e.g. *Stereum ostrea* had 1 occurrence within 200 km of
  Paris and 0 within 500 km). See the section “Coordinate cleaning” of
  their help pages.
- [`tax_crosscheck_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_crosscheck_gbif_pq.md)
  matches the names against the GBIF Backbone Taxonomy on the rgbif side
  too, as documented: with rgbif \>= 3.9.0 it compared the GBIF Backbone
  of the GNA Verifier with COL XR.
- [`tax_crosscheck_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_crosscheck_gbif_pq.md)
  no longer fails when the GBIF checklist matches none of the names, and
  aligns the GNA and GBIF results on the submitted names rather than on
  their position.
- [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md),
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md)
  and
  [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md)
  gain a `country` argument, and
  [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md)
  now applies `country` with `method = "search"` too (it was silently
  ignored) and accepts several ISO codes with the three methods.
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md)
  gains `method`. The documentation of `method` states that `"download"`
  is to be preferred whenever GBIF credentials are available: it is much
  lighter for GBIF and `n_occur` is then a random sample.
- [`tax_funendo_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_funendo_pq.md)
  only aggregates the FunEndo records of the queried names and is about
  three times faster, with identical results.
- [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md)
  stops when `elev_zoom` is outside the documented range of 1 to 14.
- [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md)
  with `method = "elevatr"` now fetches the coordinates with a direct
  GBIF search capped at `n_coor_alt` occurrences per taxon (1000 when
  `n_coor_alt` is `NULL`), so it no longer needs GBIF credentials nor
  downloads every occurrence of a widespread taxon before sampling. The
  first records returned by GBIF are not a random sample:
  `n_coor_alt = Inf` keeps the former complete fetch through the
  Download API.
- [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md)
  and
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  key their results on the submitted name, like the other GBIF
  functions: a name that GBIF matched under another name (at a higher
  rank, for example) got `NA` in the `tax_table`. In
  [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
  the column `canonicalName` holds the submitted name.
- [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md)
  and the other functions matching names against GBIF now report the
  names without a GBIF match, which were left out of the result without
  a message, and return their usual empty result when there is no name
  to query.
- [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md)
  and
  [`tax_get_wk_pages_info()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_pages_info.md)
  send an identifying User-Agent to the Wikimedia APIs, which refused
  most page-view requests of an anonymous client (HTTP 429):
  `page_views` was a partial sum, sometimes 0, and changed from one run
  to the next. Page views computed with earlier versions should be
  recomputed. A request still refused is retried, and `page_views` is
  `NA` rather than an undercount when it fails.
- [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md)
  returns `lang = 0` for a taxon without Wikipedia page and `lang = NA`
  for a taxon unknown to Wikidata, instead of `1`.
- [`tax_get_wk_pages_info()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_pages_info.md)
  returns a list, as documented, when no page matches `languages_pages`
  (it was a tibble).
- [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md)
  with `add_target_canonical = FALSE` returns the verified target names
  as GloBI gives them, where it failed with
  `Column target_taxon_Canonical doesn't exist`.
- [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md)
  with `valid_taxo_target_taxon = FALSE` joins the target taxa of an
  interaction type with `"; "` instead of returning text such as
  `c("Fagus", "Quercus")`, and no longer emits the tidyr warning about
  list-columns.
- [`tax_harmonize_backbone_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_harmonize_backbone_pq.md)
  stops when an entry of `suffixes` matches no column of the
  `tax_table`, where it warned and skipped the track.
- [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)
  now uses `dec`: when it is not `"."`, the cells that are entirely a
  number written with this decimal separator get a `"."` (`"1,5"`
  becomes `"1.5"`), so that
  [`as.numeric()`](https://rdrr.io/r/base/numeric.html) reads the values
  of a file in French format. Other cells and the `csv_taxonomic_rank`
  column are kept as written.
- [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md)
  documents that `checklist` only supports `"backbone"`.
- [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md)
  no longer emits one rgbif warning per taxon
  (`datasetKey is ignored when key is provided`) and returns `NA` for a
  taxon without IUCN category.
- [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md)
  stops when there is no name to search, where it warned and returned
  `NULL`.
- [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
  [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md)
  and the ecoregion functions no longer emit the terra warning
  `[vect] guessed crs` when cleaning the coordinates.
- [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md)
  no longer accepts `...`, which was ignored: an argument it does not
  know now stops with `unused argument`.
- [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  names the rows (taxa) and the columns (samples) of
  `otu_matrix_occurence`, and stops with an explicit message when
  `taxonomic_rank` holds several columns.
- [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  works again with `lon_column` and `lat_column`, and stops with an
  explicit message when a column is absent from the sample data.
- [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md)
  with `gallery = TRUE` no longer emits the phyloseq warning
  `prune_taxa attempted to reduce tree to 1 or fewer tips` on an object
  with a tree.
- [`tax_retroblast_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_retroblast_pq.md)
  computes the alignment cover on the ASV/OTU sequence and gains a
  `min_cover_cut` argument (default 50). The cover was computed on the
  NCBI sequence, usually much longer than a metabarcoding amplicon, so
  every hit was discarded and no assignment was confirmed. An ASV/OTU is
  also recognised whatever the order of the BLAST hits.
- [`tax_retroblast_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_retroblast_pq.md)
  filters on `start_date` and `end_date` again: the Entrez query lacked
  an `AND` and wrote the dates in a format Entrez does not read, so
  every taxon came back without sequence.
- [`tax_retroblast_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_retroblast_pq.md)
  stops with an explicit message when `marker` is missing, when the
  phyloseq object has no `refseq` slot or when a date is not in the
  `YYYY-MM-DD` format, instead of returning `blast_result = FALSE` for
  every taxon.
- [`tax_spores_size_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_spores_size_pq.md)
  parses a spore size without range (e.g. `"10 x 8 µm"`), no longer
  fails with `col_prefix` on a phyloseq object, and its documentation
  lists the columns actually returned.
- [`taxa_summary_text()`](https://adrientaudiere.github.io/taxinfo/reference/taxa_summary_text.md)
  and
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  print their filtering summary on several lines instead of showing
  `/n`.
- [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md)
  no longer returns the string `"NA"` for a missing cell of a
  single-column `taxonomic_rank`, so this name is no longer sent to the
  external databases; a name such as `"Amanita NAnus"` is no longer
  truncated.
- [`theme_idest()`](https://adrientaudiere.github.io/taxinfo/reference/theme_idest.md)
  applies a one-letter `axis_title_just` to both axis titles: the y axis
  title ignored it.

## taxinfo 0.4.1

- [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md)
  and
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  with `method = "search"` no longer return `count_in_radius = 0` for
  every taxon: the occurrences returned by
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
  have their own `key` column, which masked the taxon key when the
  records were attributed to each taxon.

## taxinfo 0.4.0

### Breaking changes

- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  now uses `data_sources = 1` (Catalogue of Life) by default instead of
  `c(1, 12)`, as do the `data_sources` argument of
  [`tax_bioshifts_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_bioshifts_pq.md)
  and
  [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md)
  and the `gna_data_sources` argument of
  [`fungal_traits_guilds()`](https://adrientaudiere.github.io/taxinfo/reference/fungal_traits_guilds.md).
  With several data sources the GNA Verifier keeps the best match of
  each name from whichever source it comes from, so the verified names
  mixed two taxonomic backbones. To get the former behavior, set
  `data_sources = c(1, 12)`.

### Changes

- Fix missing `Remotes` field in `DESCRIPTION` so that
  [`pak::pkg_install()`](https://pak.r-lib.org/reference/pkg_install.html)
  can resolve the GitHub-only dependency `MiscMetabar` when installing
  taxinfo standalone.
- [`check_backbone_pq()`](https://adrientaudiere.github.io/taxinfo/reference/check_backbone_pq.md)
  compares the GNA data source of each taxon (recorded by
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md))
  with the backbone queried downstream (by default the GBIF checklist of
  the `taxinfo.gbif_checklist` option: GNA data source `11` for the GBIF
  Backbone, `13` for the Catalogue of Life XR) and informs when they
  differ, so that two sources of taxonomic truth are not mixed silently.
  The new
  [`vignette("data-sources")`](https://adrientaudiere.github.io/taxinfo/articles/data-sources.md)
  article lists the data source matching each function.
- [`fungal_traits_guilds()`](https://adrientaudiere.github.io/taxinfo/reference/fungal_traits_guilds.md)
  now compares the FungalTraits and FUNGuild trophic modes taxon by
  taxon in `cons_trophicMode` and `cons_trophicMode_agreement`: a taxon
  whose FUNGuild mode contains its own FungalTraits mode
  (e.g. `Saprotroph` in `Pathotroph-Saprotroph`) gets that mode and
  `"Agree"` instead of `"Conflicting"` / `"Disagree"`, and FUNGuild
  values are trimmed. Consensus columns computed with earlier versions
  should be recomputed.
- [`gbif_key_to_col()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_key_to_col.md)
  converts legacy GBIF Backbone numeric taxon keys to Catalogue of Life
  Extended Release (COL XR) alpha-numeric keys (a character vector
  aligned with the input, `NA` when unmatched, or a new `col_key` column
  when given a data frame with a `usageKey` column; requires rgbif \>=
  3.9.0), preparing taxinfo for the rgbif 3.9.0 breaking change. All
  GBIF name matching now runs through a checklist-pinned layer
  ([`gbif_backbone_checklist()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_backbone_checklist.md),
  [`gbif_backbone()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_backbone.md),
  [`gbif_name_usage()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_name_usage.md))
  whose checklist is controlled by the new `taxinfo.gbif_checklist`
  option (`"colxr"` or `"backbone"`; when unset, taxinfo follows the
  installed rgbif’s default checklist and sends no `checklistKey`), so
  resolved keys no longer silently change across rgbif versions;
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md)
  and
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md)
  gain a `checklist` argument (default `"backbone"`, required by the
  GBIF-Backbone-only
  [`rgbif::name_usage()`](https://docs.ropensci.org/rgbif/reference/name_usage.html)
  API), and GBIF record attribution compares keys in a type-agnostic
  way. GBIF occurrence queries
  ([`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html),
  occurrence counts and predicate downloads) now send the `checklistKey`
  of the resolved keys when it differs from the installed rgbif’s
  default, so `taxinfo.gbif_checklist = "colxr"` no longer silently
  returns zero occurrences with rgbif \< 3.9.0 (predicate downloads of
  COL XR keys require rgbif \>= 3.9.0 and abort otherwise);
  `method = "download_sql"` re-matches COL XR taxa in the GBIF Backbone,
  the only checklist of the SQL `taxonkey` / `specieskey` columns.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  gains a `classification_col` argument (default `FALSE`) that adds the
  lineage of the best GNA Verifier match: `classificationPath`,
  `classificationRanks` and one column per rank of the new
  `classification_ranks` argument (`classificationKingdom` …
  `classificationGenus` by default).
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  gains an `id_col` argument (default `FALSE`) that adds the `recordId`
  and `currentRecordId` of the best match: with `data_sources = 210`
  (TaxRef) they are the TAXREF `CD_NOM` and `CD_REF` (`NA` for
  genus-only matches when `species_only = TRUE`), e.g. to share a list
  of taxa with French institutions such as the ONF.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  now records the GNA data source of the best match of each taxon in two
  new `tax_table` columns named after the column they document,
  `currentCanonicalSimple_dataSourceId` and
  `currentCanonicalSimple_dataSourceTitleShort` (new `data_source_col`
  argument, default `TRUE`); they take the same `col_prefix` as the
  other columns, so several verifications against different data sources
  (e.g. `col_prefix = "taxref_"` and `col_prefix = "gbif_"`) each keep
  their own source.
- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  now uses `data_sources = 1` (Catalogue of Life) by default instead of
  `c(1, 12)`, as do the `data_sources` argument of
  [`tax_bioshifts_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_bioshifts_pq.md)
  and
  [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md)
  and the `gna_data_sources` argument of
  [`fungal_traits_guilds()`](https://adrientaudiere.github.io/taxinfo/reference/fungal_traits_guilds.md).
  With several data sources the GNA Verifier keeps the best match of
  each name from whichever source it comes from, so the verified names
  mixed two taxonomic backbones. Symptom: `currentCanonicalSimple` (and
  the columns derived from it) can differ from earlier runs for names
  that were matched in the Encyclopedia of Life. To get the former
  behaviour, set `data_sources = c(1, 12)`; to keep verifications
  against several data sources, chain calls with one data source each
  and a different `col_prefix`.
- [`intra_taxnames_dist()`](https://adrientaudiere.github.io/taxinfo/reference/intra_taxnames_dist.md)
  gains an `align_method` argument and now aligns through
  [`MiscMetabar::align_pq()`](https://adrientaudiere.github.io/MiscMetabar/reference/align_pq.html),
  so the intra-taxa sequences can be aligned with MAFFT instead of
  DECIPHER, which is much faster on large `refseq` slots; a `mafft_exec`
  argument points at the executable.
- [`plot_tax_alt_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_alt_pq.md)
  draws, for each taxon, a violin of the altitudes of its GBIF
  occurrences with one horizontal line per sample in which the taxon is
  present, and
  [`tax_alt_ses_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_alt_ses_pq.md)
  computes the matching standardized effect size,
  `(mean sample altitude - mean GBIF altitude) / sd of GBIF altitudes`,
  from either occurrence altitudes or the summary of
  [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md).
- [`tax_bactotraits_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_bactotraits_pq.md)
  augments the `tax_table` of a bacterial phyloseq object with the
  BactoTraits functional-trait database (Laderriere et al. 2026),
  joining its species- and genus-level tables (built once from the
  strain-level dataset downloaded from
  <https://doi.org/10.24396/ORDAR-182> and cached, or passed via
  `file_name_species` / `file_name_genus`) with a species-to-phylum rank
  fallback whose coarser-level profiles are strain-weighted means; the
  `Species` rank may hold binomials, bare epithets or the genus glued to
  the epithet (e.g. `"Sulfolobusacidocaldarius"` in `GlobalPatterns`).
  Binary traits (e.g. `motility_yes` / `motility_no`) collapse to one
  `TRUE` / `FALSE` / probability column per trait (`merge_modalities`),
  while `raw_cols = TRUE` keeps the raw affinity columns and
  multi-modality traits always keep theirs.
- [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md),
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md)
  and
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md)
  gain an opt-in `saturation` early-stop (`saturation = TRUE`, default
  `FALSE`; only used with `method = "search"`): GBIF occurrences are
  fetched in batches of `batch_size` and fetching stops as soon as the
  taxon’s ecoregion set stops growing for `patience` consecutive batches
  (with a `min_points` floor and the `n_occur` cap), so an ecoregion
  profile needs only as many GBIF points as it takes to stabilise; the
  per-taxon fetch statistics are the `"saturation"` attribute of the
  long ecoregion tibble (`attr(result, "saturation")` for
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md)
  and `tax_ecoregion_occur_pq(add_to_phyloseq = FALSE)`,
  `attr(result$taxon_ecoregions, "saturation")` for
  [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md)).
- [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md),
  [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
  [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md)
  and
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md)
  inform when a phyloseq object’s names were verified by
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  against another backbone than the GBIF checklist they query (see
  [`check_backbone_pq()`](https://adrientaudiere.github.io/taxinfo/reference/check_backbone_pq.md)).
- [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md)
  and
  [`tax_bactotraits_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_bactotraits_pq.md)
  no longer remove an existing `taxa_name` column (e.g. the one added by
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md))
  from the `tax_table`.
- [`tax_funendo_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_funendo_pq.md)
  summarises the FunEndo global fungal endophyte repository (Moghaddam
  2026, <https://doi.org/10.65390/fdiv.2026.136016>) per taxon: record,
  reference and accession counts (exact duplicate records removed;
  references identified by their normalised DOI, or by their reference
  text when the DOI field holds none, e.g. `"Unpublished"`) plus the
  collapsed organs, study types, reference types, countries and host
  genera, matching binomials first with a genus fallback (`match_level`,
  `max_levels`, `collapse`). The repository is bundled, with the
  permission of its authors, as `inst/extdata/funendo_v0.1.csv.gz`, with
  `funendo_mini.csv` and `funendo_field_description.csv` for quick
  examples.
- [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md)
  attributes downloaded records to the queried taxa by `taxonKey` or
  `speciesKey`, falling back to the taxon name, so infraspecific records
  are kept and COL XR queries, whose records carry GBIF Backbone keys,
  are no longer emptied.
- [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
  [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  and
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md)
  no longer error when none of the queried names match GBIF: they warn,
  send no GBIF request (in particular no occurrence download without a
  taxon filter), and return their usual output with no rows or `NA`
  values.
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md)
  also no longer errors when none of the matched taxa has a photo.
- [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md)
  gains a `return_raw` argument (default `FALSE`) that returns the
  altitude of each GBIF occurrence as a long tibble (`canonicalName`,
  `elevation`), the input of
  [`plot_tax_alt_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_alt_pq.md).
- [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md)
  no longer errors when none of the queried names match GBIF: it returns
  an empty result whose `missing_taxa` attribute lists them, so
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md)
  and its wrappers keep these taxa as rows with `n_occur = 0`, as
  documented.
- [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md),
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md)
  (with `source = "wikitaxa"`) and
  [`tax_retroblast_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_retroblast_pq.md)
  inform when a phyloseq object’s names were verified by
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  against another data source than the one matching the queried
  database: Wikidata (GNA data source `207`) or NCBI (GNA data source
  `4`) (see
  [`check_backbone_pq()`](https://adrientaudiere.github.io/taxinfo/reference/check_backbone_pq.md)).
- [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)
  now merges the CSV information like the other `tax_*_pq()` functions:
  the new columns are appended after the existing `tax_table` columns
  (the taxonomic ranks stay first), an existing `taxa_name` column is
  kept, a CSV column already present in the `tax_table` gives an
  informative error asking for `col_prefix` instead of crashing (even
  with `col_prefix`), `use_duck_db = TRUE` no longer renames `tax_table`
  columns that differ from a CSV column only by case (e.g. `Trait` to
  `Trait_1`), and a two-column `taxonomic_rank` such as
  `c("Genus", "Species")` no longer errors. The `csv_taxonomic_rank`
  column is now `NA` for taxa without a match, a message reports
  duplicated values of `csv_taxonomic_rank` (only the first row is
  used), and with `taxnames` the returned tibble starts with a
  `taxa_name` column.

## taxinfo 0.3.0

### New features

- [`tax_bioshifts_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_bioshifts_pq.md)
  attaches, for each taxon of a phyloseq object, a summary of documented
  range-shift rates from the current BioShifts release (the original
  BioShifts merged with the CoRE database, Comte et al. 2024) via
  [`BioShiftR::get_shifts()`](https://bioshifts.github.io/BioShiftR/reference/get_shifts.html),
  adding mean latitudinal (`bioshift_LAT_rate`) and elevational
  (`bioshift_ELE_rate`) shift rates plus a `bioshift_n_records` count.
  Taxa are matched on the `taxonomic_rank` column(s) of the `tax_table`;
  by default the BioShifts names are harmonised with
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  and the join is made on `currentCanonicalSimple` (disable with
  `skip_name_verification = TRUE`). A pre-fetched table can be supplied
  via `shifts_data` to skip the network query.

- [`tax_faprotax_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_faprotax_pq.md)
  annotates the taxa of a phyloseq object with the ecological/metabolic
  functional groups of the FAPROTAX database (Louca et al. 2016),
  matching every group’s `*level*level*` patterns (including the
  `add_group` / `subtract_group` composites) against the taxonomic
  lineage; it adds a `faprotax_groups` summary column (and, with
  `binary = TRUE`, one 0/1 column per group). The FAPROTAX database is
  bundled in `inst/extdata/FAPROTAX.txt`. Its output was validated to be
  identical, per OTU and per functional group, to the official FAPROTAX
  Python tool (`collapse_table.py`) on
  [`phyloseq::GlobalPatterns`](https://rdrr.io/pkg/phyloseq/man/data-GlobalPatterns.html)
  (19216 taxa) and on a GTDB archaeal dataset (541 taxa). A
  `valid_word_symbols` argument (default `"-"`) reproduces FAPROTAX’s
  word-boundary rules, so `_` acts as a boundary
  (e.g. `*Methanobacterium*` matches the GTDB name
  `Methanobacterium_B`).

- [`tax_harmonize_backbone_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_harmonize_backbone_pq.md)
  re-derives the higher taxonomic ranks (those above a chosen anchor
  rank, or above each taxon’s deepest assigned rank with
  `anchor = "last_assigned"`) from a single trusted backbone (GBIF
  online via
  [`rgbif::name_backbone_checklist()`](https://docs.ropensci.org/rgbif/reference/name_backbone_checklist.html)
  or a local `backbone` data frame), making taxonomies from different
  reference databases comparable; it harmonises several databases at
  once through suffix-based tracks (e.g. `suffixes = c("", "_Euk")`),
  gates online matches on `matchType`/`confidence`, disambiguates
  homonyms with `kingdom`, optionally recovers ambiguous names that GBIF
  backs off to a higher rank via the verbose
  [`rgbif::name_backbone()`](https://docs.ropensci.org/rgbif/reference/name_backbone.html)
  alternatives (`resolve_ambiguous = TRUE`, e.g. placing a bare
  `Boletus` in Boletaceae), and optionally keeps the overwritten values
  in `_orig` companion columns.

- [`tax_metatraits_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_metatraits_pq.md)
  augments the `tax_table` with harmonised microbial phenotypic traits
  from the metaTraits resource (Podlesny et al. 2026,
  <https://metatraits.embl.de>). It matches GTDB names given by the
  `taxonomic_rank` column(s) (species-first, with genus fallback),
  downloads and caches the large summary tables once in
  `tools::R_user_dir("taxinfo", "cache")`, and supports filtering by
  `traits`, `groups` (metaTraits `group_1` category) and
  `min_consensus_percentage`.

- [`tax_spores_volume_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_spores_volume_pq.md)
  annotates the taxa of a phyloseq object with fungal spore volume and
  morphology (length, width, projected area and length/width ratio) from
  the spore-trait database of Aguilar-Trigueros et al. (2023),
  redistributed by the `q2-fungal-traits` plugin and bundled in
  `inst/extdata/Spore_data_12Nov21.tsv`. For each spore type
  (`Mitospores`, `Meiospores`, `Multinucleate sexual spores`,
  `Multinucleate asexual spores`) it matches taxa hierarchically
  (species binomial, then genus, then family, with genus/family values
  the geometric mean of the database entries) and records the matched
  rank in a `*_matching_level` column, restricting matches to fungal
  taxa. Species-, genus- and family-level matches were cross-checked
  against a recomputation of the geometric-mean matching logic on the
  bundled database.

### Changes

- [`tax_faprotax_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_faprotax_pq.md)
  now stores the per-group `binary = TRUE` columns as logical
  `TRUE`/`FALSE`/`NA` instead of integer `0`/`1`. Taxa that matched no
  FAPROTAX group (`faprotax_groups` is `NA`) receive `NA` (not found in
  the database) rather than `0`/`FALSE` (a real “definitely not in this
  group”); `faprotax_n_groups` is likewise `NA` for those taxa.

## taxinfo 0.2.0

### Bug fixes

- The phyloseq-augmenting functions
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md),
  [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md),
  [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md),
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
  [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md)
  and
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md)
  now build the `tax_table` join key with the same `"NA"`-token cleanup
  used to query the external database, fixing silently dropped
  information for genus-only taxa when `taxonomic_rank` spans several
  columns (e.g. `c("Genus", "Species")`).

- [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md)
  and
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md)
  now join GBIF results to the `tax_table` on the submitted query name
  rather than GBIF’s resolved `canonicalName`, so occurrence counts and
  IUCN codes are no longer silently dropped when GBIF maps a name to a
  different canonical (e.g. a synonym).

### Changes

- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  gains a `max_age_days` parameter (default `365`) and reports an
  informative message when a selected `data_sources` entry was last
  updated more than that many days ago; its `data_sources` documentation
  now explains how to adapt the source to the downstream database
  (e.g. `data_sources = 11`, the GBIF Backbone, before the GBIF-based
  functions).

- [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md)
  now disambiguates colliding `tax_table` column names by prefixing
  them, consistent with the other `tax_*_pq()` functions, instead of
  overwriting the existing columns.

## taxinfo 0.1.2

### Breaking changes

- The GBIF occurrence functions
  ([`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md),
  [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md))
  now default to GBIF’s Download API (`method = "download"`), which
  requires GBIF credentials (`GBIF_USER`, `GBIF_PWD`, `GBIF_EMAIL` in
  your `.Renviron`). The previous
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
  behaviour is still available with `method = "search"` (no credentials,
  capped at 100,000 records). See
  <https://docs.ropensci.org/rgbif/articles/gbif_credentials.html>.

- [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md)
  (and its `*_pq()` wrappers) now report the true worldwide
  georeferenced count in `total_count_in_world` for taxa with no
  occurrence in the search radius, where the previous behaviour returned
  `0`.

### Changes

- The WWF/TNC ecoregion layer downloaded on first use by the ecoregion
  functions
  ([`points_to_ecoregions()`](https://adrientaudiere.github.io/taxinfo/reference/points_to_ecoregions.md),
  [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md),
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md))
  is now written to a stable per-user cache directory
  (`tools::R_user_dir("taxinfo", "cache")`) instead of an
  `inst/extdata/downloads` folder created under the current working
  directory.

- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  removes the `stats` and `main_taxon_threshold` parameters. These only
  affected kingdom-level summary metadata (not per-name results), and
  `main_taxon_threshold` was never forwarded to the API by
  [`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html)
  anyway.

- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  gains a `problematic_chars` parameter (default `"[?\\\\#|&]"`) to
  detect taxonomic names containing characters that corrupt the GNA
  Verifier GET URL (`?`, `\`, `#`, `|`, `&`), and a
  `clean_problematic_chars` parameter (default `FALSE`). When
  problematic names are found, a warning reports their count and
  examples; set `clean_problematic_chars = TRUE` to replace matching
  cells with `NA` before verification, or clean the data upstream
  (e.g. with
  [`MiscMetabar::simplify_taxo()`](https://adrientaudiere.github.io/MiscMetabar/reference/simplify_taxo.html)).

- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  gains a `force_recompute` parameter (default `FALSE`). When `TRUE`,
  existing result columns matching `col_prefix` are removed from the
  `tax_table` before re-adding them, avoiding duplicate-column errors on
  re-runs.

- [`select_taxa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/select_taxa_pq.md)
  aborts with an explicit message naming the requested `taxnames` when
  none of them match the `tax_table`, instead of failing with an obscure
  `OTU abundance data must have non-zero dimensions` error;
  [`taxa_summary_text()`](https://adrientaudiere.github.io/taxinfo/reference/taxa_summary_text.md)
  inherits the same clear behaviour.

- New function
  [`tax_crosscheck_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_crosscheck_gbif_pq.md)
  compares name-verification results from GNA Verifier
  ([`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html)
  with `data_sources = 11`, i.e. GBIF Backbone Taxonomy) and
  [`rgbif::name_backbone_checklist()`](https://docs.ropensci.org/rgbif/reference/name_backbone_checklist.html).
  Returns a per-taxon comparison with status labels (`match`,
  `mismatch`, `gna_only`, `backbone_only`, `both_na`), a summary count
  vector, and an optional Venn diagram via `ggVennDiagram`.
  Discrepancies between the two services highlight taxa that may need
  manual review.

- [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md)
  gains a `method` argument (forwarded to
  [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md))
  and keeps the credential-free
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
  path as its default, so ecoregion profiling and its wrappers
  ([`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md),
  [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md))
  do not require GBIF credentials.

- [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md)
  gains a `method` argument (`"download"`, `"download_sql"`, `"search"`)
  and server-side filter arguments (`country`, `year_gte`, `year_lte`,
  `geometry`). The default `"download"` collapses the former per-taxon
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
  loop into a single, citable
  [`rgbif::occ_download()`](https://docs.ropensci.org/rgbif/reference/occ_download.html)
  request and correctly retains infraspecific and higher-rank records.

- [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md)
  gains a `method` argument (`"download"`, `"search"`); with
  `method = "download"` it issues a single
  [`rgbif::occ_download()`](https://docs.ropensci.org/rgbif/reference/occ_download.html)
  constrained to the search bounding box instead of
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html).

- [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md)
  and
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md)
  now issue a single GBIF download for all taxa (and, for
  [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md),
  all GPS points) when `method = "download"`, instead of one
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
  call per taxon per point, and expose `method`, `circle_form`,
  `clean_coord` and `n_occur` arguments.

- [`theme_idest()`](https://adrientaudiere.github.io/taxinfo/reference/theme_idest.md)
  falls back to the graphics-device default font when a requested font
  family (`Roboto Condensed`, `Linux Libertine G`, `Fira Code`) is not
  installed, instead of failing with `invalid font type` when the plot
  is printed (for example during `R CMD check` examples or a pkgdown
  render).

- [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md)
  and
  [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md)
  now call
  [`gbif.range::read_ecoreg()`](https://8ginette8.github.io/gbif.range/reference/read_ecoreg.html)
  and
  [`gbif.range::check_and_get_ecoreg()`](https://8ginette8.github.io/gbif.range/reference/check_and_get_ecoreg.html)
  instead of the removed `read_bioreg()` / `check_and_get_bioreg()`.

### Bug Fixes

- [`theme_idest()`](https://adrientaudiere.github.io/taxinfo/reference/theme_idest.md):
  when `x_is_species_name = TRUE` or `y_is_species_name = TRUE` is set,
  a message now indicates which axis will receive italic labels. This
  helps users catch the common mistake of passing
  `x_is_species_name = TRUE` when species names are on the y-axis
  (e.g. horizontal bar charts with `aes(x = n, y = sp)`), which
  previously caused ggplot2 to silently misinterpret the continuous
  x-axis as discrete and break the chart.

### Breaking changes

- [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md)
  no longer takes `taxa_name` as its first argument. The new signature
  follows the package-wide
  `physeq = NULL, taxnames = NULL, taxonomic_rank` pattern.
  Single-species positional calls like
  `tax_check_ecoregion("Sp.", lon, lat)` must become
  `tax_check_ecoregion(taxnames = "Sp.", longitudes = lon, latitudes = lat)`.
  The return shape also changes: `is_in_ecoregion` is always a
  `n_taxa × n_points` logical matrix, and the full long tibble of (taxon
  × ecoregion) counts is available in the new `taxon_ecoregions`
  element.

### Major Changes

- **Changed default behavior**: The `add_to_phyloseq` parameter now
  defaults to `TRUE` when a phyloseq object is provided, and `FALSE`
  when using the `taxnames` parameter. This makes the workflow more
  intuitive - when working with phyloseq objects, the enriched object is
  returned by default.

### New Features

- Add
  [`points_to_ecoregions()`](https://adrientaudiere.github.io/taxinfo/reference/points_to_ecoregions.md)
  to locate a set of GPS points in the WWF/TNC terrestrial ecoregion
  layer. Returns a tibble with `ECO_NAME`, `biome` and `realm` columns;
  used internally by
  [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md).

- [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md)
  has been rewritten as a thin comparison wrapper on top of the new
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md)
  and
  [`points_to_ecoregions()`](https://adrientaudiere.github.io/taxinfo/reference/points_to_ecoregions.md)
  functions. It now supports a vector of taxa (via `taxnames`) or a
  phyloseq object (via `physeq` + `taxonomic_rank`), always returns a
  `n_taxa × n_points` logical matrix in `is_in_ecoregion`, and caches
  the WWF/TNC shapefile across calls instead of re-downloading it
  through
  [`gbif.range::check_and_get_ecoreg()`](https://8ginette8.github.io/gbif.range/reference/check_and_get_ecoreg.html)
  each time. The shapefile is read via
  [`sf::st_join()`](https://r-spatial.github.io/sf/reference/st_join.html)
  (boundary-safe) instead of
  [`sf::st_intersection()`](https://r-spatial.github.io/sf/reference/geos_binary_ops.html).

- Add
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md)
  to return a long tibble of
  `taxon_name × ECO_NAME × n_occur × prop_occur` from GBIF occurrences,
  with `min_nb_occur` / `min_proportion` filters. Zero-occurrence taxa
  are kept with `n_occur = 0L` so downstream joins do not silently drop
  them.

- Add
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md)
  as the phyloseq wrapper for
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md).
  When `add_to_phyloseq = TRUE`, three columns are added to
  `@tax_table`: `ecoregion_top` (modal ecoregion), `ecoregion_n` (number
  of qualifying ecoregions) and `ecoregion_list` (semicolon-separated,
  ordered by descending occurrence count).

- Add
  [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md)
  to fetch georeferenced GBIF occurrences for a vector of taxa (capped
  by `n_occur`). Taxa with zero valid occurrences are listed in
  `attr(result, "missing_taxa")`.

- [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md)
  now works correctly with `gallery = TRUE` regardless of the
  `add_to_phyloseq` value: when `add_to_phyloseq = TRUE` the gallery is
  printed as a side-effect and the updated phyloseq object is returned
  invisibly. The `pixture` package dependency has been removed; the
  gallery is now built with `htmltools` (available on CRAN). Two new
  parameters `img_height` and `img_width` replace the previous `h`/`w`
  arguments passed via `...` to `pixture::pixgallery()`.

- Add
  [`fungal_traits_guilds()`](https://adrientaudiere.github.io/taxinfo/reference/fungal_traits_guilds.md)
  to enrich a phyloseq `tax_table` with guild and trait information from
  both the FungalTraits and FUNGuild databases in a single call. The
  function automatically calls \[gna_verifier_pq()\] when
  `currentCanonicalSimple` is absent, and optionally produces consensus
  columns (`cons_trophicMode`, `cons_trophicMode_agreement`) comparing
  the two sources.

- All main functions
  ([`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md),
  [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md),
  [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md),
  [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md),
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
  [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md))
  now support the `taxnames` parameter, allowing users to query
  information for specific taxonomic names without a phyloseq object.

- Added comprehensive tests for `taxnames` parameter usage across all
  functions.

- Add functions
  [`extract_spores_mycodb()`](https://adrientaudiere.github.io/taxinfo/reference/extract_spores_mycodb.md)
  and
  [`tax_spores_size_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_spores_size_pq.md)
  to retrieve spore size information from MycoDB.

- Add params `year_col` and `authorship_col` to
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  to output year of publication and authorship information for each
  taxa.

- Add function
  [`intra_taxnames_dist()`](https://adrientaudiere.github.io/taxinfo/reference/intra_taxnames_dist.md)
  to compute pairwise DNA distances among taxa with the same taxonomic
  names.

- Add function
  [`cluster_sbc()`](https://adrientaudiere.github.io/taxinfo/reference/cluster_sbc.md)
  to (post)cluster taxa into SBC (Species bound cluster) defined as
  “clusters that include all and only ESVs assigned to one species, the
  sequence similarity threshold can vary between these clusters” by
  Riley *et al.* 2025 (<https://doi.org/10.1186/s12915-025-02284-x>).
  Also add a new vignette to illustrate the use of
  [`cluster_sbc()`](https://adrientaudiere.github.io/taxinfo/reference/cluster_sbc.md).

- Print information when using
  [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)
  with `add_to_phyloseq = TRUE` to inform users that the phyloseq object
  is being updated.

- Add an example in
  [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)
  manual with the EPPO database to determine if pest species regulated
  in France are found in the example phyloseq object.

- Change the result column `genus` into `genusEpithet` from the
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  function to avoid confusion between “Genus” and “genus” columns and to
  debug the use of duckdb in `taxinfo_pq()`.

- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  now adds a `genusSpeciesEpithet` column (when
  `genus_species_canonical_col = TRUE`) that copies
  `currentCanonicalSimple` but is `NA` for genus-only names (i.e. when
  `specificEpithet` is `NA` or empty).

- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  gains a `species_only` parameter (default `TRUE`): when `TRUE`,
  `currentCanonicalSimple` is set to `NA` for uninomial matches
  (`matchedCardinality == 1`, i.e. genus or higher-rank names with no
  species epithet). `genusEpithet` is always populated regardless of
  this setting; `specificEpithet` is always `NA` for uninomials
  independently of this parameter.

### Bug fix

- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md):
  fixed verbose summary always reporting 0 accepted/synonym names when
  `add_to_phyloseq = FALSE` (was incorrectly reading dropped columns
  from `res_verifier_clean` instead of `res_verifier`). Fixed
  `matchedCardinality` threshold used for “uninomial” reporting (was
  `== 2` instead of `== 1`). Fixed `genusEpithet` and `specificEpithet`
  being absent from the return value when `add_to_phyloseq = FALSE` and
  `genus_species_canonical_col = TRUE` (the function was returning the
  raw GNA result instead of the cleaned tibble). Fixed potential
  many-to-many join when `add_to_phyloseq = TRUE` by deduplicating on
  `submittedName` after
  [`select()`](https://dplyr.tidyverse.org/reference/select.html) rather
  than before.

- Fixed issue in functions
  [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md)
  and
  [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md)
  due to the loss of the column verbatim_index in
  [`rgbif::name_backbone_checklist()`](https://docs.ropensci.org/rgbif/reference/name_backbone_checklist.html)
  (commit
  [c74602b](https://github.com/ropensci/rgbif/commit/c74602b1c50e9c5d1a1fd6251dcad23595a94345)).

### Documentation

- Updated documentation for all functions to clarify the new default
  behavior of `add_to_phyloseq`.
- Added examples showing both phyloseq and taxnames usage patterns.
- Updated vignettes to demonstrate the dual-input capability (phyloseq
  objects vs. taxonomic name vectors).
- Updated README to highlight the flexible input options.

## taxinfo 0.1.1

- Add `list_keywords` and `n_citation` columns in the return of
  [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md).

## taxinfo 0.1.0

- Initial github submission.
