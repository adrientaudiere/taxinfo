#' Check whether GPS points fall in ecoregions occupied by a set of taxa
#'
#' @description
#' <a href="https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle">
#' <img src="https://img.shields.io/badge/lifecycle-experimental-orange" alt="lifecycle-experimental"></a>
#'
#' For each name in `taxnames` (or for each taxon of a `physeq` object), checks
#' whether a set of test GPS points lie within a WWF/TNC terrestrial ecoregion
#' that is present in the taxon's GBIF range. The test points are mapped to
#' ecoregions with [points_to_ecoregions()]; the GBIF occurrences of the taxa
#' are fetched as set by `method` and `sampling`.
#'
#' **Prefer `method = "download"` whenever GBIF credentials are available**
#' (see [check_gbif_credentials()]): a single download request for all taxa
#' is much lighter for the GBIF infrastructure than repeated searches, and
#' the answer rests on a random sample of all the records of each taxon.
#'
#' @inheritParams tax_ecoregion_occur_pq
#' @param longitudes (numeric vector) Longitudes of the points to test.
#' @param latitudes (numeric vector) Latitudes of the points to test. Must
#'  have the same length as `longitudes`.
#' @param sampling (character, default `"points"`). Which occurrences are
#'  fetched when `method = "search"`; not used with the download methods.
#'  - `"points"`: one request per taxon and per distinct ecoregion of the test
#'    points, restricted to the bounding box of that ecoregion. `n_occur` is
#'    shared equally between these ecoregions. The number of requests does
#'    not depend on the number of GBIF records of the taxon, and
#'    `taxon_ecoregions` only describes the occurrences fetched around the
#'    ecoregions of the points, not the whole range of the taxon. A bounding
#'    box is larger than its ecoregion: when a request reaches its limit
#'    without any record inside the ecoregion, the absence is not certain and
#'    a warning says so.
#'  - `"first"`: the first `n_occur` records returned by GBIF for the taxon,
#'    wherever they are (see [tax_ecoregion_occur()]). Not a random sample: an
#'    ecoregion where a widespread taxon does occur can be missing.
#'
#' @returns A list with four elements:
#' - `taxon_ecoregions`: the long tibble produced by [tax_ecoregion_occur()].
#'   When `saturation = TRUE` (which needs `sampling = "first"`),
#'   `attr(result$taxon_ecoregions, "saturation")` holds the per-taxon fetch
#'   summary.
#' - `points_ecoregion`: the tibble produced by [points_to_ecoregions()].
#' - `is_in_ecoregion`: a logical matrix with rownames = taxon names and
#'   colnames = `"point_<i>"`, shape `n_taxa x n_points`. `TRUE` means the
#'   ecoregion of the point is among the taxon's ecoregions that pass
#'   `min_nb_occur` / `min_proportion`.
#' - `ecoregion`: a named list (one named integer vector per taxon) kept for
#'   backward compatibility with earlier versions; prefer `taxon_ecoregions`.
#'
#' @details
#' The previous positional signature `tax_check_ecoregion(taxa_name, lon, lat)`
#' is no longer supported: the first argument is now `physeq`. Use
#' `tax_check_ecoregion(taxnames = "Sp.", longitudes = lon, latitudes = lat)`
#' for single-species calls.
#'
#' @author Adrien Taudiere
#' @inheritSection tax_occur_check Coordinate cleaning
#' @seealso [tax_ecoregion_occur()], [tax_ecoregion_occur_pq()],
#'  [points_to_ecoregions()], [tax_occur_check()]
#' @examples
#' \dontrun{
#' requireNamespace("rgbif")
#' res <- tax_check_ecoregion(
#'   taxnames = "Xylobolus subpileatus",
#'   longitudes = c(2.3522, 4.2),
#'   latitudes  = c(48.8566, 33),
#'   n_occur = 200
#' )
#' res$is_in_ecoregion
#' }
#' @export
#' @inheritParams gbif_match_taxa
tax_check_ecoregion <- function(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  longitudes,
  latitudes,
  n_occur = 1000,
  min_nb_occur = 0,
  min_proportion = 0,
  clean_coord = FALSE,
  verbose = TRUE,
  time_to_sleep = 0.3,
  saturation = FALSE,
  batch_size = 250,
  min_points = 100,
  patience = 2,
  method = c("search", "download", "download_sql"),
  sampling = c("points", "first"),
  country = NULL,
  discard_genus_alone = identical(taxonomic_rank, "currentCanonicalSimple"),
  discard_NA = TRUE,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL
) {
  if (missing(longitudes) || missing(latitudes)) {
    cli::cli_abort(
      "{.arg longitudes} and {.arg latitudes} must be provided"
    )
  }
  method <- match.arg(method)
  sampling <- match.arg(sampling)
  by_points <- method == "search" && sampling == "points"
  if (saturation && by_points) {
    cli::cli_abort(
      "{.code saturation = TRUE} needs {.code sampling = \"first\"}."
    )
  }
  check_country_codes(country)

  taxnames <- resolve_taxa_input(
    physeq = physeq,
    taxnames = taxnames,
    taxonomic_rank = taxonomic_rank,
    discard_genus_alone = discard_genus_alone,
    discard_NA = discard_NA
  )$taxnames

  points_tbl <- points_to_ecoregions(longitudes, latitudes)

  truncated <- NULL
  if (by_points) {
    occ <- ecoregion_points_fetch(
      gbif_taxa = gbif_match_taxa(
        unique(taxnames),
        gbif_higherrank = gbif_higherrank,
        gbif_kingdom = gbif_kingdom
      ),
      eco_names = unique(stats::na.omit(points_tbl$ECO_NAME)),
      ecoregions = load_ecoregions(),
      n_occur = n_occur,
      country = country,
      time_to_sleep = time_to_sleep
    )
    truncated <- attr(occ, "truncated")
    if (clean_coord && nrow(occ) > 0) {
      occ <- clean_occ_coords(occ, verbose = verbose)
    }
    attr(occ, "missing_taxa") <- setdiff(unique(taxnames), occ$taxon_name)
    taxon_tbl <- ecoregion_occur_summary(
      occ,
      taxnames,
      min_nb_occur,
      min_proportion
    )
  } else {
    taxon_tbl <- tax_ecoregion_occur(
      taxnames = taxnames,
      n_occur = n_occur,
      method = method,
      min_nb_occur = min_nb_occur,
      min_proportion = min_proportion,
      clean_coord = clean_coord,
      verbose = verbose,
      time_to_sleep = time_to_sleep,
      saturation = saturation,
      batch_size = batch_size,
      min_points = min_points,
      patience = patience,
      country = country,
      gbif_higherrank = gbif_higherrank,
      gbif_kingdom = gbif_kingdom
    )
  }

  is_in <- matrix(
    FALSE,
    nrow = length(unique(taxnames)),
    ncol = length(longitudes),
    dimnames = list(
      unique(taxnames),
      paste0("point_", seq_along(longitudes))
    )
  )
  for (tn in rownames(is_in)) {
    taxon_eco <- taxon_tbl |>
      dplyr::filter(
        .data$taxon_name == tn,
        !is.na(.data$ECO_NAME)
      ) |>
      dplyr::pull(.data$ECO_NAME)
    is_in[tn, ] <- points_tbl$ECO_NAME %in% taxon_eco
  }

  if (!is.null(truncated)) {
    found <- paste(taxon_tbl$taxon_name, taxon_tbl$ECO_NAME)
    unsure <- truncated[
      !paste(truncated$taxon_name, truncated$ECO_NAME) %in% found,
    ]
    if (nrow(unsure) > 0) {
      cli::cli_warn(c(
        "{.val {nrow(unsure)}} absence{?s} {?is/are} not certain: GBIF holds more records in the bounding box of the ecoregion than were examined.",
        "i" = "For example: {.val {utils::head(paste(unsure$taxon_name, unsure$ECO_NAME, sep = ' / '), 3)}}.",
        "i" = "Raise {.arg n_occur} or use {.code method = \"download\"}."
      ))
    }
  }

  ecoregion_list <- lapply(
    split(taxon_tbl, taxon_tbl$taxon_name),
    function(df) {
      df <- df[!is.na(df$ECO_NAME), , drop = FALSE]
      stats::setNames(as.integer(df$n_occur), df$ECO_NAME)
    }
  )

  list(
    taxon_ecoregions = taxon_tbl,
    points_ecoregion = points_tbl,
    is_in_ecoregion = is_in,
    ecoregion = ecoregion_list
  )
}
