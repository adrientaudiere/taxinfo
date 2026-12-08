#' Plot the taxa occurrence using gbif.range package
#'
#' @description
#' <a href="https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle">
#' <img src="https://img.shields.io/badge/lifecycle-experimental-orange" alt="lifecycle-experimental"></a>
#'
#' Plot the GBIF occurrences of taxa (at most `n_occur` per taxon by default,
#'   all of them through [gbif.range::get_gbif()] with `n_occur = Inf`)
#'   using ggplot2. The function can take either a phyloseq object or a vector of
#'   taxonomic names. If a phyloseq object is provided, the taxonomic names are
#'   extracted from the specified taxonomic rank.
#'   The occurrences are plotted either as points or using hexagonal binning.
#'   The function can also filter the occurrences by country.
#' @param physeq (optional) A phyloseq object
#' @param taxnames (optional) A character vector of taxonomic names.
#' @param taxonomic_rank (Character, default "currentCanonicalSimple")
#'   The column(s) present in the @tax_table slot of the phyloseq object. Can
#'   be a vector of two columns (e.g. c("Genus", "Species")).
#' @param interactive_plot (logical, default FALSE) If TRUE, an interactive map is created using the package mapview.
#' @param zcol (character vector, default c("year", "taxonomicStatus")) Only used if interactive_plot is TRUE. The column(s) of the occurrences to use for coloring the points in the interactive map. See ?mapview::mapview() for more details.
#' @param hexagons (logical, default FALSE) Only used if interactive_plot is
#'  FALSE. If TRUE, use hexagonal binning to plot the occurrences.
#'  If FALSE, plot the occurrences as points.
#' @param bins (Number of bins for hexagonal binning, default 100) Only used if hexagons is TRUE and interactive_plot is FALSE.
#' @param verbose (logical, default TRUE) If TRUE, prompt some messages.
#' @param countries A character vector of country names to filter the occurrences. If NULL (default), all countries are used (no filter).
#' @param n_occur (numeric, default `1000`) Maximum number of occurrences
#'  fetched per taxon, with a direct [rgbif::occ_search()] request (about one
#'  second per 100 occurrences, whatever the number of GBIF records of the
#'  taxon). These are the first records returned by GBIF, not a random
#'  sample: for a widespread taxon they can come from a few countries, and
#'  with `hexagons = TRUE` the counts describe this sample. Set
#'  `n_occur = Inf` to fetch every occurrence with [gbif.range::get_gbif()],
#'  which takes several minutes per taxon above 10,000 GBIF records.
#' @param info_names (Character vector)
#'   The information to retrieve from GBIF for each occurrence. See
#'   [gbif.range::get_gbif()] for more details.
#' @param discard_genus_alone (logical, default `TRUE` when
#'  `taxonomic_rank == "currentCanonicalSimple"`). Passed to
#'  [taxonomic_rank_to_taxnames()].
#' @param discard_NA (logical, default `TRUE`). Passed to
#'  [taxonomic_rank_to_taxnames()].
#' @param ... Additional arguments to pass to [gbif.range::get_gbif()]. Only
#'  used with `n_occur = Inf`.
#'
#' @returns A list of ggplot2 objects, one for each taxon, or of mapview
#'  objects with `interactive_plot = TRUE` (which requires `physeq`). A taxon
#'  without GBIF match or occurrence gets no plot.
#' @export
#' @seealso [gbif.range::get_gbif()], [range_bioreg_pq()], [tax_occur_check_pq()], [tax_check_ecoregion()]
#'
#' @author Adrien Taudiere
#'
#' @examples
#' \dontrun{
#' data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini, data_sources = 210)
#'
#' p <- plot_tax_gbif_pq(
#'   subset_taxa_pq(
#'     data_fungi_mini_cleanNames,
#'     taxa_sums(data_fungi_mini) > 20000
#'   ),
#'   hexagons = TRUE,
#'   verbose = TRUE, bins = 50, n_occur = 100
#' )
#'
#' p <- plot_tax_gbif_pq(taxnames = c("Xylobolus subpileatus", "Stereum subpileatus"))
#'
#' p <- plot_tax_gbif_pq(taxnames = c("Stereum ostrea", "Mycena renati"))
#' requireNamespace("patchwork")
#' p[[1]] / p[[2]] & no_legend()
#'
#'
#' p <- plot_tax_gbif_pq(
#'   taxnames = c("Xylobolus subpileatus", "Stereum  subpileatus"),
#'   hexagons = TRUE, verbose = FALSE
#' )
#'
#' p <- plot_tax_gbif_pq(
#'   taxnames = c("Xylobolus subpileatus", "Stereum subpileatus"),
#'   hexagons = TRUE, verbose = FALSE, countries = c("france", "spain")
#' )
#'
#' p[[1]] + coord_fixed(ylim = c(30, 50), xlim = c(-5, 25)) + no_legend()
#'
#' p <- plot_tax_gbif_pq(
#'   taxnames = c(
#'     "Ossicaulis lachnopus",
#'     "Antrodiella brasiliensis",
#'     "Stereum ostrea",
#'     "Xylobolus subpileatus"
#'   ),
#'   hexagons = TRUE,
#'   verbose = F, bins = 50, n_occur = 100
#' )
#'
#' requireNamespace("patchwork")
#' (p[[1]] + p[[2]]) /
#'   (p[[3]] + p[[4]]) & no_legend()
#' }
#' @inheritParams gbif_match_taxa
plot_tax_gbif_pq <- function(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  interactive_plot = FALSE,
  zcol = c("year", "taxonomicStatus"),
  hexagons = FALSE,
  bins = 100,
  verbose = TRUE,
  countries = NULL,
  n_occur = 1000,
  info_names = c(
    "country",
    "country code",
    "acceptedScientificName",
    "ScientificName"
  ),
  discard_genus_alone = identical(taxonomic_rank, "currentCanonicalSimple"),
  discard_NA = TRUE,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL,
  ...
) {
  taxnames <- resolve_taxa_input(
    physeq = physeq,
    taxnames = taxnames,
    taxonomic_rank = taxonomic_rank,
    discard_genus_alone = discard_genus_alone,
    discard_NA = discard_NA
  )$taxnames

  if (!is.numeric(n_occur) || length(n_occur) != 1 || n_occur <= 0) {
    cli::cli_abort("{.arg n_occur} must be a positive number")
  }
  capped <- is.finite(n_occur)
  if (capped && ...length() > 0) {
    cli::cli_warn(
      "Arguments in {.arg ...} are passed to {.fn gbif.range::get_gbif}, which is only used with {.code n_occur = Inf}: they are ignored."
    )
  }
  if (capped) {
    gbif_taxa <- gbif_match_taxa(
      unique(taxnames),
      gbif_higherrank = gbif_higherrank,
      gbif_kingdom = gbif_kingdom
    )
  }
  country_codes <- NULL
  hex_note <- ""
  if (hexagons) {
    hex_note <- ", so hexagon counts describe this sample"
  }

  p <- vector("list", length(taxnames))
  check_package("maps")
  world <- map_data("world")

  if (!is.null(countries)) {
    check_package("rnaturalearth")
    # terra converts the sf object of rnaturalearth only if sf is loaded
    loadNamespace("sf")
    countries_sv <- rnaturalearth::ne_states(countries, returnclass = "sv")
    country_codes <- grep(
      "^[A-Z]{2}$",
      unique(countries_sv$iso_a2),
      value = TRUE
    )
  }

  for (i in seq_along(taxnames)) {
    if (verbose) {
      cli::cli_alert_info(paste0("Start the computation of ", taxnames[i]))
    }
    if (capped) {
      key <- gbif_taxa$usageKey[match(taxnames[i], gbif_taxa$verbatim_name)]
      if (is.na(key)) {
        cli::cli_alert_warning(
          "No GBIF taxon matches {.emph {taxnames[i]}}: no plot."
        )
        next
      }
      tax_gbif <- gbif_occ_search_page(
        key,
        limit = n_occur,
        start = 0,
        country = country_codes,
        cols = c(
          "decimalLongitude",
          "decimalLatitude",
          "basisOfRecord",
          "acceptedScientificName",
          "scientificName",
          "taxonomicStatus",
          "year",
          "country",
          "countryCode",
          "gbifID"
        )
      )
      if (nrow(tax_gbif) == 0) {
        cli::cli_alert_warning(
          "No GBIF occurrence found for {.emph {taxnames[i]}}: no plot."
        )
        next
      }
      if (verbose && nrow(tax_gbif) >= n_occur) {
        cli::cli_alert_info(
          "{.emph {taxnames[i]}}: only the first {.val {n_occur}} GBIF occurrences are plotted{hex_note}. Set {.code n_occur = Inf} to fetch them all."
        )
      }
    } else if (is.null(countries)) {
      tax_gbif <- gbif.range::get_gbif(taxnames[i], ...)
    } else {
      tax_gbif <- gbif.range::get_gbif(
        taxnames[i],
        geo = countries_sv,
        info_names = info_names,
        ...
      )
    }

    if (interactive_plot) {
      if (is.null(physeq)) {
        stop(
          "Interactive plot with taxnames only is not fully supported. Please use physeq parameter."
        )
      }

      check_package("mapview")
      check_package("htmltools")

      tax_sf <- sf::st_as_sf(
        tax_gbif,
        coords = c("decimalLongitude", "decimalLatitude"),
        crs = 4326
      )
      p[[i]] <- mapview::mapview(
        tax_sf,
        zcol = zcol,
        map.types = c(
          "CartoDB.Positron",
          "CartoDB.DarkMatter",
          "Esri.WorldImagery",
          "OpenTopoMap",
          "Stadia.StamenWatercolor",
          "Esri.NatGeoWorldMap"
        ),
        popup = leafpop::popupTable(tax_sf)
      )

      title_p_text <- taxa_summary_text(
        physeq,
        taxonomic_rank = taxonomic_rank,
        taxnames = taxnames[i],
        verbose = FALSE
      )

      title_p <- htmltools::tags$div(
        htmltools::tags$h3(
          taxnames[i],
          style = "color: black;
                   text-align: center;
                   font-family: Arial;
                   font-size: 16px;
                   margin: 0;
                   padding: 2px 15px;
    font-style: italic;"
        ),
        htmltools::tags$p(
          gsub(paste0(taxnames[i], ": "), "", title_p_text),
          style = "color: black;
                   text-align: center;
                   font-family: Arial;
                   font-size: 12px;
                   margin: 0;
                   padding: 2px 15px;
                   "
        ),
        style = "position: fixed;
           top: 10px;
           left: 50%;
           transform: translateX(-50%);
           z-index: 1000;
           border-radius: 5px;
                     background-color: rgba(255, 255, 255, 0.9);
  box-shadow: 0 2px 4px rgba(0,0,0,0.2);"
      )
      check_package("leaflet")
      p[[i]]@map <- p[[i]]@map |>
        leaflet::addControl(html = as.character(title_p), position = "topleft")
    } else {
      p[[i]] <- ggplot(data = world, aes(x = long, y = lat)) +
        geom_polygon(
          aes(group = group),
          fill = "grey80",
          color = "black",
          linewidth = 0.1
        ) +
        labs(
          title = bquote(italic(.(taxnames[i]))),
          subtitle = bquote(
            "Accepted name:" *
              " " *
              italic(.(
                unique(tax_gbif$acceptedScientificName)
              ))
          )
        )

      if (hexagons) {
        p[[i]] <- p[[i]] +
          geom_hex(
            data = tax_gbif,
            bins = bins,
            aes(
              x = decimalLongitude,
              y = decimalLatitude,
              color = basisOfRecord
            ),
            alpha = 0.8,
            linewidth = 0.4
          )
      } else {
        p[[i]] <- p[[i]] +
          geom_point(
            data = tax_gbif,
            aes(
              x = decimalLongitude,
              y = decimalLatitude,
              color = basisOfRecord
            ),
            alpha = 0.8
          )
      }
    }
  }
  return(p)
}
