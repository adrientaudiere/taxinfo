#' Get and plot the range of taxa within a bioregion using gbif.range package
#' @description
#' <a href="https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle">
#' <img src="https://img.shields.io/badge/lifecycle-experimental-orange" alt="lifecycle-experimental"></a>
#'
#' A wrapper of [gbif.range::get_gbif()] and [gbif.range::get_range()] functions
#'   to get and plot the range of taxa using ggplot2.
#'   The function takes either a phyloseq object, from which it extracts the
#'   taxonomic names at the specified taxonomic rank, or a vector of
#'   taxonomic names (`taxnames`).
#'   The occurrences are plotted as points on a map, along with the range of
#'   the taxon within a specified bioregion. The bioregion used is "eco_terra",
#'   which corresponds to terrestrial ecoregions defined by the World Wildlife
#'  Fund (WWF).
#'
#' @aliases plot_range_bioreg_pq
#' @param physeq (optional) A phyloseq object. Either `physeq` or `taxnames` must be provided, but not both.
#' @param taxnames (optional) A character vector of taxonomic names.
#' @param taxonomic_rank (Character, default "currentCanonicalSimple")
#'  The column(s) present in the @tax_table slot of the phyloseq object. Can
#'  be a vector of two columns (e.g. c("Genus", "Species")).
#' @param occ_samp (Numeric, default 5000) Number of occurrences to sample from GBIF.
#'   See [gbif.range::get_gbif()] for more details. It does not bound the
#'   run time: above 10,000 GBIF records, [gbif.range::get_gbif()] splits the
#'   extent into tiles, counts the records of each tile and applies
#'   `occ_samp` to each of them, which takes several minutes per taxon. With
#'   `verbose = TRUE`, the number of GBIF records of each taxon is given
#'   before the fetch.
#' @param verbose (logical, default TRUE) If TRUE, prompt some messages. The
#'   ecoregion layer is downloaded once and kept in the folder given by
#'   `getOption("gbif.range.save_dir")`, by default the per-user cache of
#'   taxinfo (`tools::R_user_dir("taxinfo", "cache")`).
#' @param verbose_gbif_range (logical, default FALSE) If TRUE, prompt some
#'    messages from gbif.range functions.
#' @param make_plot (logical, default FALSE; TRUE in [plot_range_bioreg_pq()]) If TRUE, return a list of ggplot objects. Else return a list of range outputs from [gbif.range::get_range()].
#' @param crop_plot (logical, default TRUE) If TRUE, crop the plot to the extent of the bioregion.
#' @param remove_legend (logical, default TRUE) If TRUE, remove the legend from the plot.
#' @param discard_genus_alone (logical, default `TRUE` when
#'  `taxonomic_rank == "currentCanonicalSimple"`). Passed to
#'  [taxonomic_rank_to_taxnames()].
#' @param discard_NA (logical, default `TRUE`). Passed to
#'  [taxonomic_rank_to_taxnames()].
#' @param ... Additional arguments to pass to [gbif.range::get_gbif()].
#' @details
#' [plot_range_bioreg_pq()] is a wrapper of just a shortcut for
#'  `range_bioreg_pq(..., make_plot = TRUE)`.
#'
#' @export
#' @seealso [gbif.range::get_gbif()], [plot_tax_gbif_pq()], [gbif.range::get_range()]
#' @return If make_plot = TRUE, a list of ggplot objects, one for each taxon.
#' If make_plot = FALSE (default), a list of range outputs from [gbif.range::get_range()].
#' @author Adrien Taudiere
#' @examples
#' \dontrun{
#'
#' data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini, data_sources = 210)
#'
#' res_range <- range_bioreg_pq(subset_taxa(
#'   data_fungi_mini_cleanNames,
#'   currentCanonicalSimple %in% c("Xylodon flaviporus", "Basidiodendron eyrei")
#' ), occ_samp = 100)
#'
#' p <- plot_range_bioreg_pq(subset_taxa(
#'   data_fungi_mini_cleanNames,
#'   currentCanonicalSimple %in% c("Xylodon flaviporus", "Basidiodendron eyrei")
#' ), occ_samp = 100)
#'
#' requireNamespace("patchwork")
#' p[[1]] / p[[2]]
#'
#' p <- plot_range_bioreg_pq(subset_taxa_pq(
#'   data_fungi_mini_cleanNames,
#'   taxa_sums(data_fungi_mini) > 20000
#' ), occ_samp = 500)
#'
#' p[[1]] / p[[2]]
#' }
#' @inheritParams gbif_match_taxa
range_bioreg_pq <- function(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  occ_samp = 5000,
  verbose = TRUE,
  verbose_gbif_range = FALSE,
  make_plot = FALSE,
  crop_plot = TRUE,
  remove_legend = TRUE,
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

  gbif_taxa <- gbif_match_taxa(
    taxnames,
    gbif_higherrank = gbif_higherrank,
    gbif_kingdom = gbif_kingdom
  )

  save_dir <- getOption(
    "gbif.range.save_dir",
    tools::R_user_dir("taxinfo", "cache")
  )
  dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
  eco.terra <- gbif.range::read_ecoreg(
    ecoreg_name = "eco_terra",
    save_dir = save_dir
  )

  range_taxa_i_bioreg <- vector(mode = "list", length = length(taxnames))
  names(range_taxa_i_bioreg) <- taxnames
  p <- vector(mode = "list", length = length(taxnames))
  names(p) <- taxnames

  if (make_plot) {
    check_package("rnaturalearth")

    countries <-
      rnaturalearth::ne_countries(type = "countries", returnclass = "sf")
  }

  if (verbose) {
    pb <- cli::cli_progress_bar(total = length(taxnames))
  }

  for (i in seq_along(taxnames)) {
    tax_i <- taxnames[i]

    if (verbose) {
      cli::cli_progress_update(id = pb, set = i)
      cli::cli_alert_info("Finding GBIF occurrence for {.emph {tax_i}}")
      key <- gbif_taxa$usageKey[match(tax_i, gbif_taxa$verbatim_name)]
      if (!is.na(key)) {
        n_gbif <- gbif_occ_count(key, hasCoordinate = TRUE)
        if (n_gbif > 10000) {
          cli::cli_alert_warning(
            "{.emph {tax_i}} has {.val {n_gbif}} georeferenced GBIF records: above 10,000 the fetch takes several minutes, whatever {.arg occ_samp}."
          )
        } else {
          cli::cli_alert_info(
            "{.emph {tax_i}} has {.val {n_gbif}} georeferenced GBIF records."
          )
        }
      }
    }
    range_taxa_i <- gbif.range::get_gbif(tax_i, occ_samp = occ_samp, ...)
    if (verbose) {
      cli::cli_alert_info("Starting range computation for {.emph {tax_i}}")
    }

    range_taxa_i_bioreg[[tax_i]] <- tryCatch(
      gbif.range::get_range(
        range_taxa_i,
        ecoreg = eco.terra,
        ecoreg_name = "ECO_NAME",
        verbose = verbose_gbif_range,
        format = "SpatVector"
      ),
      error = function(e) {
        if (verbose) {
          cli::cli_alert_warning(
            "No range computed for {.emph {tax_i}}: {conditionMessage(e)}"
          )
        }
        return(NULL)
      }
    )

    if (make_plot) {
      if (is.null(range_taxa_i_bioreg[[tax_i]])) {
        if (verbose) {
          cli::cli_alert_warning(
            "Not enough occurrence data to plot {.emph {tax_i}}"
          )
        }
      } else {
        check_package("terra")
        bb_bioreg <-
          as.vector(terra::ext(range_taxa_i_bioreg[[tax_i]]$rangeOutput))[]

        range_i_bioreg <- range_taxa_i_bioreg[[tax_i]]$rangeOutput |>
          sf::st_as_sf()

        p[[tax_i]] <- ggplot() +
          geom_sf(
            data = countries,
            fill = "#bcbddc",
            color = "white",
            size = 0.2
          ) +
          geom_sf(data = range_i_bioreg, fill = "slateblue", col = NA) +
          geom_point(
            data = range_taxa_i,
            aes(x = decimalLongitude, y = decimalLatitude),
            color = "#99340470",
            size = 1.5,
            alpha = 0.2
          ) +
          theme_void() +
          labs(
            title = bquote(italic(.(tax_i))),
            subtitle = if (!is.null(physeq)) {
              taxa_summary_text(
                physeq,
                taxonomic_rank = taxonomic_rank,
                taxnames = tax_i,
                verbose = FALSE
              )
            } else {
              NULL
            }
          )

        if (remove_legend) {
          p[[tax_i]] <- p[[tax_i]] +
            theme(
              panel.background = element_blank(),
              plot.background = element_blank(),
              legend.position = "none"
            )
        }

        if (crop_plot) {
          p[[tax_i]] <- p[[tax_i]] +
            coord_sf(
              xlim = c(bb_bioreg[1], bb_bioreg[2]),
              ylim = c(bb_bioreg[3], bb_bioreg[4]),
              expand = FALSE
            )
        }
      }
    }
  }

  # Complete progress bar
  if (verbose) {
    cli::cli_progress_done(id = pb)
  }

  if (make_plot) {
    return(p)
  } else {
    return(range_taxa_i_bioreg)
  }
}
#' @rdname range_bioreg_pq
#' @export
plot_range_bioreg_pq <- function(...) {
  range_bioreg_pq(..., make_plot = TRUE)
}
