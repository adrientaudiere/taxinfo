#' Retrieve information about taxa from wikipedia
#'
#' @description
#' <a href="https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle">
#' <img src="https://img.shields.io/badge/lifecycle-experimental-orange" alt="lifecycle-experimental"></a>
#'
#' Retrieve information about taxa from wikipedia.
#'
#' @details
#' This is a very brut/raw approach of the notion of cultural keystone species
#' (see Mattalia et al. 2025, https://doi.org/10.1002/pan3.10653 for a review of the concept).
#'  Taxa with only genus name are discarded.
#'
#' @param physeq (optional) A phyloseq object. Either `physeq` or `taxnames` must be provided, but not both.
#' @param taxnames (optional) A character vector of taxonomic names.
#' @param taxonomic_rank  (Character, default = "currentCanonicalSimple")
#'  The column(s) present in the @tax_table slot of the phyloseq object. Can
#'  be a vector of two columns (e.g. the c("Genus", "Species")).
#' @param add_to_phyloseq (logical, default TRUE when physeq is provided, FALSE when taxnames is provided)
#' If TRUE, a new phyloseq object is returned with new columns in the tax_table.
#' Automatically set to TRUE when a phyloseq object is provided and FALSE when taxnames is provided.
#' Cannot be TRUE if `taxnames` is provided.
#' @param col_prefix A character string to be added as a prefix to the new
#' columns names added to the tax_table slot of the phyloseq object (default: NULL).
#' @param verbose (logical, default TRUE) If TRUE, prompt some messages.
#' @param languages_pages (Character vector or NULL, default NULL)
#'  If not NULL, only the languages present in this vector will be queried.
#'    The language codes are the two- or three-letter codes defined by ISO 639-1.
#'    For example, c("en", "fr", "de") will query only the English, French and
#'    German Wikipedia pages. If NULL (default), all languages will be queried.
#'    See https://en.wikipedia.org/wiki/List_of_Wikipedias for the
#'    list of language codes. Note that some taxa may not have pages in the
#'    specified languages. In this case, the function will return NA for these
#'    taxa.
#' @param time_to_sleep (numeric, default 0.3) Time to sleep between two calls to
#' wikipedia API.
#' @param summarize_function_length A function to summarize the page length
#' across languages. Default is "mean".
#' @param summarize_function_views A function to summarize the page views
#' across languages. Default is "sum".
#' @param n_days (numeric, default 30) Number of days to consider for the page views.
#' @param start_date The start date for the page views. If NULL (default),
#'   the start date is set to 'n_days' before the end date. Passed to
#'   [tax_get_wk_pages_info()].
#' @param end_date The end date for the page views. If NULL (default),
#'  the end date is set to yesterday's date. Passed to
#'  [tax_get_wk_pages_info()].
#' @param discard_genus_alone (logical, default `TRUE` when
#'  `taxonomic_rank == "currentCanonicalSimple"`). Passed to
#'  [taxonomic_rank_to_taxnames()].
#' @param discard_NA (logical, default `TRUE`). Passed to
#'  [taxonomic_rank_to_taxnames()].
#'
#' @returns Either a tibble (if add_to_phyloseq = FALSE) or a new phyloseq
#' object, if add_to_phyloseq = TRUE, with new column(s) in the tax_table.
#' The tibble contains the following columns:
#'   - `lang`: Number of languages in which the taxon has a wikipedia page
#'   - `page_length`: Mean length of the wikipedia pages (in characters)
#'   - `page_views`: Total number of page views over the last 'n_days' days
#'     (`NA` when a page-view request fails, e.g. when the API throttles it)
#'   - `taxon_id`: Wikidata taxon identifier (e.g. "Q10723171" for Stereum ostrea)
#'   - `taxa_name`: Taxonomic name used to query wikipedia
#'
#' @export
#' @seealso [tax_get_wk_lang()], [tax_get_wk_pages_info()], [tax_photos_pq()]
#' @examples
#' \dontrun{
#' data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini, data_sources = 210)
#'
#' wk_info <- tax_get_wk_info_pq(subset_taxa_pq(
#'   data_fungi_mini_cleanNames,
#'   taxa_sums(data_fungi_mini_cleanNames@otu_table) > 20000
#' ))
#'
#' data_fungi_mini_cleanNames_wk_info <-
#'   tax_get_wk_info_pq(data_fungi_mini_cleanNames)
#'
#' subset_taxa(data_fungi_mini_cleanNames_wk_info, !is.na(page_views)) |>
#'   tax_table() |>
#'   as.data.frame() |>
#'   distinct(currentCanonicalSimple, .keep_all = TRUE) |>
#'   ggplot(
#'     aes(
#'       x = log10(as.numeric(page_views) + 1),
#'       y = forcats::fct_reorder(currentCanonicalSimple, as.numeric(page_views)),
#'       col = Order
#'     )
#'   ) +
#'   geom_segment(aes(
#'     x = 0, xend = log10(as.numeric(page_views) + 1),
#'     y = currentCanonicalSimple, yend = currentCanonicalSimple
#'   ), linewidth = 0.4) +
#'   geom_point(aes(size = as.numeric(page_length)), shape = 15) +
#'   geom_text(aes(label = lang), size = 2, color = "black") +
#'   xlab("Page views log-10 transformed. Number denoted the number of language in #' wikipedia.
#'       Shape size is proportional to mean page lenght in wikipedia.") +
#'   ylab("")
#' }
#' @inheritParams augment_tax_table
tax_get_wk_info_pq <- function(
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
) {
  check_package("wikitaxa")
  check_wk_dates(start_date, end_date)

  resolved <- resolve_taxa_input(
    physeq = physeq,
    taxnames = taxnames,
    add_to_phyloseq = add_to_phyloseq,
    taxonomic_rank = taxonomic_rank,
    discard_genus_alone = discard_genus_alone,
    discard_NA = discard_NA
  )
  taxnames <- resolved$taxnames
  add_to_phyloseq <- resolved$add_to_phyloseq
  if (verbose) {
    check_source_backbone(
      physeq,
      expected_source = 207L,
      taxonomic_rank = taxonomic_rank
    )
  }

  if (verbose) {
    cli::cli_alert_info("Getting taxonomic IDs from Wikidata...")
  }
  taxids <- sapply(taxnames, function(name) {
    for (attempt in seq_len(3)) {
      result <- tryCatch(
        wikitaxa::wt_data_id(name),
        error = function(e) {
          if (grepl("too-busy", e$message, ignore.case = TRUE)) {
            wait <- 2^attempt
            cli::cli_alert_warning(
              "Wikidata API busy for {.val {name}}, retrying in {wait}s (attempt {attempt}/3)..."
            )
            Sys.sleep(wait)
            return(NULL)
          }
          cli::cli_alert_warning(
            "Failed to get Wikidata ID for {.val {name}}: {.emph {e$message}}"
          )
          return(NA_character_)
        }
      )
      if (!is.null(result)) {
        return(result)
      }
    }
    cli::cli_alert_warning("Giving up on {.val {name}} after 3 attempts.")
    return(NA_character_)
  })

  wk_lang <- lapply(taxids, tax_get_wk_lang, languages_pages = languages_pages)

  if (verbose) {
    pb <- cli::cli_progress_bar(total = length(taxnames))
  }

  wk_pages_info <- Map(
    function(x, names_x) {
      if (verbose) {
        # Update progress bar
        idx <- which(names(wk_lang) == names_x)
        cli::cli_progress_update(id = pb, set = idx)
        cli::cli_alert_info(
          "Getting page views from Wikipedia for {.emph {names_x}}"
        )
      }
      tax_get_wk_pages_info(
        tib_list = x,
        languages_pages = languages_pages,
        time_to_sleep = time_to_sleep,
        summarize_function_length = summarize_function_length,
        summarize_function_views = summarize_function_views,
        n_days = n_days,
        start_date = start_date,
        end_date = end_date
      )
    },
    wk_lang,
    names(wk_lang)
  )

  # Complete progress bar
  if (verbose) {
    cli::cli_progress_done(id = pb)
  }

  tib_info_wk <- tibble(
    "lang" = sapply(wk_lang, function(x) {
      if (!is.data.frame(x)) {
        NA
      } else if (nrow(x) == 1 && (is.na(x$site) || x$site == 0)) {
        # tax_get_wk_lang() answers one row of NA (unknown taxon) or 0 (no page)
        as.numeric(x$site)
      } else {
        nrow(x)
      }
    }),
    "page_length" = sapply(wk_pages_info, function(x) {
      if (is.list(x)) x$page_length else NA
    }),
    "page_views" = sapply(wk_pages_info, function(x) {
      if (is.list(x)) x$page_views else NA
    }),
    "taxon_id" = taxids,
    "taxa_name" = taxnames
  )

  if (add_to_phyloseq) {
    return(augment_tax_table(
      physeq,
      tib_info_wk,
      taxonomic_rank = taxonomic_rank,
      col_prefix = col_prefix,
      overwrite = overwrite
    ))
  } else {
    return(tib_info_wk)
  }
}

#' Retrieve the wikipedia pages for a given Wikidata taxon identifier
#'
#' @description
#' <a href="https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle">
#' <img src="https://img.shields.io/badge/lifecycle-experimental-orange" alt="lifecycle-experimental"></a>
#'
#' Filter only wikipedia page link to a language with a two- or three-letter code
#' defined by ISO 639-1 or ISO 639-3 (e.g. "en" for English, "fr" for French,
#' "de" for German). We also add a list of more-than-three-letter codes for
#' some languages: c("zh-yue", "nds-nl", "ru-sib", "bat-smg", "fiu-vro",
#'  "roa-rup", "map-bms", "cbk-zam", "roa-tara", "tokipona", "be-tarask",
#'   "zh-min-nan", "zh-classical"))
#' @param taxon_id (Character string, required) The Wikidata taxon identifier (e.g. "Q10723171" for Xylobolus subpileatus)
#' @param languages_pages (Character vector)
#' If not NULL, only the languages present in this vector will be queried.
#'
#' @returns A tibble with three columns, "title", "site" and "lang", and one
#'  row per wikipedia page. Three cases return a tibble of one row instead,
#'  with `title` set to `taxon_id`: `site` and `lang` are `NA` if the
#'  wikidata api returns a response different from 200 or if the taxon_id is
#'  set to NA or "", and `0` if the taxon has no page in any language. The
#'  tibble has no row when no page matches `languages_pages`. `NA` is returned
#'  when the request fails.
#' @export
#' @seealso [tax_get_wk_pages_info()], [tax_get_wk_info_pq()], [tax_photos_pq()]
#' @examples
#' tax_get_wk_lang("Q10723171")
#' tax_get_wk_lang("Q10723171") |>
#'   nrow()
#'
#' tax_get_wk_lang("Q10723171")
tax_get_wk_lang <- function(taxon_id, languages_pages = NULL) {
  if (length(taxon_id) != 1) {
    cli::cli_abort(
      "{.arg taxon_id} must be a single Wikidata identifier, not {.val {length(taxon_id)}} values."
    )
  }
  if (is.na(taxon_id) | taxon_id == "") {
    tib_links <- tibble("title" = taxon_id, "site" = NA, "lang" = NA)
    return(tib_links)
  }

  tryCatch(
    {
      url <- paste0(
        "https://www.wikidata.org/w/api.php?action=wbgetentities&ids=",
        taxon_id,
        "&format=json&props=sitelinks"
      )

      response <- wk_get(url)
      if (httr::status_code(response) == 200) {
        data <- jsonlite::fromJSON(httr::content(
          response,
          "text",
          encoding = "UTF-8"
        ))

        if (!is.null(data$entities[[taxon_id]]$sitelinks)) {
          sitelinks <- data$entities[[taxon_id]]$sitelinks
          wikipedia_links <- sitelinks[grepl("wiki$", names(sitelinks))]

          title <- unlist(lapply(wikipedia_links, function(x) x[["title"]]))

          tib_links <- tibble("title" = title, "site" = names(wikipedia_links))
          tib_links <- tib_links |>
            filter(grepl("wiki$", site)) |>
            mutate(lang = gsub("wiki$", "", site)) |>
            # filter out commonswiki, specieswiki, etc.
            filter(
              stringr::str_length(lang) %in%
                c(2, 3) |
                lang %in%
                  c(
                    "zh-yue",
                    "nds-nl",
                    "ru-sib",
                    "bat-smg",
                    "fiu-vro",
                    "roa-rup",
                    "map-bms",
                    "cbk-zam",
                    "roa-tara",
                    "tokipona",
                    "be-tarask",
                    "zh-min-nan",
                    "zh-classical"
                  )
            )

          if (!is.null(languages_pages)) {
            tib_links <- tib_links |>
              filter(lang %in% languages_pages)
          }
          return(tib_links)
        } else {
          tib_links <- tibble("title" = taxon_id, "site" = 0, "lang" = 0)
          return(tib_links)
        }
      } else {
        tib_links <- tibble("title" = taxon_id, "site" = NA, "lang" = NA)
        return(tib_links)
      }
    },
    error = function(e) {
      cli::cli_alert_warning(
        "Error for taxon {.val {taxon_id}}: {.emph {e$message}}"
      )
      return(NA)
    }
  )
}

#' Retrieve information about wikipedia pages for a given taxon id
#'
#' @description
#' <a href="https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle">
#' <img src="https://img.shields.io/badge/lifecycle-experimental-orange" alt="lifecycle-experimental"></a>
#'
#' Input can be either a taxon_id (Wikidata taxon identifier) or a tibble as
#' returned by [tax_get_wk_lang()].
#'
#' @param taxon_id (Character string) The Wikidata taxon identifier; either `taxon_id` or `tib_list` must be given (e.g. "Q10723171" for Xylobolus subpileatus)
#' @param tib_list A tibble as returned by [tax_get_wk_lang()] with columns
#'   "title", "site" and "lang".
#' @param languages_pages (Character vector)
#' If not NULL, only the languages present in this vector will be queried.
#'    The language codes are the two- or three-letter codes defined by ISO 639-1.
#'    For example, c("en", "fr", "de") will query only the English, French and
#'    German Wikipedia pages.
#' @param time_to_sleep (numeric, default 0.3) Time to sleep between two calls to
#' wikipedia API.
#' @param summarize_function_length A function to summarize the page length
#' across languages. Default is "mean". Other options can be "sum", "median",
#'  "max", "min", etc.
#' @param summarize_function_views A function to summarize the page views
#'  across languages. Default is "sum". Other options can be "mean", "median",
#'  "max", "min", etc.
#' @param n_days (numeric, default 30) Number of days to consider for the
#'  page views.
#' @param start_date The start date for the page views. If NULL (default),
#'   the start date is set to 'n_days' before the end date.
#' @param end_date The end date for the page views. If NULL (default),
#'  the end date is set to yesterday's date.
#' @param verbose (logical, default FALSE) If TRUE, prompt some messages.
#'
#' @returns A list with two elements:
#'  - `page_length`: Mean length of the wikipedia pages (in characters)
#'  - `page_views`: Total number of page views over the last 'n_days' days
#'    (`NA` when a page-view request fails, e.g. when the API throttles it)
#'
#'  Both are `0` when the taxon has no page. `NA` is returned instead of the
#'  list when the computation fails.
#'
#' @author Adrien Taudiere
#' @export
#' @seealso [tax_get_wk_lang()], [tax_get_wk_info_pq()], [tax_photos_pq()]
#' @examples
#' \dontrun{
#' tax_get_wk_pages_info("Q10723171")
#' tax_get_wk_pages_info("Q10723171", languages_pages = c("fr", "en"))
#' tax_get_wk_pages_info("Q10723171", languages_pages = c("fr"))
#'
#' pages_Q10723171 <- tax_get_wk_lang("Q10723171")
#' tax_get_wk_pages_info(tib_list = pages_Q10723171)
#' tax_get_wk_pages_info(
#'   tib_list = pages_Q10723171,
#'   summarize_function_length = "sum"
#' )
#' tax_get_wk_pages_info(
#'   tib_list = pages_Q10723171,
#'   summarize_function_length = "sum",
#'   n_days = 365
#' )
#'
#' tax_get_wk_pages_info(
#'   tib_list = pages_Q10723171,
#'   start_date = "2023-01-01",
#'   end_date = "2023-12-31"
#' )
#' }
tax_get_wk_pages_info <- function(
  taxon_id = NULL,
  tib_list = NULL,
  languages_pages = NULL,
  time_to_sleep = 0.3,
  summarize_function_length = "mean",
  summarize_function_views = "sum",
  n_days = 30,
  start_date = NULL,
  end_date = NULL,
  verbose = FALSE
) {
  check_wk_dates(start_date, end_date)
  if (is.null(tib_list) & !is.null(taxon_id)) {
    tib_list_pages <- tax_get_wk_lang(
      taxon_id,
      languages_pages = languages_pages
    )
  } else if (!is.null(tib_list) & is.null(taxon_id)) {
    tib_list_pages <- tib_list
  } else {
    cli::cli_abort(
      "Provide exactly one of {.arg taxon_id} and {.arg tib_list}."
    )
  }

  if (!is.null(languages_pages)) {
    tib_list_pages <- tib_list_pages |>
      filter(lang %in% languages_pages)
    if (nrow(tib_list_pages) == 0) {
      if (verbose) {
        cli::cli_alert_warning(
          "No pages found for taxon ID {.val {taxon_id}} in languages: {.val {paste(languages_pages, collapse = ', ')}}"
        )
      }
      return(list("page_length" = 0, "page_views" = 0))
    }
  }

  tryCatch(
    {
      if (
        nrow(tib_list_pages) == 0 |
          is.na(tib_list_pages$site[1]) |
          tib_list_pages$site[1] == 0
      ) {
        if (verbose) {
          cli::cli_alert_warning(
            "No pages found for taxon ID {.val {taxon_id}}"
          )
        }
        return(list("page_length" = 0, "page_views" = 0))
      }

      pages_len <- c()
      lang_views <- c()

      for (site_name in tib_list_pages$site) {
        lang_code <- gsub("wiki$", "", site_name)
        title <- tib_list_pages$title[tib_list_pages$site == site_name]

        if (verbose) {
          cli::cli_alert_info(
            "Getting page length for {.emph {title}} ({.val {lang_code}})"
          )
        }
        wiki_url <- paste0(
          "https://",
          lang_code,
          ".wikipedia.org/w/api.php?action=query&format=json&prop=revisions&rvprop=size&titles=",
          URLencode(title)
        )

        wiki_response <- wk_get(wiki_url)
        if (httr::status_code(wiki_response) == 200) {
          wiki_data <- jsonlite::fromJSON(httr::content(
            wiki_response,
            "text",
            encoding = "UTF-8"
          ))
          pages <- wiki_data$query$pages

          if (length(pages) > 0) {
            page_id <- names(pages)[1]
            if (!is.null(pages[[page_id]]$revisions)) {
              pages_len <- c(pages_len, pages[[page_id]]$revisions$size)
            }
          }
        }

        Sys.sleep(time_to_sleep)

        if (verbose) {
          cli::cli_alert_info(
            "Getting page views for {.emph {title}} ({.val {lang_code}})"
          )
        }

        if (is.character(start_date)) {
          start_date <- as.Date(start_date)
        }
        if (is.character(end_date)) {
          end_date <- as.Date(end_date)
        }
        if (is.null(end_date) && is.null(start_date)) {
          end_date <- Sys.Date() - 1
          start_date <- end_date - n_days + 1
        }
        start_str <- format(start_date, "%Y%m%d")
        end_str <- format(end_date, "%Y%m%d")

        stats_url <- paste0(
          "https://wikimedia.org/api/rest_v1/metrics/pageviews/per-article/",
          lang_code,
          ".wikipedia/all-access/all-agents/",
          URLencode(title, reserved = TRUE),
          "/daily/",
          start_str,
          "/",
          end_str
        )

        stats_response <- wk_get(stats_url)
        if (httr::status_code(stats_response) == 200) {
          stats_data <- jsonlite::fromJSON(httr::content(
            stats_response,
            "text",
            encoding = "UTF-8"
          ))

          if (!is.null(stats_data$items)) {
            lang_views <- c(
              lang_views,
              sum(stats_data$items$views, na.rm = TRUE)
            )
          }
        } else if (httr::status_code(stats_response) != 404) {
          # 404 = no view recorded; any other failure must not read as 0 views
          lang_views <- c(lang_views, NA)
        }
      }

      f <- match.fun(summarize_function_length)
      pages_len <- f(pages_len)

      f <- match.fun(summarize_function_views)
      lang_views <- f(lang_views)

      Sys.sleep(time_to_sleep)

      return(list("page_length" = pages_len, "page_views" = lang_views))
    },
    error = function(e) {
      cli::cli_alert_warning(
        "Error for taxon {.val {taxon_id}}: {.emph {e$message}}"
      )
      return(NA)
    }
  )
}

#' GET a Wikimedia URL (Wikidata, Wikipedia, page views)
#'
#' Wikimedia refuses most requests of a client without an identifying
#' User-Agent (HTTP 429), so every request names the package. A request still
#' throttled is retried after the delay asked by the server.
#'
#' @param url (character) The URL to query.
#' @returns A `httr` response.
#' @noRd
wk_get <- function(url) {
  httr::RETRY(
    "GET",
    url,
    httr::user_agent(paste0(
      "taxinfo/",
      utils::packageVersion("taxinfo"),
      " (https://github.com/adrientaudiere/taxinfo)"
    )),
    times = 3,
    terminate_on = c(200, 404),
    quiet = TRUE
  )
}

#' Check the page-view dates of the Wikipedia functions
#'
#' @param start_date,end_date Dates, or character strings read by
#'  [as.Date()], or `NULL`.
#' @param call Environment used in the error message.
#'
#' @returns `NULL`, invisibly. Called for its error.
#'
#' @author Adrien Taudiere
#' @keywords internal
check_wk_dates <- function(start_date, end_date, call = parent.frame()) {
  if (is.null(start_date) != is.null(end_date)) {
    cli::cli_abort(
      "{.arg start_date} and {.arg end_date} must be given together, or both left to {.code NULL}.",
      call = call
    )
  }
  if (!is.null(start_date) && as.Date(end_date) < as.Date(start_date)) {
    cli::cli_abort(
      "{.arg end_date} ({.val {as.character(end_date)}}) is before {.arg start_date} ({.val {as.character(start_date)}}).",
      call = call
    )
  }
  invisible(NULL)
}
