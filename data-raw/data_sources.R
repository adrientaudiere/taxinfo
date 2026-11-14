# Databases queried by taxinfo: objective, citation, URL, description and size.
#
# Usage, from the taxinfo root:   Rscript data-raw/data_sources.R
# Writes data-raw/data_sources.md (tables, one per objective) and
# data-raw/data_sources.csv (same content, one row per database).
#
# Counts
#   traits  number of information columns of the database: taxon names, higher
#           ranks and identifiers are left out (the `exclude` vectors below).
#   values  number of non-empty cells in those columns.
# Four databases are not plain tables and use their own unit, stated in their
# description: BactoTraits, FAPROTAX, metaTraits and BDC-Statuts. Online
# services have no trait table: `traits` stays empty and `values` is the number
# of records the service announces on the day of the run.
# Every database is counted in full: the ones taxinfo does not bundle entirely
# are downloaded once (about 100 MB) into the taxinfo cache directory.
# A count that fails (no network, missing package) is left empty with a message.
#
# To add a database: add one `db()` entry to `sources`.

suppressMessages(pkgload::load_all(".", quiet = TRUE))
# The default 60 s is too short for the TAXREF and BDC-Statuts archives.
options(timeout = 900)

cache_dir <- tools::R_user_dir("taxinfo", "cache")

out_md <- file.path("data-raw", "data_sources.md")
out_csv <- file.path("data-raw", "data_sources.csv")

# ---- counting helpers -------------------------------------------------------

count_cells <- function(df, exclude = character()) {
  # A trailing separator in the header gives an unnamed column: not a trait.
  keep <- !is.na(names(df)) & nzchar(names(df)) & !names(df) %in% exclude
  info <- df[keep]
  filled <- vapply(
    info,
    \(x) sum(!is.na(x) & nzchar(trimws(as.character(x)))),
    numeric(1)
  )
  c(traits = ncol(info), values = sum(filled))
}
stopifnot(identical(
  count_cells(data.frame(id = 1:3, a = c("x", "", NA), b = c(1, NA, 2)), "id"),
  c(traits = 2, values = 3)
))

read_ext <- function(file, sep = ",") {
  utils::read.csv(
    file.path("inst", "extdata", file),
    sep = sep,
    check.names = FALSE,
    na.strings = c("", "NA")
  )
}

records_only <- function(n) {
  c(traits = NA_real_, values = as.numeric(n))
}

get_json <- function(url) {
  jsonlite::fromJSON(url)
}

cached_download <- function(url) {
  dest <- file.path(cache_dir, basename(url))
  if (!file.exists(dest)) {
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    # Download next to the cache: an interrupted download is never reused.
    tmp <- tempfile()
    utils::download.file(url, tmp, mode = "wb", quiet = TRUE)
    file.copy(tmp, dest)
    unlink(tmp)
  }
  dest
}

unzip_entry <- function(zip, entry) {
  dir <- tempfile()
  utils::unzip(zip, files = entry, exdir = dir)
  file.path(dir, entry)
}

duck_query <- function(sql) {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbGetQuery(con, sql)
}

# count_cells() for a file too large to load: same rule, computed by DuckDB.
# The literal string "NA" is a value here (e.g. a Red List category).
count_cells_big <- function(file, delim, exclude = character()) {
  from <- sprintf(
    "read_csv('%s', delim = '%s', all_varchar = true)",
    file,
    delim
  )
  cols <- duck_query(paste("DESCRIBE SELECT * FROM", from))$column_name
  info <- setdiff(cols, exclude)
  filled <- paste(
    sprintf("count(nullif(trim(\"%s\"), ''))", info),
    collapse = " + "
  )
  n <- duck_query(sprintf("SELECT %s AS n FROM %s", filled, from))$n
  c(traits = length(info), values = as.numeric(n))
}

# ---- registry ---------------------------------------------------------------

db <- function(
  objective,
  database,
  citation,
  url,
  description,
  counted_on,
  count
) {
  list(
    objective = objective,
    database = database,
    citation = citation,
    url = url,
    description = description,
    counted_on = counted_on,
    count = count
  )
}

flag <- "Flag doubtful assignments"
eco <- "Add ecological traits"
meta <- "Add non-ecological metadata"

sources <- list(
  db(
    flag,
    "Global Names Verifier",
    "Mozzherin, D. Global Names Verifier (GNverifier). Global Names Architecture.",
    "https://verifier.globalnames.org",
    "Resolves scientific names against many taxonomic data sources (Catalogue of Life, GBIF, NCBI, Index Fungorum, TAXREF...); used to verify and correct the names. Values: name records over all its data sources.",
    "live API",
    \() {
      records_only(sum(
        as.numeric(taxize::gna_data_sources()$recordCount),
        na.rm = TRUE
      ))
    }
  ),
  db(
    flag,
    "GBIF",
    "GBIF.org. GBIF: the Global Biodiversity Information Facility. GBIF Secretariat (2023). GBIF Backbone Taxonomy. https://doi.org/10.15468/39omei",
    "https://www.gbif.org",
    "Occurrence records and taxonomic backbone; used for occurrences around the samples, ecoregion and altitude profiles and name matching, and as a source of photos. Values: occurrence records.",
    "live API",
    \() records_only(rgbif::occ_count())
  ),
  db(
    flag,
    "WWF/TNC terrestrial ecoregions",
    "Olson, D. M. et al. (2001). Terrestrial ecoregions of the world: a new map of life on Earth. BioScience, 51(11), 933-938. https://doi.org/10.1641/0006-3568(2001)051[0933:TEOTWA]2.0.CO;2",
    "https://www.worldwildlife.org/publications/terrestrial-ecoregions-of-the-world",
    "Map of the terrestrial ecoregions, biomes and realms; used to compare the ecoregion of a sample with those where a taxon is recorded in GBIF.",
    "full database",
    \() count_cells(sf::st_drop_geometry(load_ecoregions()))
  ),
  db(
    flag,
    "NCBI Nucleotide",
    "Sayers, E. W. et al. (2024). Database resources of the National Center for Biotechnology Information in 2025. Nucleic Acids Research, 53(D1). https://doi.org/10.1093/nar/gkae979",
    "https://www.ncbi.nlm.nih.gov/nucleotide/",
    "Public nucleotide sequences; used to fetch the sequences of the assigned species name and BLAST them back against the ASVs. Values: sequence records.",
    "live API",
    \() records_only(rentrez::entrez_db_summary("nuccore")[["Count"]])
  ),
  db(
    eco,
    "FungalTraits",
    "Polme, S. et al. (2020). FungalTraits: a user-friendly traits database of fungi and fungus-like stramenopiles. Fungal Diversity, 105, 1-16. https://doi.org/10.1007/s13225-020-00466-2",
    "https://doi.org/10.1007/s13225-020-00466-2",
    "Genus-level traits of fungi: lifestyles, decay type, growth form, fruitbody and hymenium type, ectomycorrhizal exploration type...",
    "full database",
    \() {
      count_cells(
        read_ext("fungal_traits.csv", sep = "\t"),
        c("jrk_template", "Phylum", "Class", "Order", "Family", "GENUS")
      )
    }
  ),
  db(
    eco,
    "FUNGuild",
    "Nguyen, N. H. et al. (2016). FUNGuild: an open annotation tool for parsing fungal community datasets by ecological guild. Fungal Ecology, 20, 241-248. https://doi.org/10.1016/j.funeco.2015.06.006",
    "https://github.com/UMNFuN/FUNGuild",
    "Trophic mode and ecological guild of fungal taxa, with a confidence ranking.",
    "full database",
    \() {
      count_cells(
        MiscMetabar::get_funguild_db(),
        c("taxon", "guid", "mbNumber", "taxonomicLevel")
      )
    }
  ),
  db(
    eco,
    "FunEndo",
    "Moghaddam, M. S. H. et al. (2026). FunEndo: a comprehensive global-scale fungal endophyte repository. Fungal Diversity, 136(2). https://doi.org/10.65390/fdiv.2026.136016",
    "https://doi.org/10.65390/fdiv.2026.136016",
    "Records of fungal endophytes with their host plant, plant organ, location, climate and reference.",
    "full database",
    \() {
      count_cells(
        read_ext("funendo_v0.1.csv.gz"),
        c(
          "Accession",
          "Fungi",
          "Scientific_Name",
          "Kingdom",
          "Phylum",
          "Class",
          "Order",
          "Family",
          "Genus",
          "Species"
        )
      )
    }
  ),
  db(
    eco,
    "Fungal spore traits",
    "Aguilar-Trigueros, C. A. et al. (2023). Symbiotic status alters fungal eco-evolutionary offspring trajectories. Ecology Letters, 26(9), 1523-1534. https://doi.org/10.1111/ele.14271",
    "https://github.com/bokulich-lab/q2-fungal-traits",
    "Spore type, length, width, area, volume and shape of fungal species.",
    "full database",
    \() {
      count_cells(
        read_ext("Spore_data_12Nov21.tsv", sep = "\t"),
        c("phylum", "class", "order", "family", "genus", "names_to_use")
      )
    }
  ),
  db(
    eco,
    "MycoDB",
    "MycoDB, base de donnees mycologique.",
    "https://www.mycodb.fr",
    "French mycological website with one page per species; used to read spore sizes. Queried page by page, so it cannot be counted.",
    "not countable",
    \() c(traits = NA_real_, values = NA_real_)
  ),
  db(
    eco,
    "BactoTraits",
    "Laderriere, V. et al. (2026). BactoTraits: a trait database for exploring functional diversity of bacterial communities. Scientific Data, 13(1). https://doi.org/10.1038/s41597-026-06652-2",
    "https://doi.org/10.24396/ORDAR-182",
    "Morphological and physiological traits of bacterial strains (oxygen, pH, temperature and salinity preferences, shape, motility...) built from BacDive. Traits: number of traits; values: filled trait-modality cells of the strain-level dataset.",
    "full database",
    \() {
      bt_resolve_file(
        NULL,
        "species",
        cache_dir,
        refresh = FALSE,
        verbose = FALSE
      )
      strains <- bt_read_bactotraits(file.path(
        cache_dir,
        "BACTOTRAITS_DATASET.csv.gz"
      ))
      groups <- bt_trait_groups(names(strains))
      c(
        traits = length(groups),
        values = count_cells(strains[unlist(groups, use.names = FALSE)])[[
          "values"
        ]]
      )
    }
  ),
  db(
    eco,
    "FAPROTAX",
    "Louca, S., Parfrey, L. W. & Doebeli, M. (2016). Decoupling function and taxonomy in the global ocean microbiome. Science, 353(6305), 1272-1277. https://doi.org/10.1126/science.aaf4507",
    "http://www.loucalab.com/archive/FAPROTAX/",
    "Metabolic and ecological functions of prokaryotes (nitrification, methanogenesis, fermentation...) taken from the literature on cultured strains. Traits: functional groups; values: taxon-function entries.",
    "full database",
    \() {
      groups <- parse_faprotax(file.path("inst", "extdata", "FAPROTAX.txt"))
      n_patterns <- vapply(
        groups,
        \(g) sum(vapply(g$elements, \(e) e$type == "pattern", logical(1))),
        numeric(1)
      )
      c(traits = length(groups), values = sum(n_patterns))
    }
  ),
  db(
    eco,
    "metaTraits",
    "Podlesny, D. et al. (2026). metaTraits: a large-scale integration of microbial phenotypic trait information. Nucleic Acids Research, 54(D1), D835-D841. https://doi.org/10.1093/nar/gkaf1241",
    "https://metatraits.embl.de",
    "Harmonised phenotypic traits of bacteria and archaea, from culture collections and genome-based predictions, on the GTDB taxonomy. Traits: distinct traits; values: species-trait summaries (GTDB species file).",
    "full database",
    \() {
      file <- mt_download(
        level = "species",
        taxonomy = "gtdb",
        no_predictions = FALSE,
        cache_dir = cache_dir,
        refresh = FALSE,
        verbose = FALSE
      )
      res <- duck_query(sprintf(
        "SELECT count(DISTINCT trait_name) AS traits, count(*) AS n FROM read_csv('%s', delim = '\t')",
        file
      ))
      c(traits = as.numeric(res$traits), values = as.numeric(res$n))
    }
  ),
  db(
    eco,
    "GloBI",
    "Poelen, J. H., Simons, J. D. & Mungall, C. J. (2014). Global biotic interactions: an open infrastructure to share and analyze species-interaction datasets. Ecological Informatics, 24, 148-159. https://doi.org/10.1016/j.ecoinf.2014.08.005",
    "https://www.globalbioticinteractions.org",
    "Species interactions (parasite of, eats, pollinates, has host...) gathered from the literature and from datasets. Traits: interaction types; the API gives no total number of interactions.",
    "live API",
    \() c(traits = nrow(rglobi::get_interaction_types()), values = NA_real_)
  ),
  db(
    eco,
    "BioShifts",
    "Lenoir, J. et al. (2020). Species better track climate warming in the oceans than on land. Nature Ecology & Evolution, 4(8), 1044-1059. https://doi.org/10.1038/s41559-020-1198-2",
    "https://bioshifts.github.io/BioShiftR/",
    "Documented range shifts of species under climate change: latitudinal and elevational shift rates and their direction.",
    "full database",
    \() {
      count_cells(
        BioShiftR::get_shifts(),
        c(
          "id",
          "article_id",
          "poly_id",
          "method_id",
          "sp_name_publication",
          "sp_name_checked",
          "subsp"
        )
      )
    }
  ),
  db(
    meta,
    "OpenAlex",
    "Priem, J., Piwowar, H. & Orr, R. (2022). OpenAlex: a fully-open index of scholarly works, authors, venues, institutions, and concepts. arXiv. https://doi.org/10.48550/arXiv.2205.01833",
    "https://openalex.org",
    "Open index of scholarly works; used to count (and list) the publications that name each taxon in their title or abstract. Values: indexed works.",
    "live API",
    \() {
      records_only(
        get_json("https://api.openalex.org/works?per-page=1")$meta$count
      )
    }
  ),
  db(
    meta,
    "Wikidata and Wikipedia",
    "Vrandecic, D. & Krotzsch, M. (2014). Wikidata: a free collaborative knowledgebase. Communications of the ACM, 57(10), 78-85. https://doi.org/10.1145/2629489",
    "https://www.wikidata.org",
    "Taxon items linked to the Wikipedia pages in every language and to Wikimedia Commons; used for the number of pages, page views and photos. Values: Wikidata items with a taxon name.",
    "live API",
    \() {
      query <- "SELECT (COUNT(*) AS ?n) WHERE { ?item wdt:P225 ?name }"
      res <- get_json(paste0(
        "https://query.wikidata.org/sparql?format=json&query=",
        utils::URLencode(query, reserved = TRUE)
      ))
      records_only(res$results$bindings$n$value)
    }
  ),
  db(
    meta,
    "IUCN Red List (through GBIF)",
    "IUCN. The IUCN Red List of Threatened Species.",
    "https://www.iucnredlist.org",
    "Conservation status of species (Least Concern to Extinct), read from the copy of the Red List held by GBIF. Values: accepted species in that copy.",
    "live API",
    \() {
      records_only(
        get_json(paste0(
          "https://api.gbif.org/v1/species/search?datasetKey=",
          "19491596-35ae-4a91-9a98-85cf505f1bd3&rank=SPECIES&status=ACCEPTED&limit=0"
        ))$count
      )
    }
  ),
  db(
    meta,
    "TAXREF v18",
    "TAXREF [Eds] (2025). TAXREF v18.0, referentiel taxonomique pour la France. PatriNat (OFB-CNRS-MNHN-IRD), Museum national d'Histoire naturelle, Paris. https://inpn.mnhn.fr/telechargement/referentielEspece/taxref/18.0/menu",
    "https://inpn.mnhn.fr/referentiels-donnees",
    "French national taxonomic reference, all kingdoms: rank, vernacular names, habitat and biogeographic status in each French territory. taxinfo bundles its fungi.",
    "full database",
    \() {
      zip <- cached_download(
        "https://assets.patrinat.fr/files/referentiel/TAXREF_v18_2025.zip"
      )
      count_cells_big(
        unzip_entry(zip, "TAXREFv18.txt"),
        delim = "\t",
        exclude = c(
          "REGNE",
          "PHYLUM",
          "CLASSE",
          "ORDRE",
          "FAMILLE",
          "SOUS_FAMILLE",
          "TRIBU",
          "CD_NOM",
          "CD_TAXSUP",
          "CD_SUP",
          "CD_REF",
          "CD_BA",
          "LB_NOM",
          "LB_AUTEUR",
          "NOMENCLATURAL_COMMENT",
          "NOM_COMPLET",
          "NOM_COMPLET_HTML",
          "NOM_VALIDE",
          "NOM_VALIDE_SIMPLE"
        )
      )
    }
  ),
  db(
    meta,
    "BDC-Statuts v18",
    "PatriNat (OFB-CNRS-MNHN-IRD). Base de connaissance Statuts des especes, version 18.",
    "https://inpn.mnhn.fr/referentiels-donnees",
    "Legal and conservation statuses of species in France: red lists, protection, regulations, international conventions. Traits: status types; values: statuses given to a taxon in a territory. taxinfo bundles an extract in wide format.",
    "full database",
    \() {
      zip <- cached_download(
        "https://assets.patrinat.fr/files/referentiel/BDC.zip"
      )
      res <- duck_query(sprintf(
        "SELECT count(DISTINCT CD_TYPE_STATUT) AS traits, count(*) AS n FROM read_csv('%s', all_varchar = true)",
        unzip_entry(zip, "BDC_18/bdc_18_01.csv")
      ))
      c(traits = as.numeric(res$traits), values = as.numeric(res$n))
    }
  ),
  db(
    meta,
    "EPPO: organisms regulated in France",
    "EPPO. EPPO Global Database.",
    "https://gd.eppo.int",
    "List of the plant pests regulated in France and their category, taken from the EPPO Global Database; the lists of other countries are available on the same site.",
    "full database",
    \() {
      count_cells(
        read_ext("EPPO_regulated_FR.csv"),
        c("eppocode", "organism_prefname")
      )
    }
  )
)

# ---- run the counts ---------------------------------------------------------

run_count <- function(src) {
  tryCatch(
    suppressMessages(suppressWarnings(src$count())),
    error = function(e) {
      message("x ", src$database, ": ", conditionMessage(e))
      c(traits = NA_real_, values = NA_real_)
    }
  )
}

rows <- lapply(sources, function(src) {
  message("Counting ", src$database)
  n <- run_count(src)
  data.frame(
    date = format(Sys.Date()),
    objective = src$objective,
    database = src$database,
    citation = src$citation,
    url = src$url,
    description = src$description,
    counted_on = src$counted_on,
    n_traits = n[["traits"]],
    n_values = n[["values"]]
  )
})
tab <- do.call(rbind, rows)

# ---- write the outputs ------------------------------------------------------

utils::write.csv(tab, out_csv, row.names = FALSE, na = "")

fmt_n <- function(x) {
  ifelse(
    is.na(x),
    "",
    format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  )
}

md_table <- function(d) {
  cells <- data.frame(
    Database = d$database,
    Description = d$description,
    Citation = d$citation,
    URL = paste0("<", d$url, ">"),
    Traits = vapply(d$n_traits, fmt_n, character(1)),
    Values = vapply(d$n_values, fmt_n, character(1)),
    `Counted on` = d$counted_on,
    Date = d$date,
    check.names = FALSE
  )
  line <- \(x) paste0("| ", paste(x, collapse = " | "), " |")
  c(
    line(names(cells)),
    line(c("---", "---", "---", "---", "---:", "---:", "---", "---")),
    apply(cells, 1, line)
  )
}

md <- c(
  paste0("# Databases queried by taxinfo (", format(Sys.Date()), ")"),
  "",
  paste0(
    "Generated on ",
    format(Sys.Date()),
    " by `data-raw/data_sources.R`; do not edit by hand."
  ),
  "",
  "- **Traits**: number of information columns of the database (taxon names, higher ranks and identifiers left out).",
  "- **Values**: number of non-empty cells in those columns. For an online service, the number of records it announces on the day of the run.",
  "- **Counted on**: `full database` (the whole database, downloaded when taxinfo only bundles a part of it), `live API` or `not countable`.",
  "- **Date**: day the counts were made.",
  "- A description states the unit when a database is not a plain table.",
  ""
)
for (objective in unique(tab$objective)) {
  md <- c(
    md,
    paste("##", objective),
    "",
    md_table(tab[tab$objective == objective, ]),
    ""
  )
}
writeLines(md, out_md)

n_failed <- sum(
  is.na(tab$n_values) &
    tab$counted_on != "not countable" &
    tab$database != "GloBI"
)
message(
  "Wrote ",
  out_md,
  " and ",
  out_csv,
  " (",
  nrow(tab),
  " databases, ",
  n_failed,
  " failed counts)."
)
