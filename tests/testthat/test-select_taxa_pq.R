# Test select_taxa_pq function
# Examples from man page: select_taxa_pq.Rd

test_that("select_taxa_pq input validation", {
  # Test with NULL phyloseq object
  expect_error(select_taxa_pq(NULL))
})

test_that("select_taxa_pq aborts clearly when no taxa match", {
  expect_error(
    select_taxa_pq(
      data_fungi,
      taxonomic_rank = c("Genus", "Species"),
      taxnames = "Definitely Notataxon",
      verbose = FALSE
    ),
    "No taxa match"
  )
})

# Examples from man page: select_taxa_pq.Rd (lines 40-54)
test_that("select_taxa_pq selects taxa by currentCanonicalSimple", {
  # Example: select_taxa_pq(data_fungi_mini_cleanNames, taxonomic_rank = "currentCanonicalSimple",
  #   taxnames = c("Xylodon flaviporus", "Basidiodendron eyrei"), verbose = FALSE, clean_pq = FALSE)
  clean <- load_clean_pq()
  result <- select_taxa_pq(
    clean,
    taxonomic_rank = "currentCanonicalSimple",
    taxnames = c("Xylodon flaviporus", "Basidiodendron eyrei"),
    verbose = FALSE,
    clean_pq = FALSE
  )
  expect_s4_class(result, "phyloseq")
  # Result should have fewer taxa than original
  expect_true(ntaxa(result) <= ntaxa(clean))
})

test_that("select_taxa_pq selects taxa by multiple columns", {
  # Example: select_taxa_pq(data_fungi, taxonomic_rank = c("Genus", "Species"),
  #   taxnames = c("Xylodon flaviporus"), verbose = FALSE, clean_pq = FALSE)
  result <- select_taxa_pq(
    data_fungi,
    taxonomic_rank = c("Genus", "Species"),
    taxnames = c("Xylodon flaviporus"),
    verbose = FALSE,
    clean_pq = FALSE
  )
  expect_s4_class(result, "phyloseq")
})

test_that("select_taxa_pq selects taxa by Trait column", {
  # Example: select_taxa_pq(data_fungi, taxonomic_rank = "Trait", taxnames = c("Soft Rot"))
  expect_warning(expect_warning(expect_warning(
    result <- select_taxa_pq(
      data_fungi,
      taxonomic_rank = "Trait",
      taxnames = c("Soft Rot")
    )
  )))
  expect_s4_class(result, "phyloseq")
})

test_that("select_taxa_pq requires taxnames and drops the tree of a single taxon quietly", {
  expect_error(select_taxa_pq(data_fungi_mini, verbose = FALSE), "taxnames")

  skip_if_not_installed("ape")
  tree <- ape::rtree(phyloseq::ntaxa(data_fungi_mini))
  tree$tip.label <- phyloseq::taxa_names(data_fungi_mini)
  pq_tree <- phyloseq::merge_phyloseq(data_fungi_mini, phyloseq::phy_tree(tree))
  genera <- table(pq_tree@tax_table[, "Genus"])
  one_genus <- names(genera)[genera == 1][1]
  warns <- capture_warnings(
    expect_message(
      res <- select_taxa_pq(
        pq_tree,
        taxnames = one_genus,
        taxonomic_rank = "Genus"
      ),
      "tree is dropped"
    )
  )
  expect_false(any(grepl("reduce tree", warns)))
  expect_equal(phyloseq::ntaxa(res), 1)
})
