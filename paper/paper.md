---
title: 'Taxinfo: Augment Phyloseq Objects with Taxonomy-Based Information'
tags:
  - R
  - Bioinformatic
  - Metagenomics
  - Barcoding
  - Reproducibility
authors:
  - name: Adrien Taudière
    orcid: 0000-0003-1088-1182
    affiliation: "1"
  - name: Mélanie Roy
    orcid: 0000-0002-4565-2331
    affiliation: "2"
  - name: Benoît Perez-Lamarque
    orcid: 0000-0001-7112-7197
    affiliation: "3"
  - name: Pascal De Franssu
    orcid: 0000-0001-7112-7197
    affiliation: "3"
affiliations:
 - name: IdEst, Saint-Bonnet-de-Salendrinque, 30460 France
   index: 1
 - name: Université Toulouse III - Paul Sabatier: Toulouse, FR 
   index: 2
 - name: Université Toulouse III - Paul Sabatier: Toulouse, FR 
   index: 3

date:  XXX
bibliography: paper.bib
---

# Summary

# Statement of Need

Metabarcoding is now a widely used method for studying biodiversity, conservation and ecosystem functioning (10.1111/j.1365-294X.2012.05542.x, https://doi.org/10.1111/mec.14350). By sequencing little region of the DNA of organisms, metabarcoding can be used to caracterize communities of organisms, sometimes at the species level (https://onlinelibrary.wiley.com/doi/10.1002/ece3.11020). A popular structure to analyze the data arising from metabarcoding is the phyloseq class of the phyloseq package (https://doi.org/10.1371/journal.pone.0061217). When taxonomic information at sufficiently narrow level is available, phyloseq objects can be enriched with taxonomic-based information from various external data sources. We presents the **taxinfo** package, a set of functions to augment phyloseq objects with taxonomic-based information from various external data sources such as GBIF, Wikipedia, GLOBI, OpenAlex, and other databases.


# State of the Field in R

# Features

## Clean and harmonize taxonomic names

The first step to enable the communication between database and phyloseq objects is to clean and harmonize taxonomic names. This is achieved by the `gna_verifier_pq()` function. It verifies and standardizes taxonomic names using the Global Names Architecture (GNA) API (https://doi.org/10.5281/zenodo.23697990) and adds the results to the phyloseq object. Several databases are available including global (e.g. Catalogue of Life Extended Release as GBIF used), taxonomically-focused (e.g. Index Fungorum for Fungi) and geographically-focused (e.g. TaxRef for France) ones. Moreover, the function can also take a vector of taxonomic names to help with for processing other type of object than phyloseq. Once the taxonomic names (either Genus or *Genus species* epithet) are clean, we can cross those names with other databases that document those living organisms


## Augment phyloseq objects with taxonomic-based information from external data sources

### In order to add (ecological) traits 

Most ecological studies are now based on previous knowledge on species to study natural ecosystems. Functional traits (from global raw trait such as trophic guilds to very precise trait such as leaf specific area) are pivotal to undertand complexe community dynamics. Using taxinfo, you can easily inform you list of taxa from eDNA with convservation status (IUCN), global range in the world (GBIF), and guilds for specific groups (e.g. FunGuilds for Fungi, Faprotax for Bacteria).

Other non-biological informations may interest researcher. Taxinfo allow to automatically find taxa illustration using wikimedia photo, level on popularity of a species in the general public (Number of Wikipedia view and different language pages for each taxa) and for researcher (number of citation Openalex).

### In order to flag doubtful assignments  

GBIF, ecoregion, altitude, your list (as they often do in marine eDNA studies, see https://github.com/ISYEB-ADNe/TRIDENT)

FUNGuild

## An illustration using eDNA from forest fungal communities 




# Acknowledgements


# References
