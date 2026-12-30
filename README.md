Data and R code: Indigenous fish diversity, availability and market price in the fish markets of Narsingdi district, Bangladesh
==========================================================================================================================

Authors: Umme Khadiza, Jenuk Akter, Md. Nazmus Sakib, Ruhul Amin Rifat, Kazi Ahsan Habib
Department of Fisheries Biology and Genetics, Sher-e-Bangla Agricultural University, Dhaka, Bangladesh
Contact: Kazi Ahsan Habib, habibka@sau.edu.bd

WHAT THIS ARCHIVE CONTAINS
  Survey: 19 fish markets in six upazilas of Narsingdi district, February-September 2026.
  185 price records (one price quote per species per market, BDT per kg); 164 are indigenous freshwater fishes
  (35 species). Each market was surveyed once: 13 markets in round 1 and 6 different markets in round 2.
  One seller per market also answered a short questionnaire (19 sellers). No seller names or phone numbers are included.

DATA FILES
  fish_prices_clean.csv          price records (one row per market x species)
  species_metadata.csv           35 indigenous species: authority, family, order, Red List of Bangladesh (2015) status
  market_metadata.csv            19 markets: coordinates, survey date, seller-questionnaire answers
  market_coordinates_final.csv   market coordinates used for Figure 1
  visit1_seller_sections.csv     seller questionnaire answers transcribed from the round-1 survey sheets
  visit2_species_rows.csv        species rows transcribed from the round-2 survey sheets
  data_dictionary.csv            meaning of every column
  validation_log.csv             log of the data checks and corrections made against the survey sheets

CODE
  narsingdi_full_analysis.R      complete analysis: data checks, availability and price classes, tests,
                                 bootstrap intervals, richness estimators and Figures 2-12
  narsingdi_study_area_map.R     Figure 1 (study-area map); optional, needs internet to download GADM boundaries

HOW TO REPRODUCE
  1. Install R (version 4.2 or later).
  2. Put all files in one folder.
  3. In R:  setwd("path/to/the/folder");  source("narsingdi_full_analysis.R", echo = TRUE)
  4. Tables are written to ./tables, figures to ./figures, and the console output of the tests to
     tables/statistical_tests.txt and tables/bootstrap_output.txt.
  Random seed: 2026 (bootstrap intervals are identical on every run).
  Packages: tidyverse, scales, patchwork, ggrepel, rstatix, vegan (map: sf, geodata, ggspatial).

IMPORTANT NOTES FOR USERS OF THE DATA
  - Each species has one price quote per market, so there are no replicate prices within a market.
    Records from the same market are not independent; all tests are exploratory.
  - Markets and survey rounds are confounded (each market was visited once).
  - Fish were identified from photographs and local names; no voucher specimens were kept.
  - Prices are retail quotes in BDT per kg, not recorded transactions.
  - Conservation status is the national Red List of Bangladesh (IUCN Bangladesh 2015), not the global IUCN category.
  - Taxonomy follows FishBase.

LICENCE
  Data: Creative Commons Attribution 4.0 International (CC BY 4.0).
  Code: MIT Licence.
  Please cite the Zenodo record and the paper (Khadiza et al., 2026, submitted).
