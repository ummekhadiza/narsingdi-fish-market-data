# =====================================================================
# Indigenous fish diversity, availability and price in the fish markets
# of Narsingdi district, Bangladesh  --  complete analysis in R
# (follows the approach of Nadia et al. 2022, Heliyon 8:e10526)
#
# INPUT FILES (same folder as this script):
#   fish_prices_clean.csv   185 price records (one row per market x species; each market surveyed once)
#   market_metadata.csv     19 visited markets: coordinates, survey date, seller-sheet answers
#   species_metadata.csv    35 indigenous species: authority, family, order, Red List status
#   data_dictionary.csv     meaning of every column (documentation only, not read)
#   (164 of the 185 records are indigenous freshwater species)
# OPTIONAL: narsingdi_study_area_map.R + market_coordinates_final.csv -> Figure 1
# OUTPUT : tables/*.csv, figures/*.png (300 dpi), tables/validation_report.txt
#
# HOW TO RUN (base R, no RStudio menus needed):
#   setwd("C:/path/to/your/folder")     # folder holding the CSV files
#   source("narsingdi_full_analysis.R", echo = TRUE)
#
# REQUIREMENTS: R >= 4.2 and the packages tidyverse, scales, patchwork, ggrepel, rstatix, vegan
#   (installed automatically if missing). The optional map (Figure 1) also needs sf, geodata,
#   ggspatial and an internet connection (it downloads GADM boundaries).
# RANDOM NUMBERS: set.seed(2026) is used, so the bootstrap intervals are the same on every run.
# SAVED CONSOLE OUTPUT: tables/validation_report.txt (data checks), tables/statistical_tests.txt
#   (all tests) and tables/bootstrap_output.txt (bootstrap intervals).
# DATA AND CODE ARCHIVE: Zenodo, DOI [to be added after upload].
# =====================================================================

while (sink.number() > 0) sink()     # close any output file left open by an earlier failed run
set.seed(2026)                       # the bootstrap intervals below are then reproducible
if (!file.exists("fish_prices_clean.csv"))
  stop("Set the working directory first: setwd('folder that holds fish_prices_clean.csv')")
pkgs <- c("tidyverse", "scales", "patchwork", "ggrepel", "rstatix", "vegan")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
invisible(lapply(pkgs, library, character.only = TRUE))
dir.create("tables",  showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)
sink("tables/validation_report.txt", split = TRUE)          # everything printed in section 1 is saved

usd_rate <- 122.8                    # BDT per USD used for the price classes (change if needed)
upazilas <- c("Belabo", "Monohardi", "Narsingdi Sadar", "Palash", "Raipura", "Shibpur")
pal <- c(Belabo = "#0072B2", Monohardi = "#E69F00", `Narsingdi Sadar` = "#009E73",
         Palash = "#CC79A7", Raipura = "#D55E00", Shibpur = "#56B4E9")
theme_set(theme_classic(base_size = 11) +
            theme(plot.title = element_text(face = "bold"),
                  axis.text.y = element_text(face = "italic")))
save_fig <- function(p, f, w = 7, h = 5) ggsave(file.path("figures", f), p, width = w, height = h, dpi = 300)
hav_km <- function(lat1, lon1, lat2, lon2) {                 # great-circle distance in km
  r <- 6371; p <- pi / 180
  a <- sin((lat2 - lat1) * p / 2)^2 + cos(lat1 * p) * cos(lat2 * p) * sin((lon2 - lon1) * p / 2)^2
  2 * r * asin(sqrt(a))
}

# ================================================================ 1. DATA + VALIDATION
dat  <- read_csv("fish_prices_clean.csv", show_col_types = FALSE) %>%
  mutate(Visit = factor(Visit), Upazila = factor(Upazila, levels = upazilas),
         Period = factor(Period, levels = c("Feb 2026", "May-Jun 2026", "Aug-Sep 2026")))
mkt  <- read_csv("market_metadata.csv", show_col_types = FALSE)
chk  <- read_csv("species_metadata.csv", show_col_types = FALSE)

cat("=== 1. DATA VALIDATION ===\n")
cat("Price records:", nrow(dat), "| visit 1:", sum(dat$Visit == 1), "| visit 2:", sum(dat$Visit == 2), "\n")
cat("Markets with price data:", n_distinct(dat$Market), "| markets in metadata:", nrow(mkt), "\n")
cat("\n[a] Missing values per column:\n"); print(colSums(is.na(dat)))
cat("\n[b] Price range (BDT/kg):", range(dat$Price_mid), " | non-numeric or <=0 prices:",
    sum(is.na(dat$Price_mid) | dat$Price_mid <= 0), "\n")
cat("\n[c] Market names in price data that are NOT in market_metadata.csv (must be none):\n")
print(setdiff(unique(dat$Market), mkt$Market))
cat("\n[d] Markets in metadata with no price data (coordinates exist, no survey records):\n")
print(mkt %>% filter(!Market %in% dat$Market) %>% select(Market_ID, Market, Upazila))
cat("\n[e] Same species listed twice in one market and visit (usually different sizes/sources):\n")
dups <- dat %>% count(Visit, Market, Species) %>% filter(n > 1); print(dups)
cat("\n[f] Coordinates: inside the district's bounding box (23.75-24.25 N, 90.55-91.05 E)?\n")
print(mkt %>% filter(Latitude < 23.75 | Latitude > 24.25 | Longitude < 90.55 | Longitude > 91.05) %>%
        select(Market, Latitude, Longitude))
cat("\n[g] Pairs of markets closer than 0.5 km (possible duplicate points):\n")
pr <- expand_grid(a = seq_len(nrow(mkt)), b = seq_len(nrow(mkt))) %>% filter(a < b) %>%
  mutate(Market_a = mkt$Market[a], Market_b = mkt$Market[b],
         km = hav_km(mkt$Latitude[a], mkt$Longitude[a], mkt$Latitude[b], mkt$Longitude[b])) %>%
  filter(km < 0.5) %>% select(Market_a, Market_b, km); print(pr)
cat("\n[h] Visit-1 prices that differ between the survey sheet and the Excel data file",
    "(Excel file is used; differences reflect fish size/source/time of day):\n")
print(dat %>% filter(Price_matches_sheet == "no") %>%
        select(Market, Species, Price_data = Price_mid, Price_on_sheet))
cat("   agree:", sum(dat$Price_matches_sheet == "yes", na.rm = TRUE),
    "| differ:", sum(dat$Price_matches_sheet == "no", na.rm = TRUE), "\n")
cat("\n[i] Survey dates flagged as uncertain on the sheets:\n")
print(dat %>% filter(Date_quality != "clear", Date_quality != "phone scan") %>%
        distinct(Market, Survey_date, Date_quality))
out_tbl <- dat %>% filter(Origin == "Native FW") %>% group_by(Species) %>% filter(n() >= 4) %>%
  mutate(med = median(Price_mid), ratio = Price_mid / med) %>% filter(ratio > 2 | ratio < 0.5) %>%
  ungroup() %>% select(Visit, Market, Species, Price_mid, med, ratio)
cat("\n[j] Price outliers (>2x or <0.5x the species median, species with n>=4):\n"); print(out_tbl)
write_csv(out_tbl, "tables/price_outliers.csv")
cat("\n[k] Non-indigenous, marine or unresolved records (excluded from the analysis):\n")
print(dat %>% filter(Origin != "Native FW") %>% count(Origin, Species, name = "Records"))
sink()

# analysis set = indigenous freshwater species only
nat   <- dat %>% filter(Origin == "Native FW")
n_mkt <- n_distinct(dat$Market)                                # 19 markets with price data

# ================================================================ 2. SPECIES COMPOSITION
cat("\nSpecies:", n_distinct(nat$Species), "| genera:", n_distinct(word(nat$Species, 1)),
    "| families:", n_distinct(nat$Family), "| orders:", n_distinct(nat$Order), "\n")
by_order  <- nat %>% distinct(Order, Species) %>% count(Order, name = "Species") %>%
  mutate(Percent = round(100 * Species / sum(Species), 1)) %>% arrange(desc(Species))
by_family <- nat %>% distinct(Family, Species) %>% count(Family, name = "Species") %>%
  mutate(Percent = round(100 * Species / sum(Species), 1)) %>% arrange(desc(Species))
write_csv(by_order, "tables/species_by_order.csv"); write_csv(by_family, "tables/species_by_family.csv")
f2 <- ggplot(by_order, aes(Species, fct_reorder(Order, Species))) + geom_col(fill = "#1b7f79", width = .7) +
  geom_text(aes(label = paste0(Species, " (", Percent, "%)")), hjust = -.1, size = 3.3) +
  scale_x_continuous(expand = expansion(mult = c(0, .25))) +
  labs(x = "Number of species", y = NULL, title = "Species richness by order") +
  theme(axis.text.y = element_text(face = "plain"))
save_fig(f2, "fig2_orders.png", 6.5, 3.6)

# ================================================================ 3. AVAILABILITY
# Rajbari classes: % of markets in which the species was found
avail <- nat %>% group_by(Species, Family, Order) %>%
  summarise(Records = n(), Markets = n_distinct(Market), Occurrence = 100 * Markets / n_mkt, .groups = "drop") %>%
  mutate(Availability = cut(Occurrence, c(0, 10, 25, 50, 101), right = FALSE,
                            labels = c("Very rare", "Rare", "Few", "Common"))) %>% arrange(desc(Occurrence))
write_csv(avail, "tables/availability.csv")
print(count(avail, Availability) %>% mutate(Percent = round(100 * n / sum(n), 1)))
cols_av <- c(Common = "#1b7f79", Few = "#7fb8b3", Rare = "#e9b44c", `Very rare` = "#d95f02")
f3 <- avail %>% slice_head(n = 22) %>%
  ggplot(aes(Occurrence, fct_reorder(Species, Occurrence), fill = Availability)) + geom_col(width = .75) +
  scale_fill_manual(values = cols_av) +
  labs(x = paste0("Occurrence (% of ", n_mkt, " markets)"), y = NULL, title = "Availability of the 22 most widespread species")
save_fig(f3, "fig3_availability.png", 6.8, 5.4)

# ================================================================ 4. PRICES
lim_bdt <- round(c(3, 8, 12) * usd_rate)                      # class limits in BDT/kg (368, 982, 1474 at 122.8 BDT/USD)
price_labels <- c(paste0("Low (<=", lim_bdt[1], ")"), paste0("Medium (", lim_bdt[1] + 1, "-", lim_bdt[2], ")"),
                  paste0("High (", lim_bdt[2] + 1, "-", lim_bdt[3], ")"), paste0("Very high (>", lim_bdt[3], ")"))
sp_sum <- nat %>% group_by(Species, Family, Order) %>%
  summarise(n = n(), Mean = mean(Price_mid), SD = sd(Price_mid), Median = median(Price_mid),
            Min = min(Price_min), Max = max(Price_max), .groups = "drop") %>%
  mutate(Price_USD = Mean / usd_rate,
         # classes follow Nadia et al. (2022): <=3, >3-8, >8-12, >12 USD/kg; shown here in BDT (limits x usd_rate)
         Price_class = cut(Price_USD, c(0, 3, 8, 12, Inf), labels = price_labels)) %>%
  arrange(desc(Mean))
write_csv(sp_sum, "tables/price_by_species.csv")
print(count(sp_sum, Price_class))
cat("\nOverall price (native, BDT/kg): median", median(nat$Price_mid), "| mean", round(mean(nat$Price_mid)),
    "| range", min(nat$Price_min), "-", max(nat$Price_max), "\n")
up_sum <- nat %>% group_by(Upazila, Visit) %>%
  summarise(Markets = n_distinct(Market), Records = n(), Species = n_distinct(Species),
            Median = median(Price_mid), Mean = mean(Price_mid), .groups = "drop")
write_csv(up_sum, "tables/price_by_upazila_visit.csv")

common_sp <- nat %>% count(Species) %>% filter(n >= 4) %>% pull(Species)
f5 <- nat %>% filter(Species %in% common_sp) %>%
  ggplot(aes(Price_mid, fct_reorder(Species, Price_mid, .fun = median))) +
  stat_summary(fun = median, geom = "crossbar", width = .6, fatten = 1, colour = "black", fun.min = median, fun.max = median) +
  geom_jitter(aes(colour = Upazila), height = .15, size = 2, alpha = .85) + scale_colour_manual(values = pal) +
  labs(x = "Retail price (BDT/kg)", y = NULL, title = "Price range of the most frequently recorded species", subtitle = "Black bar = median")
save_fig(f5, "fig5_price_range.png", 7.5, 5)

hm <- nat %>% filter(Species %in% (avail %>% slice_head(n = 14) %>% pull(Species))) %>%
  group_by(Species, Upazila) %>% summarise(Mean = mean(Price_mid), .groups = "drop")
hm <- hm %>% complete(Species, Upazila)                 # keep empty (not recorded) tiles so the grid is complete
f6 <- ggplot(hm, aes(Upazila, fct_reorder(Species, Mean, .fun = mean, na.rm = TRUE), fill = Mean)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  geom_text(aes(label = round(Mean)), colour = "black", size = 3, na.rm = TRUE) +   # one text colour for every tile
  scale_fill_gradient(low = "#fff3d6", high = "#e08a2c", name = "BDT/kg", na.value = "grey93") +  # light palette: black text is readable on all tiles
  scale_x_discrete(drop = FALSE) +
  labs(x = NULL, y = NULL, title = "Mean price by species and upazila", caption = "Grey tile = species not recorded in that upazila") +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
save_fig(f6, "fig6_heatmap.png", 7, 5)

# ================================================================ 5. VISIT AND SEASON
sink("tables/statistical_tests.txt", split = TRUE)          # sections 5-7: every test is saved to this file
vis <- nat %>% group_by(Species, Visit) %>% summarise(Mean = mean(Price_mid), .groups = "drop") %>%
  pivot_wider(names_from = Visit, values_from = Mean, names_prefix = "Visit") %>% drop_na() %>%
  mutate(Change_pct = 100 * (Visit2 - Visit1) / Visit1)
write_csv(vis, "tables/visit_comparison.csv")
cat("\nPaired Wilcoxon, species means visit 1 vs visit 2 (n =", nrow(vis), "species):\n")
print(wilcox.test(vis$Visit1, vis$Visit2, paired = TRUE, exact = FALSE))
f7 <- vis %>% pivot_longer(c(Visit1, Visit2), names_to = "Visit", values_to = "Mean") %>%
  ggplot(aes(Mean, fct_reorder(Species, Mean))) + geom_line(aes(group = Species), colour = "grey60") +
  geom_point(aes(colour = Visit), size = 2.6) + scale_colour_manual(values = c(Visit1 = "#0072B2", Visit2 = "#D55E00")) +
  labs(x = "Mean retail price (BDT/kg)", y = NULL, title = paste0("Mean price in the two survey rounds (", nrow(vis), " species in both)"))
save_fig(f7, "fig7_visits.png", 6.8, 5.2)

# species-adjusted price index (price / species median) lets cheap and expensive species be pooled
# Only species with >= 3 price records get an index: a species with 1 record always has index = 1 and adds no information.
min_rec <- 3
nat <- nat %>% group_by(Species) %>% mutate(PriceIndex = ifelse(n() >= min_rec, Price_mid / median(Price_mid), NA_real_)) %>% ungroup()
idx <- filter(nat, !is.na(PriceIndex))   # records used in all index-based tests
cat("\nPrice-index tests use", nrow(idx), "records of", n_distinct(idx$Species), "species (species with >=", min_rec, "records)\n")
cat("\nKruskal-Wallis, price index ~ survey period (Feb / May-Jun / Aug-Sep):\n")
print(kruskal.test(PriceIndex ~ Period, data = idx))
print(idx %>% group_by(Period) %>% summarise(Markets = n_distinct(Market), Records = n(), Median_index = median(PriceIndex), Mean_index = mean(PriceIndex)))
cat("\nWilcoxon rank-sum, price index visit 1 vs visit 2 (record level, exploratory):\n")
print(wilcox.test(PriceIndex ~ Visit, data = idx, exact = FALSE))
# NOTE: each market was surveyed once (13 markets in round 1, 6 different markets in round 2), so visit and market are confounded.
# The species-mean paired test above (n = 20 species) and this record-level test can disagree;
# report both and say which one the conclusion rests on. Index differences are small (a few per cent).

# Multiple testing: P values of the index tests (period, visit, upazila) are exploratory and unadjusted.
# Optional: p.adjust(c(p_period, p_visit, p_upazila), method = "holm") after storing the three P values.

# ================================================================ 6. UPAZILAS
cat("\nKruskal-Wallis, price index ~ upazila:\n"); print(kruskal.test(PriceIndex ~ Upazila, data = idx))
cat("\nPairwise Dunn test (Holm):\n"); print(dunn_test(idx, PriceIndex ~ Upazila, p.adjust.method = "holm"))
for (sp in c("Labeo rohita", "Labeo catla", "Ompok pabda", "Heteropneustes fossilis")) {
  d <- filter(nat, Species == sp)
  cat("\n", sp, "- Kruskal-Wallis across upazilas (n =", nrow(d), "):\n"); print(kruskal.test(Price_mid ~ Upazila, data = d))
}
cat("\nSpearman: species mean price vs number of markets in which the species was found\n")
print(cor.test(sp_sum$Mean, avail$Markets[match(sp_sum$Species, avail$Species)], method = "spearman", exact = FALSE))

# ================================================================ 7. ORIGIN (from the survey sheets)
# Farm_source_sheet = TRUE when the sheet gives a fish farm / "Project" as the source.
# Source/origin was typed from the survey sheets for both visits (some rows could not be matched, so n is smaller than the data).
org <- idx %>% filter(!is.na(Farm_source_sheet)) %>% mutate(Origin_sheet = ifelse(Farm_source_sheet == 1, "Farm", "Wild/other"))
if (n_distinct(org$Origin_sheet) == 2) {
  cat("\nRecords with a source on the sheet: ", nrow(org), "\n"); print(count(org, Origin_sheet))
  print(wilcox.test(PriceIndex ~ Origin_sheet, data = org, exact = FALSE))
}

sink()                                                       # end of statistical_tests.txt
# ================================================================ 8. CONSERVATION
status <- chk %>% count(IUCN_BD_2015) %>% mutate(IUCN_BD_2015 = factor(IUCN_BD_2015, c("LC", "NT", "VU", "EN")))
print(status)
cat("Threatened (VU+EN):", sum(status$n[status$IUCN_BD_2015 %in% c("VU", "EN")]), "of", sum(status$n), "species\n")
print(chk %>% filter(IUCN_BD_2015 %in% c("VU", "EN")) %>% select(Species, IUCN_BD_2015) %>%
        left_join(avail %>% select(Species, Markets, Occurrence), by = "Species") %>%
        left_join(sp_sum %>% select(Species, Mean), by = "Species") %>% arrange(IUCN_BD_2015))   # recomputed from the data, not from stale columns
f8a <- ggplot(status, aes(IUCN_BD_2015, n, fill = IUCN_BD_2015)) + geom_col(show.legend = FALSE) + geom_text(aes(label = n), vjust = -.4) +
  scale_fill_manual(values = c(LC = "#7fb8b3", NT = "#e9b44c", VU = "#e07b39", EN = "#b2182b")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = NULL, y = "Species", title = "Red List of Bangladesh status")
f8b <- sp_sum %>% count(Price_class) %>% ggplot(aes(Price_class, n)) + geom_col(fill = "#3b6fb6") +
  geom_text(aes(label = n), vjust = -.4) + scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = NULL, y = NULL, title = "Price class (BDT/kg)", caption = "Class limits follow Nadia et al. (2022): USD 3, 8, 12 per kg at 122.8 BDT/USD") +
  theme(axis.text.x = element_text(size = 7))
save_fig(f8a + f8b, "fig8_status_price.png", 8, 3.4)

# ================================================================ 9. RICHNESS AMONG MARKETS
rich <- nat %>% group_by(Market, Upazila, Visit) %>% summarise(Species = n_distinct(Species), .groups = "drop")
write_csv(rich, "tables/richness_by_market.csv")
f4 <- ggplot(rich, aes(Species, fct_reorder(Market, Species), fill = Upazila)) + geom_col() + scale_fill_manual(values = pal) +
  labs(x = "Indigenous species recorded", y = NULL, title = "Species richness by market") + theme(axis.text.y = element_text(face = "plain"))
save_fig(f4, "fig4_market_richness.png", 6.5, 5)

pa <- nat %>% distinct(Market, Species) %>% mutate(v = 1) %>%
  pivot_wider(names_from = Species, values_from = v, values_fill = 0) %>% column_to_rownames("Market")
hc <- hclust(vegdist(pa, method = "jaccard", binary = TRUE), "average")
png("figures/fig9_market_dendrogram.png", 2100, 1500, res = 300)
plot(hc, main = "Similarity of species composition among markets (Jaccard)", xlab = "", sub = "", cex = .8); dev.off()

# species accumulation: expected richness as markets are added (exact method = no random permutations, same result every run)
sp_est <- specpool(pa); print(sp_est)                 # Chao2 / jackknife / bootstrap estimates of total richness
acc    <- specaccum(pa, method = "exact")
acc_df <- tibble(Markets = acc$sites, Species = acc$richness, SD = acc$sd)
f10a <- ggplot(acc_df, aes(Markets, Species)) +
  geom_ribbon(aes(ymin = pmax(Species - 2 * SD, 0), ymax = Species + 2 * SD), fill = "#cfe6e3") +   # expected richness +/- 2 SD
  geom_line(colour = "#1b7f79", linewidth = 1) +
  geom_hline(yintercept = sp_est$chao, linetype = "dashed") +
  annotate("text", x = 1, y = sp_est$chao + 1.5, hjust = 0, size = 3.3,
           label = paste0("Chao2 estimate = ", round(sp_est$chao, 1), " species")) +
  scale_x_continuous(breaks = seq(1, n_mkt, 2)) + expand_limits(y = 0) +
  labs(x = "Markets sampled", y = "Cumulative indigenous species", title = "Species accumulation curve") +
  theme(axis.text.y = element_text(face = "plain"))
save_fig(f10a, "fig10_species_accumulation.png", 6, 4.5)
write_csv(as_tibble(sp_est), "tables/species_richness_estimate_chao2.csv")

# ================================================================ 10. MARKET METADATA + VISIT-2 SELLER SHEETS
f1 <- ggplot(mkt %>% mutate(Surveyed = factor(Surveyed)), aes(Longitude, Latitude, colour = Upazila, shape = Surveyed)) +
  geom_point(size = 3) + geom_text_repel(aes(label = Market_ID), size = 3, show.legend = FALSE) +
  scale_colour_manual(values = pal) + scale_shape_manual(values = c(yes = 16, `no price data` = 1)) + coord_quickmap() +
  labs(title = "Market locations (numbers = Market_ID in market_metadata.csv)")
save_fig(f1, "fig1_locations_quick.png", 7, 5.5)         # quick check; publication map = the map script below

v2 <- mkt %>% filter(Visit %in% c(1, 2))      # seller sections typed for both visits (one seller per market)
cat("\nSeller sheets, both visits (one seller per market, n =", nrow(v2), "markets):\n")
for (v in c("Size_class", "Availability_5y", "Demand", "Demand_change", "Main_reason", "Observes_bans", "Storage")) {
  cat("\n", v, "\n"); print(count(v2, .data[[v]]))
}
f9 <- v2 %>% count(Demand) %>% ggplot(aes(fct_relevel(Demand, "Moderate", "High", "Very high"), n)) +
  geom_col(fill = "#3b6fb6", width = .6) + labs(x = "Seller rating of demand", y = "Markets", title = "Seller-reported demand (19 sellers)") +
  theme(axis.text.y = element_text(face = "plain"))
save_fig(f9, "fig11_demand.png", 5.5, 3.5)

# ================================================================ 10b. UNCERTAINTY FOR A ONE-SELLER-PER-MARKET DESIGN
sink("tables/bootstrap_output.txt", split = TRUE)           # bootstrap intervals are saved to this file
# Each price is one quote from one seller, so there are no true replicates inside a market.
# The MARKET is therefore the sampling unit. Intervals below resample whole markets with replacement
# (cluster bootstrap) from the REAL records only. They describe uncertainty in the data we have; they do not add data.
# Report them as "bootstrap 95% CI", and treat every test above as exploratory / indicative.
set.seed(2026)
B <- 2000
boot_ci <- function(d, stat) {                       # d = records with a Market column; stat = function(data) -> number
  mk <- unique(d$Market)
  v  <- replicate(B, { s <- sample(mk, length(mk), replace = TRUE)
                       stat(d[unlist(lapply(s, function(m) which(d$Market == m))), ]) })
  c(Estimate = stat(d), Lower = unname(quantile(v, .025, na.rm = TRUE)), Upper = unname(quantile(v, .975, na.rm = TRUE)))
}
# (a) overall median price and median price index of indigenous species
ci_all <- rbind(Median_price_BDT = boot_ci(nat, function(d) median(d$Price_mid)),
                Mean_price_BDT   = boot_ci(nat, function(d) mean(d$Price_mid)),
                Median_index     = boot_ci(idx, function(d) median(d$PriceIndex)))
print(round(ci_all, 2)); write.csv(round(ci_all, 2), "tables/bootstrap_overall.csv")
# (b) price of each species recorded in >= 4 markets (median and 95% CI)
sp4 <- nat %>% count(Species) %>% filter(n >= 4) %>% pull(Species)
ci_sp <- do.call(rbind, lapply(sp4, function(s) data.frame(Species = s, n = sum(nat$Species == s),
           t(boot_ci(filter(nat, Species == s), function(d) median(d$Price_mid))))))
ci_sp <- arrange(ci_sp, desc(Estimate)); print(ci_sp); write_csv(ci_sp, "tables/bootstrap_price_by_species.csv")
# (c) availability (% of markets) with an exact binomial 95% CI -- shows how uncertain 'rare' and 'common' are
ci_av <- avail %>% rowwise() %>%
  mutate(CI_low  = 100 * binom.test(Markets, n_mkt)$conf.int[1],
         CI_high = 100 * binom.test(Markets, n_mkt)$conf.int[2]) %>% ungroup() %>%
  select(Species, Markets, Occurrence, CI_low, CI_high, Availability)
write_csv(ci_av, "tables/availability_with_ci.csv")
# (d) difference in the price index between visits, with a market-level bootstrap CI (visit 2 minus visit 1)
diff_vis <- function(d) mean(d$PriceIndex[d$Visit == 2]) - mean(d$PriceIndex[d$Visit == 1])
cat("\nPrice-index difference, visit 2 - visit 1 (market bootstrap):\n")
bs <- function(d) { m1 <- unique(d$Market[d$Visit == 1]); m2 <- unique(d$Market[d$Visit == 2])
  replicate(B, { a <- sample(m1, length(m1), TRUE); b <- sample(m2, length(m2), TRUE)
    mean(d$PriceIndex[d$Visit == 2 & d$Market %in% b]) - mean(d$PriceIndex[d$Visit == 1 & d$Market %in% a]) }) }
v <- bs(idx); print(round(c(Estimate = diff_vis(idx), Lower = unname(quantile(v, .025)), Upper = unname(quantile(v, .975))), 3))
sink()                                                       # end of bootstrap_output.txt
f10 <- ci_sp %>% ggplot(aes(Estimate, fct_reorder(Species, Estimate))) +
  geom_pointrange(aes(xmin = Lower, xmax = Upper), colour = "#1b7f79") +
  labs(x = "Median retail price (BDT/kg) with market-bootstrap 95% CI", y = NULL,
       title = "Price of species recorded in at least four markets")
save_fig(f10, "fig12_price_ci.png", 7, 4.8)

# ================================================================ 11. STUDY-AREA MAP (Figure 1)
# Needs: sf, geodata (downloads GADM boundaries - internet), ggspatial, patchwork
if (file.exists("narsingdi_study_area_map.R") && file.exists("market_coordinates_final.csv")) {
  try(source("narsingdi_study_area_map.R"), silent = FALSE)
}
writeLines(capture.output(sessionInfo()), "tables/session_info.txt")
cat("\nDone. Tables in ./tables, figures in ./figures\n")
