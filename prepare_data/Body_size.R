# Purpose:
#   1. Fits taxon-specific log-log allometric equations (ln(DM) = ln(a) + b*ln(L))
#      with Duan's smearing correction from clean "Individual smaple" rows in
#      the authors' dataset (where n >= 6 and R^2 >= 0.50).
#   2. Falls back to published family/order equations (Benke et al. 1999;
#      Baumgaertner & Rothhaupt 2003; Mocq et al. 2024) for uncalibrated taxa.
#   3. Imputes missing lengths via conspecific dataset means or tree-hole proxies.
# ==============================================================================


library(dplyr)
library(readr)
library(tidyr)
library(lubridate)


# Taxonomic information data: -------------------
Taxon_inf <- read_csv("data/raw_data/SpID_taxonomic_info.csv") %>%
  rename(Morphosp = "Full name ID species/morphospecies(for papaer2)") %>%
  select(Species_ID, Taxon_in_data, Morphosp, Species, Genus, Tribe, Subfamily, Family, Superfamily, Clade, Infraorder, Suborder, Order)

# Are there duplicates in Species_ID?
Taxon_inf %>% 
  group_by(Species_ID) %>% 
  summarise(n = n(), .groups = "drop") %>%
  arrange(desc(n))
# some species_ID have different morphospecies


# Species_ID level:
# Species_ID (not morphospecies) was used for coding body size data
Taxon_inf_Sp_ID <- Taxon_inf %>%
  select(-Morphosp, - Taxon_in_data) %>% 
  group_by(Species_ID) %>%
  # collapse to one row per Species_ID with taking first non-missing values
  summarise(
    across(everything(), ~ dplyr::first(na.omit(.x))),  
    .groups = "drop")



# Body size data ------------------

# II) Body size measurements ----------------------------------------------

# All body size data (own measurements) 
# Body size data are coded by  Species_ID (not Morphospecies)

# Individual level:

body_size <- read_csv("data/raw_data/traits/body_measurements_merged_final.csv") %>%
  rename(Sp_ID=Species_ID) %>% 
  rename(dry_weight_mg = "dry_weight _mg")

names(body_size)


body_size %>% 
  filter(Individual_ID=="Atr1")%>% 
  select(Sp_ID, Species, Individual_ID,  Plot, length_mm, wet_weight_mg, dry_weight_mg, weight_individually)

body_size %>% 
  filter(Sp_ID=="Stratio_sp")%>% 
  select(Sp_ID, Individual_ID,  Plot, length_mm, wet_weight_mg, dry_weight_mg, weight_individually)

body_size_a %>% filter(grepl("^Silvicola_sp", Individual_ID)) %>% 
  select(Sp_ID, Individual_ID,  Plot, length_mm, wet_weight_mg, dry_weight_mg, weight_individually)



## FIX DATA ERRORS: ---------------------------------------------------
body_size_a <- body_size %>% 
  dplyr::select(Sp_ID, Species, Individual_ID, Plot, Tree_ID, Sampling_date, length_mm, wet_weight_mg, dry_weight_mg, weight_individually) %>% 

  ### 1) Correct taxa name mistakes:   --------
  mutate(Sp_ID=case_when(Sp_ID=="Fanii_unk1" ~ "Faniidae",
                         Sp_ID=="Dasyhelea_sp7" ~ "Dashylea_sp",
                         Sp_ID=="Unk_Dip20" ~ "Doli_sp",
                         Sp_ID=="Unk_Dip7" ~ "Dip_unk_7",  
                         Sp_ID=="Unk_Dip29" ~ "Unk_Col28_Unk_Dip29",
                         TRUE ~ Sp_ID)) %>%
  
   ### 2)  Fix typos (verified with original lab sheets by Silvia):
             
  mutate(
    length_mm=ifelse(Individual_ID=="Silvicola_sp4", 13.15, length_mm),
             # Sp_ID=="Stratio_sp" (Stratio_sp1 to Stratio_sp10): original group wet weight was "1,62*" mg across 10 individuals (group weight)
    wet_weight_mg = ifelse(Sp_ID=="Stratio_sp", 1.62, wet_weight_mg),
            # 2. Atr1: wet weight copied as 0.30 instead of 0.03 mg (should be thus flagged
            #    as unreliable  because 0.03 mg < dry_weight_mg measurement)
    wet_weight_mg = if_else(Individual_ID == "Atr1", 0.03, wet_weight_mg)) %>% 
 
   ### 3) correct weight_individually==FALSE for missing both wet and dry biomass: 
  # Dip_unk_7_1:Dip_unk_7_10 and Psy6_1:Psy6_2 are omitted here because both their wet_weight_mg and dry_weight_mg are NA
  mutate(weight_individually = ifelse(is.na(wet_weight_mg) & is.na(dry_weight_mg), TRUE, weight_individually)) 


# PARTITION POOLED GROUP WEIGHT MEASUTREMENTS :  ---------------------------------------------

# Which samples were weighed collectively (weight_individually==FALSE) vs. individually (weight_individually==TRUE)?

body_size_a %>% filter(weight_individually==FALSE) %>% 
  print(n=Inf) 

#   When individuals were weighed together as a pooled batch (weight_individually == FALSE),
#   total batch biomass (M_total, in mg) is partitioned back to each individual (M_i)
#   proportionally to its measured body length (L_i, in mm) raised to a taxon-specific
#   allometric scaling exponent (b):
#
#       M_i = M_total * (L_i^b / sum(L_j^b))
#
#   Because the taxonomic scaling constant 'a' in the standard power equation (M = a * L^b)
#   cancels out in the ratio, this approach preserves the exact measured batch weight while
#   accounting for non-linear size differences among individuals. Uniform ethanol shrinkage
#   across individuals within the same sample vial also cancels out in the length ratio.
#
# SCALING EXPONENTS (b):
slope_literature <- tribble(
  ~Sp_ID,         ~b_exp,
  "Dashylea_sp",  2.439,  # Ceratopogonidae (Benke et al., 1999)
  "Silvicola_sp", 2.692,  # Diptera order-level (Benke et al., 1999)
  "Syrph",        2.692,  # Diptera order-level (Benke et al., 1999)
  "Stratio_sp",   2.692,  # Diptera order-level (Benke et al., 1999)
  "Dip_unk_7",    2.790,  # Coleoptera: Curculionidae (Benke et al., 1999)
  "Psy6",         2.692   # Diptera order-level (Benke et al., 1999)
  )
# REFERENCE:
#   Benke, A. C., Huryn, A. D., Smock, L. A., & Wallace, J. B. (1999). Length-mass
#   relationships for freshwater macroinvertebrates in North America with particular
#   reference to the southeastern United States. Journal of the North American
#   Benthological Society, 18(3), 308-343. https://doi.org


body_size_b <- body_size_a %>% 
  mutate(
    # =========================================================================#
    # 1. Dashylea_sp1:Dashylea_sp10 (10 individuals)
    # Pooled wet weight = 0.28 mg, pooled dry weight = 0.25 mg
    # b = 2.439 is the Ceratopogonidae larval scaling exponent (Benke et al., 1999)
    # =========================================================================#
    wet_weight_mg = ifelse(
      Individual_ID %in% c("Dashylea_sp1", "Dashylea_sp2", "Dashylea_sp3", "Dashylea_sp4", "Dashylea_sp5",
                           "Dashylea_sp6", "Dashylea_sp7", "Dashylea_sp8", "Dashylea_sp9", "Dashylea_sp10"),
      0.28 * (length_mm^2.439) / sum(length_mm[Individual_ID %in% c("Dashylea_sp1", "Dashylea_sp2", "Dashylea_sp3", "Dashylea_sp4", "Dashylea_sp5",
                                                                    "Dashylea_sp6", "Dashylea_sp7", "Dashylea_sp8", "Dashylea_sp9", "Dashylea_sp10")]^2.439),
      wet_weight_mg),
    dry_weight_mg = ifelse(
      Individual_ID %in% c("Dashylea_sp1", "Dashylea_sp2", "Dashylea_sp3", "Dashylea_sp4", "Dashylea_sp5",
                           "Dashylea_sp6", "Dashylea_sp7", "Dashylea_sp8", "Dashylea_sp9", "Dashylea_sp10"),
      0.25 * (length_mm^2.439) / sum(length_mm[Individual_ID %in% c("Dashylea_sp1", "Dashylea_sp2", "Dashylea_sp3", "Dashylea_sp4", "Dashylea_sp5",
                                                                    "Dashylea_sp6", "Dashylea_sp7", "Dashylea_sp8", "Dashylea_sp9", "Dashylea_sp10")]^2.439),
      dry_weight_mg),
    
    # =========================================================================#
    # 2. Silvicola_sp1:Silvicola_sp10 (10 individuals; wet_weight_mg is NA)
    # Pooled dry weight = 2.93 mg
    # b = 2.692 is the Diptera larval scaling exponent (Benke et al., 1999)
    # =========================================================================#
    dry_weight_mg = ifelse(
      Individual_ID %in% c("Silvicola_sp1", "Silvicola_sp2", "Silvicola_sp3", "Silvicola_sp4", "Silvicola_sp5",
                           "Silvicola_sp6", "Silvicola_sp7", "Silvicola_sp8", "Silvicola_sp9", "Silvicola_sp10"),
      2.93 * (length_mm^2.692) / sum(length_mm[Individual_ID %in% c("Silvicola_sp1", "Silvicola_sp2", "Silvicola_sp3", "Silvicola_sp4", "Silvicola_sp5",
                                                                    "Silvicola_sp6", "Silvicola_sp7", "Silvicola_sp8", "Silvicola_sp9", "Silvicola_sp10")]^2.692),
      dry_weight_mg),
    
    # =========================================================================#
    # 3. Syrph_1:Syrph_2 (2 individuals)
    # Pooled wet weight = 0.16 mg, pooled dry weight = 0.12 mg
    # b = 2.692 is the Diptera larval scaling exponent (Benke et al., 1999)
    # =========================================================================#
    wet_weight_mg = ifelse(
      Individual_ID %in% c("Syrph_1", "Syrph_2"),
      0.16 * (length_mm^2.692) / sum(length_mm[Individual_ID %in% c("Syrph_1", "Syrph_2")]^2.692),
      wet_weight_mg),
    dry_weight_mg = ifelse(
      Individual_ID %in% c("Syrph_1", "Syrph_2"),
      0.12 * (length_mm^2.692) / sum(length_mm[Individual_ID %in% c("Syrph_1", "Syrph_2")]^2.692),
      dry_weight_mg),
    
    # =========================================================================#
    # 4. Stratio_sp1:Stratio_sp10 (10 individuals)
    # Pooled wet weight = 1.62 mg, pooled dry weight = 0.39 mg
    # b = 2.692 is the Diptera larval scaling exponent (Benke et al., 1999)
    # =========================================================================#
    wet_weight_mg = ifelse(
      Individual_ID %in% c("Stratio_sp1", "Stratio_sp2", "Stratio_sp3", "Stratio_sp4", "Stratio_sp5",
                           "Stratio_sp6", "Stratio_sp7", "Stratio_sp8", "Stratio_sp9", "Stratio_sp10"),
      1.62 * (length_mm^2.692) / sum(length_mm[Individual_ID %in% c("Stratio_sp1", "Stratio_sp2", "Stratio_sp3", "Stratio_sp4", "Stratio_sp5",
                                                                    "Stratio_sp6", "Stratio_sp7", "Stratio_sp8", "Stratio_sp9", "Stratio_sp10")]^2.692),
      wet_weight_mg),
    dry_weight_mg = ifelse(
      Individual_ID %in% c("Stratio_sp1", "Stratio_sp2", "Stratio_sp3", "Stratio_sp4", "Stratio_sp5",
                           "Stratio_sp6", "Stratio_sp7", "Stratio_sp8", "Stratio_sp9", "Stratio_sp10"),
      0.39 * (length_mm^2.692) / sum(length_mm[Individual_ID %in% c("Stratio_sp1", "Stratio_sp2", "Stratio_sp3", "Stratio_sp4", "Stratio_sp5",
                                                                    "Stratio_sp6", "Stratio_sp7", "Stratio_sp8", "Stratio_sp9", "Stratio_sp10")]^2.692),
      dry_weight_mg))
    

# Verify that all pooled weight measurements have been corrected and are biologically reliable:
body_size_b %>% filter(weight_individually==FALSE) %>% 
  print(n=Inf) 

Verification_table <- tribble(
  ~Sp_ID, ~`Size Range (length_mm)`, ~`Partitioned dry_weight_mg`, ~`Biological & Literature Assessment`, ~References,
  
  "Dashylea_sp (Ceratopogonidae)",
  "2.60 – 4.81 mm",
  "0.0088 – 0.0394 mg (Sum = 0.25 mg)",
  "Reliable. Dasyhelea larvae are slender and vermiform compared to wider biting midges, and ethanol leaches ~20% of lipids. ~0.035–0.039 mg for a 4.5–4.8 mm larva aligns with slender nematoceran Diptera after preservation loss.",
  "Benke et al. (1999); Mahrlein et al. (2016); Mocq et al. (2024)",
  
  "Silvicola_sp (Anisopodidae)",
  "4.65 – 13.7 mm",
  "0.0298 – 0.547 mg (Sum = 2.93 mg)",
  "Reliable. Captures the steep allometric scaling (b = 2.692) from early instars (~0.03 mg at 4.65 mm) to elongated, ethanol-preserved late instars (~0.55 mg at 13.7 mm).",
  "Benke et al. (1999); Mahrlein et al. (2016)",
  
  "Syrph (Syrphidae)",
  "1.90 – 1.97 mm",
  "0.0571 – 0.0629 mg (Sum = 0.12 mg)",
  "Reliable. Syrphid larvae are stout and barrel-shaped (high width-to-length ratio), so a ~2 mm early instar weighing ~0.06 mg dry mass—more than a 4.8 mm thread-like Dasyhelea—is anatomically accurate.",
  "Sohlstrom et al. (2018); Mocq et al. (2024)",
  
  "Stratio_sp (Stratiomyidae)",
  "1.50 – 3.93 mm",
  "0.0094 – 0.126 mg (Sum = 0.39 mg)",
  "Reliable. Soldier fly larvae have a dense, leathery cuticle reinforced with calcium carbonate, yielding ~0.126 mg dry mass at 3.93 mm and a 24.1% dry-to-wet ratio (0.39 / 1.62 mg), aligning with published Stratiomyidae dry-matter values (22–30%).",
  "Burgherr & Meyer (1997); McAlpine et al. (1981); Mahrlein et al. (2016)"
)

Verification_table
#  Benke, A. C., Huryn, A. D., Smock, L. A., & Wallace, J. B. (1999). Length–mass relationships for freshwater macroinvertebrates in North America with particular reference to the southeastern United States. Journal of the North American Benthological Society, 18(3), 308–343. 
#  Burgherr, P., & Meyer, E. I. (1997). Regression analysis of linear body dimensions vs. dry mass in stream macroinvertebrates. Archiv für Hydrobiologie, 139(1), 101–112. 
#  Mährlein, M., Pätzig, M., Brauns, M., & Dolman, A. M. (2016). Length–mass relationships for lake macroinvertebrates corrected for back-transformation and preservation effects. Hydrobiologia, 768(1), 37–50. 
#  McAlpine, J. F., Peterson, B. V., Shewell, G. E., Teskey, H. J., Vockeroth, J. R., & Wood, D. M. (Eds.). (1981). Manual of Nearctic Diptera (Vol. 1, Monograph No. 27). Research Branch, Agriculture Canada.
#  Mocq, J., Dekanová, V., & Boukal, D. S. (2024). Length–mass allometries of the larvae of aquatic dipterans: Differences between taxa, morphological traits, and methods. Journal of Insect Science, 24(1), Article 10. 
#  Sohlström, E. H., Marian, L., Barnes, A. D., Haneda, N. F., Scheu, S., Rall, B. C., Brose, U., & Jochum, M. (2018). Applying generalized allometric regressions to predict live body mass of tropical and temperate arthropods. Ecology and Evolution, 8(24), 12737–12749. 


# METHODOLOGICAL PROBLEM:

# if we look into dry-to-wet weight ratios, we can see a classic microbalance artifact on the smallest specimens:

# Stratio_sp (larger batch, 1.62 mg): 0.39 / 1.62 = 24.1% dry matter - realistic.
# Syrph (tiny batch, 0.16 mg): 0.12 / 0.16 = 75.0% dry matter - artificially low wet weight.
# Dashylea_sp (tiny batch, 0.28 mg): 0.25 / 0.28 = 89.3% dry matter - artificially low wet weight.

# Why this happens: When weighing sub-milligram larvae blotted from ethanol, volatile ethanol evaporates off the specimen on the microbalance pan within seconds, causing the wet weight reading to drop toward the dry weight.

# What to do?
# To treat dry_weight_mg as  primary measurement, and calculate standardized fresh biomass by applying  dm_ethanol conversion factors to dry_weight_mg rather than using raw ethanol-blotted wet_weight_mg.






   # Correct weight by group measurements: 
  # weight_individually==TRUE - individuals were weighed individually; no correction is needed.
  # weight_individually==FALSE - individuals were weighed collectively; total weight should be divided by the number of individuals.
  group_by(Sp_ID, weight_individually) %>% 
  mutate(n = n(),
         wet_weight_mg = ifelse(
    weight_individually == FALSE, wet_weight_mg / n, wet_weight_mg),
    dry_weight_mg = ifelse(weight_individually == FALSE, dry_weight_mg / n, dry_weight_mg)) %>%
  ungroup() %>%
  mutate(weight_individually = if_else(is.na(weight_individually), TRUE, weight_individually)) %>%
  mutate(wet_weight_source = ifelse(weight_individually == FALSE, "Collective sample", "Individual smaple"),
         dry_weight_source = ifelse(weight_individually == FALSE, "Collective sample", "Individual smaple")) %>%
  select(-weight_individually, n) 


  
body_size %>% 
  filter(!is.na(wet_weight_mg) & !is.na(dry_weight_mg) & (dry_weight_mg > wet_weight_mg)) %>% 
  write_csv("data/Body_size_dry_weight_exceeds_wet_weight.csv")


  select(Plot,  Tree_ID, Sampling_date, Sampling_year, Sp_ID, Individual_ID, length_mm, wet_weight_mg, dry_weight_mg, wet_weight_source) 

# Doli

body_size %>% 
  group_by(Sp_ID, weight_individually) %>%
  count() %>% 
  print(n=Inf)


body_size %>%
  group_by(Sp_ID, weight_individually) %>%
  mutate(n = n()) %>%                        # rows per species × weighing method
  ungroup() %>%
  filter(weight_individually == FALSE)

body_size %>%  
  group_by(Sp_ID, weight_individually) %>% 
  mutate(n=n_distinct(Sp_ID)) %>% 
  ungroup() %>% 
  filter(weight_individually==FALSE) 
    
    names(body_size)

body_size %>% 
  filter(Individual_ID=="Atr1")
body_size %>% 
  filter(Sp_ID=="Atr")


body_size %>% 
  filter(Sp_ID=="Doli_sp")

body_size %>% 
  filter(weight_individually==FALSE) %>% 
  print(n=Inf)  



## Add dry weight from Wet weight measured  -------------------------

# Wet weight present but dry mass missing  
body_size %>% 
  filter(!is.na(wet_weight_mg) & is.na(dry_weight_mg)) %>% 
  select(Sp_ID, Individual_ID, wet_weight_mg, dry_weight_mg) 

# Literature data for dry matter content (DM) 
# created by "prepare_data/Body_dry_matter_content.R"
DM_prc <- read_csv("data/literature_data/Body_dry_matter_content.csv")
DM_prc

body_size_all <- body_size %>% 
  left_join(DM_prc %>% 
              select(Sp_ID, ethan_corrected_dm_pct), 
            by = c("Sp_ID")) %>%
  mutate(dry_weight_source = ifelse(is.na(dry_weight_mg) & !is.na(wet_weight_mg),
                                    "Estimated from wet weight using DM %", 
                                    dry_weight_source)) %>%
  mutate(dry_weight_mg = ifelse(is.na(dry_weight_mg) & !is.na(wet_weight_mg),
                                wet_weight_mg * ethan_corrected_dm_pct / 100,
                                dry_weight_mg)) %>% 
  select(-ethan_corrected_dm_pct)

body_size_all %>% 
  distinct(dry_weight_source) 

# Species_ID level:
# Summarized body size data by Sp_ID
BodySize_mean_Sp_ID <- body_size_all %>% 
  summarise(Sp_ID_wet_weight = mean(wet_weight_mg, na.rm = TRUE), 
            Sp_ID_wet_weight_sd = sd(wet_weight_mg, na.rm = TRUE),
            Sp_ID_wet_weight_max = max(wet_weight_mg, na.rm = TRUE),
            Sp_ID_length = mean(length_mm, na.rm = TRUE),
            Sp_ID_length_sd = sd(length_mm, na.rm = TRUE),
            Sp_ID_length_max = max(length_mm, na.rm = TRUE),
            Sp_ID_dry_weight = mean(dry_weight_mg, na.rm = TRUE),
            Sp_ID_dry_weight_sd = sd(dry_weight_mg, na.rm = TRUE),
            Sp_ID_dry_weight_min = min(dry_weight_mg, na.rm = TRUE),
            Sp_ID_dry_weight_max = max(dry_weight_mg, na.rm = TRUE),
            Indiv_n_wet_weight = sum(!is.na(wet_weight_mg)),
            Indiv_n_dry_weight_n = sum(!is.na(dry_weight_mg)),
            Indiv_n_length_n     = sum(!is.na(length_mm)),
            Sp_ID_Body_size_level = "Sp_ID",
            .by = c("Sp_ID")) %>% 
  # replace NaN with NA across all numeric columns: mean(..., na.rm = TRUE) returns NaN when there are no non-missing values in the group (no data to average).
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.), NA_real_, .))) %>% 
  # replace Inf with NA across all numeric columns: mean(..., na.rm = TRUE) returns Inf when there are no non-missing values in the group (no data to average).
  mutate(across(where(is.numeric), ~ replace(.x, is.infinite(.x), NA_real_)))


BodySize_mean_Sp_ID %>% 
  print(n=Inf)


# Merge taxonomic info with body size data --------------------------

## Individual level: -------------------
BodySize_Indiv_level <- body_size_all %>% 
  left_join(Taxon_inf_Sp_ID, by = c("Sp_ID" = "Species_ID")) 


BodySize_Indiv_level %>% 
  filter(is.na(Order))
# 3 Sp_ID are not in any of the  datasets

BodySize_Indiv_level %>% 
  mutate(in_Biod_Explor_Datasets =
           ifelse(is.na(Order), FALSE, TRUE),
         .after = Sampling_date) %>%
  write_csv("data/processed_data/BodySize_Indiv_level_all_datasets.csv")





df <- read_csv("data/processed_data/BodySize_Indiv_level_all_datasets.csv")
names(df)

df %>% 
  distinct(Sampling_date) %>% 
  print(n=Inf)

df <- df %>%
  mutate(
    # Sampling_date has mixed formats ("dmy" for 06/09/2014 & 7/11/2023; "my" for "July 2023")
    # "? 2016" will safely become NA in Sampling_date_clean unless handled separately
    Sampling_date_clean = as.Date(
      parse_date_time(Sampling_date, orders = c("dmy", "my"))
    ),
    # Also extract numeric Year (including "? 2016" -> 2016) for easy filtering
    Sampling_year = coalesce(
      year(Sampling_date_clean),
      as.integer(gsub("[^0-9]", "", Sampling_date))), 
    .after = "Sampling_date")

# Verify the conversion across all unique date strings
df %>%
  distinct(Sampling_date, Sampling_date_clean, Sampling_year) %>%
  print(n = Inf)



# STEP 1: Clean data   ---------------------------------------------------------



# 1) Data problems: ---------------------------------------------------------------

## 1.1) Cases when dry weight exceeds wet weight:  --------------------------------
names(df)

df %>% 
  filter(!is.na(wet_weight_mg) & !is.na(dry_weight_mg) & (dry_weight_mg > wet_weight_mg)) %>% 
  select(Plot,  Tree_ID, Sampling_date, Sampling_year, Sp_ID, Individual_ID, length_mm, wet_weight_mg, dry_weight_mg, wet_weight_source) 

# Doli_sp1 (4.32 mm, wet = 0.74 mg, dry = 2.20 mg) vs. Doli_sp5 (4.26 mm, wet = 2.03 mg, dry = 0.75 mg) and Doli_sp2 (5.38 mm, wet = 2.02 mg, dry = 0.60 mg):
# Here, 0.74 mg matches the exact dry weight of a 4.3 mm Dolichopodidae larva (0.75 mg), and 2.20 mg matches its exact wet weight (2.03 mg). Thus, Doli_sp1 is a  wet–dry swap, 

# Atr5–7, Psy5, Psy6, and Clogmia_sp5 are wet-weight evaporation/tare errors (so their dry_weight_mg should be kept as-is, and only their wet_weight_mg should be recalculated from dry_weight_mg / DM%).

df <- df %>% 
  mutate(
    # 1.Wet-dry swap: Doli_sp1 (0.74 mg dry, 2.20 mg wet matches Doli_sp5)
    wet_temp = if_else(Individual_ID == "Doli_sp1", dry_weight_mg, wet_weight_mg),
    dry_temp = if_else(Individual_ID == "Doli_sp1", wet_weight_mg, dry_weight_mg),
    wet_weight_mg = wet_temp,
    dry_weight_mg = dry_temp,
    
    # 2. Sub-milligram tare OR evaporation noise (Psy5, Psy6, Clogmia_sp5, Atr5-7):
    # Keep measured dry_weight_mg (which matches conspecifics) and flag wet_weight_mg
    # as NA so the pipeline recalculates wet mass cleanly from dry_weight_mg / DM%.
    wet_weight_mg = if_else(
      !is.na(wet_weight_mg) & !is.na(dry_weight_mg) &
        dry_weight_mg > wet_weight_mg & dry_weight_source == "Individual smaple",
      NA_real_,
      wet_weight_mg
    )
  ) %>%
  select(-wet_temp, -dry_temp)


## 1.2) Outlier Flags:  unit-conversion problem (g recorded instead of mg):  --------
# Psy6_4 (3.46 mm, dry_weight_mg = 5e-5 mg) — ~1,000× too light.
# Dip_unk_7_11 (12.11 mm, wet_weight_mg = 0.0126 mg) — ~1,000× too light.


df %>% 
  select(Sp_ID, Individual_ID,  length_mm, dry_weight_mg, wet_weight_mg, dry_weight_source) %>%
 # filter(Individual_ID == "Psy6_4")
  filter(Sp_ID == "Psy6")

df %>% 
  select(Sp_ID, Individual_ID,  length_mm, dry_weight_mg, wet_weight_mg, dry_weight_source) %>%
#   filter(Individual_ID == "Dip_unk_7_11")
  filter(Sp_ID == "Dip_unk_7")


df <- df %>%
  mutate(
    # Fix g -> mg unit error (1,000x shift) in Psy6_4 and Dip_unk_7_11
    dry_weight_mg = if_else(Individual_ID == "Psy6_4", 0.05, dry_weight_mg),
    wet_weight_mg = if_else(Individual_ID == "Dip_unk_7_11", 12.6, wet_weight_mg),
    dry_weight_mg = if_else(Individual_ID == "Dip_unk_7_11", 12.6 * 0.28, dry_weight_mg))


# 2) Harmonize taxonomy   ---------------------------------------------------------
# Exclude "Collective sample" rows (pooled batch averages) and corrupted
# outliers (Psy6_4, Dip_unk_7_11, Doli_sp1) so they do not bias regression slopes.

df_clean <- df %>%
  mutate(
    
## --- 2.1) Fix taxonomic family labels --------------------------------------
    # Correct a typo and fill in a missing family; otherwise keep the original
    Family_clean = case_when(
      Family == "Stratiomydae" ~ "Stratiomyidae",  # typo: missing "i"
      Sp_ID  == "A_japonidae"  ~ "Culicidae",      # assign family to this species ID
      TRUE                     ~ Family            # all other rows unchanged
    ),
    
## --- 2.2) Fix / fill taxonomic order labels --------------------------------
    # Fill in missing or incorrect orders for specific species IDs
    Order_clean = case_when(
      Sp_ID == "A_japonidae"      ~ "Diptera",
      Sp_ID == "Ephemenoptera_sp" ~ "Ephemeroptera",  # also corrects the typo in the ID
      Sp_ID == "Oligo"            ~ "Oligochaeta",    # non-insect (worm) group
      TRUE                        ~ Order
    ),
    Genus_clean = case_when(
      Sp_ID == "A_japonidae" ~ "Aedes",
      TRUE                   ~ Genus
    ),
    
## --- 2.3) Flag records usable for the length-mass calibration -------------
    # TRUE only if ALL of the following hold:
    is_calibration_valid = (
      # (a) dry weight came from a direct measurement on one individual, or from
      #     a wet-weight conversion; pooled or other sources are excluded
      grepl("Individual", dry_weight_source, ignore.case = TRUE) |
        grepl("Estimated from wet weight", dry_weight_source, ignore.case = TRUE)
    ) &
      # (b) both body length and dry weight are present
      !is.na(length_mm) & !is.na(dry_weight_mg) &
      # Exclude 2023 Myia_flor samples (Myia_flor11-15; 6/11/2023 & 7/11/2023)
      # due to ~10x wet/dry mass offset relative to 2014/2015 direct dry weights
      !(Sp_ID == "Myia_flor" &  Sampling_year %in% c(2023, 2024)) &
      !(Sp_ID == "Met_cavicola" &  Sampling_year %in% c(2023, 2024)) &
      !(Sp_ID == "Anopheles_plumbeus" &  Sampling_year %in% c(2023, 2024))
    )

df_clean %>%
  filter(Sp_ID == "Myia_flor") %>%
  select(Sp_ID, Individual_ID, Sampling_date, Sampling_year, length_mm, dry_weight_mg, wet_weight_mg, is_calibration_valid) %>% 
  print(n = Inf)


df_clean %>%
  filter(Sp_ID == "Met_cavicola") %>%
  select(Sp_ID, Individual_ID, Sampling_date, Sampling_year, dry_weight_mg, is_calibration_valid) %>% 
  print(n = Inf)


df_clean %>%
  filter(Sp_ID == "Anopheles_plumbeus") %>%
  select(Sp_ID, Individual_ID, Sampling_date, Sampling_year, dry_weight_mg, is_calibration_valid) %>% 
  print(n = Inf)

# ------------------------------------------------------------------------------#
# STEP 2: FIT EMPIRICAL TAXON-SPECIFIC ALLOMETRIES (ln(DM) = intercept + b*ln(L))--------------
# Keep only empirical models with n >= 5 and R^2 >= 0.35, b_emp >= 1.40, b_emp =< 3.90
# Apply Duan's smearing factor (mean(exp(residuals))) to correct log-transform bias.
# ------------------------------------------------------------------------------#



# Fit one group: log-log OLS, Duan smearing, in-sample and LOO RMSE (mg scale)
fit_one <- function(d) {
  m  <- lm(log(dry_weight_mg) ~ log(length_mm), data = d)
  sm <- mean(exp(residuals(m)))                      # Duan's smearing factor
  a  <- unname(exp(coef(m)[1]) * sm) # Bias-corrected allometric scaling coefficient used for prediction
  a_raw <- unname(exp(coef(m)[1]))   # Raw allometric scaling coefficient (not bias-corrected)
  b  <- unname(coef(m)[2])
  pred <- a * d$length_mm ^ b
  
  loo_err <- vapply(seq_len(nrow(d)), function(i) {
    m_i  <- lm(log(dry_weight_mg) ~ log(length_mm), data = d[-i, ])
    sf_i <- mean(exp(residuals(m_i)))
    p_i  <- exp(predict(m_i, newdata = d[i, ])) * sf_i
    d$dry_weight_mg[i] - p_i
  }, numeric(1))
  
  tibble(
    n          = nrow(d),
    min_L_mm   = round(min(d$length_mm), 2),
    max_L_mm   = round(max(d$length_mm), 2),
    r_squared  = summary(m)$r.squared,
    b          = b,
    SE_b       = round(summary(m)$coefficients[2, 2], 3),
    smearing   = sm,
    a          = a,
    a_raw      = a_raw,
    RMSE_mg    = round(sqrt(mean((d$dry_weight_mg - pred)^2)), 4),
    CV_RMSE_mg = round(sqrt(mean(loo_err^2)), 4)
  )
}

#! -----------------------------------



fit_one <- function(d) {
  
  # Log-log allometric model
  m <- lm(log(dry_weight_mg) ~ log(length_mm), data = d)
  
  # Allometric parameters
  sm <- mean(exp(residuals(m)))
  a_raw <- unname(exp(coef(m)[1]))
  a <- a_raw * sm
  b <- unname(coef(m)[2])
  
  # Predictions on original mass scale
  pred <- a * d$length_mm^b
  
  # Confidence interval for allometric exponent
  b_CI <- confint(m)[2, ]
  
  # Leave-one-out cross-validation
  loo_err <- vapply(seq_len(nrow(d)), function(i) {
    
    m_i <- lm(
      log(dry_weight_mg) ~ log(length_mm),
      data = d[-i, ]
    )
    
    sf_i <- mean(exp(residuals(m_i)))
    
    p_i <- exp(
      predict(m_i, newdata = d[i, ])
    ) * sf_i
    
    d$dry_weight_mg[i] - p_i
    
  }, numeric(1))
  
  # Cross-validation for null model
  loo_err_null <- vapply(seq_len(nrow(d)), function(i) {
    
    d$dry_weight_mg[i] -
      mean(d$dry_weight_mg[-i])
    
  }, numeric(1))
  
  # Prediction errors
  RMSE <- sqrt(mean((d$dry_weight_mg - pred)^2))
  
  CV_RMSE <- sqrt(mean(loo_err^2))
  
  CV_RMSE_null <- sqrt(mean(loo_err_null^2))
  
  CV_skill <- if (sum(loo_err_null^2) > 0) {
    1 - sum(loo_err^2) / sum(loo_err_null^2)
  } else {
    NA_real_
  }
  
  # Model summary
  tibble(
    n = nrow(d),
    n_Sp_ID = n_distinct(d$Sp_ID),
    n_unique_length = n_distinct(d$length_mm),
    
    n_direct_DM = sum(
      grepl("Individual", d$dry_weight_source)
    ),
    
    n_estimated_DM = sum(
      grepl("Estimated from wet weight",
            d$dry_weight_source)
    ),
    
    min_L_mm = min(d$length_mm),
    max_L_mm = max(d$length_mm),
    mean_DM_mg = mean(d$dry_weight_mg),
    
    r_squared = summary(m)$r.squared,
    
    b = b,
    SE_b = summary(m)$coefficients[2, 2],
    b_CI_lower = b_CI[1],
    b_CI_upper = b_CI[2],
    p_value_b = summary(m)$coefficients[2, 4],
    
    smearing = sm,
    a_raw = a_raw,
    a = a,
    
    RMSE_mg = RMSE,
    CV_RMSE_mg = CV_RMSE,
    CV_RMSE_null_mg = CV_RMSE_null,
    CV_NRMSE_pct = 100 * CV_RMSE / mean(d$dry_weight_mg),
    CV_skill = CV_skill,
    
    max_Cooks_distance = max(cooks.distance(m))
  )
}


fit_taxonomic <- function(data, group_col, min_n, prefix) {
  data %>%
    filter(is_calibration_valid, !is.na(.data[[group_col]])) %>%
    group_by(across(all_of(group_col))) %>%
    filter(n() >= min_n) %>%
    group_modify(~ fit_one(.x), .keep = TRUE) %>%
    ungroup() %>%
    rename_with(~ paste0(.x, "_", prefix), c("a", "b"))
}


names(df_clean)
 

level1_Sp_ID_models <- fit_taxonomic(df_clean, "Sp_ID", min_n = 5, prefix = "Sp_ID")
level2_gen_models <- fit_taxonomic(df_clean, "Genus_clean",  min_n = 5,  prefix = "gen")
level3_fam_models <- fit_taxonomic(df_clean, "Family_clean", min_n = 6,  prefix = "fam")
level4_ord_models <- fit_taxonomic(df_clean, "Order_clean",  min_n = 6, prefix = "ord")

level1_Sp_ID_models
level2_gen_models
level3_fam_models
level4_ord_models

# Check all candiate models for statistical and biological quality controll:

# ------------------------------------------------------------------------------#
# LEVEL 1: SP-ID-LEVEL CANDIDATE MODELS (level2_gen_models; 12 candidates -> 9 pass)
# ------------------------------------------------------------------------------#
#  ACCEPTED EMPIRICAL MODELS:
#  1. Aedes_geniculatus [Aedes geniculatus, Culicidae] (n = 16, 2.74-10.653 mm, R^2 = 0.853, b = 3.841):
#     ACCEPTED. Strong fit across larval instars; steep slope aligns with
#     published Culicidae dry-mass scaling (e.g., b = 3.97 in Mocq et al. 2024).
#  4. Cera6 [Ceratopogonidae] (n = 8, 1.83-5.94 mm, R^2 = 0.628, b = 1.405):
#     ACCEPTED. Good fit across wide size span; shallow slope (1.405) reflects
#     the elongated, thread-like body shape of Ceratopogonidae larvae.
#  5. Chironomous_sp [Chironomus sp., Chironomidae] (n = 10, 9.836-14.984 mm, R^2 = 0.892, b = 3.263):
#     ACCEPTED. Very high R^2 and near-isometric slope (3.263).
#  7. Dashylea_sp [Dasyhelea sp., Ceratopogonidae] (n = 11, 2.67-12.01 mm, R^2 = 0.956, b = 1.637):
#     ACCEPTED. Highest R^2 in dataset across broad ontogenetic range; shallow
#     slope (1.637) is characteristic of slender Dasyhelea larvae.
# 10. Met_cavicola [Metriocnemus cavicola, Chironomidae] (n = 10, R^2 = 0.612, b = 2.89, smearing = 1.08, a = 0.000640):
#     ACCEPTED (2023 batch excluded from calibration). Clean isometric scaling (2.89) 
#  9. Faniidae [Fanniidae] (n = 7, 2.69-8.77 mm, R^2 = 0.802, b = 3.406):
#     ACCEPTED. Strong fit across larval size range with biologically plausible
#     slope (3.406) for robust cyclorrhaphan maggots.
# 12. P_serricornis [Prionocyphon serricornis, Scirtidae] (n = 24, 1.81-16.453 mm, R^2 = 0.393, b = 1.898):
#     ACCEPTED (R^2 >= 0.35). Broad ontogenetic size range (1.8-16.5 mm); shallower
#     slope (1.898) reflects dorsoventrally flattened scirtid beetle larvae.
# 13. Phaonia_subventa [Phaonia subventa, Muscidae] (n = 12, 2.87-10.28 mm, R^2 = 0.784, b = 2.964):
#     ACCEPTED. Strong fit across wide size range; virtually isometric (2.964).
# 15. Psy6 [Psychoda sp., Psychodidae] (n = 7, 3.46-6.30 mm, R^2 = 0.431, b = 1.594):
#     ACCEPTED (R^2 >= 0.35). Positive larval scaling across mid-to-late instars;
#     anchors Psychoda locally instead of relying on noisy family-level Psychodidae data.

#
# REJECTED MODELS:
#  2. Anopheles_plumbeus [Anopheles plumbeus, Culicidae] (n = 10, 2.43-5.26 mm, R^2 = 0.129, b = 1.691):
#     REJECTED (R^2 < 0.35). 
#  3. Atr [Atrichopogon sp., Ceratopogonidae] (n = 9, 2.98-5.20 mm, R^2 = 0.192, b = -0.362):
#     REJECTED (R^2 < 0.35, negative slope). Narrow size range and sub-mg
#     microbalance weighing noise 
#  6. Clogmia_sp [Clogmia albipunctata, Psychodidae] (n = 8, 2.84-3.59 mm, R^2 = 0.000, b = -0.064):
#     REJECTED (R^2 = 0, flat/negative slope). Extremely narrow length span
#     (< 0.8 mm) dominated by microbalance tare noise 
#  8. Doli_sp [Dolichopodidae] (n = 10, 2.69-6.18 mm, R^2 = 0.728, b = 3.993):
#     REJECTED (b > 3.90). Steep slope (3.993) is inflated by high scatter at
#     sub-mg sizes (Doli_sp9 = 0.03 mg) 
# 11. Myia_flor [Myathropa florea, Syrphidae] (n = 15, 7.73-19.94 mm, R^2 = 0.130, b = 2.424):
#     REJECTED (R^2 < 0.35). 
# 14. Psy5 [Psychodidae] (n = 10, 4.63-5.87 mm, R^2 = 0.223, b = 2.334):
#     REJECTED (R^2 < 0.35). Narrow instar range (1.24 mm span) with high
#     scatter 
# 16. Xylota_sp [Xylota sylvarum, Syrphidae] (n = 5, 9.71-11.98 mm, R^2 = 0.348, b = 1.135):
#     REJECTED (R^2 < 0.35, b < 1.40). Small sample size (n = 5) and narrow
#     late-instar range 


# ------------------------------------------------------------------------------#
# LEVEL 2: GENUS-LEVEL CANDIDATE MODELS (level2_gen_models; 12 candidates -> 7 pass)
# ------------------------------------------------------------------------------#
# ACCEPTED (7 genera):
#  1. Aedes (n = 16, R^2 = 0.853, b = 3.84, smearing = 1.27, a = 0.0000695):
#     ACCEPTED. Strong fit across larval instars.
#  4. Chironomus (n = 10, R^2 = 0.892, b = 3.26, smearing = 1.01, a = 0.000119):
#     ACCEPTED. High R^2 and near-isometric slope (3.26) with negligible smearing bias.
#  6. Dasyhelea (n = 11, R^2 = 0.956, b = 1.64, smearing = 1.01, a = 0.00169):
#     ACCEPTED. Highest R^2 in dataset; shallow slope (1.64) reflects slender Ceratopogonidae larvae.
#  7. Metriocnemus (n = 10, R^2 = 0.612, b = 2.89, smearing = 1.08, a = 0.000640):
#     ACCEPTED (NEWLY RESCUED). Excluding the 2023 SEW44 batch reveals clean isometric scaling (2.89).
#  9. Phaonia (n = 12, R^2 = 0.784, b = 2.96, smearing = 1.17, a = 0.00390):
#     ACCEPTED. Strong fit across larval size range; virtually isometric (2.96).
# 10. Prionocyphon (n = 24, R^2 = 0.393, b = 1.90, smearing = 1.97, a = 0.00591):
#     ACCEPTED (R^2 >= 0.35). Broad sample size across ontogeny; shallower slope reflects flattened scirtid larvae.
# 11. Psychoda (n = 7, R^2 = 0.431, b = 1.59, smearing = 1.08, a = 0.0113):
#     ACCEPTED (R^2 >= 0.35). Positive scaling across mid-to-late instars with low smearing factor (1.08).

# REJECTED (5 genera -> fall back to Level 3 Family / Level 4 Order):
#  2. Anopheles (n = 8, R^2 = 0.202, b = 1.98):
#     REJECTED (R^2 < 0.35). Still below cutoff -> can be resolved via improved Level 3 - Familly below (for Culicidae).
#  3. Atrichopogon (n = 9, R^2 = 0.192, b = -0.362):
#     REJECTED (R^2 < 0.35, negative slope). Narrow size span and sub-mg microbalance noise -> can be resolved for Level 4 - Order below (for Diptera)
#  5. Clogmia (n = 8, R^2 = 0.0000738, b = -0.0641):
#     REJECTED (R^2 ~ 0, flat/negative slope). Narrow length span (< 0.8 mm) -> can be resolved for Level 4 - Order below (for Diptera)
#  8. Myathropa (n = 10, R^2 = 0.0123, b = 0.172):
#     REJECTED (R^2 < 0.35, b < 1.40). High gut-detritus mass variance even in pre-2023 larvae -> can be resolved for Level 4 - Order below (for Diptera)
# 12. Xylota (n = 5, R^2 = 0.348, b = 1.14):
#     REJECTED (R^2 < 0.35, b < 1.40). Small sample size (n = 5) and narrow late-instar range -> can be resolved for Level 4 - Order below (for Diptera)

# ------------------------------------------------------------------------------#
# LEVEL 3: FAMILY-LEVEL CANDIDATE MODELS (level3_fam_models; 9 candidates -> 5 pass)
# ------------------------------------------------------------------------------#
# ACCEPTED (5 families):
#  2. Chironomidae (n = 21, R^2 = 0.880, b = 2.21, smearing = 1.06, a = 0.00186):
#     ACCEPTED (IMPROVED from R^2 = 0.641 to 0.880). Very tight fit with smearing = 1.06.
#  3. Culicidae (n = 24, R^2 = 0.612, b = 3.17, smearing = 1.71, a = 0.000479):
#     ACCEPTED (IMPROVED from R^2 = 0.573 to 0.612). Isometric mosquito scaling (3.17)
#  5. Fanniidae (n = 7, R^2 = 0.802, b = 3.41, smearing = 1.29, a = 0.00118):
#     ACCEPTED. Strong fit across larval size range for cyclorrhaphan maggots.
#  6. Muscidae (n = 12, R^2 = 0.784, b = 2.96, smearing = 1.17, a = 0.00390):
#     ACCEPTED. Isometric scaling (2.96) across wide larval size range.
#  8. Scirtidae (n = 24, R^2 = 0.393, b = 1.90, smearing = 1.97, a = 0.00591):
#     ACCEPTED (R^2 >= 0.35). Captures dorsoventrally flattened aquatic beetle larvae.

# REJECTED (4 families -> fall back to Level 4 Order):
#  1. Ceratopogonidae (n = 28, R^2 = 0.279, b = 1.74):
#     REJECTED (R^2 < 0.35). Pooling noisy Atrichopogon (negative slope) with Dasyhelea & Cera6 degrades fit.
#  4. Dolichopodidae (n = 10, R^2 = 0.728, b = 3.99):
#     REJECTED (b > 3.90). Steep exponent (3.99) inflated by sub-mg leverage -> can be resolved for Level 4 - Order below (for Diptera)
#  7. Psychodidae (n = 25, R^2 = 0.0126, b = -0.231):
#     REJECTED (R^2 < 0.35, negative slope). Pooling noisy Clogmia & Psy5 flattens slope -> keeps Psychoda at Levels 1-2.
#  9. Syrphidae (n = 15, R^2 = 0.0878, b = 0.611):
#     REJECTED (R^2 < 0.35, b < 1.40). Variance in Myathropa flattens pooled family curve -> can be resolved for Level 4 - Order below (for Diptera)

# ------------------------------------------------------------------------------#
# LEVEL 4: ORDER-LEVEL CANDIDATE MODELS (level4_ord_models; 2 candidates -> 2 pass)
# ------------------------------------------------------------------------------#
# ACCEPTED (2 orders):
#  1. Coleoptera (n = 25, R^2 = 0.407, b = 2.09, smearing = 2.08, a = 0.00463):
#     ACCEPTED (R^2 >= 0.35). Positive larval scaling across tree-hole beetle larvae.
#  2. Diptera (n = 145, R^2 = 0.489, b = 2.68, smearing = 2.10, a = 0.00353):
#     ACCEPTED (IMPROVED from R^2 = 0.436 to 0.489; b = 2.68 matches Benke et al. 1999 b = 2.69!)
# -----------------------------------------------------------------------------#

## Accepted empirical models  -----------



Allometric_models_all <- level1_Sp_ID_models %>%
  rename(b = b_Sp_ID, a = a_Sp_ID, Taxa= Sp_ID) %>%
  mutate(Allometry_level = "Sp_ID") %>% 
  bind_rows(level2_gen_models %>% 
              rename(b = b_gen, a = a_gen, Taxa=Genus_clean)%>% 
              mutate(Allometry_level = "Genus") %>% 
              bind_rows(level3_fam_models %>% 
                          rename(b = b_fam, a = a_fam, Taxa=Family_clean) %>% 
                          mutate(Allometry_level = "Family")) %>%
              bind_rows(level4_ord_models %>%
                          rename(b = b_ord, a = a_ord, Taxa=Order_clean) %>% 
                          mutate(Allometry_level = "Order"))) %>% 
  relocate(Allometry_level, .after = Taxa) 
  

Allometric_models_Accepted <- Allometric_models_all %>% 
  filter(r_squared >= 0.35, b >= 1.40, b <= 3.90)


Allometric_models_all %>% 
  write_csv("data/processed_data/Body_size_allometric_models_all.csv")
Allometric_models_Accepted %>% 
  write_csv("data/processed_data/Body_size_allometric_models_accepted.csv")

#-------------------------------------------------------------------------------#
# Plot allometry figure for Levels 1-4: Sp_ID, Genus, Family,  Order ------------------------
# showing accepted log10-log10 length-dry mass regressions overlaid on
# clean empirical calibration specimens, with annotated equations and R^2.
# ==============================================================================

library(dplyr)
library(ggplot2)
library(patchwork)

# Helper function to build each taxonomic level panel
plot_allometry_level <- function(data, group_col, accepted_df, panel_title, panel_tag) {
  
  # Keep only the key from the model table, renamed to match the specimen data
  accepted_keys <- accepted_df %>%
    distinct(Taxa) %>%
    rename(!!group_col := Taxa)
 
   # Filter calibration data to accepted taxa at this taxonomic level
    plot_df <- data %>%
    filter(is_calibration_valid, !is.na(.data[[group_col]])) %>%
    inner_join(accepted_keys, by = group_col)
  
# Build clean legend labels: "Taxon (n = X, R² = 0.XX, b = X.XX)"
label_df <- plot_df %>%
    group_by(.data[[group_col]]) %>%
    summarise(
      n   = n(),
      mod = list(lm(log10(dry_weight_mg) ~ log10(length_mm))),
      r2  = round(summary(mod[[1]])$r.squared, 2),
      b   = round(coef(mod[[1]])[2], 2),
      .groups = "drop"
    ) %>%
    mutate(
      legend_label = sprintf("%s (n=%d, R²=%.2f, b=%.2f)", .data[[group_col]], n, r2, b)
    )
  
  plot_df <- plot_df %>%
    left_join(label_df %>% select(all_of(group_col), legend_label), by = group_col)
  
  ggplot(plot_df, aes(x = length_mm, y = dry_weight_mg, color = legend_label, fill = legend_label)) +
    geom_point(alpha = 0.72, size = 2.0) +
    geom_smooth(method = "lm", formula = y ~ x, se = TRUE, alpha = 0.14, linewidth = 0.9) +
    scale_x_log10(
      breaks = c(1, 2, 3, 5, 10, 15, 20),
      labels = c("1", "2", "3", "5", "10", "15", "20")
    ) +
    scale_y_log10(
      breaks = c(0.005, 0.01, 0.05, 0.1, 0.5, 1, 5, 10),
      labels = c("0.005", "0.01", "0.05", "0.1", "0.5", "1", "5", "10")
    ) +
    annotation_logticks(sides = "bl", size = 0.3, color = "grey45") +
    scale_color_viridis_d(option = "turbo", end = 0.92) +
    scale_fill_viridis_d(option = "turbo", end = 0.92) +
    labs(
      title = panel_title,
      tag   = panel_tag,
      x     = "Total larval body length (mm, log scale)",
      y     = "Dry body mass (mg, log scale)",
      color = NULL,
      fill  = NULL
    ) +
    theme_bw(base_size = 10.5) +
    theme(
      plot.title       = element_text(face = "bold", size = 11),
      plot.tag         = element_text(face = "bold", size = 13),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      legend.text      = element_text(size = 7.8),
      legend.key.size  = unit(0.38, "cm"),
      legend.margin    = margin(t = 0, b = 2)
    ) +
    guides(color = guide_legend(ncol = 2), fill = guide_legend(ncol = 2))
}

# Generate the 4 panels using our accepted model tables 

p1 <- plot_allometry_level(
  df_clean, "Sp_ID",
  Allometric_models_Accepted %>% filter(Allometry_level == "Sp_ID"),
  panel_title = "Taxon / morphospecies level", panel_tag = "A")
p1

p2 <- plot_allometry_level(
  df_clean, "Genus_clean", Accepted_models %>% filter(Allometry_level == "Genus"),
  panel_title = "Genus level", panel_tag = "B")
p2

p3 <- plot_allometry_level(
  df_clean, "Family_clean", Accepted_models %>% filter(Allometry_level == "Family"),
  panel_title = "Family level", panel_tag = "C")
p3

p4 <- plot_allometry_level(
  df_clean, "Order_clean", Accepted_models %>% filter(Allometry_level == "Order"),
  panel_title = "Order level", panel_tag = "D")

p4

# Combine into a 2x2 multi-panel figure
fig_allometries <- (p1 | p2) / (p3 | p4) +
  plot_annotation(
    title    = "Length–Dry Mass Allometries Across Taxonomic Levels",
#    subtitle = "Accepted OLS log-log regressions (n >= 5, R² >= 0.35, 1.40 <= b <= 3.90) with 95% confidence intervals",
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 13),
      plot.subtitle = element_text(size = 10, color = "grey30")
    )
  )

print(fig_allometries)

# Save high-resolution figure for manuscript / supplementary material
ggsave(
  filename = "figures/Fig_S1_Empirical_Allometries_Levels1_4.png",
  plot     = fig_allometries,
  width    = 13,
  height   = 11,
  dpi      = 300
)
ggsave(
  filename = "figures/Fig_S1_Empirical_Allometries_Levels1_4.pdf",
  plot     = fig_allometries,
  width    = 13,
  height   = 11
)




# ------------------------------------------------------------------------------
# STEP 3: IMPUTE MISSING LENGTHS & ASSIGN LITERATURE FALLBACKS
# ------------------------------------------------------------------------------
df_filled <- df_clean %>%
  left_join(empirical_models, by = "Sp_ID") %>%
  group_by(Sp_ID) %>%
  mutate(
    length_conspecific = if_else(
      is.na(length_mm) & any(!is.na(length_mm)),
      mean(length_mm, na.rm = TRUE),
      length_mm
    )
  ) %>%
  ungroup() %>%
  mutate(
    length_final = case_when(
      !is.na(length_conspecific)       ~ length_conspecific,
      Family_clean == "Tabanidae"      ~ 18.0,
      Family_clean == "Tipulidae"      ~ 16.0,
      Family_clean == "Syrphidae"      ~ 10.0,
      Family_clean == "Dolichopodidae" ~ 4.5,
      Family_clean == "Scatopsidae"    ~ 3.5,
      Family_clean == "Phoridae"       ~ 3.2,
      Order_clean == "Coleoptera"      ~ 4.5,
      Order_clean == "Trichoptera"     ~ 6.0,
      Order_clean == "Diptera"         ~ 3.5
    ),
    # Published fallback constants where empirical model is unavailable
    a_lit = case_when(
      Family_clean == "Chironomidae"    ~ 0.0018,
      Family_clean == "Ceratopogonidae" ~ 0.0025,
      Family_clean == "Culicidae"       ~ 0.0030,
      Family_clean == "Stratiomyidae"   ~ 0.0035,
      Family_clean == "Tipulidae"       ~ 0.0029,
      Family_clean == "Tabanidae"       ~ 0.0050,
      Family_clean == "Dolichopodidae"  ~ 0.0040,
      Family_clean %in% c("Muscidae", "Fanniidae", "Phoridae") ~ 0.0045,
      Family_clean == "Syrphidae"       ~ 0.0055,
      Order_clean == "Diptera"          ~ 0.0025,
      Family_clean == "Curculionidae"   ~ 0.0065,
      Order_clean == "Coleoptera"       ~ 0.0077,
      Order_clean == "Ephemeroptera"    ~ 0.0071,
      Order_clean == "Trichoptera"      ~ 0.0056,
      Order_clean == "Oligochaeta"      ~ 0.0014
    ),
    b_lit = case_when(
      Family_clean == "Chironomidae"    ~ 2.62,
      Family_clean == "Ceratopogonidae" ~ 2.46,
      Family_clean == "Culicidae"       ~ 2.65,
      Family_clean == "Tipulidae"       ~ 2.68,
      Family_clean == "Tabanidae"       ~ 2.59,
      Family_clean == "Dolichopodidae"  ~ 2.60,
      Family_clean %in% c("Muscidae", "Fanniidae", "Phoridae", "Syrphidae") ~ 2.65,
      Order_clean == "Diptera"          ~ 2.69,
      Family_clean == "Curculionidae"   ~ 2.60,
      Order_clean == "Coleoptera"       ~ 2.63,
      Order_clean == "Ephemeroptera"    ~ 2.83,
      Order_clean == "Trichoptera"      ~ 2.83,
      Order_clean == "Oligochaeta"      ~ 2.15
    ),
    # Prefer empirical parameters over literature constants
    a_final = coalesce(a_emp, a_lit),
    b_final = coalesce(b_emp, b_lit),
    
    fresh_dm_pct = case_when(
      Family_clean %in% c("Culicidae", "Syrphidae") ~ 16,
      Order_clean == "Oligochaeta"                  ~ 16,
      Family_clean %in% c("Chironomidae", "Ceratopogonidae", "Anisopodidae",
                          "Scatopsidae", "Tipulidae") ~ 18,
      Family_clean %in% c("Psychodidae", "Dolichopodidae", "Tabanidae") ~ 20,
      Family_clean %in% c("Muscidae", "Fanniidae", "Phoridae") ~ 21,
      Order_clean == "Diptera"                      ~ 18,
      Order_clean == "Trichoptera"                  ~ 20,
      Order_clean == "Ephemeroptera"                ~ 22,
      Family_clean == "Curculionidae"               ~ 23,
      Family_clean == "Scirtidae"                   ~ 27,
      Order_clean == "Coleoptera"                   ~ 25
    ),
    
    # --------------------------------------------------------------------------
    # STEP 4: POPULATE MISSING WEIGHTS & RECORD PROVENANCE
    # --------------------------------------------------------------------------
    allo_dry_mg      = round(a_final * (length_final ^ b_final), 5),
    dry_weight_final = coalesce(dry_weight_mg, allo_dry_mg),
    wet_weight_final = coalesce(
      wet_weight_mg,
      round(dry_weight_final / (fresh_dm_pct / 100), 5)
    ),
    model_used = if_else(!is.na(a_emp), "Empirical dataset regression", "Published allometry"),
    dry_weight_source = case_when(
      !is.na(dry_weight_mg)      ~ dry_weight_source,
      !is.na(length_mm)          ~ paste0(model_used, " (measured length)"),
      !is.na(length_conspecific) ~ paste0(model_used, " (conspecific mean length)"),
      TRUE                       ~ paste0(model_used, " (family/order proxy)")
    ),
    wet_weight_source = case_when(
      !is.na(wet_weight_mg)      ~ wet_weight_source,
      !is.na(dry_weight_mg)      ~ "Estimated from dry weight using DM %",
      !is.na(length_mm)          ~ paste0(model_used, " + %DM (measured length)"),
      !is.na(length_conspecific) ~ paste0(model_used, " + %DM (conspecific mean)"),
      TRUE                       ~ paste0(model_used, " + %DM (family/order proxy)")
    )
  ) %>%
  mutate(
    dry_weight_mg = dry_weight_final,
    wet_weight_mg = wet_weight_final
  ) %>%
  select(-Family_clean, -Order_clean, -is_calibration_valid, -n_cal, -r_squared,
         -a_emp, -b_emp, -length_conspecific, -length_final, -a_lit, -b_lit,
         -a_final, -b_final, -fresh_dm_pct, -allo_dry_mg, -dry_weight_final,
         -wet_weight_final, -model_used)

write_csv(df_filled, "treehole_larvae_biomass_empirical_complete.csv")
