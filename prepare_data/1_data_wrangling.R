# Script: Data Preparation for Tree Hole Community Analysis

# Purpose: Import, clean, and combine tree hole community data from 2023-2024
#          sampling campaigns for biodiversity analysis

# Packages ---------------------------------------------------------------------

library(tidyverse)
library(conflicted)
# Prefer dplyr's select whenever there is a conflict
conflict_prefer("select", "dplyr")
conflict_prefer("filter", "dplyr")


# Community data ---------------------------------------------------------------

Commynity <- read_csv("data/raw_data/Community_2023_2024_DNA_corrected_22.10.26.csv") %>% 
  # chose DNA identification if available, otherwise use morphospecies identification
  mutate(Sp_ID_DNA_corrected = ifelse(is.na(DNA_final_choise), Sp_ID, DNA_final_choise),
         .after=Sp_ID) %>% 
  # correct names to match with Taxa_ID
  mutate(Sp_ID_DNA_corrected = case_when(
    Sp_ID_DNA_corrected == "Dasyhelea flavifrons" ~ "D_flavifrons",
    Sp_ID_DNA_corrected == "L_tristis/L_rothschildi" ~ "L.tristis_L.rothschildi",
    Sp_ID_DNA_corrected == "L_tristis/E_tarsalis" ~ "L.tristis_E.tarsalis",
    Sp_ID_DNA_corrected == "Phaonia rufiventris" ~ "Phaonia_rufiventris",
    Sp_ID_DNA_corrected == "Odontomyia annulata" ~ "O_annulata",
    .default = Sp_ID_DNA_corrected)) 
  
names(Commynity)

  
Taxa_Id <- read_csv("data/raw_data/Taxa_ID_DNA_merged_26.10.28.csv") %>% 
  rename(Morphosp_ID ="Full name morphospecies (only in Natural_2024_2025, not necessary match with other datasets, see sheet \"all\" )")

names(Taxa_Id)


Commynity_dat <- Commynity %>% 
  select(-c(DNA_first_sp,	DNA_second_sp,
            DNA_third_sp,	DNA_final_choise,
            "DNA_choise explanation")) %>% 
  left_join(Taxa_Id %>% 
              select(Taxon_in_data, Morphosp_ID), 
            by = c("Sp_ID_DNA_corrected" = "Taxon_in_data")) %>% 
  relocate(Morphosp_ID, .after = Sp_ID_DNA_corrected)

names(Commynity_dat)



Commynity_dat %>% 
  filter(is.na(Morphosp_ID)) %>% 
  select(Treehole_number, Sp_ID, Sp_ID_DNA_corrected, Morphosp_ID) 


## Write data -----------------------------------------------------------------------
Commynity_dat %>% 
  write_csv("data/processed_data/Community_2023_2024_DNAcorrected.csv")


# check Sp_ID 
Commynity_dat %>% 
  count(Sp_ID_DNA_corrected, Morphosp_ID) %>% 
  arrange(desc(n)) %>% 
  print(n=Inf)


# Body size data -------------------------------------------------------------

# I) Taxonomic information for each Sp_ID ----------------------------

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

# II) Body size measurements ----------------------------------------------

# All body size data (own measurements) 
# Bodz siye data are coded by  Species_ID (not Morphospecies)

# Individual level:
body_size <- read_csv("data/raw_data/traits/body_measurements_merged_final.csv") %>%
  rename(Sp_ID=Species_ID) %>% 
  rename(dry_weight_mg = "dry_weight _mg") %>% 
  dplyr::select(Sp_ID, Individual_ID, length_mm, wet_weight_mg, dry_weight_mg, weight_individually) %>% 
  # Correct taxa names:
  mutate(Sp_ID=case_when(Sp_ID=="Fanii_unk1" ~ "Faniidae",
                         Sp_ID=="Dasyhelea_sp7" ~ "Dashylea_sp",
                         Sp_ID=="Unk_Dip20" ~ "Doli_sp",
                         Sp_ID=="Unk_Dip7" ~ "Dip_unk_7",  
                         Sp_ID=="Unk_Dip29" ~ "Unk_Col28_Unk_Dip29",
                         TRUE ~ Sp_ID)) %>%
  # Correct weight by group measurements: 
  # weight_individually==TRUE - individuals were weighed individually; no correction is needed.
  # weight_individually==FALSE - individuals were weighed collectively; total weight should be divided by the number of individuals.
  group_by(Sp_ID) %>% 
  mutate(wet_weight_mg = ifelse(
    weight_individually == FALSE,
    wet_weight_mg / n_distinct(Individual_ID),
    wet_weight_mg)) %>% 
  mutate(dry_weight_mg = ifelse(
    weight_individually == FALSE,
    dry_weight_mg / n_distinct(Individual_ID),
    dry_weight_mg)) %>% 
  mutate(weight_individually = if_else(is.na(weight_individually), TRUE, weight_individually)) %>%
  mutate(wet_weight_source = ifelse(weight_individually == FALSE, "Collective sample", "Individual smaple"),
         dry_weight_source = ifelse(weight_individually == FALSE, "Collective sample", "Individual smaple")) %>%
  ungroup() %>% 
  select(-weight_individually)



names(body_size)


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
  filter(!is.na(Order)) %>% 
  write_csv("data/processed_data/BodySize_Indiv_level_all_datasets.csv")



## Species_ID level: ---------

BodySize_mean_Sp_ID_ <- BodySize_mean_Sp_ID %>% 
  left_join(Taxon_inf_Sp_ID, by = c("Sp_ID" = "Species_ID")) 

names(BodySize_mean_Sp_ID_)
BodySize_mean_Sp_ID_ %>% 
  group_by( Sp_ID) %>%
  summarise(n = n(), .groups = "drop") %>%
  filter(n > 1) 

BodySize_mean_Sp_ID_ %>% 
 write_csv("data/processed_data/BodySize_grouped_Sp_ID_level.csv")


# Gap filling for missing body size data --------------------------------------


# 1) Gapfill with own data -----------------------------------------------------

# Until which taxonomic level can we fill the gaps with our own data?
BodySize_Indiv_level %>% 
  filter(!is.na(Family)) %>% 
  group_by(Sp_ID, Species, Genus, Family) %>%
  count() %>% 
  arrange(Family) %>%
  print(n=Inf)


## 1.1) Summarized body size data by Genus -------------------------------------------

BodySize_Genus <- BodySize_Indiv_level %>% 
  filter(!is.na(Genus)) %>% 
  summarise(Genus_wet_weight = mean(wet_weight_mg, na.rm = TRUE), 
            Genus_wet_weight_sd = sd(wet_weight_mg, na.rm = TRUE),
            Genus_length = mean(length_mm, na.rm = TRUE),
            Genus_length_sd = sd(length_mm, na.rm = TRUE),
            Genus_dry_weight = mean(dry_weight_mg, na.rm = TRUE),
            Genus_dry_weight_sd = sd(dry_weight_mg, na.rm = TRUE),
            Genus_dry_weight_min = min(dry_weight_mg, na.rm = TRUE),
            Genus_dry_weight_max = max(dry_weight_mg, na.rm = TRUE),
            Genus_Indiv_n_wet_weight_n = sum(!is.na(wet_weight_mg)),
            Genus_Indiv_n_dry_weight_n = sum(!is.na(dry_weight_mg)),
            Genus_Indiv_n_length = sum(!is.na(length_mm)),
            Genus_Body_size_level = "Genus",
            .by = "Genus") %>%  
  # replace Inf with NA across all numeric columns: mean(..., na.rm = TRUE) returns Inf when there are no non-missing values in the group (no data to average).
  mutate(across(where(is.numeric), ~ replace(.x, is.infinite(.x), NA_real_)))

## 1.2) Summarised body size data by Family ------------------------------------------

BodySize_Indiv_level %>% 
  filter(is.na( Family)) %>% 
  print(n=Inf)


BodySize_Family <- BodySize_Indiv_level %>% 
  filter(!is.na(Family)) %>% 
  summarise(Family_wet_weight = mean(wet_weight_mg, na.rm = TRUE), 
            Family_wet_weight_sd = sd(wet_weight_mg, na.rm = TRUE),
             Family_length = mean(length_mm, na.rm = TRUE),
             Family_length_sd = sd(length_mm, na.rm = TRUE),
             Family_dry_weight = mean(dry_weight_mg, na.rm = TRUE),
             Family_dry_weight_sd = sd(dry_weight_mg, na.rm = TRUE),
             Family_dry_weight_min = min(dry_weight_mg, na.rm = TRUE),
             Family_dry_weight_max = max(dry_weight_mg, na.rm = TRUE),
             Family_Indiv_n_wet_weight_n = sum(!is.na(wet_weight_mg)),
             Family_Indiv_n_dry_weight_n = sum(!is.na(dry_weight_mg)),
             Family_Indiv_n_length = sum(!is.na(length_mm)),
            Family_Body_size_level = "Family",
            .by = "Family") %>%  
  # replace Inf with NA across all numeric columns: mean(..., na.rm = TRUE) returns Inf when there are no non-missing values in the group (no data to average).
  mutate(across(where(is.numeric), ~ replace(.x, is.infinite(.x), NA_real_)))

BodySize_Family %>% 
  filter(is.na(Family_length)) %>% 
  select(Family)


BodySize_Indiv_level %>% 
  filter(Family %in% c("Tipulidae", "Phoridae",  "Scatopsidae")) 



# Merge body size data, first by morphosp(Sp_ID), Genus, and then by Family
## fill NA with family values if Sp_ID  is not available, and then fill remaining NA with literature data for missing families (Tipulidae and Tabanidae)
BodySize_Genus %>% 
  names()

Body_size_gap_filling <- Taxon_inf %>% 
  select(Species_ID, Morphosp, Species, Genus, Family) %>%
  left_join(BodySize_mean_Sp_ID_ %>% 
              select(Sp_ID, Sp_ID_wet_weight, Sp_ID_wet_weight_sd, Sp_ID_wet_weight_max, 
              Sp_ID_length, Sp_ID_length_sd, Sp_ID_length_max,
              Sp_ID_dry_weight, Sp_ID_dry_weight_sd, Sp_ID_dry_weight_min,Sp_ID_dry_weight_max,
              Indiv_n_wet_weight, Indiv_n_dry_weight_n, Indiv_n_length_n,
              Sp_ID_Body_size_level),
            by = c("Species_ID" = "Sp_ID")) %>%
  left_join(BodySize_Genus, by = c("Genus")) %>%
  left_join(BodySize_Family, by = c("Family")) %>% 
# Step 1: fill in  gaps with Genus level measurements:
  mutate(Resolution_wet_weight = ifelse(is.na(Sp_ID_wet_weight), Genus_Body_size_level, Sp_ID_Body_size_level),
         Resolution_dry_weight = ifelse(is.na(Sp_ID_dry_weight), Genus_Body_size_level, Sp_ID_Body_size_level),
         Resolution_length = ifelse(is.na(Sp_ID_length), Genus_Body_size_level, Sp_ID_Body_size_level)) %>%

  mutate(wet_weight_mg = ifelse(is.na(Sp_ID_wet_weight), Genus_wet_weight, Sp_ID_wet_weight),
         wet_weight_mg_sd = ifelse(is.na(Sp_ID_wet_weight_sd), Genus_wet_weight_sd, Sp_ID_wet_weight_sd),
         length_mm = ifelse(is.na(Sp_ID_length), Genus_length, Sp_ID_length),
         length_mm_sd = ifelse(is.na(Sp_ID_length_sd), Genus_length_sd, Sp_ID_length_sd),
         dry_weight_mg = ifelse(is.na(Sp_ID_dry_weight), Genus_dry_weight, Sp_ID_dry_weight),
         dry_weight_mg_sd = ifelse(is.na(Sp_ID_dry_weight_sd), Genus_dry_weight_sd, Sp_ID_dry_weight_sd),
         dry_weight_mg_min = ifelse(is.na(Sp_ID_dry_weight_min), Genus_dry_weight_min, Sp_ID_dry_weight_min),
         dry_weight_mg_max = ifelse(is.na(Sp_ID_dry_weight_max), Genus_dry_weight_max, Sp_ID_dry_weight_max),
         Indiv_n_wet_weight = ifelse(is.na(Indiv_n_wet_weight), Genus_Indiv_n_wet_weight_n, Indiv_n_wet_weight),
         Indiv_n_dry_weight_n = ifelse(is.na(Indiv_n_dry_weight_n), Genus_Indiv_n_dry_weight_n, Indiv_n_dry_weight_n),
         Indiv_n_length_n = ifelse(is.na(Indiv_n_length_n), Genus_Indiv_n_length, Indiv_n_length_n)
         ) %>%
  # Step 2: fill in  gaps with Familly level measurements:
  mutate(Resolution_wet_weight = ifelse(is.na(Resolution_wet_weight), Family_Body_size_level, Resolution_wet_weight),
         Resolution_dry_weight = ifelse(is.na(Resolution_dry_weight), Family_Body_size_level, Resolution_dry_weight),
         Resolution_length = ifelse(is.na(Resolution_length), Family_Body_size_level, Resolution_length)) %>%
  
  mutate(wet_weight_mg = ifelse(is.na(wet_weight_mg), Family_wet_weight, wet_weight_mg),
         wet_weight_mg_sd = ifelse(is.na(wet_weight_mg_sd), Family_wet_weight_sd, wet_weight_mg_sd),
         length_mm = ifelse(is.na(length_mm), Family_length, length_mm),
         length_mm_sd = ifelse(is.na(length_mm_sd), Family_length_sd, length_mm_sd),
         dry_weight_mg = ifelse(is.na(dry_weight_mg), Family_dry_weight, dry_weight_mg),
         dry_weight_mg_sd = ifelse(is.na(dry_weight_mg_sd), Family_dry_weight_sd, dry_weight_mg_sd),
         dry_weight_mg_min = ifelse(is.na(dry_weight_mg_min), Family_dry_weight_min, dry_weight_mg_min),
         dry_weight_mg_max = ifelse(is.na(dry_weight_mg_max), Family_dry_weight_max, dry_weight_mg_max),
         Indiv_n_wet_weight = ifelse(is.na(Indiv_n_wet_weight), Family_Indiv_n_wet_weight_n, Indiv_n_wet_weight),
         Indiv_n_dry_weight_n = ifelse(is.na(Indiv_n_dry_weight_n), Family_Indiv_n_dry_weight_n, Indiv_n_dry_weight_n),
         Indiv_n_length_n = ifelse(is.na(Indiv_n_length_n), Family_Indiv_n_length, Indiv_n_length_n)) %>% 
  
  select(Species_ID, Morphosp, wet_weight_mg, wet_weight_mg_sd, length_mm, length_mm_sd, dry_weight_mg, dry_weight_mg_sd, dry_weight_mg_min, dry_weight_mg_max,
         Indiv_n_wet_weight, Indiv_n_dry_weight_n, Indiv_n_length_n,
         Resolution_wet_weight, Resolution_dry_weight, Resolution_length,
         Species, Genus, Family) 
  


## 1.3) Check remained gaps   -------------------------------

# What is missing on Species/Genus/Familly level?
Body_size_gap_filling %>% 
  select(Species_ID, Morphosp, 
         Resolution_wet_weight, Resolution_dry_weight, Resolution_length, Species, Genus, Family) %>% 
  filter(if_any(all_of(c("Resolution_length", "Resolution_wet_weight", "Resolution_dry_weight")), is.na)) %>% 
  print(n=Inf) 


# Check missing in which dataset:

# merge with taxon dataset
Taxon_inf_full <- read_csv("data/raw_data/SpID_taxonomic_info.csv") %>%
  rename(Morphosp = "Full name ID species/morphospecies(for papaer2)") %>%
  group_by(Morphosp) %>%
  # collapse to one row per Species_ID with taking first non-missing values
  summarise(
    across(everything(), ~ dplyr::first(na.omit(.x))),  
    .groups = "drop")

names(Taxon_inf_full)


# which gaps for which dataset? 
Body_size_gap_filling_ <- Body_size_gap_filling %>% 
  filter(is.na(Resolution_length)) %>% 
  select(Species_ID, Morphosp) %>% 
  left_join(Taxon_inf_full %>% 
              select(Morphosp, Gossner_Petermann_2009_011, Petermann_artificial_2015_2016, 
              Petermann_natural_2014, Natural_2024_2025, Taxon_in_data,
              Species, Genus, Tribe, Subfamily, Family, Superfamily, Clade, 
              Infraorder, Suborder, Order), 
            by = c("Morphosp")) 

Body_size_gap_filling_%>% 
  print(n=Inf) 

# What is missing in Natural_2024_2025?
Body_size_gap_filling_ %>% 
  filter(!is.na(Natural_2024_2025)) %>%
  print(n=Inf) %>% 
  select(Species_ID, Morphosp)

Body_size_gap_filling %>% 
  select(Species_ID, Morphosp, 
         Resolution_wet_weight, Resolution_dry_weight, Resolution_length) %>% 
  filter(if_any(all_of(c("Resolution_length", "Resolution_wet_weight", "Resolution_dry_weight")), is.na)) %>% 
  left_join(Taxon_inf_full %>% 
              select(Morphosp, Natural_2024_2025, Taxon_in_data,
                     Species, Genus, Tribe, Subfamily, Family, Superfamily, Clade, 
                     Infraorder, Suborder, Order), 
            by = c("Morphosp")) %>% 
  filter(!is.na(Natural_2024_2025)) %>%
  print(n=Inf) 

## 1.4) Full metadata on filled body size: ------------------------------------------

for_literature_search <- Body_size_gap_filling %>% 
  select(Species_ID, Morphosp, 
         Resolution_wet_weight, Resolution_dry_weight, Resolution_length) %>% 
  filter( is.na(Resolution_dry_weight) | Resolution_dry_weight != "Family") %>% 
  #  select(Species_ID, Morphosp) %>% 
  left_join(Taxon_inf_full %>% 
              select(Morphosp, Gossner_Petermann_2009_011, Petermann_artificial_2015_2016, 
                     Petermann_natural_2014, Natural_2024_2025, Taxon_in_data,
                     Species, Genus, Tribe, Subfamily, Family, Superfamily, Clade, 
                     Infraorder, Suborder, Order), 
            by = c("Morphosp"))


for_literature_search %>%
  print(n=Inf) 

for_literature_search %>%
  write_csv("data/for_literature_search.csv")

# for species level:
for_literature_search %>% 
  filter(!is.na(Species)) %>% 
  filter(Resolution_length != "Sp_ID"  |  is.na(Resolution_length) ) %>% 
  print(n=Inf)
# Can we find literature data for these species? If not, we can use genus level data for gap filling.


# for genus level:
for_literature_search %>% 
  filter(!is.na(Genus)) %>% 
  filter(Resolution_length != "Sp_ID"  |  is.na(Resolution_length) ) %>% 
  filter(Resolution_length != "Genus"  |  is.na(Resolution_length) ) %>% 
  print(n=Inf) 
# All genus level data are available in our own measurements, so we do not need to search for literature data for genus level.


# for familly level:
for_literature_search %>% 
  filter(!is.na(Family)) %>% 
  filter(Resolution_length != "Sp_ID"  |  is.na(Resolution_length) ) %>% 
  filter(Resolution_length != "Genus"  |  is.na(Resolution_length) ) %>% 
  filter(Resolution_length != "Family"  |  is.na(Resolution_length) ) %>% 
  print(n=Inf)
# Genus Thera is missing

# 2) Gapfill with literature data ----------------------------------------

# created by "prepare_data/Body_size_Odontomyia_sp.R"
Odontomyia_sp <- read_csv("data/literature_data/Literature_body_size_Odontomyia_sp.csv")
# created by "prepare_data/Body_size_Lepiseodina_Eupachygaster.R"
Lepiseodina_Eupachygaster <- read_csv("data/literature_data/Literature_body_size_Lepiseodina_Eupachygaster.csv")

Body_size_gap_filling_final  <- Body_size_gap_filling %>% 
  # replaces  missing values (NA or NaN) and preserves existing measurements:
  # for Odontomyia annulata
  rows_patch(Odontomyia_sp, by = "Species_ID") %>% 
  # for Lepiseodina tristis and Eupachygaster tarsalis
  rows_patch(Lepiseodina_Eupachygaster, by = "Species_ID")

# checks:
Body_size_gap_filling_final %>% 
  filter(Species_ID == "O_annulata") %>% 
  print(width = Inf)

Body_size_gap_filling_final %>% 
  filter(Species_ID == "L.tristis_E.tarsalis") %>% 
  print(width = Inf)

# Final_body_data_Natural_2024_2025 -----------------------------------------

names(Body_size_gap_filling_final)

Body_size_gap_filling_final %>% 
  group_by(Species_ID) %>%
  summarise(n = n(), .groups = "drop") %>% 
  arrange(desc(n)) 

Final_body_data_Natural_2024_2025 <- Taxon_inf_full %>% 
  filter(!is.na(Natural_2024_2025)) %>%
  select(-c(Gossner_Petermann_2009_011, Petermann_artificial_2015_2016, 
            Petermann_natural_2014, Natural_2024_2025, Taxon_in_data, Species_problem_in_data)) %>% 
  left_join(Body_size_gap_filling_final %>% 
              select(Morphosp, 
                     dry_weight_mg, dry_weight_mg_sd, dry_weight_mg_min, dry_weight_mg_max,
                     Indiv_n_dry_weight_n, Resolution_dry_weight),
            by = c("Morphosp")) %>%
  relo
  
  Body_size_gap_filling_final %>% 
    select(Species_ID, Morphosp, 
           dry_weight_mg, dry_weight_mg_sd, dry_weight_mg_min, dry_weight_mg_max,
         Resolution_dry_weight) %>% 
  left_join(Taxon_inf_full %>% 
              select(Morphosp, Natural_2024_2025, 
                     Species, Genus, Tribe, Subfamily, Family, Superfamily, Clade, 
                     Infraorder, Suborder, Order), 
            by = c("Morphosp")) %>% 
  filter(!is.na(Natural_2024_2025)) 


Final_body_data_Natural_2024_2025 %>% 
  print(n=Inf) 





# ENVIRONMENTAL DATA  --------------------------
Community_final %>% 
  select(-Sp_ID_DNAcorrected, -Species, -Abundance) %>% 
  distinct() %>%
  write_csv("data/processed_data/Environment_2023_2024.csv")

# Check unique tree holes in environmental data
Community_final %>% 
  select(-Sp_ID_DNAcorrected, -Species, -Abundance) %>% 
  group_by(Plot, Tree_ID, Treehole_number, Year, Month, Sampling_date, 
           Tree_hole_type, Tree_hole_type_coarse, Tree_hole_opening, Outside) %>%
  count()


# EXPLORATORIES DATA -----------------------------------------------------------

# Import own environmental data
Environment_2023_2024 <- read_csv("data/processed_data/Environment_2023_2024.csv")


# Tree data --------------------------------------------------------------------
# 31487_7
# single tree data, on all forest EPs, 2020 - 2023 (year is not a group, as different trees measured in different years)
# original data on species, diameter at breast height, cm (d), tree heigth, m (h), 
# wood volume, m3 (v) and geographical location (caliper limit: dbh >= 7 cm).
# tree -tree ID
# species - Tree species (name shortened to 16 characters)

tree_data <- read_csv("data/raw_data/BiodExpl/31487_7_data.csv") %>% 
  filter(Exploratory == "SCH") %>% 
  rename(tree_heigth = h,
         DBH = d,
         wood_volume = v) %>% 
  select(EP, tree, species, DBH, tree_heigth, wood_volume, year)  

tree_data


tree_data %>% 
  filter(EP=="SEW45")

# MERGE COMMUNITY AND TREE DATA 
merged_tree_data <- Environment_2023_2024 %>% 
  left_join(tree_data, by = c("Tree_ID" = "tree")) %>% 
  mutate(tree_species = ifelse(is.na(species), "Fagus_sylvatica", species),
        .after=Tree_ID, 
        .keep = "all") 

names(merged_tree_data)

# Check for missing species in merged data
merged_tree_data %>% 
  pull(tree_species) %>% 
  unique()

merged_tree_data %>% 
  filter(!Outside==TRUE) %>% 
  filter(is.na(species)) %>% 
  print(n=Inf) %>% 
  dplyr::select(Plot, Tree_ID, tree_species, species)

# two Tree_IDs are not having coordinates in our data
# Plot  Tree_ID  tree_species    Treehole_number  Year Month Sampling_date Tree_hole_type Tree_hole_type_coarse
#   1 SEW07 SEW07_T3 Fagus_sylvatica SEW07_T3_1       2024 June  2024-06-17    Trunk          rot                  
#   2 SEW07 SEW07_T5 Fagus_sylvatica SEW07_T5_1       2024 June  

# write_csv(merged_data, "data/processed_data/Community_2023_2024_with_tree_data.csv")

# Tree diversity ------

Tree_composition <- tree_data %>% 
  group_by(EP, species, year) %>% 
  count() %>% 
  ungroup() %>% 
  summarise(Abundance=mean(n),
            .by=c("EP", "species")) %>% 
  pivot_wider(names_from=species, values_from=Abundance, values_fill=0) %>% 
  ungroup() %>%
#  mutate(Total_trees = rowSums(across(-EP)), .after = "EP") %>%
#  mutate(Pinus_sylvestris_perc=Pinus_sylvestris* 100/Total_trees,
#         .after="Pinus_sylvestris") %>%
  # calculate % for each tree species
  mutate(across(-EP, ~ .x * 100/ rowSums(across(-EP)), .names = "perc_{.col}"),
         .keep="unused")


names(Tree_composition)


Tree_diversity <- tree_data %>% 
 group_by(EP, species, year) %>% 
  count() %>% 
  ungroup() %>% 
  summarise(Abundance=mean(n),
            .by=c("EP", "species")) %>%
  summarise(
    # Total number of individuals across all species in each plot
    Tree_abundance = sum(Abundance, na.rm = TRUE),
    
    # Number of unique species (species richness) in each tree hole
    Tree_sp_richness = n_distinct(species),
    Tree_Shannon = vegan::diversity(Abundance, index = "shannon"),
    .by=c("EP"))  %>% 
  left_join(Tree_composition, by = c("EP"))

# Silvicultural Management Intensity (SIM) ------------------------------
# Dynamics on all forest EPs, 2008 - 2020
# SMId (ratio) - Density component of silvicultural management intensity - relative deviance between actual basal area and basal area carrying capacity
# SMIr (value) - Risk component of silvicultural management intensity - probability of stand loss before the age of 180 years
# SMI	(index) -	Silvicultural management intensity - mean of risk and density component
# 31217_9_data.csv

SIM_all <- read_csv("data/raw_data/BiodExpl/31217_9_data.csv") %>% 
  filter(Exploratory == "SCH")

# 2008_2020
SIM_2008_2020 <- SIM_all %>% 
 # mutate(year = substr(year, 7, 10)) %>%
  summarise(across(where(is.numeric), 
                   list(mean_2008_2020 = mean, 
                        sd_2008_2020=sd), na.rm = TRUE),
            .by=c("EP"))
    
# 2018_2020
SIM_2018_2020 <- SIM_all %>% 
  mutate(year = substr(year, 7, 10)) %>%
  filter(year %in% c("2018", "2019", "2020")) %>%
  summarise(across(where(is.numeric), 
                   list(mean_2018_2020 = mean, sd_2018_2020=sd), na.rm = TRUE),
            .by=c("EP"))

SIM2020 <- SIM_all %>% 
  mutate(year = substr(year, 7, 10)) %>%
  filter(year %in% c("2020")) %>%
  summarise(across(where(is.numeric), 
                   list("2020" = mean), na.rm = TRUE),
            .by=c("EP"))

# Why sd in some cases are ==0? check if there are measurements for all year?
SIM_all %>% 
  mutate(year = substr(year, 7, 10)) %>%
  filter(year %in% c("2018", "2019", "2020")) %>%
  filter(EP=="SEW09")
# OR
SIM_all %>% 
  mutate(year = substr(year, 7, 10)) %>%
  filter(year %in% c("2018", "2019", "2020")) %>%
  filter(EP=="SEW01")
# The land use stays the same over 3 years that is why sd =0

# merge both SIM datasets
SIM_data <- SIM_2008_2020 %>% 
  left_join(SIM_2018_2020, by = "EP") %>% 
  left_join(SIM2020, by = "EP")
  

# check for missing data if merged
merged_tree_data %>% 
  left_join(SIM_data, by = c("Plot" = "EP")) %>% 
  filter(!Outside==TRUE) %>% 
  filter(is.na(SMIr_sd_2008_2020)) %>% 
  print(n=Inf)

names(SIM_data)

#  Forest Management Intensity Index (ForMI) ------------------------------
# Dynamics of all forest EPs between 2008 and 2018
# Inonat (fraction) -	Proportion of non-natural tree species
# Iharv	(fraction) - Proportion of harvested tree biomass	
# Idwcut(fraction) - Proportion of dead wood showing signs of saw cuts	
# Formi (indexv) - Index of Forest Management Intensity
# 24646_4_data.csv

ForMI_all <- read_csv("data/raw_data/BiodExpl/24646_4_data.csv") %>% 
  filter(Exploratory == "SCH") %>% 
  mutate(DWi_year = substr(DWi_year, 7, 10)) %>% 
  mutate(DWi_year = ifelse(is.na(DWi_year), "2012", DWi_year))  %>% 
  select(EP, DWi_year, Inonat, Iharv, Idwcut, Formi)

ForMI_all %>% 
  group_by(DWi_year) %>%
    count()

# 2012_2018
ForMI_2012_2018 <- ForMI_all %>% 
  summarise(across(where(is.numeric), 
                   list(mean_2012_2018 = mean, sd_2012_2018=sd), na.rm = TRUE),
            .by=c("EP"))

# 2018 only
ForMI_2018 <- ForMI_all %>%
  filter(DWi_year %in% c("2018")) %>%
  summarise(across(where(is.numeric), 
                   list("2018" = mean), na.rm = TRUE),
            .by=c("EP"))


# merge both ForMI datasets
ForMI_data <- ForMI_2018 %>% 
  left_join(ForMI_2012_2018, by = "EP")

names(ForMI_data)
# check for missing data if merged
merged_tree_data %>% 
  left_join(ForMI_data, by = c("Plot" = "EP")) %>% 
  filter(!Outside==TRUE) %>% 
  filter(is.na(Formi_2018) | is.na(Inonat_mean_2012_2018) ) %>% 
  print(n=Inf)


# Plot Biodiversity Potential -------------------------------------------------
# Index of Biodiversity Potential developed by Larrieu and Gonin (2008)
# 31873_7_data

biodiv_data <- read_csv("data/raw_data/BiodExpl/31873_7_data.csv") %>% 
  # filter ID that consists "SCH"
  filter(str_detect(ID, "SEW"))
biodiv_data

biodiv_data %>% 
  select(Wet_macrohabitats) %>% 
  print(n=Inf)

# check missing data if merged
merged_tree_data %>% 
  left_join(biodiv_data, by = c("Plot" = "EP")) %>% 
  filter(!Outside==TRUE) %>% 
  filter(is.na(Tree_richness)) %>% 
  print(n=Inf)

names(biodiv_data)
# Laser scan data -------------------------------------------------
# ENL: The effective number of layers quantifies vertical stand structure 
# SSCI: The index quantifies stand structural complexity 
# Canopy Openness: The index quantifies canopy openness as percentage of sky pixels of a simulated hemisperical image for an opening angle of 60°. 
# 32085_6_data.csv

Laser_data <- read_csv("data/raw_data/BiodExpl/32085_6_data.csv") %>% 
  filter(exploratory=="SCH" & season=="summer23") %>% 
  # correct plot_id numbers: when plots have 4 characters (SEW1), insert 0 before the last character
  mutate(plot.id = if_else(str_length(plot.id) == 4, 
                           # insert "0" before the 4th character
                           str_replace(plot.id, "^(.{3})(.)$", "\\10\\2"),
                           plot.id))


# check missing data if merged
merged_tree_data %>% 
  left_join(Laser_data, by = c("Plot" = "plot.id")) %>% 
  filter(!Outside==TRUE) %>% 
  filter(is.na(enl) | is.na(ssci) | is.na(canopy.openness)) %>% 
  print(n=Inf)


# Stand structural attributes -------------------------------------------------
# 2014 - 2018 # not grouped by year, as different plots are sampled in different years
# 22766_4_data.csv
Stand_str_data <- read_csv("data/raw_data/BiodExpl/22766_4_data.csv") %>% 
  filter(Exploratory=="SCH") 

names(Stand_str_data)

# check missing data if merged
merged_tree_data %>% 
  left_join(Stand_str_data, by = c("Plot" = "EP")) %>% 
  filter(!Outside==TRUE) %>% 
  filter(is.na(ssm_N )) %>% 
  print(n=Inf)


# Climate Data -------------------------------------------------

climate2024 <- read_csv("data/raw_data/BiodExpl/climate_data_May_June_July_2024.csv") %>% 
  select(plotID, datetime ,
         precipitation_radolan_rain_days,
         precipitation_radolan, precipitation_radolan_acc,
         Ta_10, Ta_10_max, rH_200_DMR,
         Ta_200, Ta_200_heat_index, Ta_200_humidex,
         # binary variables
         "Ta_200_extremely hot days", Ta_200_extremely_cold_days,
         Ta_200_heating_degree_days) %>% 
  rename(
    Ta_200_extremely_hot_days = "Ta_200_extremely hot days") %>%
  mutate(Year = 2024, .after = plotID) %>%
  mutate(
    Month = factor(month.name[as.integer(format(datetime, "%m"))],
                   levels = month.name, ordered = TRUE), 
    .after = Year) %>% 
  summarise(
    across(
      c(precipitation_radolan_rain_days, precipitation_radolan, precipitation_radolan_acc,
        Ta_10, Ta_10_max, rH_200_DMR,
        Ta_200, Ta_200_heat_index, Ta_200_humidex),
      ~ mean(.x, na.rm = TRUE), .names = "{.col}_mean"),
    across(
      c(Ta_200_extremely_hot_days, Ta_200_extremely_cold_days,
        Ta_200_heating_degree_days),
      ~ sum(.x, na.rm = TRUE), .names = "{.col}_sum"),

      .by = c("plotID", "Year", "Month")
  )
    
    
climate2024
names(climate2024)

climate2024 %>% 
  filter(is.na(precipitation_radolan_rain_days_mean))

climate2023 <- read_csv("data/raw_data/BiodExpl/climate_data_November_2023.csv") %>% 
  select(plotID, datetime ,
         precipitation_radolan_rain_days,
         precipitation_radolan, precipitation_radolan_acc,
         Ta_10, Ta_10_max, rH_200_DMR,
         Ta_200, Ta_200_heat_index, Ta_200_humidex,
         # binary variables
         "Ta_200_extremely hot days", Ta_200_extremely_cold_days,
         Ta_200_heating_degree_days) %>% 
  rename(
    Ta_200_extremely_hot_days = "Ta_200_extremely hot days") %>%
  mutate(Year = 2023, .after = plotID) %>%
  mutate(
    Month = factor(month.name[as.integer(format(datetime, "%m"))],
                   levels = month.name, ordered = TRUE), 
    .after = Year) %>% 
  summarise(
    across(
      c(precipitation_radolan_rain_days,
        precipitation_radolan, precipitation_radolan_acc,
        Ta_10, Ta_10_max, rH_200_DMR,
        Ta_200, Ta_200_heat_index, Ta_200_humidex),
      ~ mean(.x, na.rm = TRUE), .names = "{.col}_mean"),
    across(
      c(Ta_200_extremely_hot_days, Ta_200_extremely_cold_days,
        Ta_200_heating_degree_days),
      ~ sum(.x, na.rm = TRUE), .names = "{.col}_sum"),
    
    .by = c("plotID", "Year", "Month")
  )


climate2023 %>% 
  arrange(plotID, Year, Month)

climate2023 %>% 
  filter(is.na(precipitation_radolan_rain_days_mean))


# Merge climate data for 2023 and 2024
climate_data <- bind_rows(climate2023, climate2024)
climate_data%>% 
  filter(is.na(Ta_10_mean))


# check missing data if merged
merged_tree_data %>% 
  left_join(climate_data, by = c("Plot" = "plotID" , "Year", "Month")) %>% 
  filter(!Outside==TRUE) %>% 
  select(Plot, Year, Month, Ta_200_mean) %>%
  filter(is.na(Ta_200_mean)) %>% 
  print(n=Inf)

# Tree hole mapping data-----------------------------------------------

Tree_mapping <- read_csv("data/raw_data/BiodExpl/BExIS_20966_v2_data.csv") %>% 
  filter(Exploratory == "SEW") %>% 
  # add 0 in plot numbers after "SEW" with 1 digit characters (e.g., SEW1 -> SEW01)
  mutate(Plot = if_else(str_length(Plot) == 4, 
                           str_replace(Plot, "^(.{3})(.)$", "\\10\\2"),
                           Plot)) %>% 
  rename(Total_hole_number_mapping = Total)


Tree_mapping

# check for missing data if merged
merged_tree_data %>% 
  left_join(Tree_mapping, by = c("Plot")) %>% 
#  filter(!Outside==TRUE) %>% 
  filter(is.na(Total_hole_number_mapping)) %>% 
  print(n=Inf)




# MERGE ALL ENVIRONMENTAL DATA ---------------------------------------------------------------

merged_all_envir_data <- merged_tree_data %>% 
  left_join(Tree_mapping, by = c("Plot")) %>% 
  left_join(Tree_diversity, by = c("Plot" = "EP")) %>% 
  left_join(SIM_data, by = c("Plot" = "EP")) %>% 
  left_join(ForMI_data, by = c("Plot" = "EP")) %>% 
  left_join(biodiv_data, by = c("Plot" = "EP")) %>% 
  left_join(Laser_data, by = c("Plot" = "plot.id")) %>% 
  left_join(Stand_str_data, by = c("Plot" = "EP")) %>% 
  left_join(climate_data, by = c("Plot" = "plotID", "Year", "Month")) 



merged_all_envir_data %>% 
  pull(Month) %>%
  unique()

merged_all_envir_data %>% 
  filter(is.na(Total_hole_number_mapping))


merged_all_envir_data %>% 
  select(Plot, Total_hole_number_mapping) %>%
  print(n=Inf)


write_csv(merged_all_envir_data, "data/processed_data/Environment_ALL.csv")


# LANDSCAPE DATA -------------------------------------------------
# class level of land type is the resolution of land cover classification
# class_0: coarse level (e.g., forest, agriculture, urban)
# class_1: intermediate level (e.g., deciduous forest, cropland, residential area)
# class_2: fine level (e.g., beech forest, wheat field, high-density residential area)
# area_km2: area covered by each land cover class within the buffer
# buffer sizes: 250m and 500m around each plot

files_250m <- list.files("data/Raster_measurements/raster_measurement_250m", 
                    pattern = "^SEW.*\\.csv$", full.names = TRUE) %>%
  set_names(basename(.)) %>%  # name the list elements by filename
  map_dfr(~ readr::read_csv(.x, show_col_types = FALSE), .id = "file") %>% 
  # add buffer size
  mutate(buffer_size_m = 250) %>%
  # add a plotID extracted from filename 
  mutate(plot = tools::file_path_sans_ext(file)) %>% 
  select(-file, -plot, -fid, -id) %>% 
  mutate(class_2=ifelse(is.na(class_2), class_1, class_2)) %>% 
  # sum area for each land cover classes within each plotID 
  summarise(
    class2_area = sum(area_km2),
    .by = c("plotID", "buffer_size_m", "class_0", "class_1", "class_2")) %>% 
  mutate(class1_area = sum(class2_area), 
         .by = c("plotID", "class_1"), .before=class2_area) %>%
  mutate(class0_area = sum(class2_area), 
         .by = c("plotID", "class_0"), .before=class1_area) %>% 
  # calculate total plot area
  mutate(plot_area_km2 = sum(class2_area), .by = c("plotID"), .after=buffer_size_m) %>% 
  rename(class0_LandType=class_0,
         class1_LandType=class_1,
         class2_LandType=class_2) %>%
  pivot_longer(-c(plotID, buffer_size_m, plot_area_km2),
               names_to = c("LandType_level", ".value"),
               names_sep="_") %>% 
  rename(LandType_area_km2=area,
         LandType_code=LandType)%>% 
  # at resolution class_0 there are repetitions of land types within same plotID
  summarise(LandType_area_km2 = mean(LandType_area_km2),
            .by = c("plotID", "buffer_size_m", "plot_area_km2", "LandType_level", "LandType_code")
  )

files_250m



files_500m <- list.files("data/Raster_measurements/raster_measurement_500m", 
                         pattern = "^SEW.*\\.csv$", full.names = TRUE)%>%
  set_names(basename(.)) %>%  # name the list elements by filename
  map_dfr(~ readr::read_csv(.x, show_col_types = FALSE), .id = "file") %>% 
  # add buffer size
  mutate(buffer_size_m = 500)%>%
  # add a plotID extracted from filename 
  mutate(plot = tools::file_path_sans_ext(file)) %>% 
  select(-file, -plot, -fid, -id) %>% 
  mutate(class_2=ifelse(is.na(class_2), class_1, class_2)) %>% 
  # sum area for each land cover classes within each plotID 
  summarise(
    class2_area = sum(area_km2),
    .by = c("plotID", "buffer_size_m", "class_0", "class_1", "class_2")) %>% 
  mutate(class1_area = sum(class2_area), 
         .by = c("plotID", "class_1"), .before=class2_area) %>%
  mutate(class0_area = sum(class2_area), 
         .by = c("plotID", "class_0"), .before=class1_area) %>% 
  # calculate total plot area
  mutate(plot_area_km2 = sum(class2_area), .by = c("plotID"), .after=buffer_size_m) %>% 
  rename(class0_LandType=class_0,
         class1_LandType=class_1,
         class2_LandType=class_2) %>%
  pivot_longer(-c(plotID, buffer_size_m, plot_area_km2),
               names_to = c("LandType_level", ".value"),
               names_sep="_") %>% 
  rename(LandType_area_km2=area,
         LandType_code=LandType) %>% 
  # at resolution class_0 there are repetitions of land types within same plotID
  summarise(LandType_area_km2 = mean(LandType_area_km2),
            .by = c("plotID", "buffer_size_m", "plot_area_km2", "LandType_level", "LandType_code")
            )

files_500m

# Import Land type ID mapping
Land_type_ID <- read_csv("data/Raster_measurements/Land_type_ID.csv")

# Combine 250m and 500m landscape data
landscape_data <- files_250m %>%
  bind_rows(files_500m) %>%
  mutate(LandType_percent=LandType_area_km2/plot_area_km2*100) %>% 
   mutate(LandType_level = case_when(
    LandType_level == "class0" ~ "class_0",
    LandType_level == "class1" ~ "class_1",
    LandType_level == "class2" ~ "class_2")) %>% 
  left_join(Land_type_ID, by = c("LandType_code")) %>% 
  relocate(LandType_name, .after=LandType_code)


# check if percent adds up to 100 for each resolution of land-use type
landscape_data %>% 
  group_by(plotID, buffer_size_m, LandType_level) %>% 
  summarise(total_percent = sum(LandType_percent)) %>% 
  print(n=Inf)


write_csv(landscape_data, "data/Raster_measurements/Landscape_Type_composition_ALL_OB.csv")

# check unique land types
landscape_data %>% 
  filter(LandType_level=="class_0") %>% 
  pull(LandType_name) %>% 
  unique()


landscape_data %>% 
  filter(LandType_level=="class_1") %>%
  pull(LandType_name) %>% 
  unique()


# Main Land types - proportions per plot
# for all resolution classes of land-use type
land_types_proportions_all <- landscape_data %>% 
  mutate(LandType_name = word(LandType_name, 1)) 

write_csv(land_types_proportions_all, "data/processed_data/Landscape_types_all.csv")

# for class_0:
land_types_proportions_class_0 <-  landscape_data %>% 
  filter(LandType_level=="class_0") %>%
  # in LandType_name keep only first word
  mutate(LandType_name = word(LandType_name, 1)) %>% 
  select(plotID, buffer_size_m, LandType_name, LandType_percent) %>%
  pivot_wider(names_from = LandType_name, 
              values_from = LandType_percent,
              values_fill = 0
  ) %>%
  mutate(Forest_percent = Forest,
         Agricultural_percent=Agricultural+Bare,
         Water_bodies_percent=Mire+Water, 
         Urban_percent=Transportation + Settlements, 
         LandType_level="class_0",  
         .keep ="unused") 

# Calculate landscape heterogeneity metrics
landscape_heterogeneity <- landscape_data %>%
summarise(
  LandType_richness = n_distinct(LandType_name),
  LandType_Shannon = vegan::diversity(LandType_percent, index = "shannon"),
  LandType_even = vegan::diversity(LandType_percent, index = "invsimpson"),
  .by = c(plotID, buffer_size_m, LandType_level)) %>% 
  pivot_wider(names_from = LandType_level, 
              values_from = c(LandType_richness, LandType_Shannon, LandType_even)) %>%
  left_join(land_types_proportions_class_0, 
            by = c("plotID", "buffer_size_m"))
  


# check missing data if merged
merged_tree_data %>% 
  left_join(landscape_heterogeneity %>% 
              filter(LandType_level=="class_0" & buffer_size_m==500),
            by = c("Plot" = "plotID")) %>% 
#  filter(!Outside==TRUE) %>% 
  filter(is.na(LandType_richness_class_0)) %>% 
  print(n=Inf)



write_csv(landscape_heterogeneity, "data/processed_data/Landscape_heterogeneity.csv")




# END ###############################################################################
# NOT USED SCRIPT  ------------------------

# 2023 DATA --------------------------------------------------------------------

# Import 2023 data and calculate species abundance per tree hole
community2023 <- read_csv("data/raw_data/sampling_2023_2024/Species_and_trees_from_the_sampling_SEW2023.csv") %>% 
  pivot_longer(Clogmia_sp:Phaonia_subventa, 
               names_to = "Sp_ID", 
               values_to = "Abundance",
               values_drop_na = TRUE)


str(community2023)


# Check for duplicates (should be 0 rows)
community2023 %>% 
  group_by(Plot, Tree_ID, Treehole_number, Type_of_tree, 
           Tree_hole_type, Sampling_date, Sp_ID) %>%
  count() %>% 
  filter(n > 1)

# 2024 DATA --------------------------------------------------------------------

# Import 2024 data and sum abundance
community2024 <- read_csv("data/raw_data/sampling_2023_2024/Sampling_2024_indiviudlas.csv") %>% 
  select(-Nickname_2014, -Nickname_2015, -"ID for the sampling", 
         -"Label", -"Notes", -"Pictures") %>% 
  mutate(Abundance = ifelse(is.na(Abundance), 1, Abundance)) %>%
  summarise(Abundance = sum(Abundance), 
            .by = c("Plot", "Tree_ID", "Treehole_number", "Type_of_tree", 
                    "Outside", "Tree_hole_type", "Sampling_date", "Sp_ID")) 
community2024 %>% 
  filter(is.na(Abundance)) 

# Check for duplicates (should be 0 rows)
community2024 %>% 
  group_by(Plot, Tree_ID, Treehole_number, Type_of_tree, 
           Tree_hole_type, Sampling_date, Sp_ID) %>%
  count() %>% 
  filter(n > 1)

# COMBINE DATA -----------------------------------------------------------------

# Merge 2023 and 2024, standardize dates, extract month
Community_2023_2024 <- bind_rows(
  "2023" = community2023, 
  "2024" = community2024, 
  .id = "Year"
) %>% 
  relocate(Year, .after = Treehole_number) %>% 
  filter(!is.na(Sp_ID)) %>%  # Remove rows with missing species ID as those were pupae unidentified
  # Standardize date format to YYYY-MM-DD
  mutate(Sampling_date = case_when(
    Sampling_date == "06/11/2023" ~ "2023-11-06",
    Sampling_date == "07/11/2023" ~ "2023-11-07",
    Sampling_date == "13/06/2024" ~ "2024-06-13",
    Sampling_date %in% c("16/05/2024", "16/5/2024") ~ "2024-05-16",
    Sampling_date %in% c("16/06/2024", "16/6/2024") ~ "2024-06-16",
    Sampling_date == "17/05/2024" ~ "2024-05-17",
    Sampling_date %in% c("17/6/2024", "17/06/2024") ~ "2024-06-17",
    Sampling_date == "22/05/2024" ~ "2024-05-22",
    Sampling_date == "22/07/2024" ~ "2024-07-22",
    Sampling_date == "27/05/2024" ~ "2024-05-27",
    Sampling_date == "21/5/2024" ~ "2024-05-21",
    Sampling_date == "23/07/2024" ~ "2024-07-23",
    Sampling_date == "19/06/2024" ~ "2024-06-19")) %>% 
  # Extract month name for seasonal analysis
  mutate(Month = case_when(
    Sampling_date == "2023-11-06" ~ "November",
    Sampling_date == "2023-11-07" ~ "November",
    Sampling_date == "2024-06-13" ~ "June",
    Sampling_date == "2024-05-16" ~ "May",
    Sampling_date == "2024-06-16" ~ "June",
    Sampling_date == "2024-05-17" ~ "May",
    Sampling_date == "2024-06-17" ~ "June",
    Sampling_date == "2024-05-22" ~ "May",
    Sampling_date == "2024-07-22" ~ "July",
    Sampling_date == "2024-05-27" ~ "May",
    Sampling_date == "2024-05-21" ~ "May",
    Sampling_date == "2024-06-19" ~ "June",
    Sampling_date == "2024-07-23" ~ "July"), 
    .after = Year) %>% 
  mutate(Tree_hole_type_coarse = case_when(
    Tree_hole_type %in% c("Branch", "Cut tree", "Trunk", "Root") ~ "rot",
    Tree_hole_type %in% c("Division") ~ "pan",
    .default = Tree_hole_type), .after = Tree_hole_type)%>% 
  mutate(Tree_hole_opening = case_when(
    Tree_hole_type %in% c("Trunk", "Root") ~ "side_opening",
    Tree_hole_type %in% c("Division","Branch", "Cut tree") ~ "top_opening",
    .default = Tree_hole_type), .after = Tree_hole_type_coarse) %>% 
  relocate(Sampling_date, .after = Month) %>% 
  # Correct Tree_ID based on known issues from missing_tree_species.csv
  left_join(read_csv("data/processed_data/missing_tree_species.csv") %>% 
              group_by(Plot, Tree_ID, Reason_missing, Tree_ID_Bexis, Tree_ID_Bexis_devision_2) %>% 
              summarise(count = n(), .groups = "drop") %>% 
              select(-count),
            by = c("Plot", "Tree_ID")) %>%
  mutate(Tree_ID=case_when(Reason_missing=="Misspelling" ~ Tree_ID_Bexis,
                           Reason_missing=="Idenfitication/GPS_problem" ~ Tree_ID_Bexis,
                           Reason_missing=="Division" ~ Tree_ID_Bexis, # tree a in tree division is always larger than tree b
                           .default=Tree_ID)) %>% 
  select(-Reason_missing, -Tree_ID_Bexis, -Tree_ID_Bexis_devision_2) %>% 
  mutate(Sp_ID=ifelse(Sp_ID=="Syprh", "Syrph", Sp_ID)) # mistake  

Community_2023_2024 %>% 
  filter(str_detect(Sp_ID, "Syrph")) 

# EXPLORATORY CHECKS -----------------------------------------------------------

names(Community_2023_2024)

Community_2023_2024 %>% 
  group_by(Sp_ID) %>%
  count() 


Community_2023_2024 %>% 
  group_by(Tree_hole_type) %>%
  count()


Community_2023_2024 %>% print(n = Inf)

# Check for missing species IDs
Community_2023_2024 %>% filter(is.na(Sp_ID))

# Sampling summary by year and date
Community_2023_2024 %>% 
  group_by(Year, Sampling_date) %>%
  count() 

Community_2023_2024 %>% 
  select(Plot, Tree_ID, Treehole_number, Year, Sampling_date) %>%
  filter(is.na(Sampling_date))


Community_2023_2024 %>% filter(is.na(Sampling_date))




# COMMUNITY DATA (DNA corrected) ---------------------------------------------------------------

names(Community_2023_2024)

Community_2023_2024 %>% 
  #select(Plot, Tree_ID, Treehole_number, Tree_hole_type, Tree_hole_opening,
  select(Plot, Plot, Tree_ID, Treehole_number, Year, Month, Sampling_date, 
         Tree_hole_type, Tree_hole_type_coarse, Tree_hole_opening, Outside,
         Year, Month, Sp_ID, Abundance) %>% 
  write_csv("data/processed_data/Community_2023_2024.csv")



# Correct species given the DNA data:
# in new data ....DNA corrected:
# new columns:
# Sp_ID_DNAcorrected: corrected species ID based on DNA data
# species - full species name
# Tree_ID_Bexis - Tree ID in  database submitted to Bexis to match with our Tree_ID
# Treehole_ID_Bexis - Treehole ID in database submitted to Bexis to match with our Treehole_number
#
# DNA data:
DNA_dat <- read_csv("data/raw_data/Community_2023_2024_Sp_ID_DNAcorrected.csv") %>% 
  select(-Abundance) %>% 
  mutate(Sampling_date=lubridate::dmy(Sampling_date)) %>% 
  #  mutate(# Sp_ID_DNAcorrected=ifelse(Sp_ID_DNAcorrected=="Syrph2", "Syrph", Sp_ID_DNAcorrected), 
  #         Species=ifelse(Species=="Syrphidae sp.2", "Syrphidae sp.", Species)) %>% 
  mutate(Species=ifelse(Sp_ID_DNAcorrected=="Ceratopogonidae", "Ceratopogonidae sp.", Species)) %>% 
  mutate(Species=ifelse(Species=="Poecilobothrus nobilitatus20", "Poecilobothrus nobilitatus", Species)) %>% 
  mutate(Species=ifelse(Sp_ID=="Fagi", "Syrphidae sp.2", Species)) 

names(DNA_dat)


# Syrph and Syrph2 (Sp_ID=="Fagi") were identifyed as morphologically different species. No DNA analysis was performed on them.
# Syrph has body size directly identified 


# Merge with community data:

Community_final <- read_csv("data/processed_data/Community_2023_2024.csv") %>% 
  left_join(DNA_dat, by = c("Plot", "Tree_ID", "Treehole_number", "Year", "Month", 
                            "Sampling_date", "Tree_hole_type", "Tree_hole_type_coarse",
                            "Tree_hole_opening", "Outside", "Sp_ID")) %>% 
  #  left_join(traits_final %>% 
  #              select(Sp_ID, dry_weight_mg), by = c("Sp_ID")) %>% 
  group_by(Plot, Tree_ID, Treehole_number, Year, Month, Sampling_date, 
           Tree_hole_type, Tree_hole_type_coarse, Tree_hole_opening, Outside, 
           Sp_ID_DNAcorrected, Species) %>% 
  summarise(Abundance = sum(Abundance), .groups = "drop")  

## Write data -----------------------------------------------------------------------
# Community_final %>% 
#  write_csv("data/processed_data/Community_2023_2024_DNAcorrected.csv")

# TRAITS DATA --------------------------------------------------------------------

# traits for all species (not used in this study)
# traits <- read_csv("data/raw_data/traits/summary_traits.csv")%>% 
#  rename(Sp_ID=Species_ID) %>% 
#  rename(Full_name = `Full name`) %>% 
#  mutate(Sp_ID = case_when(
#    Sp_ID == "Anopholes_plumbeus" ~"Anopheles_plumbeus",
#    .default = Sp_ID)) 

# taxonomy includes taxonomic information for Sp_ID (but not for the DNA corrected)
# taxonomy <- traits %>% 
#  group_by( Order, Family , Full_name,  Sp_ID) %>%
#  count() %>%  ungroup() %>% 
#  drop_na(Sp_ID) %>%
#  select(-n) %>% 
#  mutate(Genus=word(Full_name, 1), .before=Full_name) 

# Traits for this study
traits_2023_2024 <- read_csv("data/raw_data/traits/Traits_Community_2023_2024.csv") %>% 
  mutate(predator=ifelse(is.na(predator), 0, predator),
         decomposer=ifelse(is.na(decomposer), 0, decomposer)) %>% 
  rename(Order_DNA_corrected = "Order",
         Sp_ID_DNAcorrected="Sp_ID_correctedDNA") %>% 
  mutate(Genus_DNA_corrected = ifelse(Genus_DNA_corrected=="Dasyhelea" & Sp_ID_DNAcorrected=="Ceratopogonidae", 
                                      "Ceratopogonidae", Genus_DNA_corrected)) %>% 
  mutate(Genus_DNA_corrected = ifelse(Genus_DNA_corrected=="Syrphidae sp.2", "Syrphidae", Genus_DNA_corrected)) 



traits_2023_2024 %>% 
  group_by(Sp_ID_DNAcorrected) %>% 
  count() %>% 
  print(n=Inf)

traits_2023_2024 %>% 
  group_by(Sp_ID_DNAcorrected, Genus_DNA_corrected, Family_DNA_corrected, Order_DNA_corrected,
           predator, decomposer, Treehole_specialist) %>% 
  count() %>% 
  print(n=Inf)

traits_2023_2024 %>% 
  group_by(Sp_ID, Sp_ID_DNAcorrected) %>% 
  count() %>%
  print(n=Inf)

DNA_ID_unique <- DNA_dat %>% 
  group_by(Sp_ID, Sp_ID_DNAcorrected, Species) %>%
  count() %>% 
  print(n=Inf)

## Check if Sp_ID match in community data and in trait data----------------------------
DNA_ID_unique %>% 
  left_join(traits_2023_2024 %>% 
              group_by(Sp_ID, Sp_ID_DNAcorrected, predator) %>%  count() %>% select(-n), 
            by = c("Sp_ID")) %>% 
  print(n=Inf)


