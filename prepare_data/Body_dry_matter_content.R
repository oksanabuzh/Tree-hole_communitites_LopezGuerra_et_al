# Purpose: This script creates a lookup table for dry matter content (DM) and correction factors for ethanol-preserved insects. 

#The table includes species identifiers, fresh and ethanol dry mass percentages, correction factors, 
#cuticle sclerotization descriptions, dry mass modifiers, and references.

# Because species-specific water content is not published for every tree-hole taxon, 
# percentage dry matter  is assigned by taxonomic family, and 
# cuticle sclerotization using standard aquatic macroinvertebrate conversion databases 
# (Dermott & Paterson, 1974; Mocq et al., 2024; ASLO Benthic Wet-to-Dry Conversion Dataset, 2024).


#  All our samples were stored in ethanol prior to weighing (NOT weighed fresh/frozen), 
# ethanol leaches lipids and dehydrates tissues, artificially inflating % DM 
# by roughly +3 to +8 percentage points unless corrected; 
# see Mährlein et al., 2016).

library(tibble)

dm_ethanol_lookup <- tribble(
  ~Sp_ID,               ~fresh_dm_pct, ~fresh_dm_min_pct, ~fresh_dm_max_pct, ~ethan_corrected_dm_pct, ~ethan_to_fresh_dm_factor, ~Cuticle_Sclerotization,                  ~DM_Modifiers,                                                          ~Reference,
  "Aedes_geniculatus",  16,            14,          19,          21,           1.22,                     "Weak (sclerotized head/siphon only)",    "High hemolymph dehydration; late-instar lipid leaching in ethanol",     "Mocq et al. (2024); Mahrlein et al. (2016)",
  "Anopheles_plumbeus", 16,            14,          19,          21,           1.22,                     "Weak (sclerotized head/tergal plates)",  "High hemolymph dehydration; overwintering lipid loss in ethanol",      "Mocq et al. (2024); Mahrlein et al. (2016)",
  "Cera6",              18,            15,          21,          23,           1.20,                     "Light-to-moderate (smooth cylindrical)", "Moderate tissue dehydration + lipid leaching",                         "Mahrlein et al. (2016)",
  "Chiro",              18,            15,          22,          23,           1.22,                     "Weak (sclerotized head capsule only)",   "Strong lipid/glycogen leaching in late instars preserved in ethanol",  "Dermott & Paterson (1974); Mahrlein et al. (2016)",
  "Clogmia_sp",         20,            17,          23,          25,           1.18,                     "Moderate (dorsal tergal plates)",        "Sclerotized plates resist shrinkage; setae trap ethanol/water film",  "Mahrlein et al. (2016)",
  "Dashylea_sp",        18,            15,          21,          23,           1.20,                     "Light-to-moderate (flexible cuticle)",   "Semi-aquatic cuticle; moderate lipid extraction in ethanol",           "Mahrlein et al. (2016)",
  "Dip_unk_7",          23,            20,          26,          28,           1.25,                     "Weak body / Strong head capsule",        "High fat-body lipids in weevil grub dissolve heavily in ethanol",      "Sohlstrom et al. (2018); Mahrlein et al. (2016)",
  "Ephemenoptera_sp",   22,            19,          25,          27,           1.15,                     "Moderate (sclerotized nota/terga/legs)", "Sclerotized chitin plates buffer mass loss; moderate lipid leaching", "Burgherr & Meyer (1997); Mahrlein et al. (2016)",
  "Faniidae",           21,            18,          24,          26,           1.20,                     "Moderate-to-strong (tough cuticle)",     "Tough maggot integument reduces dehydration; fat-body lipid leaching", "Sohlstrom et al. (2018); Mahrlein et al. (2016)",
  "Met_cavicola",       18,            15,          22,          23,           1.22,                     "Weak (sclerotized head capsule only)",   "High ethanol lipid extraction; instar-dependent dry mass bias",        "Dermott & Paterson (1974); Mahrlein et al. (2016)",
  "Myia_flor",          16,            13,          19,          22,           1.25,                     "Weak (very soft elastic cuticle)",       "Severe hemolymph dehydration + gut detritus load",                     "Mahrlein et al. (2016)",
  "P_serricornis",      27,            24,          30,          31,           1.10,                     "Strong (heavy sclerotized tergites)",    "Dense chitinous armor minimizes both ethanol dehydration and mass loss","Burgherr & Meyer (1997); Mahrlein et al. (2016)",
  "Phaonia_subventa",   21,            18,          24,          26,           1.20,                     "Moderate-to-strong (tough cuticle)",     "Predatory lipid/protein stores partially leached by ethanol",          "Sohlstrom et al. (2018); Mahrlein et al. (2016)",
  "Psy6",               20,            17,          23,          25,           1.18,                     "Moderate (dorsal tergal plates)",        "Dorsal sclerites stabilize shape; moderate ethanol lipid loss",        "Mahrlein et al. (2016)",
  "Unk_Dip1",           18,            15,          22,          23,           1.20,                     "Weak-to-moderate (generalized Diptera)", "Order-level ethanol dehydration and lipid-leaching average",           "Mahrlein et al. (2016)",
  "Atr",                19,            16,          22,          24,           1.18,                     "Moderate (tuberculate/setose cuticle)",  "Dorsoventrally flattened body with dorsal processes; moderate lipid loss", "Benke et al. (1999); Mahrlein et al. (2016)",
  "Sylvicola_sp",       17,            14,          20,          22,           1.23,                     "Weak (smooth, elongated cylindrical)",   "Soft saprophagous body; strong hemolymph dehydration and gut detritus", "Sohlstrom et al. (2018); Mahrlein et al. (2016)"
  )

write_csv(dm_ethanol_lookup, "data/literature_data/Body_dry_matter_content.csv")

ref_table <- tibble::tribble(
  ~Ref_Key,                    ~DOI,
  "Burgherr & Meyer (1997)",   "10.1127/archiv-hydrobiol/139/1997/101",
  "Dermott & Paterson (1974)", "10.1139/z74-165",
  "Mahrlein et al. (2016)",    "10.1007/s10750-015-2526-4",
  "Mocq et al. (2024)",        "10.1093/jisesa/ieae012",
  "Sohlstrom et al. (2018)",   "10.1002/ece3.4702"
)


ref_table