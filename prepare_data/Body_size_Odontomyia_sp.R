# Purpuse: Approximation of Total Dry Body Mass (mg) for Odontomyia annulata Larvae
# Specimen ID: DNA-confirmed Odontomyia annulata (Diptera: Stratiomyidae)
# Habitat: Water-filled tree hole (dendrotelma), Germany
# -----------------------------------------------------------------------------#

# 1. MORPHOMETRIC ASSUMPTION (BODY LENGTH)
# Species-specific larval dry mass is unavailable in published literature.
# Oliphant & Hyslop (2020) measured Odontomyia larvae across entire ontogeny
# from 5.2 to 18.7 mm (n = 71). Because O. annulata is a smaller European
# species (adults 7.5-10 mm) and tree holes (dendrotelmata) constrain maximum
# larval growth, a conservative late-instar length of 15 mm is assumed
# (if mixed instars are possible, midpoint across ontogeny is ~12.0 mm).
est_length_mm_max <- 15  # late-instar length
est_length_mm_min <- 5.2
est_length_mm_mid <- 12

# 2.ALLOMETRIC PARAMETERS ------------------------------------------------------

# GENUS-SPECIFIC ALLOMETRIC PARAMETERS (ODONTOMYIA)  ---------------------------
# Power function: DM = a * (Length ^ b), fitted via nonlinear least squares
# on frozen specimens across entire ontogeny (n = 71, R^2 = 0.87).
# Source: Oliphant & Hyslop (2020), Caribb. J. Sci. 50(2): 275-300;
#         compiled in Mocq et al. (2024), J. Insect Sci. 24(1): 10.
# b <- 2.625  # Allometric slope (SE = 0.223)
# Hovewer, the intercept (a) is not explicitly reported in in Mocq et al. (2024) and no access to Oliphant & Hyslop (2020) was awailable.
# When have access, replace `a` below with the exact intercept paired with b = 2.625 from Oliphant & Hyslop (2020)
# a <- 0.0042 

# ORDER-SPECIFIC ALLOMETRIC PARAMETERS   ---------------------------
# Major syntheses of aquatic insect length–mass regressions 
# (such as Benke et al. (1999), Johnston & Cunjak (1999), Mocq et al. (2024), 
# and the 2025 global aquatic insect digital database) confirm that 
# family-level parameters for Stratiomyidae are missing for roughly 65% of 
# aquatic insect families, with Diptera data heavily skewed toward Chironomidae and Simuliidae.
# Here we use order Diptera level  regression 
# (Meyer 1989 10.1127/archiv-hydrobiol/117/1989/191; Benke et al. 1999 https://doi.org/10.2307/146844), 
# accounting for the heavily sclerotized, 
# calcium carbonate (CaCO3)-encrusted cuticle characteristic of Stratiomyinae, 
# which yields higher total dry mass than soft-bodied dipterans of equal length.
a <- 0.0035  # Intercept - Scaling coefficient for robust, calcified aquatic Diptera larvae
b <- 2.69    # Allometric exponent

#3.  Calculate total dry body mass (mg)  -------------------------------------
dry_mass_mg_max <- a * (est_length_mm_max ^ b)
dry_mass_mg_max
#  4.697213 mg

dry_mass_mg_min <- a * (est_length_mm_min ^ b)
dry_mass_mg_min

dry_mass_mg_mid <- a * (est_length_mm_mid ^ b)
dry_mass_mg_mid

# 4. WET BODY MASS (mg)  -------------------------------------------------------
# General aquatic Diptera larvae average ~18-23% dry matter (DW:WM ratio ~0.18-0.23;
# e.g., Nolte 1990; Dermott & Paterson 1974). Because Stratiomyidae larvae possess a
# heavily calcified (CaCO3) cuticle, dry matter content is slightly higher (~25-30%).
# Applying a conservative DW:WM ratio of 0.25 (i.e., Wet Mass = Dry Mass * 4):
dw_wm_ratio <- 0.25
wet_mass_mg_max <- dry_mass_mg_max / dw_wm_ratio
wet_mass_mg_max
# 19.13 mg


wet_mass_mg_min <- dry_mass_mg_min / dw_wm_ratio
wet_mass_mg_min

wet_mass_mg_mid <- dry_mass_mg_mid / dw_wm_ratio
wet_mass_mg_mid


# 5. combine and save results ----------------
body_mass_estimates <- data.frame(
  Species_ID ="O_annulata",
  Morphosp = "Odontomyia annulata",
  wet_weight_mg = wet_mass_mg_mid,
  dry_weight_mg = dry_mass_mg_mid,
  dry_weight_mg_min = dry_mass_mg_min,
  dry_weight_mg_max = dry_mass_mg_max,
  length_mm = est_length_mm_mid,
  Resolution_wet_weight = "Literature",
  Resolution_dry_weight = "Literature",
  Resolution_length = "Literature")

body_mass_estimates %>% write_csv("data/literature_data/Literature_body_size_Odontomyia_sp.csv")
