# Purpose: Approximation of Body Mass (mg) for a Mixed-Species Morphospecies
# DNA-confirmed species:
# Lepiseodina tristis (Diptera: Psychodidae)
# Eupachygaster tarsalis (Diptera: Stratiomyidae)
# Habitat: Water-filled tree holes (dendrotelmata), Germany


# 1. MORPHOMETRIC ASSUMPTION (BODY LENGTH)
# Larval lengths are taken from standard European morphological keys and monographs:

# 1.1 Eupachygaster tarsalis (~6.0 mm; range 5.0–7.0 mm):
# from Rozkošný, R. (1983). A Biosystematic Study of the European Stratiomyidae (Diptera). Volume 2: Clitellariinae, Hermetiinae, Pachygasterinae and Bibliography. Dr. W. Junk Publishers, The Hague. (Reports full-grown larvae of E. tarsalis at 6.5–8.0 mm, with British field keys such as Stubbs & Drake, 2014 and the Dipterists Forum Pachygastrinae Guide noting mature larvae at ~6.0 mm; 5.0–7.0 mm represents a conservative mature range accounting for resource limits in small tree cavities).
est_length_eupachygaster_min <- 5.0
est_length_eupachygaster_max <- 7.0
est_length_eupachygaster_mid <- 6.0

# 1.2 Lepiseodina tristis [syn. Telmatoscopus tristis] (~6.5 mm; range 5.0–8.0 mm):
# from:
# Vaillant, F. (1971–1983). Psychodidae – Psychodinae. In: Lindner, E. (ed.), Die Fliegen der palaearktischen Region, Band III 1 (9d). E. Schweizerbart’sche Verlagsbuchhandlung, Stuttgart.
# AND from 
# Supplementary Tree-Hole Reference: Kitching, R. L. (2000). Food Webs and Container Habitats: The Natural History and Ecology of Phytotelmata. Cambridge University Press. 
# where late-instar dendrolimnobiont Psychodinae larvae in European tree holes typically reaching 5.0–8.0 mm
est_length_lepiseodina_min <- 5.0
est_length_lepiseodina_max <- 8.0
est_length_lepiseodina_mid <- 6.5

# 2.ALLOMETRIC PARAMETERS ------------------------------------------------------

# ORDER-SPECIFIC ALLOMETRIC PARAMETERS   ---------------------------
# Major syntheses of aquatic insect length–mass regressions 
# (such as Benke et al. (1999), Johnston & Cunjak (1999), Mocq et al. (2024), 
# and the 2025 global aquatic insect digital database) confirm that 
# family-level parameters are missing for roughly 65% of 
# aquatic insect families, with Diptera data heavily skewed toward Chironomidae and Simuliidae.
# Here we use order Diptera level  regression 
# (Meyer 1989 10.1127/archiv-hydrobiol/117/1989/191; Benke et al. 1999 https://doi.org/10.2307/146844)

# Lepiseodina tristis (Psychodidae)
# Scaling coefficient assumed for soft-bodied aquatic Diptera larvae:
a_lepiseodina <- 0.0025  
b_lepiseodina <- 2.69  

# Eupachygaster tarsalis (Stratiomyidae)
# Higher scaling coefficient assumed to account for the calcified cuticle
a_eupachygaster <- 0.0035  # Intercept - Scaling coefficient for soft, unmineralized body wall
b_eupachygaster <- 2.69  

# The two equations differ primarily in their scaling coefficient (\(a = 0.0025\) vs. \(a = 0.0035\)) to account for a major anatomical difference between the two fly families: 
# Stratiomyidae larvae (Odontomyia and Eupachygaster) have a heavy, calcium carbonate-encrusted cuticle,
# while Psychodidae larvae (Lepiseodina tristis) have a predominantly soft, unmineralized body wall.


# 3. DRY BODY MASS (mg) --------------------------------------------------------

# Lepiseodina tristis
dry_mass_lepiseodina_min <- a_lepiseodina * 
  est_length_lepiseodina_min^b_lepiseodina

dry_mass_lepiseodina_max <- a_lepiseodina * 
  est_length_lepiseodina_max^b_lepiseodina

dry_mass_lepiseodina_mid <- a_lepiseodina * 
  est_length_lepiseodina_mid^b_lepiseodina

# Eupachygaster tarsalis
dry_mass_eupachygaster_min <- a_eupachygaster * 
  est_length_eupachygaster_min^b_eupachygaster

dry_mass_eupachygaster_max <- a_eupachygaster * 
  est_length_eupachygaster_max^b_eupachygaster

dry_mass_eupachygaster_mid <- a_eupachygaster * 
  est_length_eupachygaster_mid^b_eupachygaster


# 4. WET BODY MASS (mg) --------------------------------------------------------

# Assumed dry-to-wet mass ratios:
# Psychodidae: 20% dry matter (soft-bodied larvae)
# Stratiomyidae: 25% dry matter (calcified cuticle)

dw_wm_ratio_lepiseodina <- 0.20
dw_wm_ratio_eupachygaster <- 0.25

# Lepiseodina tristis
wet_mass_lepiseodina_min <- dry_mass_lepiseodina_min / 
  dw_wm_ratio_lepiseodina

wet_mass_lepiseodina_max <- dry_mass_lepiseodina_max / 
  dw_wm_ratio_lepiseodina

wet_mass_lepiseodina_mid <- dry_mass_lepiseodina_mid / 
  dw_wm_ratio_lepiseodina

# Eupachygaster tarsalis
wet_mass_eupachygaster_min <- dry_mass_eupachygaster_min / 
  dw_wm_ratio_eupachygaster

wet_mass_eupachygaster_max <- dry_mass_eupachygaster_max / 
  dw_wm_ratio_eupachygaster

wet_mass_eupachygaster_mid <- dry_mass_eupachygaster_mid / 
  dw_wm_ratio_eupachygaster


# 5. MORPHOSPECIES-LEVEL BODY SIZE ESTIMATES ------------------------------------

# Species-specific relative abundances within the morphospecies
# are unknown. Therefore, both species are weighted equally.

# Mean body length
est_length_mm_mid <- mean(c(
  est_length_lepiseodina_mid,
  est_length_eupachygaster_mid))

# Mean individual dry body mass
dry_mass_mg_mid <- mean(c(
  dry_mass_lepiseodina_mid,
  dry_mass_eupachygaster_mid))

# Minimum estimated individual dry body mass across both species
dry_mass_mg_min <- min(c(
  dry_mass_lepiseodina_min,
  dry_mass_eupachygaster_min))

# Maximum estimated individual dry body mass across both species
dry_mass_mg_max <- max(c(
  dry_mass_lepiseodina_max,
  dry_mass_eupachygaster_max))

# Mean individual wet body mass
wet_mass_mg_mid <- mean(c(
  wet_mass_lepiseodina_mid,
  wet_mass_eupachygaster_mid))


# 6. COMBINE RESULTS INTO A DATA FRAME ------------------------------------------

body_mass_estimates <- data.frame(
  Species_ID = "L.tristis_E.tarsalis",
  wet_weight_mg = wet_mass_mg_mid,
  dry_weight_mg = dry_mass_mg_mid,
  dry_weight_mg_min = dry_mass_mg_min,
  dry_weight_mg_max = dry_mass_mg_max,
  length_mm = est_length_mm_mid,
  Resolution_wet_weight = "Literature",
  Resolution_dry_weight = "Literature",
  Resolution_length = "Literature")

body_mass_estimates %>% 
  write_csv(
    "data/literature_data/Literature_body_size_Lepiseodina_Eupachygaster.csv")
