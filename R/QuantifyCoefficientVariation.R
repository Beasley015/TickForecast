# Quantifying spatial variation in model coefficients
# For spatial out-of-sample model validation 
# E.M. Beasley
# Fall 2026

# Load packages and define global variables ----------------------
library(mclm)
library(tidyverse)
library(abind)
library(algatr)

dat.dir <- "./Data"
out.dir <- "./out/MultiSite"

iscap.sites <- str_remove(read_txt("./Data/ix_sites.txt"), "\\*")
ambly.sites <- str_remove(read_txt("./Data/am_sites.txt"), "\\*")

# Load raw data ---------------------
# Site coords
site.coords <- read_csv(file.path(dat.dir, "siteLatLon.csv"))

# % land cover
lc <- read_csv(file.path(dat.dir, "final_NLCD.csv")) %>%
  mutate(siteID = case_when(siteID %in% c("GREN","HNRY","TEA") ~ "CARY",
                            TRUE ~ siteID)) %>%
  select(-c(plotID, pct_dominant, lc_dominant)) %>%
  pivot_longer(cols = -siteID, names_to="lc_class", values_to="value") %>%
  group_by(siteID, lc_class) %>%
  summarise(value = mean(value)) %>%
  pivot_wider(names_from = lc_class, values_from = value) %>%
  suppressMessages()

# smammal data (neon only)
neon_smam <- read_csv("./Data/allSmallMammals.csv", show_col_types=F)

# Load model coefficients -------------------------
# Get file paths
all.files <- list.files(out.dir, recursive = T)

# Filter coefs and years
coef.files <- all.files[str_detect(all.files, "coefs_updated")]
coef.years <- year(as.Date(str_extract(coef.files, "[0-9]+-[0-9]+-[0-9]+"),
                           format = "%Y-%m-%d"))
coef.files <- coef.files[which(coef.years >= 2018)]

# Load coefs
coefs <- tibble()

for(i in 1:length(coef.files)){
  # Get start date and species
  start.date <- str_extract(coef.files[i], "[0-9]+-[0-9]+-[0-9]+")
  spec <- str_extract(coef.files[i], "[A-z]+_[A-z]+")
  
  # Load file and clean up
  raw <- read_csv(file.path(out.dir, coef.files[i])) %>%
    filter(str_detect(coef, "beta|gam")) %>%
    mutate(start_date = start.date, species = spec) %>%
    group_by(coef, siteID, start_date, species) %>%
    summarise(mean = mean(value)) %>%
    suppressMessages()
 
  # Append to df
  coefs <- bind_rows(coefs, raw)
}

# Basic variance/covariance matrices ---------------------
# Get coefs
coef.names <- unique(coefs$coef)
species <- unique(coefs$species)

# calculate cov matrices
for(i in 1:length(coef.names)){
  for(j in 1:length(species)){
    smol <- coefs %>%
      filter(coef==coef.names[i], species == species[j]) %>%
      select(-c(species,coef)) %>%
      pivot_wider(names_from=siteID, values_from = mean) %>%
      select(-start_date)
    
    coef.cov <- cov(smol)
    
    if(i == 1 & j == 1){
      cov.ar <- coef.cov
    } else {
      cov.ar <- abind(cov.ar, coef.cov, along = 3)
    }
  }
}

ar.names <- expand_grid(coef.names, species)
ar.names <- pull(unite(ar.names, col = "name", everything()))

dimnames(cov.ar)[[3]] <- ar.names

# MMRR to for geographic distance/land cover distance ---------------
# Coefficient distances
coef.summ <- coefs %>%
  group_by(siteID, species, coef) %>%
  summarise(mu = mean(mean))

ix.coef <- coef.summ %>%
  filter(species == "Ixodes_scapularis") %>%
  pivot_wider(names_from = coef, values_from = mu) %>%
  ungroup() %>%
  select(-species)

ambly.coef <- coef.summ %>%
  filter(species == "Amblyomma_americanum") %>%
  pivot_wider(names_from = coef, values_from = mu) %>%
  ungroup() %>%
  select(-species, siteID)

ix.dist <- dist(ix.coef)
am.dist <- dist(ambly.coef)

# Geographic distances
ix.coords <- site.coords[which(site.coords$siteID %in% iscap.sites),]
am.coords <- site.coords[which(site.coords$siteID %in% ambly.sites),]

ix.geo.dist <- dist(ix.coords)
am.geo.dist <- dist(am.coords)

# Land cover distances
ix.cover <- lc[which(lc$siteID %in% iscap.sites),]
ix.lc.dist <- dist(ix.cover)

am.cover <- lc[which(lc$siteID %in% ambly.sites),]
am.lc.dist <- dist(am.cover)

# MMRR including smammal distances (neon only) -----------------
ix.mmrr <- mmrr_run(Y = ix.dist, X = list(geo = ix.geo.dist, lc = ix.lc.dist))
am.mmrr <- mmrr_run(Y = am.dist, X = list(geo = am.geo.dist, lc = am.lc.dist))

# Land cover coefficient(s) ---------------------