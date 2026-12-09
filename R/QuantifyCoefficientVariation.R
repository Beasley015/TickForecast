# Quantifying spatial variation in model coefficients
# For spatial out-of-sample model validation 
# E.M. Beasley
# Fall 2026

# Load packages and define global variables ----------------------
library(mclm)
library(tidyverse)

dat.dir <- "./Data"
out.dir <- "./out/MultiSite"

# Load raw data ---------------------
# Site coords
site.coords <- read_csv(file.path(dat.dir, "siteLatLon.csv"))

# Load model coefficients -------------------------
# Get file paths
all.files <- list.files(out.dir, recursive = T)

coef.files <- all.files[str_detect(all.files, "coefs_updated")]
# filter all pre-2018 files here

coefs <- tibble()

for(i in 1:length(coef.files)){
  raw <- read_csv(file.path(out.dir, coef.files[i])) %>%
    filter(str_detect(coef, "beta|gam"))
  # add start date
  # pivot wider by coefficient?
}

# Basic variance/covariance matrices ---------------------

# MMRR to evaluate associations with other variables ---------------

# Land cover coefficient(s) ---------------------