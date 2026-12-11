## Hierarchical workflow script
## Based on previous work by Foster et al.
## Updated by E.M. Beasley, fall 2025
## 1 - setup
## 3 - state data intake
## 4 - weather data intake
## 5 - create informative priors
## 6 - get initial conditions
## 7 - forecast step
## 7a - mice
## 7b - ticks
## 8 - analysis step
## 9 - save

# =========================================== #
#       1 - setup ------------
# =========================================== #

library(mclm)
library(fitdistrplus)
library(tidyverse)
library(lubridate)
library(zoo)
library(nimble)
library(parallel)
library(abind)
library(doParallel)
library(foreach)
library(rstan)

options(dplyr.summarise.inform = FALSE)

dir.top <- getwd()
dir.out <- file.path(dir.top, "out")

# Define models to run
models <- c("MultiSite")

# iscap.sites <- str_remove(read_txt("./Data/ix_sites_single.txt"), "\\*")
# ambly.sites <- str_remove(read_txt("./Data/am_sites_single.txt"), "\\*")

# These are the real files, use them once Neo is done
# getting plot-level vars
iscap.sites <- str_remove(read_txt("./Data/ix_sites.txt"), "\\*")
ambly.sites <- str_remove(read_txt("./Data/am_sites.txt"), "\\*")

# Create all possible combos
iscap.jobs <- data.frame(site = iscap.sites, species = "Ixodes_scapularis")
ambly.jobs <- data.frame(site = ambly.sites, species = "Amblyomma_americanum")

jobs <- data.frame(species = c("Ixodes_scapularis", "Amblyomma_americanum"),
                   model = models)

job.num <- as.numeric(Sys.getenv("SGE_TASK_ID"))
if (is.na(job.num)) {
  job.num <- 2
}

species.job <- jobs$species[job.num] %>%
  str_replace(., " ", "_")
model.job <- jobs$model[job.num]

if(species.job=="Ixodes_scapularis"){
  sites <- iscap.sites
  } else{
    sites <- ambly.sites
  }
sites <- sites[sites != "DELA"]

# n.slots <- Sys.getenv("NSLOTS") %>% as.numeric() #Cluster var # of cores
production <- TRUE
n.iter <- 50000
# Nmc <- 2000
horizon <- 365
update <- T
phase2.iter <- 10000

# =========================================== #
#       tick data intake ----------------
# =========================================== #
source("./DataProcessing/functions_hierarchical.R")

# Get tick data based on site
neon.data <- neon_tick_data(species.job) %>% 
  mutate(siteID = case_when(siteID %in% c("GREN", "HNRY", "TEA") ~ "CARY",
                            TRUE ~ siteID)) %>%
  suppressMessages()
# function now retrieves cary sites as well as NEON

# Filter tick data based on job requirements
neon.job <- neon.data %>%
  filter(siteID %in% sites) %>%
	filter(time >= "2016-01-01" & time < "2026-01-01") %>%
	arrange(time)

# Extract sampling dates and number of samples
drag.dates <- as.Date(neon.job$time, format="%Y-%m-%d") %>% unique()
start.date <- first(drag.dates)
n.drags <- length(drag.dates)

# =========================================== #
#       get initial conditions ----------
# =========================================== #

df.latent <- read_csv(file.path("./Data", "dormantNymphTimeSeries.csv"),
                      show_col_types = F)
month.get <- if_else(month(start.date) < 5, 4, month(start.date))
data.latent <- df.latent %>%
	mutate(model = gsub("DormantNymph", "", model)) %>%
  mutate(model = case_when(model == "WithWeatherAndMiceGlobal" ~ 
                             "MultiSite",
                           TRUE ~ model)) %>%
	filter(
		model == model.job,
		type == "latent",
		statistic == "conf_50",
		month(DATE) == month.get
	) %>%
	group_by(lifeStage) %>%
  summarise(mu = mean(value), prec = 1 / var(value)) %>%
  pivot_wider(names_from = lifeStage, values_from = c(mu, prec))

IC <- tibble(
	mu = c(
		pull(data.latent, mu_larvae),
		pull(data.latent, mu_dormant),
		pull(data.latent, mu_nymphs),
		pull(data.latent, mu_adults)
	),
	prec = c(
		pull(data.latent, prec_larvae),
		pull(data.latent, prec_dormant),
		pull(data.latent, prec_nymphs),
		pull(data.latent, prec_adults)
	)
) %>%
	as.matrix()

IC <- array(IC, dim = c(nrow(IC), ncol(IC), length(sites)))

# =========================================== #
#       mouse data intake ---------------
# =========================================== #

source("./DataProcessing/capture_matrix_hierarchical.R")

if("CARY" %in% sites){
  smam.cary <- read_csv("./Data/cary_mouse_formatted.csv",
                   show_col_types=F) %>%
    rename(MNA = n_trapped)
  
  mice.obs <- ymd(smam.cary$collectDate)
  cary.mna <- smam.cary$MNA
  names(cary.mna) <- smam.cary$collectDate
}

# Read in NEON smam data
smam <- read_csv("./Data/allSmallMammals.csv", show_col_types=F)
  
ch.ls <- capture_matrix(smam, sites=sites)

ch <- ch.ls$ch %>%
  mutate_at(.vars = vars(-siteID), ~case_when(. %in% 1:3 ~ 1,
                                              TRUE ~ 0)) %>%
  mutate(ncaps = rowSums(.[2:ncol(.)])) %>%
  filter(ncaps > 0) %>%
  dplyr::select(-ncaps) %>%
  arrange(siteID)

# mna: NEON
ks <- known_states(ch)
mna <- ks %>%
  group_by(siteID) %>%
  summarise(across(.cols = everything(), sum)) %>%
  pivot_longer(cols = -siteID, names_to = "collectDate", values_to = "MNA") %>%
  mutate(collectDate = as.Date(collectDate, format = "%Y-%m-%d")) %>%
  filter(year(collectDate) >= 2015)

if("CARY" %in% sites){
  # Add Cary mna
  smam_cary <- data.frame(siteID = "CARY", collectDate=names(cary.mna),
                          MNA = cary.mna) 

  mna.full <- smam_cary %>%
    mutate(collectDate = as.Date(collectDate, format = "%Y-%m-%d")) %>%
    full_join(mna, by = c("siteID", "collectDate", "MNA")) %>%
    filter(collectDate >= ymd("2015-01-01")) %>%
    arrange(collectDate) %>%
    pivot_wider(id_cols = siteID, names_from = collectDate, values_from = MNA,
                values_fn = sum) %>%
    filter(siteID %in% sites) %>%
    mutate(pmap_df(., ~ na.locf(c(...)[-1]))) %>%
    mutate(across(-siteID, .fns = as.numeric)) %>%
    arrange(siteID)
  
} else {
  mna.full <- mna %>%
    filter(collectDate >= ymd("2015-01-01")) %>%
    arrange(collectDate) %>%
    pivot_wider(id_cols = siteID, names_from = collectDate, values_from = MNA,
                values_fn = sum) %>%
    filter(siteID %in% sites) %>%
    mutate(pmap_df(., ~ na.locf(c(...)[-1]))) %>%
    mutate(across(-siteID, .fns = as.numeric)) %>%
    arrange(siteID)
}

mice.obs <- ymd(colnames(mna.full)[-1]) # unique sampling days: mice

# every day in mouse sequence
mice.seq <- seq.Date(mice.obs[1], mice.obs[length(mice.obs)], by = 1)

mna.all.days <- matrix(NA, ncol = length(mice.seq), nrow = nrow(mna.full))
mna.count <- 1
for (i in seq_along(mice.seq)) {
	if (mice.seq[i] %in% mice.obs) {
		mna.all.days[,i] <- pull(mna.full, colnames(mna.full)[mna.count+1])
		mna.count <- mna.count + 1
	} else {
		mna.all.days[,i] <- pull(mna.full, colnames(mna.full)[mna.count+1])
	}
}

# historical mna
mna.hist <- mna_jags("Green Control", return.mean = TRUE)

# center and scale
mna.scaled <- as.data.frame((mna.all.days-mna.hist$mean)/mna.hist$sd)
colnames(mna.scaled) <- mice.seq

mna.scaled <- mna.scaled %>%
  mutate(siteID = mna.full$siteID) %>%
  pivot_longer(cols=-siteID, names_to="Date", values_to = "mna_scaled")

# =========================================== #
#       daymet intake and correction -------------
# =========================================== #
source("./DataProcessing/daymet_downscale_hierarchical.R")

cgdd <- daymet_cumGDD(sites=sites) %>%
  ungroup() %>%
  dplyr::select(-year) %>%
  group_by(Date, plotID) %>%
  summarise(cumGDD = mean(cumGDD)) %>%
  suppressMessages()

maxTemp <- daymet_temp(sites=sites, minimum = FALSE) %>%
  ungroup() %>%
  dplyr::select(Date, siteID, maxTempCorrect) %>%
  mutate(Date = as.Date(Date, format = "%Y-%m-%d")) %>%
  suppressMessages()

rh <- daymet_rh(sites) %>%
  dplyr::select(Date, maxRHCorrect, minRHCorrect, siteID) %>%
  group_by(Date, siteID) %>%
  summarise(maxRHCorrect=mean(maxRHCorrect), minRHCorrect=mean(minRHCorrect)) %>%
  suppressMessages()

precip <- daymet_precip(sites) %>%
  dplyr::select(Date, precipitation, siteID) %>%
  group_by(Date, siteID) %>%
  summarise(precipitation=mean(precipitation)) %>%
  suppressMessages()
 
# Combine all met variables
join1 <- left_join(maxTemp, rh, by = c("Date", "siteID"))
join2 <- left_join(join1, precip, by = c("Date", "siteID"))
 
# Scale met data based on historical means
hist.means <- scale_met_forecast()
  
df.daymet <- join2 %>%
  mutate(
    maxTempScale = (maxTempCorrect - hist.means$means["MAX_TEMP"]) /
        hist.means$sds["MAX_TEMP"],
    maxRHScale = (maxRHCorrect - hist.means$means["MAX_RH"]) /
        hist.means$sds["MAX_RH"],
    minRHScale = (minRHCorrect - hist.means$means["MIN_RH"]) /
        hist.means$sds["MIN_RH"],
    precipScale = (precipitation - hist.means$means["TOT_PREC"]) /
        hist.means$sds["TOT_PREC"]
  ) %>%
  ungroup() %>%
  dplyr::select(Date, siteID, contains("Scale")) %>%
  filter(Date >= "2016-01-01" & Date < "2026-01-01")

# =========================================== #
#   Remotely-sensed data intake -------------------
# =========================================== #

# Site-level cov: edge effects
# edge <- read_csv("./Data/fragstats.csv") %>%
#   mutate(siteID = case_when(siteID %in% c("GREN","HNRY","TEA") ~ "CARY",
#                             TRUE ~ siteID)) %>%
#   filter(siteID == site.job) %>%
#   pull(edge_m_per_ha) %>%
#   suppressMessages()

# Plot-level cov: land cover ---------------
plt_cover <- read_csv("./Data/final_NLCD.csv") %>%
  mutate(siteID = case_when(siteID %in% c("GREN","HNRY","TEA") ~ "CARY",
                            TRUE ~ siteID)) %>%
  filter(siteID %in% sites) %>%
  select(plotID, lc_dominant) %>%
  mutate(lc_dominant = str_remove(lc_dominant, pattern = "_pct")) %>%
  arrange(lc_dominant) %>%
  suppressMessages()

# Plot-level cov: EVI
evi2 <- read_csv("./Data/final_EVI2.csv") %>%
  mutate(siteID = case_when(siteID %in% c("GREN","HNRY","TEA") ~ "CARY",
                            TRUE ~ siteID)) %>%
  filter(siteID %in% sites) %>%
  select(plotID, date, evi2_mean) %>%
  suppressMessages()

# =========================================== #
#       get informative priors -------------------
# =========================================== #
df.params <- read_csv(file.path("./Data/dormantNymphParams.csv"),
                      show_col_types = F)

params.stats <- df.params %>%
  mutate(model = case_when(model == "WithWeatherAndMiceGlobal" ~
                             "MultiSite",
                           TRUE ~ model)) %>%
	filter(model == model.job) %>%
	dplyr::select(parameter, value) %>%
	group_by(parameter) %>%
	summarise(mu = mean(value), tau = 1 / var(value))

get_prior <- function(name) {
	pr <- numeric(2)
	xx <- params.stats %>%
		filter(parameter == name)
	
	if(str_detect(name, "prec")==T){
	  pr[1] <- xx %>% pull(alpha)
	  pr[2] <- xx %>% pull(beta)
	} else{
	  pr[1] <- xx %>% pull(mu)
	  pr[2] <- xx %>% pull(tau)
	  pr
	}
}

# Get informative priors for model parameters
# All site priors drawn from dist with the below parameters
phi.l <- get_prior("phi.l.mu")
phi.n <- get_prior("phi.n.mu")
phi.a <- get_prior("phi.a.mu")

theta.l2n <- get_prior("theta.ln")
theta.n2a <- get_prior("theta.na")

repro <- get_prior("repro.mu")
repro.mu <- repro[1] # goes to reproduction portion of transition matrix

n.beta <- params.stats %>%
	filter(grepl("beta", parameter)) %>%
	nrow()

get_beta <- function(model.job) {
	pr.beta <- matrix(NA, n.beta, 2)
	n.beta <- params.stats %>%
		filter(grepl("beta", parameter)) %>%
		nrow()

	pr.beta <- matrix(NA, n.beta, 2)
	for (i in seq_len(n.beta)) {
		if (model.job == "WithMNAMice") {
			node <- paste0("beta.m[", i, "]")
		} else {
			node <- paste0("beta[", i, "]")
		}
		pr.beta[i, ] <- get_prior(node)
	}
	return(pr.beta)
}

pr.beta <- get_beta(model.job)

# Convert to correct dimensions
phi.l <- matrix(rep(phi.l, length(sites)), ncol = 2, byrow = T)
phi.n <- matrix(rep(phi.n, length(sites)), ncol = 2, byrow = T)
phi.a <- matrix(rep(phi.a, length(sites)), ncol = 2, byrow = T)

theta.l2n <- matrix(rep(theta.l2n, length(sites)), ncol = 2, byrow = T)
theta.n2a <- matrix(rep(theta.n2a, length(sites)), ncol = 2, byrow = T)

repro.mu <- rep(repro[1], length(sites))

pr.beta <- array(rep(pr.beta, length(sites)), dim = c(n.beta, 2, length(sites)))

# function to approximate moment the inverse gamma
inv_gamma_mm <- function(x) {
	mu <- mean(x)
	v <- var(x)
	alpha <- (mu^2 / v) + 2
	beta <- mu * ((mu^2 / v) + 1)
	return(c("alpha" = alpha, "beta" = beta))
}

# get invgamma parameters
pr.sig <- df.params %>%
  mutate(model = case_when(model == "Weather" ~ "Weather_hierarchicalFull",
                           model == "WithWeatherAndMiceGlobal" ~
                             "MultiSite",
                           TRUE ~ model)) %>%
	filter(model == model.job, grepl("sig", parameter)) %>%
	dplyr::select(parameter, value) %>%
	group_by(parameter) %>%
	summarise(alpha = inv_gamma_mm(value)[1], beta = inv_gamma_mm(value)[2]) %>%
  select(-parameter)

pr.sig <- replicate(length(sites), as.matrix(pr.sig))

# iterate ====================================================================

# Make sure start is on the first time step
t = 1

# Define directories
dir.base <- file.path(
  dir.out,
  model.job,
  species.job
)

dir.save <- file.path(dir.base)

# Model assimilates 1 month of data at a time 
weekly <- logical(length = length(drag.dates))
weekly[1] <- T

for(n in 2:n.drags){
  weekly[n] <- ifelse(month(drag.dates[n])==month(drag.dates[n-1]), F, T)
}

start.dates <- drag.dates[weekly]
start.drags <- length(start.dates)

# Pick up where you left off if an update
if(update == T){
  comp.dates <- list.dirs(path=dir.save)[-1]
  comp.dates <- str_extract(comp.dates, pattern = "\\d+-\\d+-\\d+")
  
  comp.dates <- comp.dates[which(comp.dates %in% start.dates)]
  
  t <- t+length(comp.dates)
}

for (t in t:start.drags) { 
	fx.start.date <- start.dates[t]
	message("---------------------------------------------------")
	mm <- paste(fx.start.date, " (", round(t / start.drags * 100, 2), "%)")
	message(mm)
	
	dir.base <- file.path(
	  dir.out,
	  model.job,
	  gsub(" ", "", species.job)
	)
	dir.save <- file.path(dir.base)

	# initialize nimble lists
	constants <- data <- list()

	# Setup ---------------
	if (t == 1) {
		fx.sequence <- seq.Date(fx.start.date, by = 1, length.out = horizon)
		
		n.days <- horizon
		y <- array(NA, dim = c(4, horizon, length(sites)))
		
		# uninformative plot-level priors (zero inflation/phenology)
		pr.gam4 <- array(cbind(rep(0,3), rep(1,3)), dim = c(3,2,length(sites)))
	
		gam3.mu <- array(0, dim = c(3, length(unique(plt_cover$lc_dominant)), 
		                            length(sites)))
		gam3.tau <- array(1, dim = c(3, length(unique(plt_cover$lc_dominant)), 
		                             length(sites)))
	
		} else {
		  horizon <- ifelse(as.numeric(last(start.dates) - fx.start.date) >= 365,
		                    365,
		                    as.numeric(last(start.dates) - fx.start.date))

			# read last forecast parameters and state
			readDest <- file.path(
				dir.base,
				start.dates[t - 1]
			)

			last.params <- read_csv(file.path(readDest, "coefs_updated.csv")) %>%
				suppressMessages()
			
			# get parameter posterior summary
			params.stats <- last.params %>%
			  rename("parameter" = "coef") %>%
				group_by(parameter, siteID) %>%
				summarise(mu = mean(value,na.rm=T), tau = 1 / var(value,na.rm = ))

			# Priors for transitions (priors are constant across sites)
		  phi.l <- filter(params.stats, parameter == "phi.l.mu") %>%
		    ungroup() %>%
		    select(mu, tau) %>%
		    as.matrix()
			
		  phi.n <- filter(params.stats, parameter == "phi.n.mu") %>%
			  ungroup() %>%
			  select(mu, tau) %>%
			  as.matrix()
			
		  phi.a <- filter(params.stats, parameter == "phi.a.mu") %>%
			  ungroup() %>%
			  select(mu, tau) %>%
			  as.matrix()
			
			theta.l2n <- filter(params.stats, parameter == "theta.ln") %>%
			  ungroup() %>%
			  select(mu, tau) %>%
			  as.matrix()
			
			theta.n2a <- filter(params.stats, parameter == "theta.na") %>%
			  ungroup() %>%
			  select(mu, tau) %>%
			  as.matrix()

			# Priors for betas 
			betas <- params.stats %>%
			  filter(str_detect(parameter, "beta")) %>%
			  ungroup() %>%
				suppressMessages()
			
			b.names <- logical()
			for(i in 1:n.beta){b.names[i] <- paste("beta", i, sep = "")}
			
			betas <- ungroup (betas) %>%
			  arrange(factor(parameter, levels = b.names)) %>%
			  select(-parameter)
			
			pr.beta <- abind(split(betas, ~siteID), along = 3)[,-1,]
			class(pr.beta) <- "numeric"
		
			# Gammas	
			gam3.vals <- read_csv(file=file.path(readDest, "parameterSamples.csv")) %>%
			  filter(str_detect(node, "gam3")) %>%
			  mutate(lifeStage = str_extract(node, "\\[([1-9])", group = 1),
			         cover.class = str_extract(node, ", ([1-9])]", group = 1),
			         node = str_extract(node, "gam3")) %>%
			  select(-node) %>%
			  group_by(siteID, lifeStage, cover.class) %>%
			  suppressMessages()
			
			gam3.mu <- gam3.vals %>%
			  summarise(mu = mean(value)) %>%
			  pivot_wider(names_from = cover.class, values_from = mu)
			gam3.mu <- abind(split(gam3.mu, ~siteID), along = 3)[,-c(1:2),]
			class(gam3.mu) <- "numeric"
			
			gam3.tau <- gam3.vals %>%
			  summarise(tau = 1/var(value)) %>%
			  pivot_wider(names_from = cover.class, values_from = tau)
			gam3.tau <- abind(split(gam3.tau, ~siteID), along = 3)[,-c(1:2),]
			class(gam3.tau) <- "numeric"
			gam3.tau[is.infinite(gam3.tau)] <- 0
			
			gam4.vals <- last.params %>%
			  filter(str_detect(coef, "gam4")) %>%
			  group_by(coef, siteID) %>%
			  summarise(mu = mean(value), tau = 1/var(value))
			
			pr.gam4 <- abind(split(gam4.vals, ~siteID), along=3)[,-c(1:2),]
			class(pr.gam4) <- "numeric"
			
			# expected reproduction
			repro.mu <-read_csv(file.path(readDest, "parameterSamples.csv")) %>%
			  filter(str_detect(node, "repro")) %>%
			  group_by(siteID) %>%
			  summarise(repro = mean(value)) %>%
			  pull(repro) %>%
			  suppressMessages()
			  
			# get invgamma parameters
			sig.last <- read_csv(file.path(readDest, "parameterSamples.csv")) %>%
			  filter(str_detect(node, "sig")) %>%
			  rename("parameter"="node") %>%
				suppressMessages()
				
			pr.sig <- sig.last %>%
				group_by(parameter, siteID) %>%
				summarise(
					alpha = inv_gamma_mm(value)[1],
					beta = inv_gamma_mm(value)[2]
				)
			
			pr.sig <- abind(split(pr.sig, ~siteID),along=3)[,-c(1:2),]
			class(pr.sig) <- "numeric"

			# Initial conditions
			last.fx <- read_csv(file.path(readDest, "stateSamples.csv")) %>%
				suppressMessages()

			tick.stats <- last.fx %>%
			  filter(time == fx.start.date) %>%
			  group_by(lifeStage, time, siteID) %>%
			  summarise(mu = mean(value,na.rm=T), tau = 1 / var(value,na.rm=T))

			IC <- array(NA, dim = c(4, 2, length(sites)))
			
			for(i in 1:length(sites)){
			  IC[1, 1, i] <- tick.stats %>% 
			    filter(lifeStage == "Larva" & siteID==sites[i]) %>% 
			    pull(mu)
			  
			  IC[1, 2, i] <- tick.stats %>% 
			    filter(lifeStage == "Larva" & siteID==sites[i]) %>% 
			    pull(tau)
			
			  IC[2, 1, i] <- tick.stats %>% 
			    filter(lifeStage == "Dormant"& siteID==sites[i]) %>% 
			    pull(mu)
			
			  IC[2, 2, i] <- tick.stats %>% 
			    filter(lifeStage == "Dormant" & siteID==sites[i]) %>% 
			    pull(tau)
			
			  IC[3, 1, i] <- tick.stats %>% 
			    filter(lifeStage == "Nymph" & siteID==sites[i]) %>% 
			    pull(mu)
			
			  IC[3, 2, i] <- tick.stats %>% 
			    filter(lifeStage == "Nymph" & siteID==sites[i]) %>% 
			    pull(tau)
			
			  IC[4, 1, i] <- tick.stats %>% 
			    filter(lifeStage == "Adult" & siteID==sites[i]) %>% 
			    pull(mu)
			
			  IC[4, 2, i] <- tick.stats %>% 
			    filter(lifeStage == "Adult" & siteID==sites[i]) %>% 
			    pull(tau)
			}
			
			# Add uninformative ICs if none available
			IC[is.infinite(IC)] <- 0
			IC[is.na(IC)] <- 0

			fx.sequence <- seq.Date(fx.start.date, by = 1, length.out = horizon)
			n.days <- length(fx.sequence)
		}

	# Filter dates that don't have corresponding drags
	daymet.sub <- df.daymet %>%
		filter(Date %in% fx.sequence)
			
	# Create day x site matrices for each variable
	data$maxtemp <- daymet.sub %>% 
		dplyr::select(Date, siteID, maxTempScale) %>%
		pivot_wider(names_from= siteID, values_from = maxTempScale,
		              values_fill=NA, values_fn = mean) %>%
		dplyr::select(-Date) %>%
		as.matrix()
			
	data$maxrh <- daymet.sub %>%
		dplyr::select(Date, siteID, maxRHScale) %>%
		pivot_wider(names_from=siteID, values_from=maxRHScale,
			           values_fill=NA, values_fn = mean) %>%
		dplyr::select(-Date) %>%
		as.matrix()
			
	data$minrh <- daymet.sub %>% 
    dplyr::select(Date, siteID, minRHScale) %>%
	  pivot_wider(names_from=siteID, values_from=minRHScale,
	               values_fill=NA, values_fn = mean) %>%
		dplyr::select(-Date) %>%
		as.matrix()
			
	data$precip <- daymet.sub %>% 
		dplyr::select(Date, siteID, precipScale) %>%
		pivot_wider(names_from=siteID, values_from=precipScale,
			            values_fill=NA, values_fn = mean) %>%
		dplyr::select(-Date) %>%
		as.matrix()
    
	# Get observational data
	obs.dates <- fx.sequence[month(fx.sequence)==month(fx.start.date) &
	                           year(fx.sequence)==year(fx.start.date)]

	obs <- neon.job %>%
	  filter(time %in% obs.dates) %>%
	  mutate(index = match(time, obs.dates))
	
	# Get number of plots per site
	plots <- neon.job %>%
	  dplyr::select(siteID, plotID) %>%
	  arrange(siteID, plotID) %>%
	  filter(siteID %in% sites) %>%
	  distinct() 
	
	# ID and number of plots
	plot.names <- unique(plots$plotID)
	
  n.plots <- plots %>%
	  group_by(siteID) %>%
	  distinct() %>%
	  summarise(nplot=n()) %>%
	  pull(nplot)

	# Set up observation matrices
	y <- array(NA, dim = c(4, horizon, max(n.plots), length(sites)))
	area <- array(NA, dim = c(horizon, max(n.plots), length(sites)))
	
	for(site in 1:length(sites)){
	  # Filter observations from site
	  obs.site <- obs %>%
	    filter(siteID == sites[site])

	  if(nrow(obs.site) != 0){  
	    # Get all possible plots
	    plt.t <- plots %>%
	      filter(siteID == sites[site])
	    
		  for (p in 1:length(plt.t$plotID)) {
			  obs.plot <- obs.site %>% 
			    filter(plotID == plt.t$plotID[p])
			
			  if(nrow(obs.plot != 0)){
			    y[1, obs.plot$index, p, site] <- obs.plot %>% pull(Larva)
			    y[3, obs.plot$index, p, site] <- obs.plot %>% pull(Nymph)
			    y[4, obs.plot$index, p, site] <- obs.plot %>% pull(Adult)
			    area[obs.plot$index, p, site] <- obs.plot %>% pull(totalSampledArea)
			    
			    if(sites[site]=="CARY"){
			      area[obs.plot$index,p,site] <- 450
			    }
			  }
		  }
	  }
	}

	# finalize data
	data$y <- y
	data$area <- area
	data$IC <- IC
	data$pr.phi.l <- phi.l
	data$pr.phi.n <- phi.n
	data$pr.phi.a <- phi.a
	data$pr.theta.l2n <- theta.l2n
	data$pr.theta.n2a <- theta.n2a
	data$repro.mu <- repro.mu
	data$pr.beta <- pr.beta
	data$gam3.mu <- gam3.mu
	data$gam3.tau <- gam3.tau
	data$pr.gam4 <- pr.gam4
	data$pr.sig <- pr.sig 
	
	# Cumulative degree days 
	data$gdd <- cgdd %>%
	  ungroup() %>%
	  filter(Date %in% ymd(fx.sequence),
	         plotID %in% unique(plots$plotID)) %>%
	  mutate(siteID = str_extract(plotID, "[A-Z]+")) %>%
	  mutate(siteID = case_when(siteID %in% c("GREN","HNRY","TEA")~"CARY",
	                            TRUE~siteID)) %>%
	  group_by(Date, siteID) %>%
	  summarise(cumGDD = mean(cumGDD)) %>%
	  pivot_wider(names_from=siteID, values_from=cumGDD, values_fn=mean) %>%
	  ungroup() %>%
	  select(-Date) %>%
	  as.matrix()
	
	# Mice
	data$mice <- mna.scaled %>%
	  filter(Date %in% fx.sequence) %>%
	  pivot_wider(names_from=siteID, values_from=mna_scaled) %>%
	  dplyr::select(-Date) %>%
	  relocate(all_of(sites)) %>%
	  as.matrix() %>%
	  suppressMessages()
	
	# land cover 
	land.classes <- unique(plt_cover$lc_dominant)
	current.classes <- plt_cover %>%
	  mutate(siteID = str_extract(plotID, "[A-Z]+")) %>%
	  mutate(siteID = case_when(siteID %in% c("GREN", "HNRY", "TEA")~"CARY",
	                            TRUE~siteID)) %>%
	  arrange(siteID,plotID) %>%
	  pivot_wider(names_from=siteID, values_from = lc_dominant,
	              values_fill=NA) %>%
	  select(-plotID) 
	
	current.classes <- apply(current.classes, 2, 
	                         function(x) x <- c(x[!is.na(x)], x[is.na(x)]))
	rowna <- apply(current.classes, 1, function(x) sum(is.na(x)))
	rowna <- which(rowna == ncol(current.classes))
	current.classes <- current.classes[-rowna,]
	
	current.classes <- apply(current.classes, 2, match, land.classes)
	current.classes <- apply(current.classes, 2, 
	      function(x) as.numeric(factor(x, exclude = NA, levels=unique(x))))
	
	data$lc.class <- current.classes
	
	# evi 
	evi <- evi2 %>%
	  filter(date %in% fx.sequence, plotID %in% plots$plotID) %>%
	  arrange(plotID) %>%
	  mutate(siteID = str_extract(plotID, "[A-Z]+")) %>%
	  mutate(siteID = case_when(siteID %in% c("GREN","HNRY","TEA")~"CARY",
	                            TRUE ~ siteID)) %>%
	  pivot_wider(names_from = plotID, values_from = evi2_mean) 
	  
	evi.list <- split(evi, ~siteID)
	evi.list <- lapply(evi.list, 
	                     function(x) x <- x[,-which(unname(colSums(is.na(x))==nrow(x)))])
	evi.list <- lapply(evi.list, 
	                     function(x) x <- as.matrix(select(x, -c(date, siteID))))
	for(i in 1:length(evi.list)){
	  if(ncol(evi.list[[i]])<max(n.plots)){
	    new.cols <- matrix(NA, nrow = nrow(evi.list[[i]]), 
	                       ncol=max(n.plots-ncol(evi.list[[i]])))
	    evi.list[[i]] <- cbind(evi.list[[i]], new.cols)
	  }
	}
	  
	evi.ar <- do.call(abind, c(evi.list, along = 3))
	data$evi2 <- evi.ar

	if (nrow(data$mice) < length(fx.sequence)) {
	  horizon <- min(nrow(data$gdd), nrow(data$mice))
	  data$y <- y[, 1:horizon, ,]
	}

	if(year(fx.start.date) == max(year(neon.job$time))) {
	  # Make sure horizon does not go past empirical data
	  horizon <- nrow(data$cgdd)
	  data$y <- as.array(y[, 1:horizon, ,])
	}

	# finalize constants
	constants$n.beta <- n.beta
	constants$horizon <- horizon
	constants$ns <- 4
	
	# Initialize area
	area.init <- area
	nai <- which(is.na(area))	
	area.init[nai] <- 160
	area.init[-nai] <- NA
	if("CARY" %in% sites){
	  area.init[,,2] <- 450
	}
		
	# PP-RB Phase I --------------------------------
	source("./R/nimble_forecast_multisite.R")
	source("./R/run_transfer_nimble_multisite.R")
	
	# Create matrix with all chains to run
	iter.mat <- expand.grid(sites, 1:3) %>%
	  rename(site = Var1, chain = Var2)
	
	# Set up parallel processing
	cores <- parallel::detectCores()/2
	
	cluster <- parallel::makeCluster(cores, type = "PSOCK")
	
	doParallel::registerDoParallel(cl = cluster)
	
	# Export packages and data
	export.vec <- c(
	  "constants",
	  "data",
	  "n.iter",
	  "if_else_nimble",
	  "dZIP",
	  "rZIP"
	)
	
	clusterExport(cl=cluster, export.vec, envir = environment())
	
	all.chains <- foreach(rep = 1:nrow(iter.mat), .combine='c') %dopar% {
	  # sample on each cluster
	  library(nimble)
	  library(coda)
	  
	  # Extract constants per site
	  site <- which(iter.mat$site[rep] == sites)
	  
	  constant <- constants
	  constant$n.plots <- n.plots[site]
	  constant$n.lc <- sum(!is.na(unique(data$lc.class[,site])))
	  
	  dat <- list()
	  
	  # Extract data per site
	  for(d in 1:length(data)){
	    if(is.null(dim(data[[d]]))){
	      if(length(data[[d]])==length(sites)){
	        dat[[d]] <- data[[d]][site]
	      } else {
	        dat[[d]] <- data[[d]]
	      }
	    } else if(length(dim(data[[d]]))==2){
	      if(nrow(data[[d]]) == length(sites)){
	        dat[[d]] <- data[[d]][site,]
	      } else{
	        dat[[d]] <- data[[d]][,site]
	      }
	    } else if(length(dim(data[[d]]))==3){
	      dat[[d]] <- data[[d]][,,site]
	    } else if(length(dim(data[[d]]))==4){
	      dat[[d]] <- data[[d]][,,,site]
	    } 
	  }
	  names(dat) <- names(data)
	  dat$lc.class <- dat$lc.class[!is.na(dat$lc.class)]
	  dat$area <- dat$area[,1:constant$n.plots]
	  dat$y <- dat$y[,,1:constant$n.plots]
	  
	  # Initial values to send to nimble
	  inits <- function() {
	    list(
	     area = matrix(ifelse(iter.mat$site[rep]=="CARY",450,160),nrow=constant$horizon,
	                   ncol=constant$n.plots),
       phi.l.mu = rnorm(1, dat$pr.phi.l[1], 1 / sqrt(dat$pr.phi.l[2])),
       phi.n.mu = rnorm(1, dat$pr.phi.n[1], 1 / sqrt(dat$pr.phi.n[2])),
       phi.a.mu = rnorm(1, dat$pr.phi.a[1], 1 / sqrt(dat$pr.phi.a[2])),
       theta.ln = rnorm(1, dat$pr.theta.l2n[1], 1 / sqrt(dat$pr.theta.l2n[2])),
       theta.na = rnorm(1, dat$pr.theta.n2a[1], 1 / sqrt(dat$pr.theta.n2a[2])),
       beta = rnorm(constant$n.beta, dat$pr.beta[,1], 1 / sqrt(dat$pr.beta[,2])),
       sig = rinvgamma(4, dat$pr.sig[,1], dat$pr.sig[,2]),
       x = matrix(rpois(4 * constant$horizon, mean(dat$y,na.rm=T)+5) / 160 * 450, 
                  4, constant$horizon),
       Ex = matrix(rpois(4 * constant$horizon, 2) / 160 * 450, 4, constant$horizon),
       y = array(rpois(4 * constant$horizon * constant$n.plots, mean(dat$y,na.rm=T)+1), 
                 dim = dim(dat$y)),
       tau.temp = rexp(1),
       tau.maxrh = rexp(1),
       tau.minrh = rexp(1),
       tau.precip = rexp(1),
       x1 = jitter(dat$maxtemp),
       x2 = jitter(dat$maxrh),
       x3 = jitter(dat$minrh),
       x4 = jitter(dat$precip)
	     )
   }
	
	  # Parameters to save (uses less memory)
	  params.to.save <- c("beta", "phi.a.mu", "phi.l.mu", "phi.n.mu", "sig",
	                      # "tau.maxrh", "tau.minrh", "tau.precip", "tau.temp", 
	                      "theta.ln", "theta.na", "gam4", "repro",
	                      "x" #, "x1", "x2", "x3", "x4"
	                      )  
	  
	  if(constant$n.lc > 1){
	    params.to.save <- c(params.to.save, "gam3")
	  }

	  # Run the model	
	  out.nchains <- run_transfer_nimble(,
		  model = model.code,
		  dat = dat,
		  constant = constant,
		  inits = inits,
		  n.iter = n.iter,
		  parms = params.to.save
		) 
	  
	  out.nchains <- cbind(out.nchains, iter.mat$site[rep])
	  colnames(out.nchains)[ncol(out.nchains)] <- "site"
	  
	  out.nchains <- list(out.nchains)
	}
	
	parallel::stopCluster(cl = cluster)
  
	# Merge outputs of chains
	site.parms <- function(dat, latent=F){
	  if(latent == F){
	    param.names <- colnames(dat)[-which(str_detect(colnames(dat), "pz|x"))]
	    param.names <- unique(str_remove(param.names, pattern = "\\[.*\\]"))
	  
	    parm.string <- paste(param.names, collapse = "|")
	  
	    cols <- which(str_detect(colnames(dat), parm.string))
	  
	    out <- as.data.frame(dat[,cols])
	    out$site <- dat[,ncol(dat)]
	  } else {
	    cols <- which(str_detect(colnames(dat), "x"))
	    
	    out <- as.data.frame(dat[,cols])
	    out$site <- dat[,ncol(dat)]
	  }
	  
	  return(out)
	}
	
	# data frame with saved params
	saved.params <- lapply(all.chains, site.parms, latent = F)
	saved.params <- do.call(bind_rows, saved.params) 
	
	# Frame with est. latent states
	latent.states <- lapply(all.chains, site.parms, latent = T)
	latent.states <- do.call(bind_rows, latent.states) 
	
	# Change to site names
	site.mat <- data.frame(siteID=sites, siteno = 1:length(sites))
	
	saved.params <- saved.params %>%
	  left_join(site.mat, by = c("site"="siteno")) %>%
	  select(-site)
	
	latent.states <- latent.states %>%
	  left_join(site.mat, by = c("site"="siteno")) %>%
	  select(-site)

	rm(all.chains)

	# Test MCMC convergence with Gelman-Rubin statistic ------------
	if(year(fx.start.date)>=2018){
	  message("Checking convergence...")
	  nodes <- names(saved.params)
	  nodes <- nodes[!str_detect(nodes, "gam3|site")]
	  gelman.keep <-list()

	  for (ff in seq_along(nodes)) {
	    mcmc.check <- list()
		  col <- nodes[ff]
		  param.mat <- matrix(saved.params[,col], ncol = 3)

		  gelman.keep[[ff]] <- Rhat(param.mat)
	  }
	  
	  if(any(unlist(gelman.keep) > 1.2)){
	    message("WARNING: Convergence not reached!")
		  bad.nodes <- which(unlist(gelman.keep) > 1.2)
		  bad.params <- tibble(node = nodes[bad.nodes],
		                       Rhat = unlist(gelman.keep[bad.nodes])) %>%
		      arrange(Rhat)
			print(tail(bad.params))

			} else {
		      message("Convergence = TRUE")
			}
	}
  
	# Thin the chains ---------------
	if(nrow(latent.states) > 5000*length(sites)){
	  draws <- round(seq.int(1, nrow(latent.states), length.out = 5000*length(sites)))
	} else {
	  draws <- seq_len(nrow(latent.states))
	}
	
	latent.states <- latent.states[draws,]
	saved.params <- saved.params[draws,]
	
	# Output processing and save ----------------------
	fileDest <- file.path(dir.save, fx.start.date)
	
	message("Running analysis...")
	
	transfer_analysis(
	  fx.df = list(latent.states=latent.states, saved.params=saved.params),
		observations = neon.job,
		fx.dates = fx.sequence,
		model = model.job,
		horizon = horizon,
		spp = species.job,
		out.dir = fileDest)
	
	# Extract betas
	g.cols <- which(str_detect(colnames(saved.params), 
	                           "gam3|repro|sig"))
	
	betas <- saved.params[,-g.cols] %>%
	  ungroup()
	
	# Clear environment
	rm(latent.states, saved.params)
	
	# PP-RB Phase II ----------------------
	message("Starting Phase II...")
	
	# Create output list
	data2 <- constants2 <- list()
	
	# Create df of site names
	site.df <- data.frame(siteID = sites, siteno = 1:length(sites))
	
	# Priors for comm. distributions
	if(t == 1){
	  mu.pr <- rep(0, ncol(betas))
	  var.pr <- rep(1, ncol(betas))
	  
	  # q.pr <- matrix(1, ncol=2, nrow=ncol(betas))
	  # r.pr <- matrix(1, ncol=2, nrow=ncol(betas))
	} else{
	  last.dist <- read_csv(file.path(readDest, "comm_params.csv")) %>%
	    filter(param %in% c("mu", "tau")) %>% #, "q", "r")) %>%
	    suppressMessages
	  
	  mu.pr <- last.dist %>%
	    filter(param == "mu") %>%
	    group_by(coef) %>%
	    summarise(mean = median(value)) %>%
	    pull(mean)
	  
	  var.pr <- last.dist %>%
	    filter(param == "tau") %>%
	    group_by(coef) %>%
	    summarise(var = 1/median(value)) %>%
	    pull(var)
	  
	  # # Error here: error code 7
	  # q.pr <- last.dist %>%
	  #   filter(param == "q") %>%
	  #   group_by(coef) %>%
	  #   summarise(alpha = fitdist(value, 'gamma', lower=c(0,0))$estimate[1],
	  #             beta = fitdist(value, 'gamma', lower=c(0,0))$estimate[2]) %>%
	  #   select(-coef) %>%
	  #   as.matrix()
	  # 
	  # # produces NaN but still works. MASSIVE rate params
	  # r.pr <- last.dist %>%
	  #   filter(param == "r") %>%
	  #   group_by(coef) %>%
	  #   summarise(alpha = fitdist(value, 'gamma', lower=c(0,0))$estimate[1],
	  #             beta = fitdist(value, 'gamma', lower=c(0,0))$estimate[2]) %>%
	  #   select(-coef) %>%
	  #   as.matrix()
	}
	
	data2$mu.pr <- mu.pr
	data2$var.pr <- var.pr
	# data2$q.pr <- q.pr
	# data2$r.pr <- r.pr
	
	nodestats <- betas %>%
	  pivot_longer(cols=-siteID, names_to = "node", values_to = "value") %>%
	  group_by(siteID,node) %>%
	  summarise(mean = mean(value), tau = 1/var(value)) %>%
	  suppressMessages()
	
	data2$mu.coef <- nodestats %>%
	  select(siteID, node, mean) %>%
	  pivot_wider(names_from = node, values_from = mean) %>%
	  ungroup() %>%
	  select(-siteID)
	
	data2$tau.coef <- nodestats %>%
	  select(siteID, node, tau) %>%
	  pivot_wider(names_from = node, values_from = tau) %>%
	  ungroup() %>%
	  select(-siteID)
	
	constants2$n.coef <- ncol(betas)-1
	constants2$sites <- length(unique(sites))
	
	parms2 <- c("coef", "coef.tau", "coef.mu") #, "q", "r")
	
	inits2 <- function(){
	  list(
	    # q.start = rgamma(ncol(betas),1,1),
	    # r.start = rgamma(ncol(betas),1,1),
	    s2.temp = rgamma(ncol(betas),1,1),
	    coef = matrix(rnorm(ncol(betas)*length(unique(nodestats$siteID))),ncol=ncol(betas),
	                  nrow = length(unique(nodestats$siteID)))
	  )
	}

	source("./R/nimble_pprb2.R")
	
	# Set up parallel processing
	cluster <- parallel::makeCluster(3, type = "PSOCK")
	
	doParallel::registerDoParallel(cl = cluster)
	
	# Export packages and data
	export.vec <- c(
	  "constants2",
	  "data2",
	  "inits2",
	  "parms2",
	  "phase2.iter"
	)
	
	clusterExport(cl=cluster, export.vec, envir = environment())
	
	comm.chains <- foreach(rep = 1:3, .combine='c') %dopar% {
	  # sample on each cluster
	  library(nimble)
	  library(coda)
	  
	  # Run the model	
	  out.pprb <- run_transfer_nimble(,
	                                  model = model.code,
	                                  dat = data2,
	                                  constant = constants2,
	                                  inits = inits2,
	                                  n.iter = phase2.iter,
	                                  parms = parms2) 
	  
	  out.pprb <- list(out.pprb)
	  
	}
	
	parallel::stopCluster(cl = cluster)
	
	# bind lists
	comm.df <- do.call(rbind, comm.chains)
	
	# Check convergence -----------------------
	if(year(fx.start.date)>=2018){
	  message("Checking convergence...")
	  nodes <- colnames(comm.df)
	  nodes <- nodes[str_detect(nodes, "coef.mu|coef.tau")]
	  gelman.keep <-list()
	  
	  for (ff in seq_along(nodes)) {
	    mcmc.check <- list()
	    col <- nodes[ff]
	    param.mat <- matrix(comm.df[,col], ncol = 3)
	    
	    gelman.keep[[ff]] <- Rhat(param.mat)
	  }
	  
	  if(any(unlist(gelman.keep) > 1.2)){
	    message("WARNING: Convergence not reached!")
	    bad.nodes <- which(unlist(gelman.keep) > 1.2)
	    bad.params <- tibble(node = nodes[bad.nodes],
	                         Rhat = gelman.keep[[bad.nodes]]) %>%
	      arrange(Rhat)
	    print(tail(bad.params))
	    
	  } else {
	    message("Convergence = TRUE")
	  }
	}
	
	# Save outputs
	message("Saving updated coefficients...")
	
	# Create separate data frames for coefficients & hyperparameters
	comm.params <- as.data.frame(comm.df[,which(str_detect(colnames(comm.df),
	                                                       "coef.mu|coef.tau"))])#|q|r"))])
	
	param.names <- data.frame(name = colnames(betas), 
	                          coef = as.character(1:ncol(betas))) %>%
	  filter(name != "siteID")
	
	comm.params <- comm.params %>%
	  pivot_longer(cols = everything(), names_to = "node", values_to = "value") %>%
	  mutate(coef = str_extract(node, "[0-9]+"),
	         param = str_extract(node, "([a-z]+)\\[", group = 1)) %>%
	  left_join(param.names, by = c("coef")) %>% 
	  select(-c(node, coef)) %>%
	  rename("coef" = "name")
	
	upd.coefs <- as.data.frame(comm.df[,-which(str_detect(colnames(comm.df),
	                                                     "coef.mu|coef.tau"))])#|q|r"))])
	
	upd.coefs <- as.data.frame(upd.coefs) %>%
	  pivot_longer(cols = everything(), names_to = "node", values_to = "value") %>%
	  mutate(site = str_extract(node, "\\[([0-9]+),", group = 1),
	         coef = str_extract(node, "([0-9]+)\\]", group = 1)) %>%
	  left_join(param.names, by = c("coef")) %>%
	  select(-c(node, coef)) %>%
	  rename("coef" = "name") %>%
	  mutate(site = as.numeric(site)) %>%
	  left_join(site.df, by = c("site"="siteno")) %>%
	  select(-site)
	  
	# Save
	write_csv(comm.params, file.path(fileDest,"comm_params.csv"))
	write_csv(upd.coefs, file.path(fileDest,"coefs_updated.csv"))
	
	# Remove unnecessary objects
	rm(comm.chains, comm.df)
}
