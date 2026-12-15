#library(WeMix)
library(kableExtra)
library(brms)
library(fixest)
#library(modelsummary)
library(marginaleffects)
library(data.table)
#library(howManyImputations)
library(future)
library(future.apply)
g <- glue::glue

setwd(Sys.getenv("CALL_THE_COPS"))

source("code/helpers/coef_map.R")
source("code/helpers/X_definition.R")
source("code/helpers/functions.R")

# Dir to store results
out_brm <- file.path("temp", "brm")
#out_mlm <- file.path("data", "temp", "mlm")
out_lpm <- file.path("temp", "lpm")
#dir.create(out_mlm, showWarnings = F, recursive = T)
dir.create(out_brm, showWarnings = F, recursive = T)
dir.create(out_lpm, showWarnings = F, recursive = T)

# Set random seed for reproducibility
set.seed(0)

#n_workers <- floor(parallelly::availableCores() * 2/3)
#plan(multisession, workers = n_workers)

# Load data 
victims_pooled <- readRDS("data/processed/victims_pooled.Rds")
victims_2024 <- readRDS("data/processed/victims_2024.Rds")

# Formulas =====================================================================
## MLM
#fml_prop_mlm_pooled <- as.formula(glue::glue("reported.police ~ social.told_someone + {paste(X_property, collapse = '+')} + year + (1|region)"))
#fml_viol_mlm_pooled <- as.formula(glue::glue("reported.police ~ social.told_someone + {paste(X_violent, collapse = '+')} + year + (1|region)"))
#fml_prop_mlm_2024 <- as.formula(glue::glue("reported.police ~ social.told_someone + {paste(X_property_2024, collapse = '+')} + (1|region)"))
#fml_viol_mlm_2024 <- as.formula(glue::glue("reported.police ~ social.told_someone + {paste(X_violent_2024, collapse = '+')} + (1|region)"))

fml_prop_brm_pooled <- as.formula(glue::glue("reported.police | weights(weight) ~ social.told_someone + {paste(X_property, collapse = '+')} + year + (1|region)"))
fml_viol_brm_pooled <- as.formula(glue::glue("reported.police | weights(weight) ~ social.told_someone + {paste(X_violent, collapse = '+')} + year + (1|region)"))
fml_prop_brm_pooled_noWeights <- as.formula(glue::glue("reported.police ~ social.told_someone + {paste(X_property, collapse = '+')} + year + (1|region)"))
fml_viol_brm_pooled_noWeights <- as.formula(glue::glue("reported.police ~ social.told_someone + {paste(X_violent, collapse = '+')} + year + (1|region)"))
fml_prop_brm_2024 <- as.formula(glue::glue("reported.police | weights(weight) ~ social.told_someone + {paste(X_property_2024, collapse = '+')} + (1|region)"))
fml_viol_brm_2024 <- as.formula(glue::glue("reported.police | weights(weight) ~ social.told_someone + {paste(X_violent_2024, collapse = '+')} + (1|region)"))
fml_prop_brm_2024_noEmo <- as.formula(glue::glue("reported.police | weights(weight) ~ social.told_someone + {paste(X_property, collapse = '+')} + (1|region)"))
fml_viol_brm_2024_noEmo <- as.formula(glue::glue("reported.police | weights(weight) ~ social.told_someone + {paste(X_violent, collapse = '+')} + (1|region)"))
fml_prop_brm_2024_FFommited <- as.formula(glue::glue("reported.police | weights(weight) ~ {paste(X_property_2024, collapse = '+')} + (1|region)"))
fml_viol_brm_2024_FFommited <- as.formula(glue::glue("reported.police | weights(weight) ~ {paste(X_violent_2024, collapse = '+')} + (1|region)"))

## LPM
fml_prop_lpm_pooled <- as.formula(glue::glue("reported.police ~ social.told_someone + {paste(X_property, collapse = '+')} | year + region"))
fml_viol_lpm_pooled <- as.formula(glue::glue("reported.police ~ social.told_someone + {paste(X_violent, collapse = '+')} | year + region"))
fml_prop_lpm_2024 <- as.formula(glue::glue("reported.police ~ social.told_someone + {paste(X_property_2024, collapse = '+')} | region"))
fml_viol_lpm_2024 <- as.formula(glue::glue("reported.police ~ social.told_someone + {paste(X_violent_2024, collapse = '+')} | region"))
fml_prop_lpm_2024_noEmo <- as.formula(glue::glue("reported.police ~ social.told_someone + {paste(X_property, collapse = '+')} | region"))
fml_viol_lpm_2024_noEmo <- as.formula(glue::glue("reported.police ~ social.told_someone + {paste(X_violent, collapse = '+')} | region"))
fml_prop_lpm_2024_FFommited <- as.formula(glue::glue("reported.police ~ {paste(X_property_2024, collapse = '+')} | region"))
fml_viol_lpm_2024_FFommited <- as.formula(glue::glue("reported.police ~ {paste(X_violent_2024, collapse = '+')} | region"))

# Data =========================================================================
#victims_pooled[, reg_weight := 1]
#victims_2024[, reg_weight := 1]

dat_cyber_pooled <- victims_pooled[incident.crime_class == "Cybercrime"]
dat_cyber_pooled <- dat_cyber_pooled[complete.cases(dat_cyber_pooled[, ..X_property])]
dat_cyber_pooled[, region := fdroplevels(region)]

dat_prop_pooled <- victims_pooled[incident.crime_class == "Property"]
dat_prop_pooled <- dat_prop_pooled[complete.cases(dat_prop_pooled[, ..X_property])]
dat_prop_pooled[, region := fdroplevels(region)]

dat_viol_pooled <- victims_pooled[incident.crime_class == "Violent"]
dat_viol_pooled <- dat_viol_pooled[complete.cases(dat_viol_pooled[, ..X_violent])]
dat_viol_pooled[, region := fdroplevels(region)]

dat_cyber_2024 <- victims_2024[incident.crime_class == "Cybercrime"]
dat_cyber_2024 <- dat_cyber_2024[complete.cases(dat_cyber_2024[, ..X_property_2024])]
dat_cyber_2024[, region := fdroplevels(as.factor(region))]

dat_prop_2024 <- victims_2024[incident.crime_class == "Property"]
dat_prop_2024 <- dat_prop_2024[complete.cases(dat_prop_2024[, ..X_property_2024])]
dat_prop_2024[, region := fdroplevels(as.factor(region))]

dat_viol_2024 <- victims_2024[incident.crime_class == "Violent"]
dat_viol_2024 <- dat_viol_2024[complete.cases(dat_viol_2024[, ..X_violent_2024])]
dat_viol_2024[, region := fdroplevels(as.factor(region))]

# Modeling =====================================================================

## Panel A
brm_cyber_pooled <- brm(
  formula = fml_prop_brm_pooled,
  data    = dat_cyber_pooled,
  family  = bernoulli(link = "logit"),
  cores   = 4, chains = 4,
  prior = prior(normal(0, 3), class = "b"),
  backend = "cmdstanr"  
)
brm_prop_pooled <- brm(
  formula = fml_prop_brm_pooled,
  data    = dat_prop_pooled,
  family  = bernoulli(link = "logit"),
  cores   = 4, chains = 4,
  prior = prior(normal(0, 3), class = "b"),
  backend = "cmdstanr"  
)
brm_viol_pooled <- brm(
  formula = fml_viol_brm_pooled,
  data    = dat_viol_pooled,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)

lpm_cyber_pooled <- feols(fml_prop_lpm_pooled,
                          data = dat_cyber_pooled, 
                          weights= ~ weight.reg_scaled, 
                          cluster = ~region)
lpm_prop_pooled <- feols(fml_prop_lpm_pooled,
                         data = dat_prop_pooled, 
                         weights= ~ weight.reg_scaled, 
                         cluster = ~region)
lpm_viol_pooled <- feols(fml_viol_lpm_pooled,
                         data = dat_viol_pooled, 
                         weights= ~ weight.reg_scaled, 
                         cluster = ~region)

## Panel B
#mlm_cyber_2024 <- mix(fml_prop_mlm_2024, 
                      #data = dat_cyber_2024,
                      #weights = c("weight.reg_scaled", "reg_weight"))
#mlm_prop_2024 <- mix(fml_prop_mlm_2024, 
                     #data = dat_prop_2024,
                     #weights = c("weight.reg_scaled", "reg_weight"))
#mlm_viol_2024 <- mix(fml_viol_mlm_2024, 
                     #data = dat_viol_2024,
                     #weights = c("weight.reg_scaled", "reg_weight"))
brm_cyber_2024 <- brm(
  formula = fml_prop_brm_2024,
  data    = dat_cyber_2024,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)
brm_prop_2024 <- brm(
  formula = fml_prop_brm_2024,
  data    = dat_prop_2024,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)
brm_viol_2024 <- brm(
  formula = fml_viol_brm_2024,
  data    = dat_viol_2024,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)

lpm_cyber_2024 <- feols(fml_prop_lpm_2024,
                        data = dat_cyber_2024, 
                        weights= ~ weight.reg_scaled, 
                        cluster = ~region)
lpm_prop_2024 <- feols(fml_prop_lpm_2024,
                       data = dat_prop_2024, 
                       weights= ~ weight.reg_scaled, 
                       cluster = ~region)
lpm_viol_2024 <- feols(fml_viol_lpm_2024,
                       data = dat_viol_2024, 
                       weights= ~ weight.reg_scaled, 
                       cluster = ~region)

brm_cyber_2024_noEmo <- brm(
  formula = fml_prop_brm_2024_noEmo,
  data    = dat_cyber_2024,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)
brm_prop_2024_noEmo <- brm(
  formula = fml_prop_brm_2024_noEmo,
  data    = dat_prop_2024,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)
brm_viol_2024_noEmo <- brm(
  formula = fml_viol_brm_2024_noEmo,
  data    = dat_viol_2024,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)

lpm_cyber_2024_noEmo <- feols(fml_prop_lpm_2024_noEmo,
                        data = dat_cyber_2024, 
                        weights= ~ weight.reg_scaled, 
                        cluster = ~region)
lpm_prop_2024_noEmo <- feols(fml_prop_lpm_2024_noEmo,
                       data = dat_prop_2024, 
                       weights= ~ weight.reg_scaled, 
                       cluster = ~region)
lpm_viol_2024_noEmo <- feols(fml_viol_lpm_2024_noEmo,
                       data = dat_viol_2024, 
                       weights= ~ weight.reg_scaled, 
                       cluster = ~region)

brm_cyber_2024_FFommited <- brm(
  formula = fml_prop_brm_2024_FFommited,
  data    = dat_cyber_2024,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)
brm_prop_2024_FFommited <- brm(
  formula = fml_prop_brm_2024_FFommited,
  data    = dat_prop_2024,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)
brm_viol_2024_FFommited <- brm(
  formula = fml_viol_brm_2024_FFommited,
  data    = dat_viol_2024,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)

lpm_cyber_2024_FFommited <- feols(fml_prop_lpm_2024_FFommited,
                        data = dat_cyber_2024, 
                        weights= ~ weight.reg_scaled, 
                        cluster = ~region)
lpm_prop_2024_FFommited <- feols(fml_prop_lpm_2024_FFommited,
                       data = dat_prop_2024, 
                       weights= ~ weight.reg_scaled, 
                       cluster = ~region)
lpm_viol_2024_FFommited <- feols(fml_viol_lpm_2024_FFommited,
                       data = dat_viol_2024, 
                       weights= ~ weight.reg_scaled, 
                       cluster = ~region)

etable(lpm_cyber_2024_FFommited)


## Panel C
#mlm_cyber_pooled_noWeights <- glmer(fml_prop_mlm_pooled, 
                                    #data = dat_cyber_pooled,
                                    #family = binomial(link = "logit"))
#mlm_prop_pooled_noWeights <- glmer(fml_prop_mlm_pooled, 
                                   #data = dat_prop_pooled,
                                   #family = binomial(link = "logit"))
#mlm_viol_pooled_noWeights <- glmer(fml_viol_mlm_pooled, 
                                   #data = dat_viol_pooled,
                                   #family = binomial(link = "logit"))
brm_cyber_pooled_noWeights <- brm(
  formula = fml_prop_brm_pooled_noWeights,
  data    = dat_cyber_pooled,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)
brm_prop_pooled_noWeights <- brm(
  formula = fml_prop_brm_pooled_noWeights,
  data    = dat_prop_pooled,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)
brm_viol_pooled_noWeights <- brm(
  formula = fml_viol_brm_pooled_noWeights,
  data    = dat_viol_pooled,
  family  = bernoulli(link = "logit"),
  prior = prior(normal(0, 3), class = "b"),
  cores   = 4, chains = 4,
  backend = "cmdstanr"  
)


lpm_cyber_pooled_noWeights <- feols(fml_prop_lpm_pooled,
                                    data = dat_cyber_pooled, 
                                    cluster = ~region)
lpm_prop_pooled_noWeights <- feols(fml_prop_lpm_pooled,
                                   data = dat_prop_pooled, 
                                   cluster = ~region)
lpm_viol_pooled_noWeights <- feols(fml_viol_lpm_pooled,
                                   data = dat_viol_pooled, 
                                   cluster = ~region)

save(list = grep("^(lpm|brm)_", ls(), value = T), file = "temp/models.RData")

# Calculate AMEs  ==============================================================

load("temp/models.RData")

# ames_brm_cyber_pooled <- avg_slopes(brm_cyber_pooled, variables = "social.told_someone", wts = "weight")
# ames_brm_prop_pooled <- avg_slopes(brm_prop_pooled, variables = "social.told_someone", wts = "weight")
# ames_brm_viol_pooled <- avg_slopes(brm_viol_pooled, variables = "social.told_someone", wts = "weight")

ames_brm_cyber_pooled_full <- avg_slopes(brm_cyber_pooled, wts = "weight",
ndraws = 1000, re_formula = NULL, vcov = F)
ames_brm_prop_pooled_full <- avg_slopes(brm_prop_pooled,  wts = "weight",
ndraws = 1000, re_formula = NULL, vcov = F)
ames_brm_viol_pooled_full <- avg_slopes(brm_viol_pooled,  wts = "weight",
 ndraws = 1000, re_formula = NULL, vcov = F)

# ames_brm_cyber_2024 <- avg_slopes(brm_cyber_2024, variables = "social.told_someone", wts = "weight")
# ames_brm_prop_2024 <- avg_slopes(brm_prop_2024, variables = "social.told_someone", wts = "weight")
# ames_brm_viol_2024 <- avg_slopes(brm_viol_2024, variables = "social.told_someone", wts = "weight")

ames_brm_cyber_2024_full <- avg_slopes(brm_cyber_2024,  wts = "weight",
 ndraws = 1000, re_formula = NULL, vcov = F)
ames_brm_prop_2024_full <- avg_slopes(brm_prop_2024,  wts = "weight",
 ndraws = 1000, re_formula = NULL, vcov = F)
ames_brm_viol_2024_full <- avg_slopes(brm_viol_2024,  wts = "weight",
 ndraws = 1000, re_formula = NULL, vcov = F)

ames_brm_cyber_pooled_noWeights_full <- avg_slopes(brm_cyber_pooled_noWeights,
 ndraws = 1000, re_formula = NULL, vcov = F)
ames_brm_prop_pooled_noWeights_full <- avg_slopes(brm_prop_pooled_noWeights,
 ndraws = 1000, re_formula = NULL, vcov = F)
ames_brm_viol_pooled_noWeights_full <- avg_slopes(brm_viol_pooled_noWeights,
 ndraws = 1000, re_formula = NULL, vcov = F)
#ames_mlm_cyber_pooled <- bootstrap_wemix_ame(mlm_cyber_pooled, dat_cyber_pooled, "social.told_someone", weighted = T)
#ames_mlm_prop_pooled <- bootstrap_wemix_ame(mlm_prop_pooled, dat_prop_pooled, "social.told_someone", weighted = T)
#ames_mlm_viol_pooled <- bootstrap_wemix_ame(mlm_viol_pooled, dat_viol_pooled, "social.told_someone", weighted = T)

#ames_mlm_cyber_2024 <- bootstrap_wemix_ame(mlm_cyber_2024, dat_cyber_2024, "social.told_someone", weighted = T)
#ames_mlm_prop_2024 <- bootstrap_wemix_ame(mlm_prop_2024, dat_prop_2024, "social.told_someone", weighted = T)
#ames_mlm_viol_2024 <- bootstrap_wemix_ame(mlm_viol_2024, dat_viol_2024, "social.told_someone", weighted = T)

#ames_lpm_cyber_pooled <- avg_slopes(lpm_cyber_pooled, variables = "social.told_someone", wts = "weight.reg_scaled")
#ames_lpm_prop_pooled <- avg_slopes(lpm_prop_pooled, variables = "social.told_someone", wts = "weight.reg_scaled")
#ames_lpm_viol_pooled <- avg_slopes(lpm_viol_pooled, variables = "social.told_someone", wts = "weight.reg_scaled")

#ames_lpm_cyber_2024 <- avg_slopes(lpm_cyber_2024, variables = "social.told_someone", wts = "weight.reg_scaled")
#ames_lpm_prop_2024 <- avg_slopes(lpm_prop_2024, variables = "social.told_someone", wts = "weight.reg_scaled")
#ames_lpm_viol_2024 <- avg_slopes(lpm_viol_2024, variables = "social.told_someone", wts = "weight.reg_scaled")

#ames_mlm_cyber_pooled_noWeights <- avg_slopes(mlm_cyber_pooled_noWeights, variables = "social.told_someone")
#ames_mlm_prop_pooled_noWeights <- avg_slopes(mlm_prop_pooled_noWeights, variables = "social.told_someone")
#ames_mlm_viol_pooled_noWeights <- avg_slopes(mlm_viol_pooled_noWeights, variables = "social.told_someone")

#ames_lpm_cyber_pooled_noWeights <- avg_slopes(lpm_cyber_pooled_noWeights, variables = "social.told_someone")
#ames_lpm_prop_pooled_noWeights <- avg_slopes(lpm_prop_pooled_noWeights, variables = "social.told_someone")
#ames_lpm_viol_pooled_noWeights <- avg_slopes(lpm_viol_pooled_noWeights, variables = "social.told_someone")

ames_brm_cyber_2024_noEmo_full <- avg_slopes(brm_cyber_2024_noEmo,  wts = "weight",
 ndraws = 1000, re_formula = NULL, vcov = F)
ames_brm_prop_2024_noEmo_full <- avg_slopes(brm_prop_2024_noEmo,  wts = "weight",
 ndraws = 1000, re_formula = NULL, vcov = F)
ames_brm_viol_2024_noEmo_full <- avg_slopes(brm_viol_2024_noEmo,  wts = "weight",
 ndraws = 1000, re_formula = NULL, vcov = F)

save(list = grep("^ames_", ls(), value = T), file = "temp/ames.RData")

# Goodness of Fit (GoF) Extraction --------------------------------------------

get_brms_r2 <- function(brm_model) {
  return(brms::bayes_R2(brm_model)[1, "Estimate"])
}

## Panel A
r2_brm_cyber_pooled <- get_brms_r2(brm_cyber_pooled)
r2_brm_prop_pooled  <- get_brms_r2(brm_prop_pooled)
r2_brm_viol_pooled  <- get_brms_r2(brm_viol_pooled)

r2_lpm_cyber_pooled <- r2(lpm_cyber_pooled, "wr2")
r2_lpm_prop_pooled  <- r2(lpm_prop_pooled, "wr2")
r2_lpm_viol_pooled  <- r2(lpm_viol_pooled, "wr2")

## Panel B
r2_brm_cyber_2024_noEmo   <- get_brms_r2(brm_cyber_2024_noEmo)
r2_brm_prop_2024_noEmo    <- get_brms_r2(brm_prop_2024_noEmo)
r2_brm_viol_2024_noEmo    <- get_brms_r2(brm_viol_2024_noEmo)

r2_brm_cyber_2024   <- get_brms_r2(brm_cyber_2024)
r2_brm_prop_2024    <- get_brms_r2(brm_prop_2024)
r2_brm_viol_2024    <- get_brms_r2(brm_viol_2024)

r2_lpm_cyber_2024   <- r2(lpm_cyber_2024, "wr2")
r2_lpm_prop_2024    <- r2(lpm_prop_2024, "wr2")
r2_lpm_viol_2024    <- r2(lpm_viol_2024, "wr2")

## Panel C
r2_brm_cyber_pooled_noWeights <- get_brms_r2(brm_cyber_pooled_noWeights)
r2_brm_prop_pooled_noWeights  <- get_brms_r2(brm_prop_pooled_noWeights)
r2_brm_viol_pooled_noWeights  <- get_brms_r2(brm_viol_pooled_noWeights)

r2_lpm_cyber_pooled_noWeights <- r2(lpm_cyber_pooled_noWeights, "wr2")
r2_lpm_prop_pooled_noWeights  <- r2(lpm_prop_pooled_noWeights, "wr2")
r2_lpm_viol_pooled_noWeights  <- r2(lpm_viol_pooled_noWeights, "wr2")

save(list = grepv("^r2_", ls()), file = "temp/r2s.RData")

# Table Processing System ======================================================

load("temp/ames.RData") 
load("temp/r2s.RData")

library(kableExtra)
ames_to_table_crimeclass(list("Cybercrime" = ames_brm_cyber_pooled_full,
                              "Property" = ames_brm_prop_pooled_full,
                              "Violent" = ames_brm_viol_pooled_full),
                         list("Cybercrime" = brm_cyber_pooled,
                         "Property" = brm_prop_pooled,
                         "Violent" = brm_viol_pooled),
"paper/tables/ames_pooled_full.tex")

ames_to_table_crimeclass(list("Cybercrime" = ames_brm_cyber_2024_full,
                              "Property" = ames_brm_prop_2024_full,
                              "Violent" = ames_brm_viol_2024_full),
                         list("Cybercrime" = brm_cyber_2024,
                         "Property" = brm_prop_2024,
                         "Violent" = brm_viol_2024),
"paper/tables/ames_2024_full.tex")

ames_to_table_crimeclass(list("Cybercrime" = ames_brm_cyber_2024_noEmo_full,
                              "Property" = ames_brm_prop_2024_noEmo_full,
                              "Violent" = ames_brm_viol_2024_noEmo_full),
                         list("Cybercrime" = brm_cyber_2024_noEmo,
                         "Property" = brm_prop_2024_noEmo,
                         "Violent" = brm_viol_2024_noEmo),
"paper/tables/ames_2024_noEmo_full.tex")

ames_to_table_crimeclass(list("Cybercrime" = ames_brm_cyber_pooled_noWeights_full,
                              "Property" = ames_brm_prop_pooled_noWeights_full,
                              "Violent" = ames_brm_viol_pooled_noWeights_full),
                         list("Cybercrime" = brm_cyber_pooled_noWeights,
                         "Property" = brm_prop_pooled_noWeights,
                         "Violent" = brm_viol_pooled_noWeights),
"paper/tables/ames_pooled_noWeights_full.tex")



