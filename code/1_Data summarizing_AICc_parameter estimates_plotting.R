library(dplyr)
library(lme4)
library(glmmTMB)
library(AICcmodavg)
library(emmeans)
library(ggplot2)
library(patchwork)

#####################################################################
### Import data
#####################################################################

behavior_dat <- read.csv("behavior_dat.csv") # Dragonfly behavior 
bodytemp_dat <- read.csv("bodytemp_dat.csv") # Dragonfly body temperature
habitat_dat <- read.csv("habitat_dat.csv") # Habitat temperature and pond vegetation cover
bodysize_dat <- read.csv("bodysize_dat.csv") # Dragonfly body length & mass 


#####################################################################
### Prepare data frames prior to modelling
#####################################################################

###############################
# Fight duration
###############################

# Subset behavior_dat to only defensive behavior (territorial fights)
fight_dat <- subset(behavior_dat, behavior == 'D')

# Subset defensive observations to only those with durations
duration_dat <- fight_dat[!is.na(fight_dat$duration_seconds), ]

# Calculate the mean fight duration per sampling unit and number of fights contributing to the mean (N)
duration_summary <- duration_dat %>%
  group_by(focal_id, obs_location_id, decimaltime) %>% 
  summarise(mean_duration_seconds = mean(duration_seconds, na.rm = TRUE), 
                   N = n()) %>% ungroup() 

# Create a data frame for the analysis by rejoining the summary data with the full data frame by the sampling unit
mean_duration_dat <- duration_dat %>%
  distinct(focal_id, obs_location_id, decimaltime, sitetype, fire, sitename, .keep_all = TRUE) %>% # Remove duplicate rows
  left_join(duration_summary, by = c("focal_id", "obs_location_id", "decimaltime")) 

# Subset to only necessary columns
mean_duration_dat <- subset(mean_duration_dat, select = c(date, fire, sitetype, sitename, latitude, longitude, obs_location_id, decimaltime, 
                                                          family, genus, genus_species, focal_id, m_wing_color, behavior, mean_duration_seconds, N))

# Convert nominal variables to factors before modelling
mean_duration_dat <- mean_duration_dat %>% mutate(across(c(fire, sitetype, m_wing_color), as.factor))


###############################
# Probability of all fights
###############################

# Calculate the number of fights vs other territorial behaviors and total behaviors per sampling unit
defensive_summary <- behavior_dat %>%
  group_by(focal_id, obs_location_id, decimaltime) %>%
  summarize(
    defensive_obs = sum(behavior == "D"),
    non_defensive_obs = sum(behavior %in% c("HP","PE")),
    total_obs = n()) %>% ungroup() 

# Create a data frame for the analysis by rejoining the summary data with the full data frame by the sampling unit
defensive_dat <- behavior_dat %>%
  distinct(focal_id, obs_location_id, decimaltime, sitetype, fire, sitename, .keep_all = TRUE) %>% 
  left_join(defensive_summary, by = c("focal_id", "obs_location_id", "decimaltime"))

# Subset to only necessary columns
defensive_dat <- subset(defensive_dat, select = c(date, fire, sitetype, sitename,obs_location_id, decimaltime, 
                                                  family, genus, genus_species, focal_id, m_wing_color, defensive_obs, non_defensive_obs, total_obs)) 

# Convert nominal variables to factors before modelling
defensive_dat <- defensive_dat %>% mutate(across(c(fire, sitetype, m_wing_color), as.factor))


###############################
# Probability of interspecific fights
###############################

# Subset behavior_dat to only defensive behavior (territorial fights)
fight_dat <- subset(behavior_dat, behavior == 'D')

# Calculate the number of interspecific vs intraspecific fights and total fights per sampling unit 
fight_type_summary <- fight_dat %>%
  group_by(focal_id, obs_location_id, decimaltime) %>%
  summarize(
    interspecific = sum(interaction_type == "Interspecific"),
    intraspecific = sum(interaction_type == "Intraspecific"),
    total_fights = n()) %>% ungroup()

# Create a data frame for the analysis by rejoining the summary data with the full data frame by the sampling unit
fight_type_dat <- fight_dat %>%
  distinct(focal_id, obs_location_id, decimaltime, sitetype, fire, sitename, .keep_all = TRUE) %>% 
  left_join(fight_type_summary, by = c("focal_id", "obs_location_id", "decimaltime"))

# Subset to only necessary columns
fight_type_dat <- subset(fight_type_dat, select = c(date, fire, sitetype, sitename, obs_location_id, decimaltime, 
                                                    family, genus, genus_species, focal_id, m_wing_color, interspecific, intraspecific, total_fights)) 

# Convert nominal variables to factors before modelling
fight_type_dat <- fight_type_dat %>% mutate(across(c(fire, sitetype, m_wing_color), as.factor))


###############################
# Thermoregulating probability
###############################

# Calculate the number of perching vs patrolling and fighting observations and total behaviors observed per sampling unit
thermoreg_summary <- behavior_dat %>%
  group_by(focal_id, obs_location_id, decimaltime) %>%
  summarize(
    perching_obs = sum(behavior == "PE"),
    non_perching_obs = sum(behavior %in% c("HP","D")),
    total_obs = n()) %>% ungroup() 

# Create a data frame for the analysis by rejoining the summary data with the full data frame by the sampling unit
thermoreg_dat <- behavior_dat %>%
  distinct(focal_id, obs_location_id, decimaltime, sitetype, fire, sitename, .keep_all = TRUE) %>% 
  left_join(thermoreg_summary, by = c("focal_id", "obs_location_id", "decimaltime"))

# Subset to only necessary columns
thermoreg_dat <- subset(thermoreg_dat, select = c(date, fire, sitetype, sitename, obs_location_id, decimaltime, 
                                                  family, genus, genus_species, focal_id, m_wing_color, perching_obs, non_perching_obs, total_obs)) 

# Convert nominal variables to factors before modelling
thermoreg_dat <- thermoreg_dat %>% mutate(across(c(fire, sitetype, m_wing_color), as.factor))


###############################
# Body temperature
###############################

# If an individual was photographed more than once on a given date, average the measurements
sum(table(bodytemp_dat$focal_id) > 1) # 23 individuals with more than one measurement

temp_summary <- bodytemp_dat %>%
  group_by(focal_id) %>% 
  summarise(bodytemp_max = mean(bodytemp_max_c, na.rm = TRUE), # Average an individual's max temperature measurements
            bodytemp_mean = mean(bodytemp_mean_c, na.rm = TRUE), # Average an individual's mean temperature measurements
            N = n()) %>% ungroup() 

# Create a data frame for the analysis by rejoining the summary data with the full data frame by the focal individual
mean_bodytemp_dat <- bodytemp_dat %>%
  distinct(focal_id, .keep_all = TRUE) %>% # Ensure any duplicate rows of subject ID are removed
  left_join(temp_summary, by = c("focal_id"))

# Subset to only necessary columns
mean_bodytemp_dat <- subset(mean_bodytemp_dat, select = c(date, fire, sitetype, sitename, obs_location_id, decimaltime, image_id, focal_id, 
                                                          family, genus, genus_species, m_wing_color, bodytemp_max, bodytemp_mean, N)) 

# Convert nominal variables to factors before modelling
mean_bodytemp_dat <- mean_bodytemp_dat %>% mutate(across(c(fire, sitetype, m_wing_color), as.factor))


###############################
# Habitat temperature
###############################

# Calculate mean temperature per site/date to reduce temporal autocorrelation 
habitattemp_summary <- habitat_dat %>%
  group_by(date, sitename) %>%
  summarise(temp_mean = mean(temperature, na.rm = TRUE), .groups = "keep") %>% ungroup()  

# Create a data frame for the analysis by rejoining the summary data with the full data frame by the sampling unit
mean_habitat_dat <- habitat_dat %>%
  distinct(date, sitename, fire, sitetype,  sitename, .keep_all = TRUE) %>% 
  left_join(habitattemp_summary, by = c("date", "sitename"))

# Subset to only necessary columns
mean_habitat_dat <- subset(mean_habitat_dat, select = c(date, fire, sitetype, sitename, decimaltime, temp_mean))

# Convert nominal variables to factors before modelling
mean_habitat_dat <- mean_habitat_dat %>% mutate(across(c(fire, sitetype, sitename), as.factor))


###############################
# Defensible mating habitat
###############################

# Subset to necessary columns for defensible mating habitat (aquatic vegetation cover) analyses with one distinct row per site
territory_dat <- habitat_dat %>% select(fire, sitetype, sitename, prop_area_veg) %>% distinct(sitename, .keep_all = TRUE)

# Convert variables to factors
territory_dat <- territory_dat %>% mutate(across(c(fire, sitetype, sitename), as.factor))


###############################
# Body condition
###############################

# Subset bodysize_dat to only species with at least 5 measurements in both burned and unburned sites
condition_dat <- bodysize_dat %>%
  group_by(genus_species) %>% filter(sum(sitetype == "Burned") >= 5, sum(sitetype == "Unburned") >= 5 ) %>% ungroup()

table(condition_dat$genus_species, condition_dat$sitetype) # check which species retained (should be L. proxima, L. quadrimaculata, and S. internum)


### Calculate ordinary least-squares (OLS) residual mass as a proxy of body condition

# Create an empty condition column for all species
condition_dat$condition <- NA_real_ 


## Leucorrhinia proxima (Belted whiteface)

# Fit log length-mass relationship without habitat type (sitetype) to get expected mass for a given body length
expected_mod_BW <- lm(log(mass_mg) ~ log(bodylength_mm), na.action = na.fail, data = condition_dat, subset = genus_species == "Leucorrhinia_proxima")

# Extract residuals (deviations = condition indices) and assign to the corresponding species observations
condition_dat$condition[condition_dat$genus_species == "Leucorrhinia_proxima"] <- resid(expected_mod_BW) 


## Libellula quadrimaculata (Four-spotted skimmer)
expected_mod_FSS <- lm(log(mass_mg) ~ log(bodylength_mm), na.action = na.fail, data = condition_dat, subset = genus_species == "Libellula_quadrimaculata")
condition_dat$condition[condition_dat$genus_species == "Libellula_quadrimaculata"] <- resid(expected_mod_FSS) 


## Sympetrum internum (Cherry-faced meadowhawk)
expected_mod_CM <- lm(log(mass_mg) ~ log(bodylength_mm), na.action = na.fail, data = condition_dat, subset = genus_species == "Sympetrum_internum")
condition_dat$condition[condition_dat$genus_species == "Sympetrum_internum"] <- resid(expected_mod_CM) 


# Check how many condition indices were calculated per species
table(condition_dat$genus_species) 
condition_dat %>% group_by(genus_species) %>% summarise(n_condition = sum(!is.na(condition))) # n_condition should match # observations per species

# Convert sitetype to a factor before modelling
condition_dat$sitetype <- factor(condition_dat$sitetype, levels = c("Burned", "Unburned"))



#####################################################################
### Supplementary information & analyses in the main text
#####################################################################

###############################
# Table S1: Dragonfly species included in models
###############################

# Dragonfly species included in territorial behavior models
duration_dat %>% select(genus_species, m_wing_color) %>% distinct() %>% arrange(genus_species)

# Dragonfly species included in body temperature models
mean_bodytemp_dat %>% select(genus_species, m_wing_color) %>% distinct() %>% arrange(genus_species)


###############################
# Table S2: linear mixed-effects models of log-transformed mean fight duration (unweighted) 
###############################

# Test hypotheses using AICc model comparison - fit using maximum likelihood to compare linear mixed-effects models
ML_mean_duration_intx <- lmer(log(mean_duration_seconds) ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, data = mean_duration_dat)
ML_mean_duration_sitetype <- lmer(log(mean_duration_seconds) ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, data = mean_duration_dat)
ML_mean_duration_intercept <- lmer(log(mean_duration_seconds) ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, data = mean_duration_dat)

(mean_duration_aic <- aictab(list("Wing ornaments x habitat type" = ML_mean_duration_intx, "Habitat type" = ML_mean_duration_sitetype, "Intercept" = ML_mean_duration_intercept)))
# Model selection based on AICc:
# 
#                                K   AICc Delta_AICc AICcWt Cum.Wt      LL
# Wing ornaments x habitat type 10 902.82       0.00   0.72   0.72 -441.13
# Habitat type                   8 905.81       2.99   0.16   0.88 -444.72
# Intercept                      7 906.38       3.56   0.12   1.00 -446.05

evidence(mean_duration_aic, model.high = "Wing ornaments x habitat type", model.low = "Habitat type") 
# 4.46
evidence(mean_duration_aic, model.high = "Wing ornaments x habitat type", model.low = "Intercept") 
# 5.94


# Parameter estimates - refit linear mixed-effects models using restricted maximum likelihood
mean_duration_intx <- lmer(log(mean_duration_seconds) ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = mean_duration_dat)
emmeans(mean_duration_intx, pairwise ~ sitetype | m_wing_color, type = 'response', infer = c(TRUE, FALSE))$contrasts
# m_wing_color = n:
#  contrast          ratio    SE   df lower.CL upper.CL
#  Burned / Unburned 1.208 0.282 47.3    0.755    1.933
# 
# m_wing_color = y:
#  contrast          ratio    SE   df lower.CL upper.CL
#  Burned / Unburned 0.687 0.118 19.9    0.480    0.982
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log scale  

mean_duration_sitetype <- lmer(log(mean_duration_seconds) ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = mean_duration_dat)
emmeans(mean_duration_sitetype, pairwise ~ sitetype, type = 'response', infer = c(TRUE, FALSE))$contrasts 
#  contrast          ratio    SE   df lower.CL upper.CL
#  Burned / Unburned  0.75 0.136 15.1     0.51      1.1
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log scale 

mean_duration_intercept <- lmer(log(mean_duration_seconds) ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = mean_duration_dat)
emmeans(mean_duration_intercept, ~ 1, type = 'response', infer = c(TRUE, FALSE))
#  1       response    SE   df lower.CL upper.CL
#  overall     2.23 0.861 2.33    0.522     9.56
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log scale


###############################
# Table S3: linear mixed-effects models of the log-transformed duration of all fights
###############################

# Test hypotheses using AICc model comparison - fit linear mixed-effects models using maximum likelihood for comparison 
ML_duration_intx <- lmer(log(duration_seconds) ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, data = duration_dat)
ML_duration_sitetype <- lmer(log(duration_seconds) ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, data = duration_dat)
ML_duration_intercept <- lmer(log(duration_seconds) ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, data = duration_dat)

(all_duration_aic <- aictab(list("Wing ornaments x habitat type" = ML_duration_intx, "Habitat type" = ML_duration_sitetype, "Intercept" = ML_duration_intercept))) 
# Model selection based on AICc:
# 
#                                K    AICc Delta_AICc AICcWt Cum.Wt       LL
# Wing ornaments x habitat type 10 3415.62       0.00   0.75   0.75 -1697.73
# Habitat type                   8 3418.09       2.47   0.22   0.97 -1700.99
# Intercept                      7 3422.17       6.55   0.03   1.00 -1704.04

evidence(all_duration_aic, model.high = "Wing ornaments x habitat type", model.low = "Habitat type") 
# 3.43
evidence(all_duration_aic, model.high = "Wing ornaments x habitat type", model.low = "Intercept") 
# 26.4


# Parameter estimates - refit linear mixed-effects models using restricted maximum likelihood
duration_intx <- lmer(log(duration_seconds) ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = duration_dat)
emmeans(duration_intx, pairwise ~ sitetype | m_wing_color, type = 'response', infer = c(TRUE, FALSE))$contrasts
# m_wing_color = n:
#  contrast          ratio     SE   df lower.CL upper.CL
#  Burned / Unburned 1.028 0.2150 61.6    0.676    1.562
# 
# m_wing_color = y:
#  contrast          ratio     SE   df lower.CL upper.CL
#  Burned / Unburned 0.676 0.0961 18.5    0.502    0.911
#
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log scale 

duration_sitetype <- lmer(log(duration_seconds) ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = duration_dat)
emmeans(duration_sitetype, pairwise ~ sitetype, type = 'response', infer = c(TRUE, FALSE))$contrasts
#  contrast          ratio    SE   df lower.CL upper.CL
#  Burned / Unburned 0.685 0.101 16.1    0.501    0.938
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log scale

duration_intercept <- lmer(log(duration_seconds) ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = duration_dat)
emmeans(duration_intercept, ~ 1, type = 'response', infer = c(TRUE, FALSE))
#  1       response    SE   df lower.CL upper.CL
#  overall     2.14 0.706 2.28    0.608     7.57
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log scale 


###############################
# Table S4: linear mixed-effects models of mean body temperature
###############################

# Test hypotheses using AICc model comparison - fit linear mixed-effects models using maximum likelihood for comparison 
ML_mean_bodytemp_intx <- lmer(bodytemp_mean ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, data = mean_bodytemp_dat)
ML_mean_bodytemp_sitetype <- lmer(bodytemp_mean ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, data = mean_bodytemp_dat)
ML_mean_bodytemp_intercept <- lmer(bodytemp_mean ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, data = mean_bodytemp_dat)

(mean_bodytemp_aic <- aictab(list("Wing ornaments x habitat type" = ML_mean_bodytemp_intx, "Habitat type" = ML_mean_bodytemp_sitetype, "Intercept" = ML_mean_bodytemp_intercept)))
# Model selection based on AICc:
# 
#                                K   AICc Delta_AICc AICcWt Cum.Wt      LL
# Wing ornaments x habitat type 10 351.76       0.00   0.46   0.46 -163.64
# Habitat type                   8 352.68       0.92   0.29   0.76 -166.93
# Intercept                      7 353.05       1.29   0.24   1.00 -168.45

evidence(mean_bodytemp_aic, model.high = "Wing ornaments x habitat type", model.low = "Habitat type") 
# 1.58 
evidence(mean_bodytemp_aic, model.high = "Wing ornaments x habitat type", model.low = "Intercept") 
# 1.90

# Parameter estimates - refit linear mixed-effects models using restricted maximum likelihood
mean_bodytemp_intx <- lmer(bodytemp_mean ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = mean_bodytemp_dat)
emmeans(mean_bodytemp_intx, pairwise ~ sitetype | m_wing_color, infer = c(TRUE, FALSE))$contrasts 
# m_wing_color = n:
#  contrast          estimate   SE    df lower.CL upper.CL
#  Burned - Unburned     8.61 3.04 18.05     2.22     15.0
# 
# m_wing_color = y:
#  contrast          estimate   SE    df lower.CL upper.CL
#  Burned - Unburned     1.68 2.12  5.08    -3.74      7.1
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95

mean_bodytemp_sitetype <- lmer(bodytemp_mean ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = mean_bodytemp_dat)
emmeans(mean_bodytemp_sitetype, pairwise ~ sitetype, infer = c(TRUE, FALSE))$contrasts
#  contrast          estimate   SE   df lower.CL upper.CL
#  Burned - Unburned     2.88 1.91 8.83    -1.46     7.23
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 

mean_bodytemp_intercept <- lmer(bodytemp_mean ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = mean_bodytemp_dat)
emmeans(mean_bodytemp_intercept, ~ 1, infer = c(TRUE, FALSE))
        # 1 emmean   SE   df lower.CL upper.CL
# 1 overall  32.36 1.33 1.87    26.22    38.50
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95


###############################
# Table S5 & main text: generalized linear mixed-effects models of the probability of observing territorial fights
###############################

# Test hypotheses using AICc model comparison
dtrials_intx <- glmer(cbind(defensive_obs, total_obs - defensive_obs) ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), family = binomial(link = "logit"), data = defensive_dat)
dtrials_sitetype <- glmer(cbind(defensive_obs, total_obs - defensive_obs) ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), family = binomial(link = "logit"), data = defensive_dat)
dtrials_intercept <- glmer(cbind(defensive_obs, total_obs - defensive_obs) ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), family = binomial(link = "logit"), data = defensive_dat)

(dtrials_aic <- aictab(list("Wing ornaments x habitat type" = dtrials_intx, "Habitat type" = dtrials_sitetype, "Intercept" = dtrials_intercept)))
# Model selection based on AICc:
# 
#                               K    AICc Delta_AICc AICcWt Cum.Wt      LL
# Intercept                     6 1775.97       0.00   0.65   0.65 -881.93
# Habitat type                  7 1777.49       1.52   0.30   0.96 -881.67
# Wing ornaments x habitat type 9 1781.47       5.51   0.04   1.00 -881.62

evidence(dtrials_aic, model.high = "Intercept", model.low = "Habitat type") 
# 2.14
evidence(dtrials_aic, model.high = "Intercept", model.low = "Wing ornaments x habitat type") 
# 15.69


# Parameter estimates
emmeans(dtrials_intercept, ~ 1, type = 'response', infer = c(TRUE, FALSE)) 
#  1        prob     SE  df asymp.LCL asymp.UCL
#  overall 0.297 0.0424 Inf     0.221     0.386
# 
# Confidence level used: 0.95 
# Intervals are back-transformed from the logit scale  

emmeans(dtrials_sitetype, pairwise ~ sitetype, type = 'response', infer = c(TRUE, FALSE))$contrasts
#   contrast          odds.ratio    SE  df asymp.LCL asymp.UCL
#  Burned / Unburned       1.26 0.403 Inf     0.674      2.36
# 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log odds ratio scale

emmeans(dtrials_intx, pairwise ~ sitetype | m_wing_color, type = 'response', infer = c(TRUE, FALSE))$contrasts 
# m_wing_color = n:
#  contrast          odds.ratio    SE  df asymp.LCL asymp.UCL
#  Burned / Unburned       1.21 0.523 Inf     0.520      2.83
# 
# m_wing_color = y:
#  contrast          odds.ratio    SE  df asymp.LCL asymp.UCL
#  Burned / Unburned       1.26 0.407 Inf     0.669      2.37
# 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log odds ratio scale 


###############################
# Table S6 & main text: generalized linear mixed-effects models of the probability of observing interspecific fights
###############################

# Test hypotheses using AICc model comparison
intxtrials_intx <- glmer(cbind(interspecific, total_fights - interspecific) ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), family = binomial(link = "logit"), data = fight_type_dat)
intxtrials_sitetype <- glmer(cbind(interspecific, total_fights - interspecific) ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), family = binomial(link = "logit"), data = fight_type_dat)
intxtrials_intercept <- glmer(cbind(interspecific, total_fights - interspecific) ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), family = binomial(link = "logit"), data = fight_type_dat)

(intxtrials_aic <- aictab(list("Wing ornaments x habitat type" = intxtrials_intx, "Habitat type" = intxtrials_sitetype, "Intercept" = intxtrials_intercept)))
# Model selection based on AICc:
# 
#                               K    AICc Delta_AICc AICcWt Cum.Wt      LL
# Wing ornaments x habitat type 9  995.23       0.00   0.84   0.84 -488.39
# Habitat type                  7  999.23       4.00   0.11   0.96 -492.48
# Intercept                     6 1001.19       5.96   0.04   1.00 -494.49

evidence(intxtrials_aic, model.high = "Wing ornaments x habitat type", model.low = "Habitat type") 
# 7.39 
evidence(intxtrials_aic, model.high = "Wing ornaments x habitat type", model.low = "Intercept") 
# 19.71


# Parameter estimates
emmeans(intxtrials_intx, pairwise ~ sitetype | m_wing_color, type = 'response', infer = c(TRUE, FALSE))$contrasts 
# m_wing_color = n:
#  contrast          odds.ratio    SE  df asymp.LCL asymp.UCL
#  Burned / Unburned       1.03 0.766 Inf     0.242      4.42
# 
# m_wing_color = y:
#  contrast          odds.ratio    SE  df asymp.LCL asymp.UCL
#  Burned / Unburned       4.77 2.620 Inf     1.623     14.00

# Confidence level used: 0.95 
# Intervals are back-transformed from the log odds ratio scale

emmeans(intxtrials_sitetype, pairwise ~ sitetype, type = 'response', infer = c(TRUE, FALSE))$contrasts 
#  contrast          odds.ratio   SE  df asymp.LCL asymp.UCL
#  Burned / Unburned       3.41 1.92 Inf      1.13      10.31
# 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log odds ratio scale 

emmeans(intxtrials_intercept, ~ 1, type = 'response', infer = c(TRUE, FALSE)) 
#  1        prob    SE  df asymp.LCL asymp.UCL
#  overall 0.309 0.119 Inf      0.13     0.572
# 
# Confidence level used: 0.95 
# Intervals are back-transformed from the logit scale 


###############################
# Table S7 & main text: linear mixed-effects models of log-transformed mean fight duration weighted by the # observations contributing to the mean
###############################

# Test hypotheses using AICc model comparison - fit linear mixed-effects models using maximum likelihood for comparison 
ML_mean_duration_wt_intx <- lmer(log(mean_duration_seconds) ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, weights = N, data = mean_duration_dat)
ML_mean_duration_wt_sitetype <- lmer(log(mean_duration_seconds) ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, weights = N, data = mean_duration_dat)
ML_mean_duration_wt_intercept <- lmer(log(mean_duration_seconds) ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, weights = N, data = mean_duration_dat)

(mean_duration_wt_aic <- aictab(list("Wing ornaments x habitat type" = ML_mean_duration_wt_intx, "Habitat type" = ML_mean_duration_wt_sitetype, "Intercept" = ML_mean_duration_wt_intercept)))
# Model selection based on AICc:
# 
#                                K   AICc Delta_AICc AICcWt Cum.Wt      LL
# Wing ornaments x habitat type 10 792.74       0.00   0.59   0.59 -386.09
# Habitat type                   8 793.78       1.04   0.35   0.94 -388.71
# Intercept                      7 797.29       4.56   0.06   1.00 -391.51

evidence(mean_duration_wt_aic, model.high = "Wing ornaments x habitat type", model.low = "Habitat type") 
# 1.69 
evidence(mean_duration_wt_aic, model.high = "Wing ornaments x habitat type", model.low = "Intercept") 
# 9.77


# Parameter estimates - refit linear mixed-effects models using restricted maximum likelihood
mean_duration_wt_intx <- lmer(log(mean_duration_seconds) ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), weights = N, data = mean_duration_dat)
emmeans(mean_duration_wt_intx, pairwise ~ sitetype | m_wing_color, type = 'response', infer = c(TRUE, FALSE))$contrasts
# m_wing_color = n:
#  contrast          ratio     SE    df lower.CL upper.CL
#  Burned / Unburned 1.019 0.2220 109.0    0.661     1.57
# 
# m_wing_color = y:
#  contrast          ratio     SE    df lower.CL upper.CL
#  Burned / Unburned 0.697 0.0968  62.6    0.528     0.92
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log scale 

mean_duration_wt_sitetype <- lmer(log(mean_duration_seconds) ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), weights = N, data = mean_duration_dat)
emmeans(mean_duration_wt_sitetype, pairwise ~ sitetype, type = 'response', infer = c(TRUE, FALSE))$contrasts
#  contrast          ratio    SE   df lower.CL upper.CL
#  Burned / Unburned 0.707 0.106 35.1    0.522    0.957
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log scale

mean_duration_wt_intercept <- lmer(log(mean_duration_seconds) ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), weights = N, data = mean_duration_dat)
emmeans(mean_duration_intercept, ~ 1, type = 'response', infer = c(TRUE, FALSE))
#  1       response    SE   df lower.CL upper.CL
#  overall     2.23 0.861 2.33    0.522     9.56
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log scale


###############################
# Table S8 & main text: linear mixed-effects models mean daily microhabitat temperature
###############################

# Test hypotheses using AICc model comparison - fit linear mixed-effects models using maximum likelihood for comparison 
ML_habitattemp_sitetype <- lmer(temp_mean ~ sitetype + (1|fire), REML = FALSE, data = mean_habitat_dat)
ML_habitattemp_intercept <- lmer(temp_mean ~ 1 + (1|fire), REML = FALSE, data = mean_habitat_dat)

(habitattemp_aic <- aictab(list("Habitat type" = ML_habitattemp_sitetype, "Intercept" = ML_habitattemp_intercept)))
# Model selection based on AICc:
# 
#              K   AICc Delta_AICc AICcWt Cum.Wt      LL
# Habitat type 4 206.96       0.00      1      1  -98.71
# Intercept    3 218.13      11.17      0      1 -105.62

evidence(habitattemp_aic, model.high = "Habitat type", model.low = "Intercept") 
# 265.85


# Parameter estimates - refit linear mixed-effects models using restricted maximum likelihood
habitattemp_sitetype <- lmer(temp_mean ~ sitetype + (1|fire), data = mean_habitat_dat)
emmeans(habitattemp_sitetype, pairwise ~ sitetype, infer = c(TRUE, FALSE))$contrasts 
#  contrast          estimate   SE df lower.CL upper.CL
#  Burned - Unburned     8.48 2.17 28     4.05    12.92
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 

habitattemp_intercept <- lmer(temp_mean ~ 1 + (1|fire), data = mean_habitat_dat)
emmeans(habitattemp_intercept, ~ 1, infer = c(TRUE, FALSE))
#  1       emmean   SE   df lower.CL upper.CL
#  overall  39.97 2.82 1.99    27.74    52.19
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 


###############################
# Table S9 & main text: linear mixed-effects models of dragonfly maximum body temperature
###############################

# Test hypotheses using AICc model comparison - fit linear mixed-effects models using maximum likelihood for comparison 
ML_max_bodytemp_intx <- lmer(bodytemp_max ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, data = mean_bodytemp_dat)
ML_max_bodytemp_sitetype <- lmer(bodytemp_max ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, data = mean_bodytemp_dat)
ML_max_bodytemp_intercept <- lmer(bodytemp_max ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), REML = FALSE, data = mean_bodytemp_dat)

(max_bodytemp_aic <- aictab(list("Wing ornaments x habitat type" = ML_max_bodytemp_intx, "Habitat type" = ML_max_bodytemp_sitetype, "Intercept" = ML_max_bodytemp_intercept)))
# Model selection based on AICc:
# 
#                                K   AICc Delta_AICc AICcWt Cum.Wt      LL
# Wing ornaments x habitat type 10 346.13       0.00   0.65   0.65 -160.82
# Habitat type                   8 348.71       2.58   0.18   0.83 -164.94
# Intercept                      7 348.76       2.63   0.17   1.00 -166.30

evidence(max_bodytemp_aic, model.high = "Wing ornaments x habitat type", model.low = "Intercept") 
# 3.73
evidence(max_bodytemp_aic, model.high = "Wing ornaments x habitat type", model.low = "Habitat type") 
# 3.63


# Parameter estimates - refit linear mixed-effects models using restricted maximum likelihood
max_bodytemp_intx <- lmer(bodytemp_max ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = mean_bodytemp_dat)
emmeans(max_bodytemp_intx, pairwise ~ sitetype | m_wing_color, infer = c(TRUE, FALSE))$contrasts
# m_wing_color = n:
#  contrast          estimate   SE    df lower.CL upper.CL
#  Burned - Unburned     9.04 2.92 17.79     2.91    15.18
# 
# m_wing_color = y:
#  contrast          estimate   SE    df lower.CL upper.CL
#  Burned - Unburned     1.58 2.02  5.35    -3.52     6.68
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 


max_bodytemp_sitetype <- lmer(bodytemp_max ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = mean_bodytemp_dat)
emmeans(max_bodytemp_sitetype, pairwise ~ sitetype, infer = c(TRUE, FALSE))$contrasts 
#  contrast          estimate  SE   df lower.CL upper.CL
#  Burned - Unburned     2.86 1.9 9.48    -1.41     7.12
# 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 

max_bodytemp_intercept <- lmer(bodytemp_max ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = mean_bodytemp_dat)
emmeans(max_bodytemp_intercept, ~ 1, infer = c(TRUE, FALSE)) 
        # 1 emmean   SE   df lower.CL upper.CL
# 1 overall  32.83 1.38 1.98    26.82    38.83

# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95



###############################
# Table S10 & main text: generalized linear mixed-effects models of the probability of perching during territorial defense 
###############################

# Test hypotheses using AICc model comparison
thermotrials_intx <- glmer(cbind(perching_obs, total_obs - perching_obs) ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), family = binomial(link = "logit"), data = thermoreg_dat)
thermotrials_sitetype <- glmer(cbind(perching_obs, total_obs - perching_obs) ~ sitetype + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), family = binomial(link = "logit"), data = thermoreg_dat)
thermotrials_intercept <- glmer(cbind(perching_obs, total_obs - perching_obs) ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), family = binomial(link = "logit"), data = thermoreg_dat)

(thermotrials_aic <- aictab(list("Wing ornaments x habitat type" = thermotrials_intx, "Habitat type" = thermotrials_sitetype, "Intercept" = thermotrials_intercept)))
# Model selection based on AICc:
# 
#                               K    AICc Delta_AICc AICcWt Cum.Wt      LL
# Wing ornaments x habitat type 9 1635.10       0.00   0.81   0.81 -808.43
# Intercept                     6 1639.28       4.18   0.10   0.91 -813.59
# Habitat type                  7 1639.54       4.44   0.09   1.00 -812.70

evidence(thermotrials_aic, model.high = "Wing ornaments x habitat type", model.low = "Intercept") 
# 8.09
evidence(thermotrials_aic, model.high = "Wing ornaments x habitat type", model.low = "Habitat type") 
# 9.21


# Parameter estimates
emmeans(thermotrials_intx, pairwise ~ sitetype | m_wing_color, type = 'response', infer = c(TRUE, FALSE))$contrasts 
# m_wing_color = n:
#  contrast          odds.ratio    SE  df asymp.LCL asymp.UCL
#  Burned / Unburned      0.842 0.489 Inf     0.270      2.63
# 
# m_wing_color = y:
#  contrast          odds.ratio    SE  df asymp.LCL asymp.UCL
#  Burned / Unburned      1.925 0.870 Inf     0.794      4.67
# 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log odds ratio scale 

emmeans(thermotrials_intercept, ~ 1, type = 'response', infer = c(TRUE, FALSE)) 
#  1         prob     SE  df asymp.LCL asymp.UCL
#  overall 0.0499 0.0397 Inf      0.01     0.213
# 
# Confidence level used: 0.95 
# Intervals are back-transformed from the logit scale

emmeans(thermotrials_sitetype, pairwise ~ sitetype, type = 'response', infer = c(TRUE, FALSE))$contrasts
#  contrast          odds.ratio   SE  df asymp.LCL asymp.UCL
#  Burned / Unburned       1.94 0.95 Inf      0.74      5.07
# 
# Confidence level used: 0.95 
# Intervals are back-transformed from the log odds ratio scale 


###############################
# Table S11 & main text: generalized linear models of the percent of aquatic vegetation cover (defensible mating habitat)
###############################

# Test hypotheses using AICc model comparison- fit using maximum likelihood for comparison
ML_prop_veg_sitetype <- glmmTMB(prop_area_veg ~ sitetype, REML = FALSE, family = beta_family(link = "logit"), data = territory_dat)
ML_prop_veg_intercept <- glmmTMB(prop_area_veg ~ 1, REML = FALSE, family = beta_family(link = "logit"), data = territory_dat)

(prop_veg_aic <- aictab(list("Habitat type" = ML_prop_veg_sitetype, "Intercept" = ML_prop_veg_intercept)))
# Model selection based on AICc:
# 
#              K AICc Delta_AICc AICcWt Cum.Wt   LL
# Habitat type 3 2.51       0.00   0.72   0.72 3.46
# Intercept    2 4.37       1.86   0.28   1.00 0.57

evidence(prop_veg_aic, model.high = "Habitat type", model.low = "Intercept") 
# 2.53


# Parameter estimates - refit using restricted maximum likelihood
prop_veg_sitetype <- glmmTMB(prop_area_veg ~ sitetype, family = beta_family(link = "logit"), data = territory_dat)
prop_veg_intercept <- glmmTMB(prop_area_veg ~ 1, family = beta_family(link = "logit"), data = territory_dat)

# Use regrid = "response" to transform the estimates from logit scale back to proportions and then calculate the difference, then multiply estimates by 100 to convert to percentages 
emmeans(prop_veg_sitetype, pairwise ~ sitetype, regrid = "response", infer = c(TRUE, FALSE))$contrasts %>% as.data.frame() %>% mutate(across(c(estimate, SE, asymp.LCL, asymp.UCL), ~ .x * 100))  
#            contrast estimate       SE  df asymp.LCL asymp.UCL
# 1 Burned - Unburned 36.42349 12.41577 Inf  12.08903  60.75795

emmeans(prop_veg_intercept, ~ 1, regrid = "response", infer = c(TRUE, FALSE))  %>% as.data.frame() %>% mutate(across(c(response, SE, asymp.LCL, asymp.UCL), ~ .x * 100))  
# 1 response       SE  df asymp.LCL asymp.UCL
# 1 overall 41.23624 7.926831 Inf  25.69994  56.77255


###############################
# Table S12 & main text: linear models of body condition 
###############################

### L. proxima (Belted whiteface = BW)
# Test hypotheses using AICc model comparison
BW_condition_sitetype <- lm(condition ~ sitetype, na.action = na.fail, data = condition_dat, subset = genus_species == "Leucorrhinia_proxima")
BW_condition_intercept <- lm(condition ~ 1, na.action = na.fail, data = condition_dat, subset = genus_species == "Leucorrhinia_proxima")

(BW_condition_aic <- aictab(list("Habitat type" = BW_condition_sitetype, "Intercept" = BW_condition_intercept))) 
# Model selection based on AICc:
# 
#              K   AICc Delta_AICc AICcWt Cum.Wt    LL
# Intercept    2 -51.78       0.00   0.58   0.58 28.19
# Habitat type 3 -51.17       0.61   0.42   1.00 29.22

evidence(BW_condition_aic, model.high = "Intercept", model.low = "Habitat type") 
# 1.35


# Parameter estimates
emmeans(BW_condition_sitetype, pairwise ~ sitetype, infer = c(TRUE, FALSE))$contrasts # Main text
#  contrast          estimate     SE df lower.CL upper.CL
#  Burned - Unburned  -0.0504 0.0359 21   -0.125   0.0244
# 
# Confidence level used: 0.95 

emmeans(BW_condition_intercept, ~ 1, infer = c(TRUE, FALSE)) # Table S12
#  1       emmean     SE df lower.CL upper.CL
#  overall      0 0.0151 22  -0.0314   0.0314
# 
# Confidence level used: 0.95 



### L. quadrimaculata (Four-spotted skimmer = FSS)
# Test hypotheses using AICc model comparison
FSS_condition_sitetype <- lm(condition ~ sitetype, na.action = na.fail, data = condition_dat, subset = genus_species == "Libellula_quadrimaculata")
FSS_condition_intercept <- lm(condition ~ 1, na.action = na.fail, data = condition_dat, subset = genus_species == "Libellula_quadrimaculata")

(FSS_condition_aic <- aictab(list("Habitat type" = FSS_condition_sitetype, "Intercept" = FSS_condition_intercept)))
# Model selection based on AICc:
# 
#              K   AICc Delta_AICc AICcWt Cum.Wt    LL
# Intercept    2 -23.99       0.00   0.53   0.53 14.13
# Habitat type 3 -23.74       0.25   0.47   1.00 15.14

evidence(FSS_condition_aic, model.high = "Intercept", model.low = "Habitat type") 
# 1.13


# Parameter estimates
emmeans(FSS_condition_sitetype, pairwise ~ sitetype, infer = c(TRUE, FALSE))$contrasts # Main text
# contrast          estimate     SE df lower.CL upper.CL
# Burned - Unburned    0.104 0.0737 46  -0.0445    0.252
#
# Confidence level used: 0.95 

emmeans(FSS_condition_intercept, ~ 1, infer = c(TRUE, FALSE)) # Table S12
#  1       emmean     SE df lower.CL upper.CL
#  overall      0 0.0263 47  -0.0529   0.0529
# 
# Confidence level used: 0.95 



### S. internum (Cherry-faced meadowhawk = CM)
# Test hypotheses using AICc model comparison
CM_condition_sitetype <- lm(condition ~ sitetype, na.action = na.fail, data = condition_dat, subset = genus_species == "Sympetrum_internum")
CM_condition_intercept <- lm(condition ~ 1, na.action = na.fail, data = condition_dat, subset = genus_species == "Sympetrum_internum")

(CM_condition_aic <- aictab(list("Habitat type" = CM_condition_sitetype, "Intercept" = CM_condition_intercept)))
# Model selection based on AICc:
# 
#              K    AICc Delta_AICc AICcWt Cum.Wt     LL
# Intercept    2 -204.53       0.00   0.74   0.74 104.32
# Habitat type 3 -202.43       2.11   0.26   1.00 104.32

evidence(CM_condition_aic, model.high = "Intercept", model.low = "Habitat type") 
# 2.87


# Parameter estimates
emmeans(CM_condition_sitetype, pairwise ~ sitetype, infer = c(TRUE, FALSE))$contrasts # Main text
#  contrast           estimate     SE  df lower.CL upper.CL
#  Burned - Unburned -0.000499 0.0247 116  -0.0495   0.0485
# 
# Confidence level used: 0.95

emmeans(CM_condition_intercept, ~ 1, infer = c(TRUE, FALSE)) # Table S12
#  1          emmean      SE  df lower.CL upper.CL
#  overall -7.67e-18 0.00924 117  -0.0183   0.0183
# 
# Confidence level used: 0.95 



#####################################################################
### Figures
#####################################################################

###############################
# Figure S2: Temporal autocorrelation check for habitat temperature model
###############################

# Open graphics device and specify figure dimensions and resolution
png("acf_fig.png", width = 84, height = 84, units = "mm", res = 600, pointsize = 9)

# Format plot appearance
par(family = "serif", mar = c(3.5, 3.5, 1, 0.5), mgp = c(2, 0.5, 0), tcl = -0.25, bty = "l")

# Compute and plot ACF of model residuals
acf(residuals(habitattemp_sitetype), main = "", xlab = "Lag", ylab = "ACF")

# Close graphics device and save figure
dev.off()


###############################
# Figure 2a: Probability of all fights 
###############################

### Bootstrap the 95% CIs for the model in the main text

# Main text model of the probability of interspecific fights vs intraspecific fights
dtrials_intercept <- glmer(cbind(defensive_obs, total_obs - defensive_obs) ~ 1 + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), family = binomial(link = "logit"), data = defensive_dat)

# Create the prediction data frame
dtrials_intercept.frame <- data.frame(1)

# Predicted fixed effect (predicted probability) from the binomial model
dtrials_intercept.frame$pred <- predict(dtrials_intercept, newdata = dtrials_intercept.frame, re.form = NA, type = "response")

# Define bootstrap function for the predictions
dtrials_intercept.myFunc <- function(model) {
  predict(model, newdata = dtrials_intercept.frame, re.form = NA, type = "response") # type ='response = back transformed
}

### Run bootstrap
dtrials_intercept.boot <- bootMer(dtrials_intercept, FUN = dtrials_intercept.myFunc, nsim = 500, seed = 123, use.u = TRUE, type = "parametric")

# Calculate the 2.5th and 97.5th percentiles (confidence intervals)
dtrials_intercept.pred.boot <- t(apply(dtrials_intercept.boot$t, 2, quantile, probs = c(0.025, 0.975)))
dtrials_intercept.frame$lci <- dtrials_intercept.pred.boot[, 1]
dtrials_intercept.frame$uci <- dtrials_intercept.pred.boot[, 2]

# Calculate standard error
dtrials_intercept.frame$se <- apply(dtrials_intercept.boot$t, 2, sd)

# Inspect prediction frame
head(dtrials_intercept.frame)

# Create proportions to display raw jittered points
defensive_dat$defensive_prop <- defensive_dat$defensive_obs / defensive_dat$total_obs

# Plot: Probability of observing fights
dtrials_fig <- ggplot(dtrials_intercept.frame, aes(x = "Overall estimate", y = pred)) +
  geom_jitter(data = defensive_dat, aes(x = "Overall estimate", y = defensive_prop), position = position_jitter(seed = 12, width = 0.2, height = 0), alpha = 0.05) +
  geom_errorbar(aes(ymin = lci, ymax = uci), linewidth = 0.6, width = 0, position = position_dodge(0.6), color = "black") +
  geom_point(size = 2.75, shape = 18, position = position_dodge(0.6)) +
  labs(x = NULL, y = "Probability of observing fights", tag = expression(plain("(")*italic(a)*plain(")"))) +
  scale_x_discrete(labels = "All fights", expand = expansion(add = 0.15)) +
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.25, 0.5, 0.75, 1.0), labels = c("0", "0.25", "0.50", "0.75", "1.00"), expand = expansion(mult = c(0.02, 0.02))) +
  theme_minimal()


###############################
# Figure 2b: Probability of interspecific fights 
###############################

### Bootstrap the 95% CIs for the model in the main text

# Main text model of the probability of interspecific fights vs intraspecific fights
intxtrials_intx <- glmer(cbind(interspecific, total_fights - interspecific) ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), family = binomial(link = "logit"), data = fight_type_dat)

# Create the prediction data frame using all combinations of fixed effects
intxtrials_intx.frame <- expand.grid(sitetype = c("Burned", "Unburned"), m_wing_color = c("n", "y"))

# Predicted fixed effects (predicted probabilities) for the new data (prediction data frame) from the binomial model
intxtrials_intx.frame$pred <- predict(intxtrials_intx, newdata = intxtrials_intx.frame, re.form = NA, type = "response") 

# Define bootstrap function for the predictions
intxtrials_intx.myFunc <- function(model) {
  predict(model, newdata = intxtrials_intx.frame, re.form = NA, type = "response") 
}

### Run bootstrap
intxtrials_intx.boot <- bootMer(intxtrials_intx, FUN = intxtrials_intx.myFunc, nsim = 500, seed = 123, use.u = TRUE, type = "parametric")

# Calculate the 2.5th and 97.5th percentiles (confidence intervals) of bootstrapped predictions
intxtrials_intx.pred.boot <- t(apply(intxtrials_intx.boot$t, 2, quantile, probs = c(0.025, 0.975)))
intxtrials_intx.frame$lci <- intxtrials_intx.pred.boot[, 1]  # lower bound of CI
intxtrials_intx.frame$uci <- intxtrials_intx.pred.boot[, 2]  # upper bound of CI

# Calculate the standard error of bootstrapped predictions
intxtrials_intx.frame$se <- apply(intxtrials_intx.boot$t, 2, sd)

# Inspect the bootstrapped prediction frame
head(intxtrials_intx.frame)

# Reorder factor levels for plotting
intxtrials_intx.frame$m_wing_color <- factor(intxtrials_intx.frame$m_wing_color, levels = c("y", "n"))
fight_type_dat$m_wing_color <- factor(fight_type_dat$m_wing_color, levels = c("y", "n"))

# Create proportions to display raw jittered points
fight_type_dat$interspecific_prop <- fight_type_dat$interspecific / fight_type_dat$total_fights

# Plot: Probability of interspecific fights
intxtrials_fig <- ggplot(intxtrials_intx.frame, aes(x = m_wing_color, y = pred, color = sitetype, group = sitetype)) +
  geom_jitter(data = fight_type_dat, aes(x = m_wing_color, y = interspecific_prop, color = sitetype), position = position_jitterdodge(seed = 12, dodge.width = 0.6, jitter.width = 0.3), alpha = 0.15) +
  geom_errorbar(aes(ymin = lci, ymax = uci), linewidth = 0.5, width = 0, position = position_dodge(0.6), color = "black") +
  geom_point(size = 2.5, shape = 15, position = position_dodge(0.6)) +
  labs(x = NULL, y = "Probability of interspecific fights", color = NULL, tag = expression(plain("(")*italic(b)*plain(")"))) +
  scale_colour_manual(values = c("firebrick4", "turquoise3"), labels = c("Burned habitat", "Unburned habitat")) +
  scale_x_discrete(limits = c("y", "n"), labels = c("Wing\nornaments", "No wing\nornaments"), expand = expansion(mult = c(0.05, 0.05))) +
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.25, 0.5, 0.75, 1.0), labels = c("0", "0.25", "0.50", "0.75", "1.00"), expand = expansion(mult = c(0.02, 0.02))) +
  theme_minimal()


###############################
# Figure 2c: Log-transformed mean fight duration weighted by the # observations contributing to the mean
###############################

### Bootstrap the 95% CIs for the model in the main text

# Main text model of fight duration
mean_duration_wt_intx <- lmer(log(mean_duration_seconds) ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), weights = N, data = mean_duration_dat)

# Create the data frame for prediction with all combinations
mean_duration_wt_intx.frame <- expand.grid(sitetype = c('Burned', 'Unburned'), m_wing_color = c('n', 'y'))

# Predicted fixed effects for the new prediction data frame from the mixed-effects model
# Since we fit log(mean_duration_seconds) in the model, the predictions are pred_log_mean_duration_seconds
mean_duration_wt_intx.frame$pred_log_mean_duration_seconds <- predict(mean_duration_wt_intx, newdata = mean_duration_wt_intx.frame, re.form = NA)

# Back-transform predictions to seconds
mean_duration_wt_intx.frame$pred_mean_duration_seconds <- exp(mean_duration_wt_intx.frame$pred_log_mean_duration_seconds)

# Define bootstrap function for the predictions
mean_duration_wt_intx.myFunc <- function(mm) {
  predict(mm, newdata = mean_duration_wt_intx.frame, re.form = NA)
}

### Run bootstrap
mean_duration_wt_intx.boot <- bootMer(mean_duration_wt_intx, FUN = mean_duration_wt_intx.myFunc, seed = 123, use.u = TRUE, type = 'parametric', nsim = 500)

# Calculate the standard error of bootstrapped predictions
mean_duration_wt_intx.frame$se <- apply(exp(mean_duration_wt_intx.boot$t), MARGIN = 2, FUN = sd)

# Calculate the 2.5th and 97.5th percentiles of bootstrapped predictions (still on log scale)
mod.pred.mean_duration_wt_intx.boot <- t(apply(mean_duration_wt_intx.boot$t, MARGIN = 2, FUN = quantile, probs = c(0.025, 0.975)))

# Back-transform confidence intervals from log to response scale
mean_duration_wt_intx.frame$lci <- exp(mod.pred.mean_duration_wt_intx.boot[,1])
mean_duration_wt_intx.frame$uci <- exp(mod.pred.mean_duration_wt_intx.boot[,2])

# Inspect the bootstrapped prediction frame
head(mean_duration_wt_intx.frame) 

# Reorder factor levels for plotting
mean_duration_wt_intx.frame$m_wing_color <- factor(mean_duration_wt_intx.frame$m_wing_color, levels = c("y", "n"))
mean_duration_dat$m_wing_color <- factor(mean_duration_dat$m_wing_color, levels = c("y", "n"))

# Plot: Mean fight duration
duration_fig <- ggplot(mean_duration_wt_intx.frame, aes(x = m_wing_color, y = pred_mean_duration_seconds, color = sitetype, group = sitetype)) +
  geom_jitter(data = mean_duration_dat, aes(x = m_wing_color, y = mean_duration_seconds, color = sitetype), position = position_jitterdodge(seed = 12, dodge.width = 0.6, jitter.width = 0.3), alpha = 0.15) +
  geom_errorbar(aes(ymin = lci, ymax = uci), linewidth = 0.5, width = 0, position = position_dodge(0.6), color = "black") +
  geom_point(size = 2.5, shape = 15, position = position_dodge(0.6)) +
  labs(x = NULL, y = "Mean fight duration (s)", color = NULL, tag = expression(plain("(")*italic(c)*plain(")"))) +
  scale_colour_manual(values = c("firebrick4", "turquoise3"), labels = c("Burned habitat", "Unburned habitat")) +
  scale_x_discrete(limits = c("y", "n"), labels = c("Wing\nornaments", "No wing\nornaments"), expand = expansion(mult = c(0.05, 0.05))) +
  coord_cartesian(ylim = c(0, 10)) +
  scale_y_continuous(breaks = c(0, 2.5, 5.0, 7.5, 10), labels = c("0", "2.5", "5.0", "7.5", "10.0"), expand = expansion(mult = c(0.02, 0.02))) +
  theme_minimal()


###############################
# Figure 3a: Mean daily microhabitat temperature
###############################

### Bootstrap the 95% CIs for the model in the main text

# Main text model of habitat temperature
habitattemp_sitetype <- lmer(temp_mean ~ sitetype + (1|fire), data = mean_habitat_dat)

# Create the data frame for prediction with all combinations
habitattemp_sitetype.frame <- expand.grid(sitetype = c('Burned', 'Unburned'))

# Predicted fixed effects for the new prediction data frame from the mixed-effects model
habitattemp_sitetype.frame$pred <- predict(habitattemp_sitetype, newdata = habitattemp_sitetype.frame, re.form = NA)

# Define bootstrap function for the predictions
habitattemp_sitetype.myFunc <- function(mm) {
  predict(mm, newdata = habitattemp_sitetype.frame, re.form = NA)
}

### Run bootstrap
habitattemp_sitetype.boot <- bootMer(habitattemp_sitetype, FUN = habitattemp_sitetype.myFunc, seed = 123, use.u = TRUE, type = 'parametric', nsim = 500)

# Calculate the standard error of bootstrapped predictions
habitattemp_sitetype.frame$se <- apply(habitattemp_sitetype.boot$t, MARGIN = 2, FUN = sd)

# Calculate the 2.5th and 97.5th percentiles of bootstrapped predictions
mod.pred.habitattemp_sitetype.boot <- t(apply(habitattemp_sitetype.boot$t, MARGIN = 2, FUN = quantile, probs = c(0.025, 0.975)))
habitattemp_sitetype.frame$lci <- mod.pred.habitattemp_sitetype.boot[,1] # lower bound of CI
habitattemp_sitetype.frame$uci <- mod.pred.habitattemp_sitetype.boot[,2] # upper bound of CI

# Inspect the bootstrapped prediction frame
head(habitattemp_sitetype.frame) 

# Plot: Mean habitat temperature
habitattemp_fig <- ggplot(habitattemp_sitetype.frame, aes(x = sitetype, y = pred, color = sitetype, group = sitetype)) +
  geom_jitter(data = mean_habitat_dat, aes(x = sitetype, y = temp_mean, color = sitetype), position = position_jitterdodge(seed = 12, dodge.width = 0.6, jitter.width = 0.3), alpha = 0.15) +
  geom_errorbar(aes(ymin = lci, ymax = uci), linewidth = 0.5, width = 0, position = position_dodge(0.6), color = "black") +
  geom_point(size = 2.5, shape = 15, position = position_dodge(0.6)) +
  labs(x = NULL, y = "Mean habitat temperature (°C)", color = NULL, tag = expression(plain("(")*italic(a)*plain(")"))) +
  scale_colour_manual(values = c("firebrick4", "turquoise3"), labels = c("Burned habitat", "Unburned habitat")) +
  scale_x_discrete(limits = c("Burned", "Unburned"), labels = c("Burned\nhabitat", "Unburned\nhabitat"), expand = expansion(mult = c(0.4, 0.4))) +
  coord_cartesian(ylim = c(24, 50)) +
  scale_y_continuous(breaks = seq(25, 50, 5), expand = expansion(mult = c(0.02, 0.02))) +
  theme_minimal()


###############################
# Figure 3b: Dragonfly maximum body temperature
###############################

### Bootstrap the 95% CIs for the model in the main text

# Main text model of dragonfly body temperature
max_bodytemp_intx <- lmer(bodytemp_max ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), data = mean_bodytemp_dat)

# Create the data frame for prediction with all combinations
max_bodytemp_intx.frame <- expand.grid(sitetype = c('Burned', 'Unburned'), m_wing_color = c('n', 'y'))

# Predicted fixed effects for the new prediction data frame from the mixed-effects model
max_bodytemp_intx.frame$pred <- predict(max_bodytemp_intx, newdata = max_bodytemp_intx.frame, re.form = NA)

# Define bootstrap function for the predictions
max_bodytemp_intx.myFunc <- function(mm) {
  predict(mm, newdata = max_bodytemp_intx.frame, re.form = NA)
}

### Run bootstrap
max_bodytemp_intx.boot <- bootMer(max_bodytemp_intx, FUN = max_bodytemp_intx.myFunc, seed = 123, use.u = TRUE, type = 'parametric', nsim = 500)

# Calculate the standard error of bootstrapped predictions
max_bodytemp_intx.frame$se <- apply(max_bodytemp_intx.boot$t, MARGIN = 2, FUN = sd)

# Calculate the 2.5th and 97.5th percentiles of bootstrapped predictions
mod.pred.max_bodytemp_intx.boot <- t(apply(max_bodytemp_intx.boot$t, MARGIN = 2, FUN = quantile, probs = c(0.025, 0.975)))
max_bodytemp_intx.frame$lci <- mod.pred.max_bodytemp_intx.boot[,1] # lower bound of CI
max_bodytemp_intx.frame$uci <- mod.pred.max_bodytemp_intx.boot[,2] # upper bound of CI

# Inspect the bootstrapped prediction frame
head(max_bodytemp_intx.frame) 

# Reorder factor levels for plotting
max_bodytemp_intx.frame$m_wing_color <- factor(max_bodytemp_intx.frame$m_wing_color, levels = c("y", "n"))
mean_bodytemp_dat$m_wing_color <- factor(mean_bodytemp_dat$m_wing_color, levels = c("y", "n"))

# Plot: Maximum body temperature
bodytemp_fig <- ggplot(max_bodytemp_intx.frame, aes(x = m_wing_color, y = pred, color = sitetype, group = sitetype)) +
  geom_jitter(data = mean_bodytemp_dat, aes(x = m_wing_color, y = bodytemp_max, color = sitetype), position = position_jitterdodge(seed = 1212, dodge.width = 0.6, jitter.width = 0.3), alpha = 0.15) +
  geom_errorbar(aes(ymin = lci, ymax = uci), linewidth = 0.5, width = 0, position = position_dodge(0.6), color = "black") +
  geom_point(size = 2.5, shape = 15, position = position_dodge(0.6)) +
  labs(x = NULL, y = "Maximum body temperature (°C)", color = NULL, tag = expression(plain("(")*italic(b)*plain(")"))) +
  scale_colour_manual(values = c("firebrick4", "turquoise3"), labels = c("Burned habitat", "Unburned habitat")) +
  scale_x_discrete(limits = c("y", "n"), labels = c("Wing\nornaments", "No wing\nornaments"), expand = expansion(mult = c(0.05, 0.05))) +
  coord_cartesian(ylim = c(24, 50)) +
  scale_y_continuous(breaks = seq(25, 50, 5), expand = expansion(mult = c(0.02, 0.02))) +
  theme_minimal()


###############################
# Figure 3c: Probability of perching during territorial defense
###############################

### Bootstrap the 95% CIs for the model in the main text

# Main text model of the probability of perching during territorial defense
thermotrials_intx <- glmer(cbind(perching_obs, total_obs - perching_obs) ~ sitetype * m_wing_color + (1|fire) + (1|date) + (1|obs_location_id) + (1|genus) + (1|genus_species), family = binomial(link = "logit"), data = thermoreg_dat)

# Create the prediction data frame using all combinations of fixed effects
thermotrials_intx.frame <- expand.grid(sitetype = c("Burned", "Unburned"), m_wing_color = c("n", "y"))

# Predicted fixed effects (predicted probabilities) for the new data (prediction data frame) from the binomial model
thermotrials_intx.frame$pred <- predict(thermotrials_intx, newdata = thermotrials_intx.frame, re.form = NA, type = "response") 

# Define bootstrap function for the predictions
thermotrials_intx.myFunc <- function(model) {
  predict(model, newdata = thermotrials_intx.frame, re.form = NA, type = "response") 
}

### Run bootstrap
thermotrials_intx.boot <- bootMer(thermotrials_intx, FUN = thermotrials_intx.myFunc, nsim = 500, seed = 123, use.u = TRUE, type = "parametric")

# Calculate the standard error of bootstrapped predictions
thermotrials_intx.frame$se <- apply(thermotrials_intx.boot$t, 2, sd)

# Calculate the 2.5th and 97.5th percentiles (confidence intervals) of bootstrapped predictions
thermotrials_intx.pred.boot <- t(apply(thermotrials_intx.boot$t, 2, quantile, probs = c(0.025, 0.975)))
thermotrials_intx.frame$lci <- thermotrials_intx.pred.boot[, 1]  # lower bound of CI
thermotrials_intx.frame$uci <- thermotrials_intx.pred.boot[, 2]  # upper bound of CI

# Inspect the bootstrapped prediction frame
head(thermotrials_intx.frame)

# Reorder factor levels for plotting
thermotrials_intx.frame$m_wing_color <- factor(thermotrials_intx.frame$m_wing_color, levels = c("y", "n"))
thermoreg_dat$m_wing_color <- factor(thermoreg_dat$m_wing_color, levels = c("y", "n"))

# Create proportions to display raw jittered points
thermoreg_dat$perching_prop <- thermoreg_dat$perching_obs / thermoreg_dat$total_obs

# Plot: Probability of perching
thermotrials_fig <- ggplot(thermotrials_intx.frame, aes(x = m_wing_color, y = pred, color = sitetype, group = sitetype)) +
  geom_jitter(data = thermoreg_dat, aes(x = m_wing_color, y = perching_prop, color = sitetype), position = position_jitterdodge(seed = 12, dodge.width = 0.6, jitter.width = 0.3), alpha = 0.15) +
  geom_errorbar(aes(ymin = lci, ymax = uci), linewidth = 0.5, width = 0, position = position_dodge(0.6), color = "black") +
  geom_point(size = 2.5, shape = 15, position = position_dodge(0.6)) +
  labs(x = NULL, y = "Probability of perching", color = NULL, tag = expression(plain("(")*italic(c)*plain(")"))) +
  scale_colour_manual(values = c("firebrick4", "turquoise3"), labels = c("Burned habitat", "Unburned habitat")) +
  scale_x_discrete(limits = c("y", "n"), labels = c("Wing\nornaments", "No wing\nornaments"), expand = expansion(mult = c(0.05, 0.05))) +
  scale_y_continuous(limits = c(0, 1), expand = expansion(mult = c(0.02, 0.02)), trans = scales::pseudo_log_trans(sigma = 0.03), breaks = c(0, 0.1, 0.2, 0.4, 0.6, 0.8, 1.0), labels = c("0", "0.1", "0.2", "0.4", "0.6", "0.8", "1.0")) +
  theme_minimal()


###############################
# Figure 3d: Mating territory
###############################

### Bootstrap the 95% CIs for the model in the main text

# Main text model of mating territory
prop_veg_sitetype <- glmmTMB(prop_area_veg ~ sitetype, family = beta_family(link = "logit"), data = territory_dat)

# Create the data frame for prediction with all combinations
prop_veg_sitetype.frame <- expand.grid(sitetype = c('Burned', 'Unburned'))

# Predicted fixed effects for the new prediction data frame from the mixed-effects model. Use type = "response" to back-transform logit scale predictions to proportions
prop_veg_sitetype.frame$pred <- predict(prop_veg_sitetype, newdata = prop_veg_sitetype.frame, re.form = NA, type = "response")

# Define bootstrap function for the predictions
prop_veg_sitetype.myFunc <- function(mm) {
  predict(mm, newdata = prop_veg_sitetype.frame, re.form = NA, type = "response")
}

### Run bootstrap
prop_veg_sitetype.boot <- bootMer(prop_veg_sitetype, FUN = prop_veg_sitetype.myFunc, seed = 123, use.u = TRUE, type = 'parametric', nsim = 500)

# Calculate the standard error of bootstrapped predictions
prop_veg_sitetype.frame$se <- apply(prop_veg_sitetype.boot$t, MARGIN = 2, FUN = sd)

# Calculate the 2.5th and 97.5th percentiles of bootstrapped predictions
mod.pred.prop_veg_sitetype.boot <- t(apply(prop_veg_sitetype.boot$t, MARGIN = 2, FUN = quantile, probs = c(0.025, 0.975)))
prop_veg_sitetype.frame$lci <- mod.pred.prop_veg_sitetype.boot[,1] # lower bound of CI
prop_veg_sitetype.frame$uci <- mod.pred.prop_veg_sitetype.boot[,2] # upper bound of CI

# Inspect the bootstrapped prediction frame
head(prop_veg_sitetype.frame) 

# Multiply bootstrapped predictions by 100 to display percentages
pct_veg_sitetype.frame <- prop_veg_sitetype.frame %>% as.data.frame() %>% mutate(across(c(pred, se, lci, uci), ~ .x * 100))

# Multiply raw data proportions by 100 to display percentages
territory_dat <- territory_dat %>% mutate(pct_area_veg = prop_area_veg * 100)

# Plot: Pond vegetation cover
prop_veg_fig <- ggplot(pct_veg_sitetype.frame, aes(x = sitetype, y = pred, color = sitetype, group = sitetype)) +
  geom_jitter(data = territory_dat, aes(x = sitetype, y = pct_area_veg, color = sitetype), position = position_jitterdodge(seed = 1234, dodge.width = 0.6, jitter.width = 0.3), alpha = 0.15) +
  geom_errorbar(aes(ymin = lci, ymax = uci), linewidth = 0.5, width = 0, position = position_dodge(0.6), color = "black") +
  geom_point(size = 2.5, shape = 15, position = position_dodge(0.6)) +
  labs(x = NULL, y = "Pond vegetation cover (%)", color = NULL, tag = expression(plain("(")*italic(d)*plain(")"))) +
  scale_colour_manual(values = c("firebrick4", "turquoise3"), labels = c("Burned habitat", "Unburned habitat")) +
  scale_x_discrete(limits = c("Burned", "Unburned"), labels = c("Burned\nhabitat", "Unburned\nhabitat"), expand = expansion(mult = c(0.4, 0.4))) +
  coord_cartesian(ylim = c(0, 100)) +
  scale_y_continuous(breaks = c(0, 25, 50, 75, 100), labels = c("0", "25", "50", "75", "100"), expand = expansion(mult = c(0.02, 0.02))) +
  theme_minimal()


###############################
# Figure S4a: Body condition for L. proxima
###############################

# Habitat type model of body condition  
BW_condition_sitetype <- lm(condition ~ sitetype, na.action = na.fail, data = condition_dat, subset = genus_species == "Leucorrhinia_proxima")

# Extract estimated marginal means and 95% CIs and convert to data frame for plotting
em_BW_condition_sitetype <- emmeans(BW_condition_sitetype, ~ sitetype, infer = c(TRUE, FALSE)) %>% as.data.frame

# Plot: Leucorrhinia proxima
BW_condition_fig <- ggplot(em_BW_condition_sitetype, aes(x = sitetype, y = emmean, color = sitetype, group = sitetype)) +
  geom_jitter(data = subset(condition_dat, genus_species == "Leucorrhinia_proxima"), aes(x = sitetype, y = condition, color = sitetype), position = position_jitterdodge(seed = 1234, dodge.width = 0.6, jitter.width = 0.3), alpha = 0.15) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray70", linewidth = 0.6) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), linewidth = 0.5, width = 0, position = position_dodge(0.6), color = "black") +
  geom_point(size = 2.5, shape = 15, position = position_dodge(0.6)) +
  labs(title = "Leucorrhinia proxima", x = NULL, y = "Body condition (residual mass)", color = NULL) +
  scale_colour_manual(values = c("firebrick4", "turquoise3"), labels = c("Burned habitat", "Unburned habitat")) +
  scale_x_discrete(limits = c("Burned", "Unburned"), labels = c("Burned\nhabitat", "Unburned\nhabitat"), expand = expansion(mult = c(0.4, 0.4))) +
  coord_cartesian(ylim = c(-0.34, 0.44)) +
  scale_y_continuous(breaks = c(-0.2, 0, 0.2, 0.4), labels = c("-0.2", "0", "0.2", "0.4"), expand = c(0.01, 0.01)) +
  annotate("text", x = -Inf, y = Inf, label = "plain('(')*italic(a)*plain(')')", parse = TRUE, hjust = -0.25, vjust = 1.25, size = 9 / ggplot2::.pt, family = "Times New Roman") +
  theme_minimal()


###############################
# Figure S4b: Body condition for L. quadrimaculata
###############################

# Habitat type model of body condition
FSS_condition_sitetype <- lm(condition ~ sitetype, na.action = na.fail, data = condition_dat, subset = genus_species == "Libellula_quadrimaculata")

# Extract estimated marginal means and 95% CIs and convert to data frame for plotting
em_FSS_condition_sitetype <- emmeans(FSS_condition_sitetype, ~ sitetype, infer = c(TRUE, FALSE)) %>% as.data.frame

# Plot: Libellula quadrimaculata
FSS_condition_fig <- ggplot(em_FSS_condition_sitetype, aes(x = sitetype, y = emmean, color = sitetype, group = sitetype)) +
  geom_jitter(data = subset(condition_dat, genus_species == "Libellula_quadrimaculata"), aes(x = sitetype, y = condition, color = sitetype), position = position_jitterdodge(seed = 1234, dodge.width = 0.6, jitter.width = 0.3), alpha = 0.15) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray70", linewidth = 0.6) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), linewidth = 0.5, width = 0, position = position_dodge(0.6), color = "black") +
  geom_point(size = 2.5, shape = 15, position = position_dodge(0.6)) +
  labs(title = "Libellula quadrimaculata", x = NULL, y = "Body condition (residual mass)", color = NULL) +
  scale_colour_manual(values = c("firebrick4", "turquoise3"), labels = c("Burned habitat", "Unburned habitat")) +
  scale_x_discrete(limits = c("Burned", "Unburned"), labels = c("Burned\nhabitat", "Unburned\nhabitat"), expand = expansion(mult = c(0.4, 0.4))) +
  coord_cartesian(ylim = c(-0.34, 0.44)) +
  scale_y_continuous(breaks = c(-0.2, 0, 0.2, 0.4), labels = c("-0.2", "0", "0.2", "0.4"), expand = c(0.01, 0.01)) +
  annotate("text", x = -Inf, y = Inf, label = "plain('(')*italic(b)*plain(')')", parse = TRUE, hjust = -0.25, vjust = 1.25, size = 9 / ggplot2::.pt, family = "Times New Roman") +
  theme_minimal()


###############################
# Figure S4c: Body condition for S. internum
###############################

# Habitat type model of body condition
CM_condition_sitetype <- lm(condition ~ sitetype, na.action = na.fail, data = condition_dat, subset = genus_species == "Sympetrum_internum")

# Extract estimated marginal means and 95% CIs and convert to data frame for plotting
em_CM_condition_sitetype <- emmeans(CM_condition_sitetype, ~ sitetype, infer = c(TRUE, FALSE)) %>% as.data.frame

# Plot: Sympetrum internum
CM_condition_fig <- ggplot(em_CM_condition_sitetype, aes(x = sitetype, y = emmean, color = sitetype, group = sitetype)) +
  geom_jitter(data = subset(condition_dat, genus_species == "Sympetrum_internum"), aes(x = sitetype, y = condition, color = sitetype), position = position_jitterdodge(seed = 1234, dodge.width = 0.6, jitter.width = 0.3), alpha = 0.15) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray70", linewidth = 0.6) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), linewidth = 0.5, width = 0, position = position_dodge(0.6), color = "black") +
  geom_point(size = 2.5, shape = 15, position = position_dodge(0.6)) +
  labs(title = "Sympetrum internum", x = NULL, y = "Body condition (residual mass)", color = NULL) +
  scale_colour_manual(values = c("firebrick4", "turquoise3"), labels = c("Burned habitat", "Unburned habitat")) +
  scale_x_discrete(limits = c("Burned", "Unburned"), labels = c("Burned\nhabitat", "Unburned\nhabitat"), expand = expansion(mult = c(0.4, 0.4))) +
  coord_cartesian(ylim = c(-0.34, 0.44)) +
  scale_y_continuous(breaks = c(-0.2, 0, 0.2, 0.4), labels = c("-0.2", "0", "0.2", "0.4"), expand = c(0.01, 0.01)) +
  annotate("text", x = -Inf, y = Inf, label = "plain('(')*italic(c)*plain(')')", parse = TRUE, hjust = -0.25, vjust = 1.25, size = 9 / ggplot2::.pt, family = "Times New Roman") +
  theme_minimal()



### Combine individual plots into figures 2, 3, and S4 ###

## Uncomment the code below to map the font name before defining the formatting in figs_theme. Disregard if Times New Roman isn't necessary
## Windows:
# windowsFonts(`Times New Roman` = windowsFont("TT Times New Roman"))
# windowsFonts() # Check that it worked
## macOS:
# grDevices::quartzFonts(TimesNewRoman = grDevices::quartzFont(c("TimesNewRomanPSMT", "TimesNewRomanPS-BoldMT", "TimesNewRomanPS-ItalicMT", "TimesNewRomanPS-BoldItalicMT")))


figs_theme <- theme(text = element_text(size = 9, family = "Times New Roman"), # macOS: family = "TimesNewRoman"
                    plot.title = element_blank(),
                    axis.title.x = element_blank(),
                    axis.title.y = element_text(size = 9, margin = margin(r = 2, unit = "mm")),
                    axis.text.x = element_text(size = 9, color = "black"),
                    axis.text.y = element_text(size = 9, color = "black"),
                    axis.text.x.bottom = element_text(margin = margin(t = 1)),
                    axis.text.y.left = element_text(margin = margin(r = 1)),
                    legend.title = element_blank(),
                    legend.text = element_text(size = 9, margin = margin(l = 0)),
                    legend.key.size = unit(3.8, "mm"),
                    legend.key.spacing.x = unit(2.5, "mm"),
                    legend.margin = margin(0, 0, 3, 0),
                    legend.box.spacing = unit(0.25, "mm"),
                    axis.ticks = element_line(color = "black", linewidth = 0.3),
                    axis.ticks.length = unit(1.25, "mm"),
                    axis.line.x.top = element_blank(),
                    axis.line.y.right = element_blank(),
                    axis.line.x.bottom = element_line(color = "black", linewidth = 0.3),
                    axis.line.y.left = element_line(color = "black", linewidth = 0.3),
                    panel.border = element_blank(),
                    panel.grid = element_blank(),
                    panel.background = element_rect(fill = "white", color = NA),
                    plot.margin = margin(2, 2, 0, 2),
                    plot.background = element_rect(fill = "white", color = NA))


#####################################
# Figure 2: Territorial behavior
#####################################

### Combine territorial behavior figures ###
combined_trials_fig <- wrap_plots(
  dtrials_fig + figs_theme + theme(plot.margin = margin(4, 0, 0, 0.7, unit = "mm"), legend.position = "none"),
  intxtrials_fig + figs_theme + theme(plot.margin = margin(4, 0, 0, 0, unit = "mm"), legend.position = "none"),
  duration_fig + figs_theme + theme(plot.margin = margin(4, 0.7, 0, 0, unit = "mm"), legend.position = "inside", legend.position.inside = c(1, 1), legend.justification.inside = c(1, -0.3), legend.direction = "horizontal", legend.margin = margin(0, 0, 0, 0)),
  design = "A#B#C",
  widths = grid::unit(c(0.5, 1.25, 1, 1.25, 1), c("null", "mm", "null", "mm", "null")), guides = "keep") +
  plot_annotation(theme = theme(plot.margin = margin(1, 0, 0, 0, unit = "mm"))) &
  theme(plot.tag = element_text(size = 9, family = "Times New Roman", face = "plain", hjust = 0, vjust = -0.5), plot.tag.location = "plot", plot.tag.position = c(0, 1))

ggsave("combined_trials_fig.png", combined_trials_fig, width = 165, height = 105, units = "mm", dpi = 600)


#####################################
# Figure 3: Habitat and thermoregulation
#####################################

### Combine habitat and thermoregulation figures ###
combined_habitat_fig <- wrap_plots(
  A = habitattemp_fig + figs_theme + theme(plot.margin = margin(4, 0, 0, 0.7, unit = "mm"), legend.position = "none"),
  B = bodytemp_fig + figs_theme + theme(plot.margin = margin(4, 0.7, 0, 0, unit = "mm"), legend.position = "inside", legend.position.inside = c(1, 1), legend.justification.inside = c(1, -0.3), legend.direction = "horizontal", legend.margin = margin(0, 0, 0, 0)),
  C = thermotrials_fig + figs_theme + theme(plot.margin = margin(4, 0, 0, 0.7, unit = "mm"), legend.position = "none"),
  D = prop_veg_fig + figs_theme + theme(plot.margin = margin(4, 0.7, 0, 0, unit = "mm"), legend.position = "none"),
  design = "A#B\n###\nC#D",
  widths = grid::unit(c(1, 1.25, 1), c("null", "mm", "null")),
  heights = grid::unit(c(1, 1.25, 1), c("null", "mm", "null")), guides = "keep") +
  plot_annotation(theme = theme(plot.margin = margin(1, 0, 0, 0, unit = "mm"))) &
  theme(plot.tag = element_text(size = 9, family = "Times New Roman", face = "plain", hjust = 0, vjust = -0.5), plot.tag.location = "plot", plot.tag.position = c(0, 1))

ggsave("combined_habitat_fig.png", combined_habitat_fig, width = 165, height = 125, units = "mm", dpi = 600)


#####################################
# Figure S4: Body condition
#####################################

### Combine body condition figures ###

combined_condition_fig <- wrap_plots(
  BW_condition_fig + figs_theme + theme(plot.margin = margin(2, 0, 0, 2), legend.position = "none"),
  FSS_condition_fig + figs_theme + theme(plot.margin = margin(2, 0, 0, 0), legend.position = "none", axis.title.y = element_blank(), axis.text.y = element_blank(), axis.text.y.left = element_blank()),
  CM_condition_fig + figs_theme + theme(plot.margin = margin(2, 2, 0, 0), legend.position = "none", axis.title.y = element_blank(), axis.text.y = element_blank(), axis.text.y.left = element_blank()),
  design = "A#B#C",
  widths = grid::unit(c(1, 1.25, 1, 1.25, 1), c("null", "mm", "null", "mm", "null"))) + # Equal panel widths with 1.25 mm spacers
  plot_annotation(theme = theme(plot.margin = margin(0, 0, 0, 0, unit = "mm")))

ggsave("combined_condition_fig.png", combined_condition_fig, width = 165, height = 85, units = "mm", dpi = 600)
