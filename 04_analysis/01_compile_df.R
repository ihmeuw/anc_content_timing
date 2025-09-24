################################################################################################### 
## Compile dataset for health outcmoes analysis with all ANC variables, outcomes and covariates
## Anna Gage, annagage@uw.edu
## August 20, 2025
################################################################################################### 

rm(list=ls())
invisible(sapply(list.files("/share/cc_resources/libraries/current/r/", full.names = T), source))
source("/ihme/code/st_gpr/central/src/stgpr/api/public.R")
library(dplyr)

#Pull all data and combine into single dataset

locsdf <- get_location_metadata(location_set_id = 22, release_id = 31)
years<- 1995:2023
#WB income classifications
wb <- read.csv("/homes/annagage/scratch/WB_income_class.csv")
locsdf<- left_join(locsdf, wb, by = c("ihme_loc_id" = "Code"))
locs<- locsdf %>% 
  subset(level == 3 & Income.group!="High income")
locs<-locs$location_id
loc_id<- dplyr::select(locsdf, c(location_id, ihme_loc_id, super_region_name))
#loc_names<- dplyr::select(locs, c(ihme_loc_id, location_name, super_region_name))

#Pull in health outcomes
sbr<- get_covariate_estimates(covariate_id=2549, release_id = 16, location_id = locs, year_id = years, sex_id = 3) %>%
  transmute(location_id = location_id, year_id = year_id, sbr = mean_value)
nmr <- get_life_table(age_group_id = 42, location_id = locs, year_id = years, sex_id = 3, life_table_parameter_id = 3, 
                      release_id = 16, with_shock = 1, with_hiv = 1) %>%
  transmute(location_id = location_id, year_id = year_id, nmr = mean)
enmr <- get_life_table(age_group_id = 2, location_id = locs, year_id = years, sex_id = 3, life_table_parameter_id = 3, 
                      release_id = 16, with_shock = 1, with_hiv = 1) %>%
  transmute(location_id = location_id, year_id = year_id, enmr = mean)
mmr <- get_outputs("cause", cause_id=366, measure_id = 25, metric_id=3, age_group_id = 22, release_id = 16, location_id=locs,
                   year_id = years, sex_id = 2) %>%
  transmute(location_id = location_id, year_id = year_id, mmr = val)

pop<- get_population(release_id = 9, location_id = locs, year_id = 1995:2024, age_group_id = 2, sex_id = c(1,2))
lbw<- get_model_results(gbd_team = 'epi', gbd_id = 16282, release_id = 9, location_id = locs, year_id = 1995:2024, age_group_id = 2)

joined_df <- inner_join(pop, lbw, by = c("location_id", "year_id", "sex_id"))
joined_df <- joined_df %>%
  group_by(location_id, year_id) %>%
  dplyr::summarise(lbw = sum(mean * population) / sum(population), .groups = 'drop') 

outcomes<- left_join(sbr, nmr) %>% left_join(enmr) %>% left_join(mmr) %>% left_join(joined_df)

#Get covariates
ldi<- get_covariate_estimates(covariate_id=57, release_id = 31, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, ldi = mean_value)
tfr<- get_covariate_estimates(covariate_id=149, release_id = 31, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, tfr = mean_value)
mat_edu<- get_covariate_estimates(covariate_id=463, release_id = 31, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, mat_edu = mean_value)
edu<- get_covariate_estimates(covariate_id=1975, release_id = 31, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, edu = mean_value) 
haq<- get_covariate_estimates(covariate_id=1099, release_id = 31, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, haq = mean_value)
sdi<- get_covariate_estimates(covariate_id=881, release_id = 31, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, sdi = mean_value)
ifd<- get_covariate_estimates(covariate_id=51, release_id = 33, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, ifd = mean_value)
sba<- get_covariate_estimates(covariate_id=143, release_id = 33, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, sba = mean_value)
over35<- get_covariate_estimates(covariate_id=84, release_id = 33, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, over35 = mean_value)
over40<- get_covariate_estimates(covariate_id=85, release_id = 33, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, over40 = mean_value)
hosp_beds<- get_covariate_estimates(covariate_id=50, release_id = 33, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, hosp_beds = mean_value)
adol_asfr<- get_covariate_estimates(covariate_id=1982, release_id = 33, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, adol_asfr = mean_value)
hiv<- get_covariate_estimates(covariate_id=986, release_id = 33, location_id = locs, year_id = years, sex_id=2) %>%
  transmute(location_id = location_id, year_id = year_id, hiv = mean_value)
births<- get_covariate_estimates(covariate_id=60, release_id = 33, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, births = mean_value)
pop<- get_population(release_id = 33, location_id = locs, year_id = years, sex_id=3, age_group_id=22)
  
covars<-left_join(ldi, tfr) %>% left_join(mat_edu) %>% left_join(edu) %>% left_join(haq) %>% left_join(sdi) %>% 
  left_join(ifd) %>% left_join(sba) %>% left_join(hiv) %>% left_join(births) %>% left_join(pop) %>%
  left_join(over35) %>% left_join(over40) %>% left_join(hosp_beds) %>% left_join(adol_asfr)

#Pull in ANC variables
anc_dir<- "/mnt/share/scratch/projects/hssa/pcp/anc_quality/stgpr_results/aggregates/among_livebirths/paper/"

anc_bin <- read.csv(paste0(anc_dir,"anc_bin_comp_st-gpr_results_aggregates_scaled_lmic2025-06-11.csv")) %>%
  transmute(location_id = location_id, year_id = year_id, anc_bin = mean)
anc_mean <- read.csv(paste0(anc_dir, "anc_mean_comp_st-gpr_results_aggregates_scaled_lmic2025-06-11.csv")) %>%
  transmute(location_id = location_id, year_id = year_id, anc_mean = mean)
anc_bp <- read.csv(paste0(anc_dir,"anc_bp_prop_st-gpr_results_aggregates_scaled_lmic2025-06-11.csv")) %>%
  transmute(location_id = location_id, year_id = year_id, anc_bp = mean)
anc_blood <- read.csv(paste0(anc_dir,"anc_bloodsample_prop_st-gpr_results_aggregates_scaled_lmic2025-06-11.csv")) %>%
  transmute(location_id = location_id, year_id = year_id, anc_blood = mean)
anc_urine <- read.csv(paste0(anc_dir,"anc_urine_prop_st-gpr_results_aggregates_scaled_lmic2025-06-11.csv")) %>%
  transmute(location_id = location_id, year_id = year_id, anc_urine = mean)
anc_iron <- read.csv(paste0(anc_dir,"anc_iron_prop_st-gpr_results_aggregates_scaled_lmic2025-06-11.csv")) %>%
  transmute(location_id = location_id, year_id = year_id, anc_iron = mean)
anc_weight <- read.csv(paste0(anc_dir,"anc_weight_prop_st-gpr_results_aggregates_scaled_lmic2025-06-11.csv")) %>%
  transmute(location_id = location_id, year_id = year_id, anc_weight = mean)
anc_early <- read.csv(paste0(anc_dir,"anc1_first3months_st-gpr_results_aggregates_scaled_lmic2025-06-11.csv")) %>%
  transmute(location_id = location_id, year_id = year_id, anc_early = mean)
anc_times <- read.csv(paste0(anc_dir,"anc_times_mean_st-gpr_results_aggregates_scaled_lmic2025-06-11.csv")) %>%
  transmute(location_id = location_id, year_id = year_id, anc_times = mean)
anc4<- get_covariate_estimates(covariate_id=8, release_id = 33, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, anc4 = mean_value)
anc1<- get_covariate_estimates(covariate_id=7, release_id = 33, location_id = locs, year_id = years) %>%
  transmute(location_id = location_id, year_id = year_id, anc1 = mean_value)

anc <- left_join(anc4, anc_bin) %>% left_join(anc_mean) %>% left_join(anc1) %>%
  left_join(anc_bp) %>% left_join(anc_blood) %>% left_join(anc_urine) %>% left_join(anc_iron) %>% 
  left_join(anc_weight) %>% left_join(anc_early) %>% left_join(anc_times) 


#Combine into single dataframe 

df<- left_join(outcomes, covars) %>% left_join(anc) %>% left_join(loc_id)

#create log vars for skew
log_vars <- c("ldi", "tfr", "mmr", "nmr", "anc_bp", "anc_weight", "anc_blood", "anc_urine", "anc_iron", "anc_early",
              "anc1", "anc_mean")
df <- df %>% 
  dplyr::mutate(across(all_of(log_vars), log, .names = "{.col}_log")) %>%
  dplyr::mutate(sbr_log = log(1000*sbr), nmr_log = log(1000*nmr), lbw_log = log(100*lbw))

set.seed(123)
holdout1 <- sample(locs, size = round(0.2 * length(locs)))
holdout2 <- sample(locs, size = round(0.2 * length(locs)))
df<- df %>%
  dplyr::mutate(holdout_0= ifelse(location_id %in% holdout1, 1, 0), 
         holdout_1= ifelse(location_id %in% holdout2, 1, 0))

write.csv(df, "/mnt/share/scratch/projects/hssa/pcp/anc_quality/data/health_outcomes.csv")

#Create lag for sensitivity analysis
df<- read.csv("/mnt/share/scratch/projects/hssa/pcp/anc_quality/data/health_outcomes.csv")

anc_vars <- c('anc4', 'anc_mean', 'anc_times', 'anc_urine', 'anc_blood', 'anc_bp', 'anc_iron', 'anc_weight')

df <- df %>%
  arrange(location_id, year_id) %>%
  group_by(location_id) %>%
  mutate(across(all_of(anc_vars), ~lag(.x, n = 1), .names = "lag1_{.col}")) %>%
  ungroup()

#Demean for rover
df_demean <- df %>%
  group_by(ihme_loc_id, location_id) %>%
  dplyr::mutate(across(everything(), ~ if(is.numeric(.)) . - mean(., na.rm=TRUE) else .))
standardize <- function(data){
  (data-mean(data, na.rm = T))/sd(data, na.rm = T)
}
df_demean<-as.data.table(df_demean)
df_demean <- cbind(do.call(cbind, lapply(df_demean[, !c("location_id", "ihme_loc_id", "year_id", "super_region_name")], standardize)),df_demean[, c("location_id", "ihme_loc_id", "year_id", "super_region_name")])

df_demean<- df_demean %>%
  mutate(holdout_0= ifelse(location_id %in% holdout1, 1, 0), 
         holdout_1= ifelse(location_id %in% holdout2, 1, 0))

df_2023<- subset(df, year_id==2023)
write.csv(df_demean, "/mnt/share/scratch/projects/hssa/pcp/anc_quality/data/rover_input.csv")
no_2023<- subset(df_demean, !is.na(lbw_log))
write.csv(no_2023, "/mnt/share/scratch/projects/hssa/pcp/anc_quality/data/rover_input_lbw.csv")

