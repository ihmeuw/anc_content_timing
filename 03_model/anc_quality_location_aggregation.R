# ###########################################################################
# #Location Aggregation for ANC quality indicators
# ##########################################################################
pacman::p_load(data.table, ggplot2, gtools, tidyverse, haven, labelled,readxl)
#  ndraws <- 1000
#  n_draws<- ndraws-1
# draw_names <- paste0("draw_", 0:n_draws)
# #locs = get_location_metadata(location_set_id = 22, release_id = 16)
# # #1. Read in draws MEs are anc_urine_prop, anc_bp_prop, anc_bloodsample_prop, anc_iron_prop, anc_weight_prop, anc1_first3months_prop, anc_times_mean, anc_hiv_prop, anc_tt_prop, anc_comp_prop, anc_comp_mean
# anc1_first3months_prop_run_id <- 224617
# anc_times_mean_run_id <- 224616
# anc_urine_prop_run_id <- 224645
# anc_bp_prop_run_id <- 224646
# anc_bloodsample_prop_run_id <- 224647
# anc_iron_prop_run_id <- 224614
# anc_weight_prop_run_id <- 224648
# anc1_ever_run_id <- 224412
# anc_binary_run_id <- 223859
# 
# anc1_first3months_draw_path <- paste0("/ihme/covariates/ubcov/model/output/", anc1_first3months_prop_run_id, "/draws_temp_0/")
# anc_times_mean_draw_path <- paste0("/ihme/covariates/ubcov/model/output/", anc_times_mean_run_id, "/draws_temp_0/")
# anc_urine_prop_draw_path <- paste0("/ihme/covariates/ubcov/model/output/", anc_urine_prop_run_id, "/draws_temp_0/")
# anc_bp_prop_draw_path <- paste0("/ihme/covariates/ubcov/model/output/", anc_bp_prop_run_id, "/draws_temp_0/")
# anc_bloodsample_prop_draw_path <- paste0("/ihme/covariates/ubcov/model/output/", anc_bloodsample_prop_run_id, "/draws_temp_0/")
# anc_iron_prop_draw_path <- paste0("/ihme/covariates/ubcov/model/output/", anc_iron_prop_run_id, "/draws_temp_0/")
# anc_weight_prop_draw_path <- paste0("/ihme/covariates/ubcov/model/output/", anc_weight_prop_run_id, "/draws_temp_0/")
# anc1_ever_draw_path <- paste0("/share/covariates/maternal/draws/gbd2023/2025-01-14/maternal_anc1/")
# anc_binary_draw_path <- paste0("/ihme/covariates/ubcov/model/output/", anc_binary_run_id, "/draws_temp_0/")
# 
# anc1_first3months_files <- list.files(anc1_first3months_draw_path)
# anc_times_mean_files <- list.files(anc_times_mean_draw_path)
# anc_urine_prop_files <- list.files(anc_urine_prop_draw_path)
# anc_bp_prop_files <- list.files(anc_bp_prop_draw_path)
# anc_bloodsample_prop_files <- list.files(anc_bloodsample_prop_draw_path)
# anc_iron_prop_files <- list.files(anc_iron_prop_draw_path)
# anc_weight_prop_files <- list.files(anc_weight_prop_draw_path)
# anc1_ever_files <- list.files(anc1_ever_draw_path)
# anc_binary_files <- list.files(anc_binary_draw_path)
# 
# fread_stgpr <- function(file, draw_names) {
#   dt <- fread(paste0(file))
#   #Create the mean, upper and lower using quantiles and then drop draws.
#   dt[, mean:= apply(.SD, 1, mean), .SDcols = draw_names]
#   dt[, lower:= apply(.SD, 1, quantile, c(0.025)), .SDcols = draw_names]
#   dt[, upper:= apply(.SD, 1, quantile, c(0.975)), .SDcols = draw_names]
#   ##  dt[, (draw_names) := NULL] #Comment out if you want to keep the draws
#   return(dt[])
# }
# 
# anc1_first3months_results <- rbindlist(lapply(paste0(anc1_first3months_draw_path, anc1_first3months_files),
#                                      FUN = fread_stgpr,
#                                      draw_names = draw_names), use.names=TRUE) %>%
#   mutate(me_id = "anc1_first3months_prop")
# 
# 
# anc_times_mean_results <- rbindlist(lapply(paste0(anc_times_mean_draw_path, anc_times_mean_files),
#                                      FUN = fread_stgpr,
#                                      draw_names = draw_names), use.names=TRUE) %>%
#   mutate(me_id = "anc_times_mean")
# anc_urine_prop_results <- rbindlist(lapply(paste0(anc_urine_prop_draw_path, anc_urine_prop_files),
#                                      FUN = fread_stgpr,
#                                      draw_names = draw_names), use.names=TRUE) %>%
#   mutate(me_id = "anc_urine_prop")
# anc_bp_prop_results <- rbindlist(lapply(paste0(anc_bp_prop_draw_path, anc_bp_prop_files),
#                                      FUN = fread_stgpr,
#                                      draw_names = draw_names), use.names=TRUE) %>%
#   mutate(me_id = "anc_bp_prop")
# 
# anc_bloodsample_prop_results <- rbindlist(lapply(paste0(anc_bloodsample_prop_draw_path, anc_bloodsample_prop_files),
#                                      FUN = fread_stgpr,
#                                      draw_names = draw_names), use.names=TRUE) %>%
#   mutate(me_id = "anc_bloodsample_prop")
# anc_iron_prop_results <- rbindlist(lapply(paste0(anc_iron_prop_draw_path, anc_iron_prop_files),
#                                      FUN = fread_stgpr,
#                                      draw_names = draw_names), use.names=TRUE) %>%
#   mutate(me_id = "anc_iron_prop")
# anc_weight_prop_results <- rbindlist(lapply(paste0(anc_weight_prop_draw_path, anc_weight_prop_files),
#                                      FUN = fread_stgpr,
#                                      draw_names = draw_names), use.names=TRUE) %>%
#   mutate(me_id = "anc_weight_prop")
# 
# anc1_ever_results <- rbindlist(lapply(paste0(anc1_ever_draw_path, anc1_ever_files),
#                                      FUN = fread_stgpr,
#                                      draw_names = draw_names), use.names=TRUE) %>%
#   mutate(me_id = "anc1_ever") %>%
#   select(-c(covariate_id,run_id))
# 
# # ##saving just the st-gpr results
# write_csv(anc1_first3months_results, "/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/anc1_first3months_results_plain_2025-05-27.csv")
# write_csv(anc_times_mean_results, "/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/anc_times_mean_results_plain_2025-05-27.csv")
# write_csv(anc_urine_prop_results, "/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/anc_urine_prop_results_plain_2025-05-21.csv")
# write_csv(anc_bp_prop_results, "/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/anc_bp_prop_results_plain_2025-05-21.csv")
# write_csv(anc_bloodsample_prop_results, "/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/anc_bloodsample_prop_results_plain_2025-05-21.csv")
# write_csv(anc_iron_prop_results, "/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/anc_iron_prop_results_plain_2025-05-30.csv")
# write_csv(anc_weight_prop_results, "/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/anc_weight_prop_results_plain_2025-05-21.csv")
# write_csv(anc1_ever_results, "/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/anc1_ever_results_plain_2025-05-21.csv")

#2. aggregate among all live births for region, super region, and select countries
#MEs are anc_urine_prop, anc_bp_prop, anc_bloodsample_prop, anc_iron_prop, anc_weight_prop, anc1_first3months, anc_times_mean, anc_binary
rm(list=ls())
indir <- file.path("/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/")
outdir <- file.path("/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/aggregates/among_anc1/") #either among_livebirths or among_anc1
release <- 33
'%ni%' <- Negate('%in%')
VERSION <- "2025-05-21" 
date = Sys.Date()
source('/ihme/cc_resources/libraries/current/r/get_population.R')
source('/ihme/cc_resources/libraries/current/r/get_location_metadata.R')
source('/ihme/cc_resources/libraries/current/r/get_covariate_estimates.R')
source("/share/code/st_gpr/central/stgpr/r_functions/utilities/utility.r")
source("/ihme/code/st_gpr/central/src/stgpr/api/public.R")
wb = read_excel("/ihme/scratch/projects/hssa/pcp/delivery_location_remapping/figures/mcconrad_deliver_location_paper_figures/CLASS.xlsx")
wb = wb %>% mutate(`Income group` = ifelse(Code == "VEN", "Upper middle income", `Income group`))
wb = wb %>% filter(`Income group` != "High income") # read in births from covariate data base for super region aggregation
wb = wb %>% select("Code", "Income group")
birth_dt <- get_covariate_estimates(covariate_id = 60, release_id = 16)
birth_dt <- birth_dt[, c("location_id", "year_id", "mean_value")]
setnames(birth_dt, "mean_value", "births")
## we only need births from 1980 for the delivery location aggregates
birth_dt <- birth_dt %>%
  dplyr::filter(year_id >= 1980)
anc1_ever <-read.csv("/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/anc1_ever_results_plain_2025-05-21.csv")
anc1_ever <- anc1_ever %>% dplyr::select(-c("mean", "lower", "upper", "me_id"))

# read in location data
locs <- get_location_metadata(release_id = 16, location_set_id = 22)
lmics <- locs[ihme_loc_id %in% wb$Code] 


#change this to read in stgpr results
message("reading in data")
me = "anc_urine_prop"
df <- read.csv(file.path(indir, paste0(me,"_results_plain_", VERSION, ".csv")))
df <- df %>% dplyr::select(-c("mean", "lower", "upper", "me_id"))
message("done reading in data")
# #anc binary requires post processing so read in separately
me = "anc_bin_comp_anc1"
df = read.csv(file.path("/mnt/share/scratch/projects/hssa/pcp/anc_quality/stgpr_results/aggregates/anc_bin_comp_st-gpr_draws_aggregates_postprocessing_2025-05-30.csv"))
#pivot wider by draw
df = pivot_wider(df, names_from = "variable", values_from = "value")
df = as.data.table(df)
# 
# #anc_mean comp requires post processing so read in separately
# me = "anc_mean_comp"
# df = read.csv(file.path("/mnt/share/scratch/projects/hssa/pcp/anc_quality/stgpr_results/aggregates/anc_mean_comp_st-gpr_draws_aggregates_postprocessing_2025-05-29.csv"))
# #pivot wider by draw
allowed_subnat_ids <- c(163, 179, 214, 180)

## Aggregate estimates GBD
draw_cols <- names(df)[grepl("draw_[0-9]*", names(df))]
# aggregate_estimates <- function(df, vars) {
#   # Convert df to a data.table
#   setDT(df)
#   # merge on level, super region name, region name
#   df <- merge(df, locs[, c("super_region_name", "level", "region_name", "location_id", "super_region_id", "region_id","parent_id")], by=c("location_id"))
#   # filter out draws that don't need to be aggregated (level >2)
#   nonagg_draws <- copy(df)
#   nonagg_draws <- nonagg_draws[level > 2 & location_id %ni% c(163, 179, 214, 180)]
#   check = nonagg_draws %>% filter(location_id == 214)
#   # # if needing to scale to live births, multiply by anc1_ever (weight,urine,bp,bloodsample,bin_comp,mean_comp)
#   nonagg_draws <- merge(
#     nonagg_draws,
#     anc1_ever,
#     by = c("location_id", "year_id", "age_group_id", "sex_id"),
#     suffixes = c("", "_anc1")
#   )
#   draw_cols <- grep("^draw_[0-9]+$", names(nonagg_draws), value = TRUE)
#   anc1_cols <- paste0(draw_cols, "_anc1")
# 
#   nonagg_draws[, (draw_cols) := Map(`*`, .SD, mget(anc1_cols)), .SDcols = draw_cols] #/ for iron and mean times and anc1_first3months to be among anc1
#   #drop _anc1 columns
#   nonagg_draws[, (anc1_cols) := NULL]
# 
#   agg <- copy(nonagg_draws)
#   
#   #only want to aggregate from level 3 locations 
#   agg <- agg[level == 3 | (parent_id %in% c(163, 179, 214, 180) & level == 4)]
#   agg <- agg
# 
#   ## Merge on births
#   agg <- merge(agg, birth_dt, by= c("location_id", "year_id") )
#   
#   agg[, (vars) := .SD * births, .SDcols = vars]
#   
#   global_draws <- agg[, lapply(.SD, sum), by = c("year_id", "age_group_id", "sex_id"), .SDcols = c(vars, "births")]
#   #lmic_draws <- agg[!is.na(income_group),  lapply(.SD, sum), by = c("year_id", "age_group_id", "income_group", "sex_id"), .SDcols = c(vars, "births")]
#   super_region_draws <- agg[!is.na(super_region_name), lapply(.SD, sum), by = c("year_id", "age_group_id", "super_region_name", "super_region_id", "sex_id"), .SDcols = c(vars, "births")]
#   region_draws <- agg[!is.na(region_name), lapply(.SD, sum), by = c("year_id", "age_group_id", "super_region_name", "region_name", "region_id", "sex_id"), .SDcols = c(vars, "births")]
#   nat_draws <- agg[level == 4, lapply(.SD, sum), by = c("year_id", "age_group_id", "parent_id", "sex_id"), .SDcols = c(vars, "births")]
#   
#   global_draws[, (vars) := .SD / births, .SDcols = vars]
#   #lmic_draws[, (vars) := .SD / births, .SDcols = vars]
#   super_region_draws[, (vars) := .SD / births, .SDcols = vars]
#   region_draws[, (vars) := .SD / births, .SDcols = vars]
#   nat_draws[, (vars) := .SD / births, .SDcols = vars]
#   
#   # Add back on location info
#   global_draws[, location_id := 1]
#   super_region_draws[, location_id := super_region_id]
#   region_draws[, location_id := region_id]
#   nat_draws[, location_id := parent_id]
#   check = nat_draws %>% filter(location_id == 214)
#   
#   # check<- super_region_draws[, .(
#   #   mean_value = rowMeans(.SD, na.rm = TRUE),
#   #   lower_value = apply(.SD, 1, function(x) quantile(x, 0.025, na.rm = TRUE)),
#   #   upper_value = apply(.SD, 1, function(x) quantile(x, 0.975, na.rm = TRUE)), 
#   #   me_name = me
#   # )]
#   # path = paste0("/share/scratch/projects/hssa/pcp/anc_quality/stgpr_results/aggregates/mcconrad_",me,"lmic_summary.csv")
#   # write.csv(lmic_summary,path,row.names=F)
#   # Combine draws
#   df_return <- rbindlist(list(global_draws, super_region_draws, region_draws, nat_draws,nonagg_draws), fill=T)
#   check = df_return %>% filter(location_id == 214)
#   # Remove columns that we no longer need
#   #df_return <- df_return[, -c("births", "super_region_id", "region_id", "super_region_name", "region_name", "level")]
#   
#   return(df_return)
# }

#Aggregate estimates paper
aggregate_estimates <- function(df, vars) {
  setDT(df)
  setDT(locs)
  setDT(wb)
  setDT(anc1_ever)
  setDT(birth_dt)
  
  #### Apply ANC1 scaling first ####
  # df <- merge(df, anc1_ever,
  #             by = c("location_id", "year_id", "age_group_id", "sex_id"),
  #             suffixes = c("", "_anc1"))
  # 
  # draw_cols <- grep("^draw_[0-9]+$", names(df), value = TRUE)
  # anc1_cols <- paste0(draw_cols, "_anc1")
  # 
  # df[, (draw_cols) := Map(`*`, .SD, mget(anc1_cols)), .SDcols = draw_cols]
  # df[, (anc1_cols) := NULL]  ## drop anc1 cols after scaling
  # # 
  #### Merge on location hierarchy & World Bank income groups ####
  df <- merge(df, locs[, c("super_region_name", "level", "ihme_loc_id", 
                           "region_name", "location_id", "super_region_id", 
                           "region_id", "parent_id")],
              by = "location_id", all.x = TRUE)
  
  df <- left_join(df, wb, by = c("ihme_loc_id" = "Code"))
  df <- df %>% mutate(super_region_name = if_else(ihme_loc_id == "ARG", "Latin America and Caribbean", super_region_name),
                      super_region_id = if_else(ihme_loc_id == "ARG",103,super_region_id))
  
  #### Build allowed national-level LMICs from WB income group ####
  wb_lmic <- wb[`Income group` != 'High income']
  allowed_nat_ids <- merge(wb_lmic, locs[, .(ihme_loc_id, location_id)], 
                           by.x = "Code", by.y = "ihme_loc_id", all.x = TRUE)[, location_id]
  
  #### Apply full filtering BEFORE aggregation ####
  df <- df %>% filter((level == 3 & (location_id %in% allowed_nat_ids | location_id %in% allowed_subnat_ids)) |
                        (level >= 4 & parent_id %in% allowed_subnat_ids))
  
  #### Build nonagg_draws ####
  nonagg_draws <- copy(df)
  nonagg_draws <- nonagg_draws[level >= 3 & location_id %ni% c(163, 179, 214, 180)]
  
  #### Subnational priority aggregation ####
  subnat_countries <- unique(df[level >= 4, parent_id])
  agg <- df[(level >= 4) | (level == 3 & !(location_id %in% subnat_countries))]
  
  #### Merge births for weighting ####
  agg <- merge(agg, birth_dt, by = c("location_id", "year_id"))
  
  #### Apply births weighting ####
  agg[, (vars) := lapply(.SD, function(x) x * births), .SDcols = vars]
  agg[, income_group := ifelse(location_id %in% lmics$location_id | (parent_id %in% c(163, 179, 214, 180) & level == 4), "LMIC", "HIC")] ##
  
  #### Perform aggregations ####
  global_draws <- agg[, lapply(.SD, sum), by = .(year_id, age_group_id, sex_id), .SDcols = c(vars, "births")]
  lmic_draws <- agg[!is.na(income_group),  lapply(.SD, sum), by = c("year_id", "age_group_id", "income_group", "sex_id"), .SDcols = c(vars, "births")]
  super_region_draws <- agg[, lapply(.SD, sum), by = .(year_id, age_group_id, super_region_name, super_region_id, sex_id), .SDcols = c(vars, "births")]
  region_draws <- agg[, lapply(.SD, sum), by = .(year_id, age_group_id, super_region_name, region_name, region_id, sex_id), .SDcols = c(vars, "births")]
  nat_draws <- agg[level >= 4, lapply(.SD, sum), by = .(year_id, age_group_id, parent_id, sex_id), .SDcols = c(vars, "births")]
  
  #### Unweight after summing ####
  global_draws[, (vars) := lapply(.SD, function(x) x / births), .SDcols = vars]
  lmic_draws[, (vars) := .SD / births, .SDcols = vars]
  super_region_draws[, (vars) := lapply(.SD, function(x) x / births), .SDcols = vars]
  region_draws[, (vars) := lapply(.SD, function(x) x / births), .SDcols = vars]
  nat_draws[, (vars) := lapply(.SD, function(x) x / births), .SDcols = vars]
  
  #### Assign location ids ####
  global_draws[, location_id := 1]
  super_region_draws[, location_id := super_region_id]
  region_draws[, location_id := region_id]
  nat_draws[, location_id := parent_id]
  
  lmic_summary <- lmic_draws[, .(
    mean_value = rowMeans(.SD, na.rm = TRUE),
    lower_value = apply(.SD, 1, function(x) quantile(x, 0.025, na.rm = TRUE)),
    upper_value = apply(.SD, 1, function(x) quantile(x, 0.975, na.rm = TRUE)), 
    me_name = me
  ), .SDcols = vars, by = c("year_id", "age_group_id", "income_group", "sex_id")]
  path = paste0("/share/scratch/projects/hssa/pcp/anc_quality/stgpr_results/aggregates/mcconrad_",me,"lmic_summary.csv")
  write.csv(lmic_summary,path,row.names=F)
  
  #### Combine aggregated draws + nonagg draws ####
  df_return <- rbindlist(
    list(global_draws, super_region_draws, region_draws, nat_draws, nonagg_draws),
    fill = TRUE
  )
  
  return(df_return)
}
## Collapse draws
collapse.draws <- function(df) {
  cols <- grep("draw_", names(df), value=TRUE)
  df <- df[, mean_value := rowMeans(.SD), .SDcols=cols]
  df$lower_value <- apply(df[, (cols), with=F], 1, quantile, probs=0.025)
  df$upper_value <- apply(df[, (cols), with=F], 1, quantile, probs=0.975)
  df <- df[, -(cols), with=F]
  return(df)
}
message("aggregating")
df <- aggregate_estimates(df, draw_cols)
message("summarizing")
df_summary <- collapse.draws(df) 


#3. Save out
## merge country and super region/region aggregates 
df <- merge(df, df_summary) %>%
  #  mutate(true = case_when(mean == mean_value ~ 1, 
  #                          TRUE ~ 0)) %>%
  # dplyr::select("year_id", "age_group_id", "sex_id", "location_id", "mean_value", "lower_value", "upper_value", # "true",
  #               "draw_0", "draw_1", "draw_10", "draw_11", "draw_12", "draw_13", "draw_14", "draw_15", "draw_16", "draw_17",
  #               "draw_18", "draw_19", "draw_2", "draw_20", "draw_21", "draw_22", "draw_23", "draw_24", "draw_25", "draw_26",
  #               "draw_27", "draw_28", "draw_29", "draw_3", "draw_30", "draw_31", "draw_32", "draw_33", "draw_34", "draw_35",
  #               "draw_36", "draw_37", "draw_38", "draw_39", "draw_4", "draw_40", "draw_41", "draw_42", "draw_43", "draw_44",
  #               "draw_45", "draw_46", "draw_47", "draw_48", "draw_49", "draw_5", "draw_50", "draw_51", "draw_52", "draw_53",
  #               "draw_54", "draw_55", "draw_56", "draw_57", "draw_58", "draw_59", "draw_6", "draw_60", "draw_61", "draw_62",
  #               "draw_63", "draw_64", "draw_65", "draw_66", "draw_67", "draw_68", "draw_69", "draw_7", "draw_70", "draw_71",
  #               "draw_72", "draw_73", "draw_74", "draw_75", "draw_76", "draw_77", "draw_78", "draw_79", "draw_8", "draw_80" ,
  #               "draw_81", "draw_82", "draw_83", "draw_84", "draw_85", "draw_86", "draw_87", "draw_88", "draw_89", "draw_9",
  #               "draw_90", "draw_91", "draw_92", "draw_93", "draw_94", "draw_95", "draw_96", "draw_97", "draw_98", "draw_99") %>%
  dplyr::rename(mean = "mean_value", lower = "lower_value", upper = "upper_value") 
df = df %>%  dplyr::select(-c("births", "region_id", "region_name", "level","parent_id","Income group","ihme_loc_id")) 
df = df %>% select(-c(super_region_name,super_region_id))

## writing out weighted aggregates
write_csv(df, file.path(outdir, paste0(me, "_st-gpr_results_aggregates_unscaled_lmic", date, ".csv")))

