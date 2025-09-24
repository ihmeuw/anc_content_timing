####################################################
# Visuals for ANC quality
#####################################################

pacman::p_load(data.table, ggplot2, gtools, tidyverse, haven, labelled, tidyselect, sf, weights, survey, scales, viridis, ggrepel, ggpubr, sp, patchwork,readxl)
#### setting filepaths ####
indir <- file.path("/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/aggregates/among_livebirths/paper/")
outdir <- file.path("/ihme/scratch/projects/hssa/pcp/anc_quality/figures/")

VERSION <- "2025-06-11" ## version of scaled st-gpr results
date <- Sys.Date()

#### Load functions
source("/snfs1/DATA/SHAPE_FILES/GBD_geographies/master/GBD_2021/inset_maps/gbd2021_map.R")
source('/ihme/cc_resources/libraries/current/r/get_location_metadata.R')
## read in location data and world bank income data
locs <- get_location_metadata(release_id = 16, location_set_id = 22)
wb_groups <- read_excel("/ihme/scratch/projects/hssa/pcp/delivery_location_remapping/figures/mcconrad_deliver_location_paper_figures/CLASS.xlsx")
#fill in Venezuela
wb_groups <- wb_groups %>% mutate(`Income group` = ifelse(Code == "VEN", "Lower middle income", `Income group`))
#Want all MEs: anc_urine_prop, anc_bp_prop, anc_bloodsample_prop, anc_iron_prop, anc_weight_prop, anc1_first3months_prop, anc_times_mean, anc_hiv_prop, anc_tt_prop, anc_comp_prop, anc_comp_mean
anc_urine_prop <- read_csv(file.path(indir, paste0("anc_urine_prop_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### updating variable names so we know which results correspond to each 
  dplyr::rename(anc_urine_prop = "mean",
                anc_urine_prop_lower = "lower",
                anc_urine_prop_upper = "upper")
anc_bp_prop <- read_csv(file.path(indir, paste0("anc_bp_prop_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### updating variable names so we know which results correspond to each 
  dplyr::rename(anc_bp_prop = "mean",
                anc_bp_prop_lower = "lower",
                anc_bp_prop_upper = "upper")

anc_bloodsample_prop <- read_csv(file.path(indir, paste0("anc_bloodsample_prop_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### updating variable names so we know which results correspond to each 
  dplyr::rename(anc_bloodsample_prop = "mean",
                anc_bloodsample_prop_lower = "lower",
                anc_bloodsample_prop_upper = "upper")
anc_iron_prop <- read_csv(file.path(indir, paste0("anc_iron_prop_st-gpr_results_aggregates_scaled_lmic",VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### updating variable names so we know which results correspond to each 
  dplyr::rename(anc_iron_prop = "mean",
                anc_iron_prop_lower = "lower",
                anc_iron_prop_upper = "upper")
anc_weight_prop <- read_csv(file.path(indir, paste0("anc_weight_prop_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### updating variable names so we know which results correspond to each 
  dplyr::rename(anc_weight_prop = "mean",
                anc_weight_prop_lower = "lower",
                anc_weight_prop_upper = "upper")
anc1_first3months_prop <- read_csv(file.path(indir, paste0("anc1_first3months_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### updating variable names so we know which results correspond to each 
  dplyr::rename(anc1_first3months_prop = "mean",
                anc1_first3months_prop_lower = "lower",
                anc1_first3months_prop_upper = "upper")
anc_times_mean <- read_csv(file.path(indir, paste0("anc_times_mean_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### updating variable names so we know which results correspond to each 
  dplyr::rename(anc_times_mean = "mean",
                anc_times_mean_lower = "lower",
                anc_times_mean_upper = "upper")
anc_binary = read_csv(file.path(indir, paste0("anc_bin_comp_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### creating a me_id variable so we know which results correspond to each
  dplyr:: mutate(me_name = "anc_binary_mean") %>%
  dplyr::rename(mean = mean,
                lower = lower,
                upper = upper,
                me_id = me_name)
anc_mean_comp = read_csv(file.path(indir, paste0("anc_mean_comp_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### creating a me_id variable so we know which results correspond to each
  dplyr:: mutate(me_name = "anc_comp_mean") %>%
  dplyr::rename(mean = mean,
                lower = lower,
                upper = upper,
                me_id = me_name)
## merge location data to delivery location aggregates
anc_urine_prop_combined <- left_join(anc_urine_prop, locs, by = "location_id")
anc_urine_prop_combined <- left_join(anc_urine_prop_combined, wb_groups, by = c("ihme_loc_id" = "Code"))
anc_bp_prop_combined <- left_join(anc_bp_prop, locs, by = "location_id")
anc_bp_prop_combined <- left_join(anc_bp_prop_combined, wb_groups, by = c("ihme_loc_id" = "Code"))
anc_bloodsample_prop_combined <- left_join(anc_bloodsample_prop, locs, by = "location_id")
anc_bloodsample_prop_combined <- left_join(anc_bloodsample_prop_combined, wb_groups, by = c("ihme_loc_id" = "Code"))
anc_iron_prop_combined <- left_join(anc_iron_prop, locs, by = "location_id")
anc_iron_prop_combined <- left_join(anc_iron_prop_combined, wb_groups, by = c("ihme_loc_id" = "Code"))
anc_weight_prop_combined <- left_join(anc_weight_prop, locs, by = "location_id")
anc_weight_prop_combined <- left_join(anc_weight_prop_combined, wb_groups, by = c("ihme_loc_id" = "Code"))
anc1_first3months_prop_combined <- left_join(anc1_first3months_prop, locs, by = "location_id")
anc1_first3months_prop_combined <- left_join(anc1_first3months_prop_combined, wb_groups, by = c("ihme_loc_id" = "Code"))
anc_times_mean_combined <- left_join(anc_times_mean, locs, by = "location_id")
anc_times_mean_combined <- left_join(anc_times_mean_combined, wb_groups, by = c("ihme_loc_id" = "Code"))
anc_binary_combined <- left_join(anc_binary, locs, by = "location_id")
anc_binary_combined <- left_join(anc_binary_combined, wb_groups, by = c("ihme_loc_id" = "Code"))
anc_mean_comp_combined <- left_join(anc_mean_comp, locs, by = "location_id")
anc_mean_comp_combined <- left_join(anc_mean_comp_combined, wb_groups, by = c("ihme_loc_id" = "Code"))
#create mapping data
anc_urine_mapdata_2023 = anc_urine_prop_combined %>%
  dplyr::select(year_id, location_id,`Income group`, anc_urine_prop) %>%
  dplyr::mutate(mapvar = anc_urine_prop) %>%
  filter(year_id == 2023) %>%
  filter(`Income group` %in% c("Low income", "Lower middle income", "Upper middle income"))

anc_bp_mapdata_2023 = anc_bp_prop_combined %>%
  dplyr::select(year_id, location_id,`Income group`, anc_bp_prop) %>%
  dplyr::mutate(mapvar = anc_bp_prop) %>%
  filter(year_id == 2023) %>%
  filter(`Income group` %in% c("Low income", "Lower middle income", "Upper middle income"))

anc_bloodsample_mapdata_2023 = anc_bloodsample_prop_combined %>%
  dplyr::select(year_id, location_id,`Income group`, anc_bloodsample_prop) %>%
  dplyr::mutate(mapvar = anc_bloodsample_prop) %>%
  filter(year_id == 2023) %>%
  filter(`Income group` %in% c("Low income", "Lower middle income", "Upper middle income"))

anc_iron_mapdata_2023 = anc_iron_prop_combined %>%
  dplyr::select(year_id, location_id,`Income group`, anc_iron_prop) %>%
  dplyr::mutate(mapvar = anc_iron_prop) %>%
  filter(year_id == 2023) %>%
  filter(`Income group` %in% c("Low income", "Lower middle income", "Upper middle income"))

anc_weight_mapdata_2023 = anc_weight_prop_combined %>%
  dplyr::select(year_id, location_id,`Income group`, anc_weight_prop) %>%
  dplyr::mutate(mapvar = anc_weight_prop) %>%
  filter(year_id == 2023) %>%
  filter(`Income group` %in% c("Low income", "Lower middle income", "Upper middle income"))

anc1_first3months_mapdata_2023 = anc1_first3months_prop_combined %>%
  dplyr::select(year_id, location_id,`Income group`, anc1_first3months_prop) %>%
  dplyr::mutate(mapvar = anc1_first3months_prop) %>%
  filter(year_id == 2023) %>%
  filter(`Income group` %in% c("Low income", "Lower middle income", "Upper middle income"))

anc_times_mean_mapdata_2023 = anc_times_mean_combined %>%
  dplyr::select(year_id, location_id,`Income group`, anc_times_mean) %>%
  dplyr::mutate(mapvar = anc_times_mean) %>%
  filter(year_id == 2023) %>%
  filter(`Income group` %in% c("Low income", "Lower middle income", "Upper middle income"))


anc_binary_mapdata_2023 = anc_binary_combined %>%
  dplyr::select(year_id, location_id,`Income group`, mean) %>%
  dplyr::mutate(mapvar = mean) %>%
  filter(year_id == 2023) %>%
  filter(`Income group` %in% c("Low income", "Lower middle income", "Upper middle income"))  

anc_mean_comp_mapdata_2023 = anc_mean_comp_combined %>%
  dplyr::select(year_id, location_id,`Income group`, mean) %>%
  dplyr::mutate(mapvar = mean) %>%
  filter(year_id == 2023) %>%
  filter(`Income group` %in% c("Low income", "Lower middle income", "Upper middle income"))
## limits and labels
prop_lims <- c(0, 0.11, 0.21, 0.31, 0.41, 0.51, 0.61, 0.71, 0.81, 0.91,1.05)
prop_labs <- c("0 - 0.1", "0.11 - 0.2", "0.21 - 0.3", "0.31 - 0.4", "0.41 - 0.5", "0.51 - 0.6", "0.61 - 0.7", "0.71 - 0.8", "0.81 - 0.9","0.91 - 1")

# mean_lims <- c(2, 4.01, 6.01, 8.01, 10.01, 12.01, 14.01, 16.01, 18.01)
# mean_labs <- c("2 - 4", "4 - 6", "6 - 8", "8 - 10", "10 - 12", "12 - 14", "14 - 16", "16 - 18")
mean_lims <- c(2, 4.01, 6.01, 8.01, 18.01)
mean_labs <- c("2 - 4", "4 - 6", "6 - 8", "8 +")

## maps
gbd_map(data=anc_urine_mapdata_2023,
        inset = F,
        sub_nat="none",
        limits=prop_lims, # change to whatever bins make sense for your data
        label=prop_labs, # label bins in the legend
        col="RdYlBu", # choose palette
        col.reverse=FALSE, #reverse palette if you want
        na.color="grey",
        title="Proportion who had their urine sampled during\n their ANC visit among women with a live birth, 2023", # map title 
        fname=paste0(outdir, "anc_urine_prop_map_2023_live.pdf"), # output file name
        legend.title="Percent urine sampled") # save as .tif .eps or .pdf
gbd_map(data=anc_bp_mapdata_2023,
        inset = F,
        sub_nat="none",
        limits=prop_lims, # change to whatever bins make sense for your data
        label=prop_labs, # label bins in the legend
        col="RdYlBu", # choose palette
        col.reverse=FALSE, #reverse palette if you want
        na.color="grey",
        title = "Proportion who had their blood pressure taken\n  during their ANC visit among women with a live birth, 2023", # map title
        fname=paste0(outdir, "anc_bp_prop_map_2023_live.pdf"), # output file name
        legend.title="Percent blood pressure taken") # save as .tif .eps or .pdf
gbd_map(data=anc_bloodsample_mapdata_2023,
        inset = F,
        sub_nat="none",
        limits=prop_lims, # change to whatever bins make sense for your data
        label=prop_labs, # label bins in the legend
        col="RdYlBu", # choose palette
        col.reverse=FALSE, #reverse palette if you want
        na.color="grey",
        title = "Proportion who had a blood sample taken during their ANC visit\n among women with a live birth, 2023", # map title
        fname=paste0(outdir, "anc_bloodsample_prop_map_2023_live.pdf"), # output file name
        legend.title="Percent blood sample taken") # save as .tif .eps or .pdf
gbd_map(data=anc_iron_mapdata_2023,
        inset = F,
        sub_nat="none",
        limits=prop_lims, # change to whatever bins make sense for your data
        label=prop_labs, # label bins in the legend
        col="RdYlBu", # choose palette
        col.reverse=FALSE, #reverse palette if you want
        na.color="grey",
        title = "Proportion who received iron supplementation during their\n ANC visit among women with a live birth, 2023", # map title
        fname=paste0(outdir, "anc_iron_prop_map_2023_live.pdf"), # output file name
        legend.title="Percent iron supplementation") # save as .tif .eps or .pdf
gbd_map(data=anc_weight_mapdata_2023,
        inset = F,
        sub_nat="none",
        limits=prop_lims, # change to whatever bins make sense for your data
        label=prop_labs, # label bins in the legend
        col="RdYlBu", # choose palette
        col.reverse=FALSE, #reverse palette if you want
        na.color="grey",
        title = "Proportion who had their weight measured during their ANC visit among women with a live birth, 2023", # map title
        fname=paste0(outdir, "anc_weight_prop_map_2023_live.pdf"), # output file name
        legend.title="Percent weight measured") # save as .tif .eps or .pdf
gbd_map(data=anc1_first3months_mapdata_2023,
        inset = F,
        sub_nat="none",
        limits=prop_lims, # change to whatever bins make sense for your data
        label=prop_labs, # label bins in the legend
        col="RdYlBu", # choose palette
        col.reverse=FALSE, #reverse palette if you want
        na.color="grey",
        title = "Proportion who had their first ANC visit in the first trimester\n among women with a live birth, 2023", # map title
        fname=paste0(outdir, "anc1_first3months_prop_map_2023_live.pdf"), # output file name
        legend.title="Percent first ANC visit in first 3 months") # save as .tif .eps or .pdf
gbd_map(data=anc_times_mean_mapdata_2023,
        inset = F,
        sub_nat="none",
        limits=mean_lims, # change to whatever bins make sense for your data
        label=mean_labs, # label bins in the legend
        col= c("darkred","darkgoldenrod2","yellow","navy"), # choose palette
        col.reverse=FALSE, #reverse palette if you want
        na.color="grey",
        title = "Mean number of ANC visits among women with a live birth, 2023", # map title
        fname=paste0(outdir, "anc_times_mean_map_2023_live.pdf"), # output file name
        legend.title="Mean number of ANC visits") # save as .tif .eps or .pdf
gbd_map(data=anc_binary_mapdata_2023,
        inset = F,
        sub_nat="none",
        limits=prop_lims, # change to whatever bins make sense for your data
        label=prop_labs, # label bins in the legend
        col="RdYlBu", # choose palette
        col.reverse=FALSE, #reverse palette if you want
        na.color="grey",
        title = "Proportion who received all key interventions in ANC care\n among women with a live birth, 2023", # map title
        fname=paste0(outdir, "anc_binary_prop_map_2023_live.pdf"), # output file name
        legend.title="Percent received") # save as .tif .eps or .pdf
gbd_map(data=anc_mean_comp_mapdata_2023,
        inset = F,
        sub_nat="none",
        limits=prop_lims, # change to whatever bins make sense for your data
        label=prop_labs, # label bins in the legend
        col="RdYlBu", # choose palette
        col.reverse=FALSE, #reverse palette if you want
        na.color="grey",
        fname = paste0(outdir, "anc_mean_comp_map_2023_live.pdf"), # output file name
        legend.title = "Percent received")
        
      
        
        
        
        
