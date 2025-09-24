########################################################################################################################
## Author: Will Gardner | wgard@uw.edu
## Adapted for HSSA Pregnancy Care by Thomas Glucksman | gluckt@uw.edu
## Date: 10/16/2024
## Project: Pregnancy Care Project (PCP)
## Purpose: Process collapsed data, add to exisiting data, and prep for model upload
########################################################################################################################

message("Setting up environment...")
rm(list=ls())

os <- .Platform$OS.type
if (os == "windows") {
    j <- "J:/"
    h <- "H:/"
    m <- "R:/team"
} else {
    j <- "/home/j/"
    m <- "/mnt/team"
    user <- Sys.info()[["user"]]
    h <- paste0("/snfs2/HOME/", user)
}

# load libraries & functions 
library(pacman)
pacman::p_load(data.table, stringr, glue, xlsx)
source(paste0("/ihme/cc_resources/libraries/current/r/get_location_metadata.R"))
source("/ihme/cc_resources/libraries/current/r/upload_bundle_data.R")
source("/ihme/cc_resources/libraries/current/r/get_bundle_data.R")
source("/ihme/cc_resources/libraries/current/r/save_bundle_version.R")
`%ni%` <- Negate(`%in%`)

# set arguments 
collapse_version <- "04232025"
repo_dir<- glue("/mnt/team/hs/pub/code/{user}/pcp/anc_quality")
input_dir <- glue("/mnt/team/hs/pub/anc_quality/data/collapsed_{collapse_version}")
xwalk_dir<- "/mnt/share/scratch/projects/hssa/pcp/anc_quality/xwalk"
output_dir <- paste0("/ihme/covariates/maternal/data/exp")

setwd(repo_dir)

locs <- get_location_metadata(release_id = 33, location_set_id=22)[level>=3, .(ihme_loc_id,location_id)]

############################################## MODEL PREP #############################################################
model_prep <- function(me, variable, parity_outlier, xwalk){
    message("Prepping collapsed data...")
    message("Loading input dataset...")
    
    # set up function
    clean_ihme_loc_id <- function(vec){
        vec <- str_remove_all(string = vec, pattern = "\\n")
        vec <- str_remove_all(string = vec, pattern = "\\r")
        vec <- str_remove_all(string = vec, pattern = "\\t")
        return(vec)
    }
    
    # load and clean data -----------------------------------------------------------------------------------------------
    if(xwalk==FALSE){
      df_new <- fread(glue("{input_dir}/{dir(input_dir)}"))[var == variable]
    } else {
      df_new <- fread(glue("{xwalk_dir}/anc_xwalk_vars.csv"))[var == variable]
    }
    df_new$ihme_loc_id <- clean_ihme_loc_id(df_new$ihme_loc_id)
    message(paste0("New collapsed ", variable, " data has ", nrow(df_new), " rows."))
    if(nrow(df_new) == 0){
        message(paste0("No data for ", variable, ". Skipping."))
        next
    }
    if(xwalk==FALSE){
      setnames(df_new,"mean","val")
    } else {
      setnames(df_new,"meanvar_adjusted","val")
      df_new<- dplyr::select(df_new, -mean)
      df_new$standard_error<- df_new$standard_error
    }
    
    df_new$underlying_nid <- ""
    df_new$me_name <- me
    df_new$year_id <- floor((df_new$year_start + df_new$year_end)/2)
    df_new$missing_design_vars <- NA
    df_new$cv_outlier <- ""
    df_new$bundle <- me #maternal?
    df_new$dhs_data <- NA
    # make covariates for survey names
    df_new$cv_dhs <- 0
    df_new$cv_dhs[df_new$survey_name == "DHS"|
                      df_new$survey_name == "MACRO_DHS"|
                      df_new$survey_name == "DHS estimate"|
                      df_new$survey_name == "MACRO_DHS_SP"] <- 1
    df_new$cv_mics <- 0
    df_new$cv_mics[df_new$survey_name == "MICS" | df_new$survey_name == "UNICEF_MICS"] <- 1
    df_new$cv_papfam <- 0
    df_new$cv_papfam[df_new$survey_name == "ARAB_LEAGUE_PAPFAM" | df_new$survey_name == "PAPFAM"] <- 1
    df_new$cv_rhs <- 0
    df_new$cv_rhs[df_new$survey_name == "CDC_RHS" | df_new$survey_name == "RHS"] <- 1
    df_new$cv_lsms <- 0
    df_new$cv_lsms[df_new$survey_name == "WB_LSMS" | df_new$survey_name == "LSMS" | df_new$survey_name == "WB_LSMS_ISA"] <- 1
    df_new$cv_whs <- 0
    df_new$cv_whs[df_new$survey_name == "WHO_WHS" | df_new$survey_name == "WHS"] <- 1
    df_new$cv_global_fund <- 0
    df_new$cv_global_fund[df_new$survey_name == "GLOBAL_FUND_HOUSEHOLD_SURVEY"] <- 1
    df_new$cv_survey_other <- 0
    df_new[!is.na(survey_name) & cv_dhs == 0 & cv_mics == 0 & cv_papfam == 0 & cv_rhs == 0 & cv_lsms == 0 & cv_whs == 0 & cv_global_fund == 0, 
           cv_survey_other := 1]
    df_new$cv_admin <- 0
    
    # set a few additional needed variables 
    df_new$file_nid <- NA
    df_new$file_location <- NA
    df_new$sex_id <- 3
    df_new$sex <- "Both"
    df_new$age_group_id <- 22
    df_new$var <- NULL
    df_new[is.na(standard_error), standard_error := max(standard_error, na.rm = TRUE)] # impute as max observed standard error
    df_new$variance <- df_new$standard_error^2
    #df_new[variance < 0.000000001, `:=`)variance := 0.000000001]
    # ST-GPR will fail if variance = 0. It's rounded down to 0 at 1e-12
    #df_new[variance < 1e-11, `:=`(variance = 1e-11, note_modeler = paste0(note_modeler, "; Variance increased to 0.0001."))]
    if("note_modeler" %in% colnames(df_new)){
        df_new[variance < 1e-11, note_modeler := paste0(note_modeler, "; Variance increased from ", variance, "to 1e-11")]
    } else {
        df_new[variance < 1e-11, note_modeler := paste0("Variance increased from ", variance, "to 1e-11")]#paste0(note_modeler, "; Variance increased from ", variance, "to 1e-11")]
    }
    df_new[variance < 1e-11, variance := 1e-11]
    
    df_new$is_outlier <- 0
    if (variable %in% c("anc_times")) {
      df_new$measure<- "continuous"
    } else {
    df_new$measure <- "proportion"
    }
    df_new <- merge(df_new,locs,by="ihme_loc_id")
    setnames(df_new,"age_start","age_year")
    df_new$age_end <- NULL
    # filter age <2
    df_new <- df_new[age_year < 2,]
    df_new$year_id <- df_new$year_id - df_new$age_year # cohort aging back
    df_new$year_start <- df_new$year_id
    df_new$year_end <- df_new$year_id
    df_new$seq <- ""
    if("note_modeler" %ni% colnames(df_new)) df_new$note_modeler <- ""
    if("note_SR" %ni% colnames(df_new)) df_new$note_SR <- ""
    message("Collapsed data prepped!")
    
    message("Adding to bundle...")
    print(me)
    # bid <- fread("util/reference/paths.csv")[me_names==me, stgpr_bundle_id]
    bid <- fread("03_model/anc_quality_model_db.csv")[me_name==me, bundle_id]
    print(bid)
    
    # Clear out any matching NIDs already in bundle and upload new data SHOULDN'T BE NECESSARY ANYMORE
    message("Clearing old NIDs")
    bundle <- get_bundle_data(bid)
    bundle <- bundle[nid %in% unique(df_new$nid) | (val == 0 & nid %ni% unique(df_new$nid)), .(seq)]
    if(nrow(bundle) > 0){
        write.xlsx(bundle, paste0("/share/covariates/maternal/data/bundle/", me, "clear_seqs.xlsx"), row.names = FALSE, sheetName="extraction")
        upload_bundle_data(bid, paste0("/share/covariates/maternal/data/bundle/", me, "clear_seqs.xlsx"))
    }
    message("Uploading new data")
    # df_new <- rbind(df_new, bundle, fill=TRUE)
    filepath <- paste0("/share/covariates/maternal/data/bundle/", me, "_upload_", 
                       format(lubridate::with_tz(Sys.time(), tzone="America/Los_Angeles"), "%Y-%m-%d"),".xlsx")
    write.xlsx(df_new, filepath, sheetName="extraction")
    upload_bundle_data(bid, filepath)
    message("saving bundle version pre-outlier")
    save_bundle_version(bid, description = paste0("Saving pre-outliering ", today(tzone = "America/Los_Angeles")),automatic_crosswalk = TRUE)
    # 2/22/24 we added this correction because ANC1, ANC4, and PPC have within-survey bias due to woman's parity
    #if(parity_outlier & variable %in% c("anc1", "anc2", "anc4", "anc8", "pnc", "pnc_child", "mcare")){
    #    message("outliering data from more than 2 year before survey (parity correction)")
    #    # save the bundle version (this is why we save the bundle after uploading data first)
    #    message("saving bundle version pre-outlier")
    #    save_bundle_version(bid, description = paste0("pre-parity outlier ", today(tzone = "America/Los_Angeles")))
    #    df_new[, max_yr := max(year_end), by = .(nid, ihme_loc_id)]
    #    df_new[year_end <= max_yr - 2, is_outlier := 1]
    #    df_new[year_end <= max_yr - 2, note_modeler := paste(note_modeler, "outliered bc >2 years before data collection")]
    #    filepath <- paste0("/share/covariates/maternal/data/bundle/", me, "_upload_parity_outlier_", 
    #                       format(lubridate::with_tz(Sys.time(), tzone="America/Los_Angeles"), "%Y-%m-%d"),".xlsx")
    #    write.xlsx(df_new, filepath, sheetName="extraction")
    #    message("re-saving bundle with outliers")
    #    upload_bundle_data(bid, filepath)
    #}
    
  
    output_old = paste0(output_dir, "/", me, ".csv")
    if (file.exists(output_old)) df_old <- data.table(read.csv(output_old))
    if (exists("df_old")) {
        message("Adding to old data...")
        write.csv(df_old, paste0(output_dir, "/archive/", me, ".csv"), row.names=F)
        message(paste0("Old data archived at /share/covariates/maternal/data/exp/archive/", me, ".csv"))
        message("Removing any duplicate NIDs from old data")
        nids <- df_new$nid
        df_old <- df_old[!df_old$nid %in% nids, ]
        df <- rbind(df_old, df_new, fill = TRUE)
    } else {
        df <- df_new
    }
   
    
    
    message("New data successfully added!")
    message(paste0("Final dataset has ", nrow(df), " rows."))
    message("Exporting final dataset for model upload...")
    write.csv(df, paste0(output_dir, "/", me, ".csv"), row.names = F)
    
    message("Success! New data uploaded.")
}

# Run prep
# Designate which indicators you want to prep and upload
# for(item in list(c("anc_urine_prop", "anc_urine"),
#                  c("anc_bp_prop", "anc_bp"),
#                  c("anc_bloodsample_prop", "anc_bloodsample"),
#                  c("anc_iron_prop", "anc_iron"),
#                  c("anc_weight_prop", "anc_weight"),
#                  c("anc_comp_prop", "anc_bin_comp"),
#                  c("anc_comp_mean", "anc_mean_comp"))) {
# for(item in list(c("anc_comp_prop", "anc_bin_comp"),
#                  c("anc_comp_mean", "anc_mean_comp"))) {
for (item in list(c("anc_iron_prop","anc_iron"))) {
    
    variable <- item[2]
    me <- item[1]
    print(c(variable, me))
    model_prep(me = me, variable = variable, parity_outlier = TRUE, xwalk= FALSE)
}

### END ###