###################################################################################################  
## Launch GPR exec script
## 11/12/2023
## Jessica Bishai | jbishai@uw.edu
## Description: 
###################################################################################################

# Set up environment ==============================================================================

rm(list=ls())

# filepath setup ----------------------------------------------------------------------------------
message("Setting up environment...")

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
repo_dir <- file.path(m , "hs/pub/code", user, "pcp/anc_quality")
message("test1")

# source function ==========================================================================================
source(file.path(repo_dir, "03_model/03S__launch_gpr_function.R"))
message("test1")

paths <- file.path(repo_dir, "util", "reference", "paths.csv")
  message("test1")

# launch GPR ======================================================================================
launch_gpr(group = "maternal_anc1",
           best = TRUE,
           notes = "",
           paths = paths)
  # 
  # rm(list = ls())
  # pacman::p_load(data.table, ggplot2, gtools, tidyverse, haven, labelled)
  # 
  # source('/ihme/code/st_gpr/central/stgpr/r_functions/utilities/utility.r')
  # source("/ihme/code/st_gpr/central/src/stgpr/api/public.R")
  # 
  # #source("r_functions/registration/sendoff.R")
  # 
  # # Read in config
  # run_id <- register_stgpr_model("/mnt/team/hs/pub/code/mcconrad/pcp/anc_quality/03_model/anc_quality_model_db.csv", 
  #                                model_index_id = 107)
  # 
  # stgpr_sendoff(run_id = run_id, 
  #               project = 'proj_health_sys')
  # 
  # # Check model status every minute (so we don't overwhelm the db!) until it finishes
  # status <- get_model_status(run_id)
  # while (status == 2) {
  #   cat("Model still running! Waiting a minute...\n")
  #   Sys.sleep(60)
  #   status <- get_model_status(run_id, verbose = TRUE)
  # }
  # 
  # print("Model finished!")
  

