###################################################################################################  
## Collapse maternal anc quality
## 11/07/2023
## Jessica Bishai | jbishai@uw.edu
## Description: Source the collapse function and run
###################################################################################################

# Collapse Instructions ==============================================================================

# mcparent's method for standardized runs:
#   0. Optional: if running multiple versions,
#       rename run.date in collapse.R (optional: if running multiple versions on the same day)
#       adjust config path in collapse.R (optional: if running multiple versions in parallel)
#       adjust collapse_prep path in collapse.R (optional: if running multiple versions in parallel)
#   1. Save collapse.R
#   2. Submit job
#       In "Terminal" tab in RStudio, enter the following, in order:
#         ssh mcparent@gen-slurm-slogin-p01.cluster.ihme.washington.edu
#         srun --mem=200G -c 4 -t 24:00:00 -C archive -A proj_health_sys -p long.q --pty bash
#         python3 /ihme/singularity-images/rstudio/shells/python/interactiveR.py
#         source("/mnt/team/hs/pub/code/mcparent/pcp/anc_quality/01_extract/01R_collapse.R")
#   3. Confirmed job ran successfully (it may not always)

# Manual Combination of L & J Collapsed Data:
  # Note that because LIMITED USE prepped data needs to remain on L:,
  # and because the collapse.launch function can only pull from 1 prepped directory,
  # you will need to manually combine L: and J: collapses.
  # This could be set up better but works for now.
  # Code template below - make sure to update file paths to desired collapse dates.
# collapse_l <- fread("/ihme/limited_use/LIMITED_USE/LU_GBD/ubcov_extractions/pregnancy_care/anc_quality/data/collapsed_01272025/collapse_maternal_2025-01-27.csv")
# collapse_j <- fread("/mnt/team/hs/pub/anc_quality/data/collapsed_01292025/collapse_maternal_2025-01-30.csv")
# collapse_l_and_j <- rbind(collapse_l, collapse_j)
# fwrite(collapse_l_and_j, paste0("/mnt/team/hs/pub/anc_quality/data/collapsed_l_and_j/collapse_maternal_",Sys.Date(), ".csv"))


# Set up environment ==============================================================================

rm(list=ls())

# filepath setup ----------------------------------------------------------------------------------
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

# load packages -----------------------------------------------------------------------------------
library(pacman)
pacman::p_load(lubridate, data.table, glue, dplyr, readr)

# Step 1: Prep ====================================================================================
repo_dir <- glue("{m}/hs/pub/code/gluckt/pcp/anc_quality")
source(glue("{repo_dir}/01_extract/01S_collapse_prep.R"))

# Note: This code is designed to prep and collapse on EITHER limited-use OR non-limited use data.
# Make your selection on which to run in the following chunk.
# To combine the collapsed data sets, see the Note at the end of this file.

# NON-LIMITED USE DATA
# extract.path.full <- "/mnt/team/hs/pub/lsae/microdata/best_extractions"
# output.path <- "/mnt/team/hs/pub/anc_quality/data/mcconrad_test"

# LIMITED USE DATA
extract.path.full <- "/mnt/share/limited_use/LIMITED_USE/LU_GBD/ubcov_extractions/pregnancy_care/best_extractions"
output.path <- "/ihme/limited_use/LIMITED_USE/LU_GBD/ubcov_extractions/pregnancy_care/anc_quality/data/mcconrad_test"  # previously "/ihme/limited_use/LIMITED_USE/LU_GBD/ubcov_extractions/pregnancy_care/quality_prepped"

run.date <- format(Sys.Date(), "%m%d%Y")
run.date <- "040232025"
collapse_prep(extract.path.full, output.path, run.date)

####################################################################################################
####################################################################################################
######################################## PAUSE HERE ################################################
####################################################################################################
####################################################################################################

# Pause here to see if the file `errors_{j/l_date}.csv` was generated in the output subdirectory /errors. 
# If so, either deal with the errors or make note of the errors so they can be dealt with later. 
# The file `errors.csv` MUST BE REMOVED before step 2 can commence.
# Step 2: Launch ==================================================================================
## Update config
config <- fread(glue("/mnt/team/hs/pub/code/mcconrad/pcp/anc_quality/01_extract/01S_config.csv"))
config$input.root <- glue("{output.path}/prepped_{run.date}")
config$output.root <- glue("{output.path}/collapsed_{run.date}")
fwrite(config, glue("{repo_dir}/01_extract/01S_config.csv"))

## Load Functions 
ubcov_central <- glue("{repo_dir}/util/ubcov_central/") # paste0("/share/code/ubcov/ubcov_central/")
setwd(ubcov_central)
source("modules/collapse/launch.r")

######################################################################################################################

## Settings
topic <- "maternal" ## Subset config.csv
config.path <-  glue("/mnt/team/hs/pub/code/mcconrad/pcp/anc_quality/01_extract/01S_config.csv") ## Path to config.csv
parallel <- TRUE ## Run in parallel?
cluster_project <- 'proj_health_sys' ## You must enter a cluster project in order to run in parallel
fthreads <- 8 ## How many threads per job (used in mclapply) | Set to 1 if running on desktop
m_mem_free <- 100 ## How many GBs of RAM to use per job # mcparent: increased from 25-->125-->525 on 29 Jan 2025, due to 12/697 jobs running out of memory.  The largest dataset of these 12 was about 4.2x as big as the largest dataset that did not run out of memory on collapse.  These are US datasets: not important for estimation per se, but potentially helpful for anc_tt gold standard definition.  I think the 125 worked, but reup to 525 if "out of memory" error.
h_rt <- "10:00:00"  ## How much run time to request per job | format is HH:MM:SS | 
  # mcparent: As of 29 Jan 2025, 9 data files are timing out (tested multiple runs) even after increasing time limit to 10 hrs 2 525 memory.
  # If you need to troubleshoot these, look into the output logs (not error), which will tell you the names/NIDs of the datasets & show that they appear to freeze after trying to collapse anc_iron_folic.
  # Notably they appear to be large surveys (IND), but not the largest files.
  # Corey Teply also offered his rewritten collapse code: https://ihme.slack.com/archives/CPELNEBM5/p1738260336045569?thread_ts=1738259738.241839&cid=CPELNEBM5
  # Best practice that may clear the error would be moving from ubcov to the new infrastructure, Winnower.
logs <- paste0("/share/temp/slurmoutput/", user, "/errors/") # Path to logs

## Launch collapse

df <- collapse.launch(topic=topic, 
                      config.path=config.path, 
                      parallel=parallel, 
                      cluster_project=cluster_project, 
                      fthreads=fthreads, 
                      m_mem_free=m_mem_free, 
                      h_rt=h_rt, 
                      logs=logs, 
                      central.root=ubcov_central,
                      run_epi = FALSE)