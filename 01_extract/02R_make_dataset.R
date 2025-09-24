###################################################################################################  
## Collapse maternal microdata
## 11/07/2023
## Jessica Bishai | jbishai@uw.edu
## Description: Source the collapse function and run
###################################################################################################

# Set up environment ==============================================================================

rm(list=ls())

# filepath setup ----------------------------------------------------------------------------------
os <- .Platform$OS.type
if (os == "windows") {
  j <- "J:/"
  h <- "H:/"
} else {
  j <- "/home/j/"
  user <- Sys.info()[["user"]]
  h <- paste0("/snfs2/HOME/", user)
}

# load packages -----------------------------------------------------------------------------------
library(pacman)
pacman::p_load(tidyverse, ggpubr, lubridate, data.table)

# merge datasets together -------------------------------------------------------------------------
j_sources <- fread("/mnt/team/hs/pub/anc_quality/data/collapsed_04072025/collapse_maternal_2025-04-23.csv")
l_sources <- fread("/mnt/team/hs/pub/anc_quality/data/collapsed_04072025/LU/collapse_maternal_2025-04-23.csv")
dataset <- rbind(j_sources, l_sources)
fwrite(dataset, "/mnt/team/hs/pub/anc_quality/data/collapsed_04232025/iron_only_anc.csv")
