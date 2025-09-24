########################################################################################################################
## Authors: Jessica Bishai  | jbishai@uw.edu  | April 2024 - Aug 2024 
##          Marie Parent    | mcparent@uw.edu | Sep 2024 - present
## Date: 04/23/2024
## Project: PCP-- ANC Quality
## Purpose: Generate ANC Quality indicators for collapsing
########################################################################################################################
## REQUIRED INPUT:
##    extract.path ->  file path to where extracted data resides ("/share/covariates/maternal/data/extract/")
##    output.path  ->  file path to where indicator-generated data should be stored pre-collapse ("/share/covariates/maternal/data/prepped/")                     
########################################################################################################################
## ANC Quality Indicators: 
## MATERNAL
## anc_iron_folic: iron-folic acide supplementation
## anc_iron: iron supplementation
## anc_weight
## anc_bp
## anc_bloodsample
## anc_urine
## anc_tt: tetanus toxoid vaccination reference def
## anc_tt_alt1: tetanus toxoid vaccination alternative def 1
## anc_tt_alt2: tetanus toxoid vaccination alternative def 2
## anc_tt_alt3: tetanus toxoid vaccination alternative def 3
## anc_tt_alt4: tetanus toxoid vaccination alternative def 4
## anc_dangersigns_counseling
## anc_hiv: HIV testing/counseling
## anc_iptp: intermittent preventive treatment of malaria in pregnancy (malaria prophylaxis)
## anc_tx_worms
## anc1_first3months
## anc_times: number of ANC visits
########################################################################################################################


collapse_prep <- function(extract.path, output.path, run.date){
  
  # Set up environment ============================================================================
  message("Setting up environment...")
  library(pacman)
  pacman::p_load(data.table, dplyr, parallel, haven, readstata13)
  
  os <- .Platform$OS.type
  if (os == "windows") {
    j <- "J:/"
    h <- "H:/"
  } else {
    j <- "/home/j/"
    user <- Sys.info()[["user"]]
    h <- paste0("/snfs2/HOME/", user)
  }
  
  `%ni%` <- Negate(`%in%`)
  source("/ihme/cc_resources/libraries/current/r/get_location_metadata.R")
  locs <- get_location_metadata(location_set_id = 35, release_id = 33)
  
  ## Set up to collapse ===========================================================================
  # create output path if it doesn't exist already
  output.dir = output.path
  output.path = glue("{output.path}/prepped_{run.date}")
  if (!dir.exists(output.path)) dir.create(output.path, recursive=TRUE)
  
  ## create indicators lists
  qual_indicators <- c("anc_bin_abcd", "anc_mean_abcd", "anc_bin_abce", "anc_mean_abce", 
                       "anc_bin_abcf", "anc_mean_abcf", "anc_bin_abde", "anc_mean_abde", 
                       "anc_bin_abdf", "anc_mean_abdf", "anc_bin_abef", "anc_mean_abef", 
                       "anc_bin_acde", "anc_mean_acde", "anc_bin_acdf", "anc_mean_acdf", 
                       "anc_bin_acef", "anc_mean_acef", "anc_bin_adef", "anc_mean_adef", 
                       "anc_bin_bcde", "anc_mean_bcde", "anc_bin_bcdf", "anc_mean_bcdf", 
                       "anc_bin_bcef", "anc_mean_bcef", "anc_bin_bdef", "anc_mean_bdef", 
                       "anc_bin_cdef", "anc_mean_cdef", "anc_bin_abcde", "anc_mean_abcde", 
                       "anc_bin_abcdf", "anc_mean_abcdf", "anc_bin_abcef",  "anc_mean_abcef", 
                       "anc_bin_abdef", "anc_mean_abdef", "anc_bin_acdef", "anc_mean_acdef", 
                       "anc_bin_bcdef", "anc_mean_bcdef", "anc_bin_abcdef", "anc_mean_abcdef")
  
  indicators <- c("anc_iron_folic", "anc_iron", "anc_weight", "anc_bp", "anc_bloodsample", "anc_urine",
                  "anc_tt", "anc_tt_alt1", "anc_tt_alt2", "anc_tt_alt3", "anc_tt_alt4",
                  "anc_dangersigns_counseling", "anc_hiv", "anc_iptp", "anc_tx_worms", "anc1_first3months",
                  "anc_times", qual_indicators)
  
  sources <- c("anc_ever", "anc_times", "anc_attendant_mapped", "anc_location_mapped",
               "anc_height", "anc_weight", "anc_bp", "anc_urine", "anc_bloodsample",
               "anc_ultrasound", "anc_dangersigns_counseling", "anc_wheretogo_compl",
               "anc_bf_promotion", "anc_hiv_counseling", "anc_hiv_testing", "anc_aids_counselandtest",
               "anc_malaria_medicine", "anc_malaria_alcoartem", "anc_malaria_chloroquine",
               "anc_malaria_fansidar", "anc_malaria_panadol", "anc_malaria_quinine", 
               "anc1_first3months", "anc1_months", "anc_dangersigns_counseling",
               "anc_tx_worms", "iron_supp_pregnancy", "folic_supp_pregnancy", 
               "iron_folic_supp_pregnancy", "tt_ever", "tt_duringpreg_ever", "tt_duringpreg_times", 
               "tt_beforepreg_ever", "tt_beforepreg_times")
  message("Indicators being passed to fix.anc.denom:")
  print(setdiff(indicators, c("anc_times", "anc_iron")))
  
  ## Other reference
  error <- data.frame()
  count <- 0
  
  ## Define collapse functions ====================================================================
  # load files function ---------------------------------------------------------------------------
  load.file <- function(file) {
    ext <- strsplit(basename(file), "[.]")[[1]][2] %>% tolower
    if (ext=="csv") {
      df <- fread(file)
    } else if (ext %in% c("dta", "tmp")) {
      df <- try(read_dta(file))
      if ('try-error' %in% class(df)) df <- read.dta13(file)
    } else stop("File not accepted")
    return(data.table(df))
  }
  
  # Prep for indicator generation function --------------------------------------------------------
  collapse.prep <- function(df) {
    
    ## age_id prep
    # Child age is based on either "child_age_year" or "age_year".
    # child_age_year should always be used over age_year.
    # Rename age variable "age_year" if "child_age_year".
    if ("child_age_year" %in% names(df)) {
      df[, age_year := child_age_year] # this will overwrite the entire age_year column if it exists, or create the age_year column
      df[, child_age_year := NULL]
      # If child_age_year replaces age_year but there is no corresponding child_sex_id,
      # then we need to delete the adult sex_id variable so it isn't incorrectly carried over as child's sex_id.
      # (Unlikely since we don't currently collapse based on child's sex_id).
      if ("sex_id" %in% names(df) && !("child_sex_id" %in% names(df))) {df[, sex_id := NULL]}
    }

    ## sex_id prep
    # If child_sex_id exists, replace sex_id with child_sex_id.
    # FYI: as of Jan 27 2025, no surveys have a variable called child_sex_id.
    if ("child_sex_id" %in% names(df)) {
      df[, sex_id := child_sex_id]
      df[, child_sex_id := NULL]
    }
    
    ## Round age_year and restrict ages to < 5
    if ("age_year" %in% names(df)) { # "if" statement is required here, since check for age_year existence happens later in pre.collapse.check()
      df[, age_year := floor(age_year)]
      df <- df[age_year < 5, ]
    }
    
    ## Impute 0s for tt_beforepreg_times and tt_duringpreg_times:
    ## An investigation found that for some surveys, a 0 answer to tt_ever or 
    ## tt_duringpreg_ever resulted in "NA" rather than 0 for tt_beforepreg_times 
    ## or tt_duringpreg_times.  Recode these NAs as 0.

    ## Impute 0s for tt_beforepreg_times
    # If the prepped data has tt_beforepreg_times column
    if ("tt_beforepreg_times" %in% colnames(df) &&
        # And tt_beforepreg_times minimum value is 1 (indicating that 0 values must be imputed)
        min(df$tt_beforepreg_times, na.rm = T) == 1) {
      # Check if tt_ever column exists and is not only NA values.
      if ("tt_ever" %in% colnames(df) && any(!is.na(df[, tt_ever]))) {
        # If so, use a tt_ever == 0 to assume tt_beforepreg_times == 0 (if tt_ever is 1 or NA, tt_beforepreg_times is left as NA)
        message(paste("Imputing tt_beforepreg_times = 0 using tt_ever == 0 for", file))
        df[tt_ever == 0, tt_beforepreg_times := 0]
        } else { # If tt_ever column DNE / does not have non-NA values,
          # use the same set of source variables as for anc_quality to impute 0 where tt_beforepreg_times == NA.
          message(paste("Imputing tt_beforepreg_times = 0 using anc quality sources for ", file))
          impute_sources <- c("anc_iron", "anc_weight", "anc_bp", "anc_bloodsample", "anc_urine")
          has_sources <- impute_sources[impute_sources %in% colnames(df)]
          if (length(has_sources) == 0) {
            message(paste("Cannot impute tt_duringpreg_times = 0. No anc quality sources available. 
                          Dropping tt_duringpreg_times from this dataset. 
                          File:", file))
            df[, tt_beforepreg_times := NULL]
          } else {
            df[, ttimpute_source_count_nonNA := rowSums(!is.na(.SD), na.rm = TRUE), .SDcols = has_sources]
            # if any of the anc quality sources is non-NA, impute 0 for the missing tt_beforepreg_times.
            df[is.na(tt_beforepreg_times) & ttimpute_source_count_nonNA > 0, tt_beforepreg_times := 0]
          }
    } }
    
    # Impute 0s for tt_duringpreg_times
    # If the prepped data has tt_duringpreg_times column
    if ("tt_duringpreg_times" %in% colnames(df) &&
        # And tt_duringpreg_times minimum value is 1 (indicating that 0 values must be imputed)
        min(df$tt_duringpreg_times, na.rm = T) == 1) {
      # Check if tt_duringpreg_ever column exists and is not only NA values.
      if ("tt_duringpreg_ever" %in% colnames(df) && any(!is.na(df[, tt_duringpreg_ever]))) {
        # If so, use a tt_duringpreg_ever == 0 to assume tt_duringpreg_times == 0 (if tt_duringpreg_ever is 1 or NA, tt_duringpreg_times is left as NA)
        message(paste("Imputing tt_duringpreg_times = 0 using tt_duringpreg_ever == 0 for", file))
        df[tt_duringpreg_ever == 0, tt_duringpreg_times := 0]
      } else { # If tt_duringpreg_ever column DNE / does not have non-NA values,
        # use the same set of source variables as for anc_quality to impute 0 where tt_duringpreg_times == NA.
        message(paste("Imputing tt_duringpreg_times = 0 using anc quality sources for ", file))
        impute_sources <- c("anc_iron", "anc_weight", "anc_bp", "anc_bloodsample", "anc_urine")
        has_sources <- impute_sources[impute_sources %in% colnames(df)]
        if (length(has_sources) == 0) {
          message(paste("Cannot impute tt_duringpreg_times = 0. No anc quality sources available. 
                        Dropping tt_duringpreg_times from this dataset. 
                        File:", file))
          df[, tt_duringpreg_times := NULL]
          } else {
            df[, ttimpute_source_count_nonNA := rowSums(!is.na(.SD), na.rm = TRUE), .SDcols = has_sources]
            # if any of the anc quality sources is non-NA, impute 0 for the missing tt_duringpreg_times.
            df[is.na(tt_duringpreg_times) & ttimpute_source_count_nonNA > 0, tt_duringpreg_times := 0]
          }
      } }
        
    return(df)
  }
  
  ## Check for errors function --------------------------------------------------------------------
  pre.collapse.check <- function(df) {
    continue <- FALSE
    error <- ""
    survey_mod <- unique(df$survey_module)
    
    check1 <- 0 # check for key anc variable columns
    check2 <- 0 # check for age_year column
    check3 <- 0 # check for (under 5) rows in the dataframe
    check4 <- 0 # check whether anc data exists for any (under 5) rows
    
    # Check for key anc variable columns
    # jbishai: If none of the following columns exist, then we cannot derive anc1, 
    # which often leads to all anc_quality indicators generating no data.
    anc1_vars <- c("anc_ever", "anc_attendant", "anc_location", "anc_times") # key anc variables
    check1 <- ifelse(any(anc1_vars %in% names(df)), 1, 0)
    if (check1 == 0) error <- paste0(error, ";Missing all key anc variables (anc_ever, anc_attendant, anc_location, anc_times)")
    
    # Check for age_year column
    check2 <- ifelse("age_year" %in% names(df), 1, 0)
    if (check2 == 0) error <- paste0(error, ";No age_year variable (derived from child_age_year or age_year)")
    
    # Check for (under 5) rows in the dataframe
    check3 <- ifelse(nrow(df) > 0, 1, 0)
    if (check3 == 0) error <- paste0(error, ";No under 5 rows")
    
    # Check whether key anc variable data exists for (under 5) rows
    anc1_vars_in_df <- anc1_vars[anc1_vars %in% names(df)]
    missing_data = sapply(df[, .SD, .SDcols = anc1_vars_in_df],
                          function(x) all(is.na(x)))
    check4 <- ifelse(!(all(missing_data)), 1, 0)
    if (check4 == 0) error <- paste0(error, ";Under 5 rows have no anc data")
    
    checklist <- c(check1, check2, check3, check4)
    
    # If there are any errors, do not collapse
    continue <- all(checklist==1)
    if (error != "") print(error)
    return(list(continue, error))
  }
  
  ## Check for errors post-indicator gen -----------------------------------------------------------
  post.collapse.check <- function(df) {
    continue <- FALSE
    error <- ""
    
    # Make sure at least one generated indicator has data
    validation_indicators = setdiff(indicators, qual_indicators)
    inds = intersect(names(df), validation_indicators)
    check1 = 0 
    for (ind in inds) {
      check1 <- check1 + any(!is.na(df[[ind]]))
    }
    
    if (check1 == 0) error <- glue::glue("{error}; No indicator data generated for {glue_collapse(inds, sep = ', ')}")
    
    checklist <- c(check1)
    # If there are any errors, do not write collapse file
    continue = all(checklist >= 1)
    print(error)
    print(error != "")
    if (error != "") print(error)
    return(list(continue, error))
  }

  ## Helpers ---------------------------------------------------------------------------------------
  # For anc indicators, set to NA if no anc was recieved 
  fix.anc.denom <- function(df, ind) {
    if (ind %in% names(df)) {
      message("Fixing: ", ind)
      df[anc1 == 0 | is.na(anc1), eval(ind) := NA]
    }
  }

  ## Generate indicators function -----------------------------------------------------------------
  collapse.gen <- function(df) {
    
    # DO NOT GENERATE ANC_TIMES BEFORE THIS!
    # Clean anc_times. 
    if ("anc_times" %in% names(df)) {
      # Defer to anc_ever where anc_times conflicts.
      if ("anc_ever" %in% names(df)) {
        df <- df[anc_ever == 0, anc_times := 0] 
        df <- df[anc_ever == 1 & anc_times == 0, anc_times := NA]
      }
      # Values above 40 are considered implausible.
      df <- df[anc_times > 40, anc_times := NA] 
    }
      
    # Generate anc1, anc2, anc4, anc8
    df <- df[, anc1 := NA_integer_] # NA by default, representing cases where we don't know whether there was ANC
    if ("anc_ever" %in% names(df)) {
      df <- df[anc_ever==1, anc1 := 1]
      df <- df[anc_ever==0, anc1 := 0]
    }
    if ("anc_times" %in% names(df)) {
      df <- df[anc_times >=1, anc1 := 1]
      df <- df[anc_times < 1, anc1 := 0]
      df <- df[anc_times >=4, anc4 := 1]
      df <- df[anc_times < 4, anc4 := 0]
      df <- df[anc_times >=2, anc2 := 1]
      df <- df[anc_times < 2 & anc_times >= 1, anc2 := 0]
      df <- df[anc1 == 0, anc2 := NA]
      df <- df[anc_times >=8, anc8 := 1]
      df <- df[anc_times < 8 & anc_times >= 1, anc8 := 0]
      df <- df[anc1 == 0, anc8 := NA]
    }
    # If neither anc_ever nor anc_times is given, but anc_attendant is given, 
    # we can assume there was at least 1 anc visit.
    if ("anc_attendant_mapped" %in% names(df)) {
      df <- df[is.na(anc1) & !(is.na("anc_attendant_mapped") |
                                   anc_attendant_mapped == "" |
                                   anc_attendant_mapped == "none"),
               anc1 := 1]
    }
    # If neither anc_ever nor anc_times is given, but anc_location is given, 
    # we can assume there was at least 1 anc visit.
    if ("anc_location_mapped" %in% names(df)) {
      df <- df[is.na(anc1) & !(is.na("anc_location_mapped") |
                                   anc_location_mapped == "" |
                                   anc_location_mapped == "none"),
               anc1 := 1]
    } 

    # Add any missing source columns as NA vectors.
    for (source in sources) {
      if (source %ni% names(df)) {
          df[, (source) := NA] } }
    
    # Clean tt_beforepreg_times & tt_duringpreg_times. Values above 7 are considered implausible.
    if ("tt_beforepreg_times" %in% names(df)) {df <- df[tt_beforepreg_times > 7, tt_beforepreg_times := NA]}
    if ("tt_duringpreg_times" %in% names(df)) {df <- df[tt_duringpreg_times > 7, tt_duringpreg_times := NA]}
    
    # Create "condition" vector to subset the data to only rows where at least 
    # one of the source variables of interest is non-NA
    existing_vars <- sources[sources %in% names(df)]
    condition <- Reduce(`|`, lapply(df[, ..existing_vars, with = FALSE], function(x) !is.na(x)))
    # Subset the data table based on the condition
    df <- df[condition]
    
    # Generate year_id
    if(nrow(df[year_start != year_end]) > 0){
      message("Note: year_start and year_end do not always match")
    }
    df[, year_id := ceiling(mean(c(year_start, year_end)))]
    
    ## anc_iron_folic ---------------------------------------------------------------------------
    message("anc_iron_folic collapse")
    if("iron_folic_supp_pregnancy" %in% names(df)){
      # if iron_folic_supp_pregnancy exists
      df <- df[!is.na(iron_folic_supp_pregnancy), anc_iron_folic := ifelse(iron_folic_supp_pregnancy == 1, 1, 0)]
      if("iron_supp_pregnancy" %in% names(df) & "folic_supp_pregnancy" %in% names(df)){
        # if iron_folic_supp_pregnancy exists but is 0, and iron_supp_pregnancy and folic_supp_pregnancy exist
        df <- df[anc_iron_folic == 0 & !is.na(iron_supp_pregnancy) & !is.na(folic_supp_pregnancy), anc_iron_folic := ifelse(iron_supp_pregnancy == 1 & folic_supp_pregnancy == 1, 1, 0)]
      }
    }
    if("iron_supp_pregnancy" %in% names(df) & "folic_supp_pregnancy" %in% names(df)){
      # if anc_iron_folic doesn't exist yet, create it
      if("anc_iron_folic" %ni% names(df)) df[, anc_iron_folic := NA]
      # if iron_folic_supp_pregnancy doesn't exist but iron_supp_pregnancy and folic_supp_pregnancy do
      df <- df[(is.na(anc_iron_folic) | anc_iron_folic == 0) & !is.na(iron_supp_pregnancy) & !is.na(folic_supp_pregnancy), 
               anc_iron_folic := ifelse(iron_supp_pregnancy == 1 & folic_supp_pregnancy == 1, 1, 0)]
    }
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_iron --------------------------------------------------------------------------------
    message("anc_iron collapse")
    # if iron_supp_pregnancy is in the df, anc_iron = iron_supp_pregnancy
    if("iron_supp_pregnancy" %in% names(df)){
      df <- df[!is.na(iron_supp_pregnancy), anc_iron := ifelse(iron_supp_pregnancy == 1, 1, 0)]
    }
    # if iron_supp_pregnancy is not in the df or is 0, anc_iron = iron_folic_supp_pregnancy
    if("iron_folic_supp_pregnancy" %in% names(df)){
      if("anc_iron" %ni% names(df)) df[, anc_iron := NA]
      df <- df[(is.na(anc_iron) | anc_iron == 0) & !is.na(iron_folic_supp_pregnancy), 
               anc_iron := ifelse(iron_folic_supp_pregnancy == 1, 1, 0)]
    }
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_weight ------------------------------------------------------------------------------
    message("anc_weight collapse")
    if("anc_weight" %in% names(df)){
      df <- df[!is.na(anc_weight), anc_weight := ifelse(anc_weight == 1, 1, 0)]
    }
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_bp ----------------------------------------------------------------------------------
    message("anc_bp collapse")
    if("anc_bp" %in% names(df)){
      df <- df[!is.na(anc_bp), anc_bp := ifelse(anc_bp == 1, 1, 0)]
    }
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_bloodsample -------------------------------------------------------------------------
    message("anc_bloodsample collapse")
    if("anc_bloodsample" %in% names(df)){
      df <- df[!is.na(anc_bloodsample), anc_bloodsample := ifelse(anc_bloodsample == 1, 1, 0)]
    }
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_urine -------------------------------------------------------------------------------
    message("anc_urine collapse")
    if("anc_urine" %in% names(df)){
      df <- df[!is.na(anc_urine), anc_urine := ifelse(anc_urine == 1, 1, 0)]
    }
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_tt -----------------------------------------------------------------------------
    message("anc_tt collapse")
    df[, anc_tt :=
         fifelse( (tt_beforepreg_times == 0 & tt_duringpreg_times >= 2) |
                    ((tt_beforepreg_times > 0 & tt_beforepreg_times < 5) & tt_duringpreg_times >= 1) |
                    (tt_beforepreg_times >= 5 & !is.na(tt_duringpreg_times)), 
                  1,
                  fifelse( (tt_beforepreg_times == 0 & tt_duringpreg_times < 2) |
                             ((tt_beforepreg_times > 0 & tt_beforepreg_times < 5) & tt_duringpreg_times < 1),
                           0,
                           NA ) ) ]
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_tt_alt1 -----------------------------------------------------------------------------
    message("anc_tt_alt1 collapse")
    df[, anc_tt_alt1 :=
         fifelse(tt_duringpreg_times >= 2, 1,
                 fifelse(tt_duringpreg_times < 2, 0, NA ) ) ]
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_tt_alt2 -----------------------------------------------------------------------------
    message("anc_tt_alt2 collapse")
    df[, anc_tt_alt2 :=
         fifelse(tt_duringpreg_ever == 1, 1,
                 fifelse(tt_duringpreg_ever == 0, 0, NA ) ) ]
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_tt_alt3 -----------------------------------------------------------------------------
    message("anc_tt_alt3 collapse")
    df[, anc_tt_alt3 :=
         fifelse(tt_ever == 1, 1,
                 fifelse(tt_ever == 0, 0, NA ) ) ]
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_tt_alt4 -----------------------------------------------------------------------------
    message("anc_tt_alt4 collapse")
    df[, anc_tt_alt4 :=
         fifelse(tt_duringpreg_times >= 1, 1,
                 fifelse(tt_duringpreg_times < 1, 0, NA ) ) ]
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_dangersigns_counseling -----------------------------------------------------------
    message("anc_dangersigns_counseling collapse")
    if("anc_dangersigns_counseling" %in% names(df)){
      df <- df[!is.na(anc_dangersigns_counseling), anc_dangersigns_counseling := ifelse(anc_dangersigns_counseling == 1, 1, 0)]
    }
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_hiv --------------------------------------------------------------------------------
    message("anc_hiv collapse")
    
    # Create hiv composite
    hiv_cols = c('anc_hiv_counseling', 'anc_hiv_testing', 'anc_aids_counselandtest')
    hiv_cols = hiv_cols[hiv_cols %in% names(df)]
    
    df[, anc_hiv := fifelse(rowSums(!is.na(.SD)) > 0, # As long as at least one of the component variables in the row is non-NA 
                            as.numeric(rowSums(.SD, na.rm=TRUE) > 0), # then 1 if they received at least one hiv service, 0 otherwise
                            NA_integer_), # NA when all component variables are NA
       .SDcols = hiv_cols] 
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()

    ## 14) anc_iptp --------------------------------------------------------------------------------
    # message("anc_iptp collapse")
    # malaria_locs <- c(168, 169, 170, 171, 172, 173, 175, 176, 177, 178, 179, 180, 181, 182, 184, 
    #                   185, 187, 435, 190, 189, 191, 193, 197, 195, 196, 198, 200, 201, 203, 202, 
    #                   204, 205, 206, 207, 208, 209, 210, 211, 212, 213, 214, 215, 216, 217, 218)
    # if("anc_malaria_fansidar" %in% names(df)){
    #   df[!is.na(anc_malaria_fansidar) & year_id >= 2004, anc_iptp := ifelse(anc_malaria_fansidar == 1, 1, 0)]
    #   #if(year_id < 2004){
    #   df[!is.na(anc_malaria_fansidar) & year_id < 2004 & (is.na(anc_iptp) | anc_iptp == 0), anc_iptp := ifelse(anc_malaria_fansidar == 1, 1, 0)]
    #   if("anc_malaria_medicine" %in% names(df)){
    #     df[!is.na(anc_malaria_fansidar) & !is.na(anc_malaria_medicine) & year_id < 2004 & (is.na(anc_iptp) | anc_iptp == 0), anc_iptp := ifelse(anc_malaria_medicine == 1, 1, 0)]
    #   }
    #   if("anc_malaria_chloroquine" %in% names(df)){
    #     df[!is.na(anc_malaria_fansidar) & !is.na(anc_malaria_chloroquine) & year_id < 2004 & (is.na(anc_iptp) | anc_iptp == 0), anc_iptp := ifelse(anc_malaria_chloroquine == 1, 1, 0)]
    #   }
    #   #}
    # } else {
    #   df[, anc_iptp := NA] # should always be NA if anc_malaria_fansidar is missing
    # }
    # 
    # # NA if location isn't a malaria location
    # if("anc_iptp" %in% names(df)) df[!(location_id %in% malaria_locs), anc_iptp := NA]
    # NA if we did encode the variable but no ANC was received
    # if("anc_iptp" %in% names(df)) df <- df[anc1 == 0, anc_iptp := NA]

    ## anc_iptp --------------------------------------------------------------------------------
    message("anc_iptp collapse")
    malaria_locs <- c(168, 169, 170, 171, 172, 173, 175, 176, 177, 178, 179, 180, 181, 182, 184, 
                      185, 187, 435, 190, 189, 191, 193, 197, 195, 196, 198, 200, 201, 203, 202, 
                      204, 205, 206, 207, 208, 209, 210, 211, 212, 213, 214, 215, 216, 217, 218)
    if("anc_malaria_fansidar" %in% names(df)){
      df[!is.na(anc_malaria_fansidar) & year_id >= 2004, anc_iptp := ifelse(anc_malaria_fansidar == 1, 1, 0)]
      #if(year_id < 2004){
      df[!is.na(anc_malaria_fansidar) & year_id < 2004 & (is.na(anc_iptp) | anc_iptp == 0), anc_iptp := ifelse(anc_malaria_fansidar == 1, 1, 0)]
      if("anc_malaria_medicine" %in% names(df)){
        df[!is.na(anc_malaria_fansidar) & !is.na(anc_malaria_medicine) & year_id < 2004 & (is.na(anc_iptp) | anc_iptp == 0), anc_iptp := ifelse(anc_malaria_medicine == 1, 1, 0)]
      }
      if("anc_malaria_chloroquine" %in% names(df)){
        df[!is.na(anc_malaria_fansidar) & !is.na(anc_malaria_chloroquine) & year_id < 2004 & (is.na(anc_iptp) | anc_iptp == 0), anc_iptp := ifelse(anc_malaria_chloroquine == 1, 1, 0)]
      }
      #}
    } else {
      df[, anc_iptp := NA] # should always be NA if anc_malaria_fansidar is missing
    }
    
    # NA if location isn't a malaria location
    if("anc_iptp" %in% names(df)) df[!(location_id %in% malaria_locs), anc_iptp := NA]
    
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc_tx_worms ---------------------------------------------------------------------------
    message("anc_tx_worms collapse")
    if("anc_tx_worms" %in% names(df)){
      df <- df[!is.na(anc_tx_worms), anc_tx_worms := ifelse(anc_tx_worms == 1, 1, 0)]
    }
    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom()
    
    ## anc1_first3months ----------------------------------------------------------------------
    message("anc1_first3months collapse")
    
    if("anc1_first3months" %in% names(df)){
      df <- df[!is.na(anc1_first3months), anc1_first3months := ifelse(anc1_first3months == 1, 1, 0)]
    }
    # also encode with anc1_months
    if("anc1_months" %in% names(df)){
      if("anc1_first3months" %ni% names(df)) df[, anc1_first3months := NA]
      df[anc1_months > 9, anc1_months := NA] # invalid result
      df <- df[!is.na(anc1_months) & (anc1_first3months == 0 | is.na(anc1_first3months)), 
               anc1_first3months := ifelse(anc1_months <= 3, 1, 0)]
    }

    # NA if we did encode the variable but no ANC was received - this is achieved with fix.anc.denom() - mcparent previously this variable was among all pregnancies; with fix.anc.denom we have made the denominator pregnancies for which anc1 == 1

    ## anc_bin_* & anc_mean_* -----------------------------------------------------------------
    # These are our composite anc quality indicators
    message("qual_indicators: anc_bin_* and anc_mean_* collapse")
    
    # First, create anc_tt_for_composite, which will be used instead of anc_tt
    # alone since anc_tt has poor coverage.
    # This variable uses anc_tt and anc_tt_alt1, in that order
    # based on whether the definition is defined anywhere for that particular 
    # dataset (rather than for a particular individual - i.e., if anc_tt is 
    # defined for nid 99999, anc_tt_alt1 will not be used for 
    # anc_tt_for_composite for any rows).
    ## Determine whether each definition exists for this dataset
    use_anc_tt <- !(all(is.na(df[["anc_tt"]])))
    use_anc_tt_alt1 <- !(all(is.na(df[["anc_tt_alt1"]])))
    ## Assign values to anc_tt_for_composite
    if (use_anc_tt) { df[, anc_tt_for_composite := anc_tt] }
    if (use_anc_tt_alt1) {
      if ("anc_tt_for_composite" %in% names(df)) {
        df[is.na(anc_tt_for_composite), anc_tt_for_composite := anc_tt_alt1] 
      } else {
        df[, anc_tt_for_composite := anc_tt_alt1] }
    }
    
    vars <- c("anc_iron", "anc_weight", "anc_bp", "anc_bloodsample", "anc_urine",  "anc_tt_for_composite")
    col_to_letter <- setNames(c("a", "b", "c", "d", "e", "f"), 
                              c("anc_iron", "anc_weight", "anc_bp", "anc_bloodsample", "anc_urine", "anc_tt_for_composite"))
    
    # Generate all combinations of at least 4 elements
    combination_list <- list()
    for (i in 4:length(vars)) {
      # Generate all combinations of size i
      comb <- combn(vars, i, simplify = FALSE)
      combination_list <- c(combination_list, comb)
    }
    
    # Function to process each combination
    process_combination <- function(combination, data_table, col_to_letter) {
      # Create the suffix
      suffix <- paste(sapply(combination, function(x) col_to_letter[x]), collapse = "")
      
      # Calculate anc_bin_ and anc_mean_ with the specified suffix
      data_table[, paste0("anc_bin_", suffix) := ifelse(rowSums(is.na(.SD)) > 0, NA, do.call(pmin, .SD)), .SDcols = combination]
      data_table[, paste0("anc_mean_", suffix) := ifelse(rowSums(is.na(.SD)) > 0, NA, rowMeans(.SD, na.rm = FALSE)), .SDcols = combination]
      return(data_table)
    }
    
    for (i in seq_along(combination_list)) { 
      combination <- combination_list[[i]]  
      # Check if all columns in the combination are present in df
      if (!all(combination %in% names(df))) next
      # Process the combination to get new columns since all are present
      process_combination(combination, df, col_to_letter)
    }
    df <- copy(df)

    ## Other custom processing -------------------------------------------------
    
    # Adjust denominator to be only among women who had at least 1 anc visit
    # (i.e., any ANC indicators should be NA if no anc was received or unknown).
    # Exception: anc_times
    for (ind in setdiff(indicators, c("anc_times", "anc_iron"))){ fix.anc.denom(df, ind)}
    
    # assert all indicator cols be numeric
    current_inds = indicators[indicators %in% names(df)]
    df[,(current_inds) := lapply(.SD, as.numeric), .SDcols = current_inds]
    
    return(df)
    message("completed prep")
  }
  
  ## Generate indicators ==========================================================================
  setwd(extract.path.full)
  file <- list.files()
  
  #data_test_iron_folic <- expand.grid(location_id = 6, age_year = 0, anc_ever = c(0, 1, NA), anc_times = c(0:8, NA), anc_attendant = c("doctor", "none", NA), anc_location = c("hospital", "home", NA), 
  #                           iron_supp_pregnancy = c(0, 1, NA), folic_supp_pregnancy = c(0,1,NA), iron_folic_supp_pregnancy = c(0,1,NA)) %>% data.table()
  #data_test_tt <- expand.grid(location_id = 6, age_year = 0, anc_ever = c(0, 1, NA), anc_times = c(0:8, NA), anc_attendant = c("doctor", "none", NA), anc_location = c("hospital", "home", NA),
  #                            tt_beforepreg_ever = c(0,1,NA), tt_beforepreg_times = c(0:8, NA), tt_duringpreg_ever = c(0,1,NA), tt_duringpreg_times = c(0:8, NA), tt_ever = c(0,1,NA)) %>% data.table()
  #data_test_malaria <- expand.grid(location_id = c(6,168), year_id = c(2003,2004,2005), age_year = 0, anc_ever = c(0, 1, NA), anc_times = c(0:8, NA), anc_attendant = c("doctor", "none", NA), anc_location = c("hospital", "home", NA),
  #                                 anc_malaria_fansidar = c(0,1,NA), anc_malaria_medicine = c(0,1,NA), anc_malaria_chloroquine = c(0,1,NA)) %>% data.table()
  #data_test_hiv <- expand.grid(location_id = 6, age_year = 0, anc_ever = c(0, 1, NA), anc_times = c(0:8, NA), anc_attendant = c("doctor", "none", NA), anc_location = c("hospital", "home", NA),
  #                             anc_hiv_counseling = c(0,1,NA), anc_hiv_testing = c(0,1,NA), anc_aids_counselandtest = c(0,1,NA)) %>% data.table()
  #data_test_full <- expand.grid(location_id = c(6,168), year_id = c(2003,2004,2005), age_year = 0, anc_ever = c(0, 1, NA), anc_times = c(0, 1, 4, 8, NA), anc_attendant = c("doctor", "none", NA), anc_location = c("hospital", "home", NA), 
  #                              anc_iron_folic = c(0, 1, NA), anc_weight = c(0, 1, NA), anc_bp = c(0, 1, NA), anc_bloodsample = c(0, 1, NA), anc_urine = c(0, 1, NA), anc_tt = c(0, 1, NA), anc_dangersigns_counseling = c(0, 1, NA)) %>% data.table()
  #
  #files <- c("data_test_iron_folic", "data_test_tt", "data_test_malaria", "data_test_hiv", "data_test_full")
  
  for (file in files){
    message(paste0("Loading input dataset ",file))
    data <- load.file(file) %>% data.table()
    # If data for some reason has location_id already, drop it to prevent var name conflicts when merging
    if ("location_id" %in% names(data)) dplyr::select(data, -location_id)
    data <- merge(data, locs[, .(ihme_loc_id, location_id)], by = c("ihme_loc_id"), all.x = TRUE)
    this_nid = unique(data$nid)
    
    message(paste0("Input data ",file," starts with ",nrow(data)," rows."))
    message("Prepping for Collapse")
    
    data <- data %>% collapse.prep
    pre_check <- pre.collapse.check(data) 
    pre_continue <- pre_check[[1]]
    pre_errors <- pre_check[[2]]
    if (pre_continue) {
      data <- collapse.gen(data)
      # post indicator gen validation
      post_check <- post.collapse.check(data)
      post_continue <- post_check[[1]]
      post_errors <- post_check[[2]]
      if (post_continue) {
        message(paste0("Indicators generated for ",file,"!"))
        message("Writing prepped file to ",output.path)
        file_out <- strsplit(basename(file), "[.]")[[1]][1] 
        fwrite(data,file=paste0(output.path,"/",file_out,".csv"),row.names=F)
      } else {
          message(paste0("Validation Errors in ", file, ". Not writing."))
          out <- data.frame(this_nid, file, post_errors)
          error <- bind_rows(error, out)
          count <- count + 1
      }
      
    } else {
      message(paste0("Error: could not prep ",file))
      out <- data.frame(this_nid, file, pre_errors)
      error <- bind_rows(error, out)
      count <- count+1
    } 
  }  
  
  if (count > 0) {
    error.dir = paste0(output.dir, "/errors")
    if (!dir.exists(error.dir)) dir.create(error.dir)
    extract_type = ifelse(grepl("limited_use",extract.path.full),"lu", "j")
    error.path = glue("{error.dir}/errors_{extract_type}_{run.date}.csv")
    message("Writing list of files with errors to ",error.path)
    write.csv(error,error.path,row.names=F)
  } 
  message("Success! Indicator generation complete")
}
#collapse_prep("~", "/mnt/share/scratch/projects/hssa/pcp/anc_quality/data/testing/")
