## ANC quality composite crosswalk
rm(list=ls())

## Load packages
library(pacman)
pacman::p_load(dplyr, readr, tidyr, ggplot2, ggrepel, stringr, plyr, reticulate, DescTools)

## Load crosswalk package
reticulate::use_python("/ihme/code/mscm/miniconda3/envs/mrtool_0.0.1/bin/python")
mr <- import("mrtool")
cw <- import("crosswalk")

## functions
'%ni%' <- Negate('%in%')
'%nike%' <- Negate('%like%')
invisible(sapply(list.files("/share/cc_resources/libraries/current/r/", full.names = TRUE), source))
source("/snfs1/DATA/SHAPE_FILES/GBD_geographies/master/GBD_2023/inset_maps/gbd2023_map.R")

## directories 
output_path <- "/mnt/share/scratch/projects/hssa/pcp/anc_quality/xwalk" 

## parameters
release <- 16 
print_plots <- T

## location metadata 
locs <- get_location_metadata(location_set_id = 35, release_id = release)

#Read in aggregated microdata and tabs
df <- read.csv("/mnt/team/hs/pub/anc_quality/data/collapsed_03252025/collapse_maternal_both_2025-03-26.csv") ##TODO: coordinate with rest of ANC quality team to use latest version of collapse where tetanus is properly prepped 
df <- read.csv("/mnt/team/hs/pub/anc_quality/data/collapsed_01292025/collapse_maternal_2025-01-30.csv")

# 
df<- distinct(df, nid, ihme_loc_id, age_start, year_start, var, .keep_all = TRUE) 

suffixes<- c("abcde", "abce", "abde", "acde", "bcde")
bin_vars<- paste0("anc_bin_", suffixes)
mean_vars<- paste0("anc_mean_", suffixes)
#bin_vars<- unique(grep("^anc_bin_", df$var, value = TRUE))
#mean_vars<- unique(grep("^anc_mean_", df$var, value = TRUE))

mapping <- df
setDT(mapping)
mapping <- unique(mapping[var %in% bin_vars | var %in% mean_vars, c('ihme_loc_id','year_start','nid')])
mapping <- mapping[, .(mapvar=.N), by = c('ihme_loc_id')]
mapping <- merge(mapping, locs[, c('location_id','ihme_loc_id')], by = 'ihme_loc_id')

gbd_map(mapping[, c('location_id','mapvar')], 
        limits=c(1,2,5,11),
        labels = c('1','2-5','6-10'),
        sub_nat="none", 
        legend=TRUE, 
        inset=F,
        pattern=NULL,
        col=c('#d53e4f','#ffffbf','#3288bd'),
        col.reverse=FALSE, 
        na.color = "gray",
        title.cex=1, 
        title = '',
        fname=NULL,
        legend.title="Country-years",
        legend.columns = T, 
        legend.cex=2, 
        legend.shift=c(0,0))


#####Binary composite####
#Create a match_id
df_bin <- subset(df, age_start %in% c(0,1) & var %in% c(bin_vars)) %>% 
  group_by(nid, ihme_loc_id, age_start, year_start) %>%
  dplyr::mutate(match_id = cur_group_id()) %>%
  ungroup() %>%
  select(match_id, everything()) 

#Handle zeros and identify data that needs to be crosswalked
subset_zero = subset(df_bin, mean>0 & mean<1)
recode_zero = min(subset_zero$mean)/2
recode_one = max(subset_zero$mean)
df_bin <- df_bin %>%
  group_by(match_id) %>%
  dplyr:: mutate(count = n(), 
                 has_ref = any(var == "anc_bin_abcde")) %>%
  ungroup() %>%
  mutate(mean = case_when(mean>0 & mean<1 ~ mean, mean==0 ~ recode_zero, mean==1~ recode_one))

bin_noxwalk<- subset(df_bin, var=="anc_bin_abcde") 
bin_toxwalk <- subset(df_bin, has_ref==FALSE) %>% 
  arrange(desc(nchar(var))) %>%
  distinct(match_id, .keep_all = TRUE)
bin_distinct <- rbind(bin_noxwalk, bin_toxwalk)
table(bin_distinct$var) ###Use for reporting in supplement

method_var <- "var"
gold_def <- "anc_bin_abcde"
keep_vars <- c("match_id", "mean", "standard_error", "year_start", "sample_size")
outlier<- subset(df_bin, nid %in% c(218572, 286780))
outlier_match<- unique(outlier$match_id)

df_matched <- do.call("rbind", lapply(unique(df_bin$match_id), function(i) {
  dat_i <- filter(df_bin, match_id == i) %>% mutate(dorm = get(method_var))
  keep_vars <- c("dorm", keep_vars)
  row_ids <- expand.grid(idx1 = 1:nrow(dat_i), idx2 = 1:nrow(dat_i))
  do.call("rbind", lapply(1:nrow(row_ids), function(j) {
    dat_j <- row_ids[j, ] 
    dat_j[, paste0(keep_vars, "_alt")] <- dat_i[dat_j$idx1, keep_vars]
    dat_j[, paste0(keep_vars, "_ref")] <- dat_i[dat_j$idx2, keep_vars]
    filter(dat_j, dorm_alt != gold_def & dorm_alt != dorm_ref)
  })) %>% 
    rowwise() %>% mutate(id = i, year_start = year_start_ref,
                         combined = paste0(if_else(dorm_ref < dorm_alt, dorm_ref, dorm_alt), "-", if_else(dorm_ref < dorm_alt, dorm_alt, dorm_ref))) %>% 
    ungroup() 
}))

#Remove duplicated indirect comparisons
df_matched<- df_matched %>%
  distinct(combined, id, .keep_all = TRUE) %>% select(-combined, -year_start_ref, -year_start_alt) %>%
  filter(!(match_id_alt %in% outlier_match))

#Graphs
ggplot(subset(df_matched, dorm_ref==gold_def), 
       aes(x = mean_ref, y = mean_alt, color = dorm_alt)) + 
  geom_point(size = .5) + 
  geom_abline(slope = 1, intercept=0) 

#Prep matched dataset for crosswalk
matched_logit <- as.data.frame(copy(df_matched))
matched_logit[, c("mean_ref_logit", "standard_error_ref_logit")] <- as.data.table(cw$utils$linear_to_logit(mean = array(matched_logit$mean_ref), sd = array(matched_logit$standard_error_ref)))
matched_logit[, c("mean_alt_logit", "standard_error_alt_logit")] <- as.data.table(cw$utils$linear_to_logit(mean = array(matched_logit$mean_alt), sd = array(matched_logit$standard_error_alt)))

matched_logit <- matched_logit %>%
  mutate(ydiff_logit_mean = mean_alt_logit - mean_ref_logit,
         ydiff_logit_se = sqrt(standard_error_alt_logit^2 + standard_error_ref_logit^2))

# format data for meta-regression; pass in data.frame and variable names
dat <- cw$CWData(
  df = matched_logit,
  obs = "ydiff_logit_mean",   # matched differences in logit space
  obs_se = "ydiff_logit_se",  # SE of matched differences in logit space
  alt_dorms = "dorm_alt",   # var for the alternative def/method
  ref_dorms = "dorm_ref",   # var for the reference def/method
  covs = list("year_start"),            # list of (potential) covariate column names
  study_id = "id"          # var for random intercepts; i.e. (1|study_id)
)

fit <- cw$CWModel(
  cwdata = dat,           # result of CWData() function call
  obs_type = "diff_logit",   # must be "diff_logit" or "diff_log"
  cov_models = list(       # specify covariate details
    cw$CovModel("intercept")
    #,cw$CovModel(cov_name = "year_start")
  ),
  gold_dorm = gold_def 
)

fit$fit() 
cw_result <- fit$create_result_df()

preds <- fit$adjust_orig_vals(
  df = bin_distinct,
  orig_dorms = "var",
  orig_vals_mean = "mean",
  orig_vals_se = "standard_error"
  #data_id = "match_id"   # optional argument to add a user-defined ID to the predictions;
  # name of the column with the IDs
)

bin_distinct[, 
             c("meanvar_adjusted", "sdvar_adjusted", 
               "pred_logit", "pred_se_logit", "data_id")] <- preds

#Revert recoded 0s and 1s back
bin_distinct <- bin_distinct %>%
  mutate(mean = case_when(mean==recode_one ~ 1, 
                          mean==recode_zero ~ 0, TRUE ~ mean), 
         meanvar_adjusted = ifelse(var== gold_def, mean, meanvar_adjusted))

ggplot(bin_distinct, aes(x = mean, y = meanvar_adjusted,  color = var)) + geom_point(size = 2) +
  geom_abline(slope = 1, intercept=0) +
  labs(x="Original mean", y = "Adjusted mean", title = 'Adjusted complete ANC care', color = 'Definition') + 
  theme_bw() + 
  theme(text = element_text(size = 18))


write.csv(bin_distinct, paste0(output_path,"anc_bin_comp.csv"))

####Continuous composite
#Create a match_id
df_mean <- subset(df, age_start %in% c(0,1) & var %in% c(mean_vars)) %>% 
  group_by(nid, ihme_loc_id, age_start, year_start) %>%
  dplyr::mutate(match_id = cur_group_id()) %>%
  ungroup() %>%
  select(match_id, everything()) 

#Handle zeros and identify data that needs to be crosswalked
subset_zero = subset(df_mean, mean>0 & mean<1)
recode_zero = min(subset_zero$mean)/2
recode_one = max(subset_zero$mean)
df_mean <- df_mean %>%
  group_by(match_id) %>%
  dplyr:: mutate(count = n(), 
                 has_ref = any(var == "anc_mean_abcde")) %>%
  ungroup() %>%
  mutate(mean = case_when(mean>0 & mean<1 ~ mean, mean==0 ~ recode_zero, mean==1~ recode_one))

mean_noxwalk<- subset(df_mean, var=="anc_mean_abcde") 
mean_toxwalk <- subset(df_mean, has_ref==FALSE) %>% 
  arrange(desc(nchar(var))) %>%
  distinct(match_id, .keep_all = TRUE)
mean_distinct <- rbind(mean_noxwalk, mean_toxwalk)

method_var <- "var"
gold_def <- "anc_mean_abcde"
keep_vars <- c("match_id", "mean", "standard_error", "year_start", "sample_size")
outlier<- subset(df_bin, nid %in% c(218572, 286780))
outlier_match<- unique(outlier$match_id)

df_matched <- do.call("rbind", lapply(unique(df_mean$match_id), function(i) {
  dat_i <- filter(df_mean, match_id == i) %>% mutate(dorm = get(method_var))
  keep_vars <- c("dorm", keep_vars)
  row_ids <- expand.grid(idx1 = 1:nrow(dat_i), idx2 = 1:nrow(dat_i))
  do.call("rbind", lapply(1:nrow(row_ids), function(j) {
    dat_j <- row_ids[j, ] 
    dat_j[, paste0(keep_vars, "_alt")] <- dat_i[dat_j$idx1, keep_vars]
    dat_j[, paste0(keep_vars, "_ref")] <- dat_i[dat_j$idx2, keep_vars]
    filter(dat_j, dorm_alt != gold_def & dorm_alt != dorm_ref)
  })) %>% 
    rowwise() %>% mutate(id = i, year_start = year_start_ref,
                         combined = paste0(if_else(dorm_ref < dorm_alt, dorm_ref, dorm_alt), "-", if_else(dorm_ref < dorm_alt, dorm_alt, dorm_ref))) %>% 
    ungroup() 
}))

#Remove duplicated indirect comparisons
df_matched<- df_matched %>%
  distinct(combined, id, .keep_all = TRUE) %>% select(-combined, -year_start_ref, -year_start_alt) %>%
  filter(!(match_id_alt %in% outlier_match))

#Graphs
ggplot(subset(df_matched, dorm_ref==gold_def), 
       aes(x = mean_ref, y = mean_alt, color = dorm_alt)) + 
  geom_point(size = .5) + 
  geom_abline(slope = 1, intercept=0) 

#Prep matched dataset for crosswalk
matched_logit <- as.data.frame(copy(df_matched))
matched_logit[, c("mean_ref_logit", "standard_error_ref_logit")] <- as.data.table(cw$utils$linear_to_logit(mean = array(matched_logit$mean_ref), sd = array(matched_logit$standard_error_ref)))
matched_logit[, c("mean_alt_logit", "standard_error_alt_logit")] <- as.data.table(cw$utils$linear_to_logit(mean = array(matched_logit$mean_alt), sd = array(matched_logit$standard_error_alt)))

matched_logit <- matched_logit %>%
  mutate(ydiff_logit_mean = mean_alt_logit - mean_ref_logit,
         ydiff_logit_se = sqrt(standard_error_alt_logit^2 + standard_error_ref_logit^2))

# format data for meta-regression; pass in data.frame and variable names
dat <- cw$CWData(
  df = matched_logit,
  obs = "ydiff_logit_mean",   # matched differences in logit space
  obs_se = "ydiff_logit_se",  # SE of matched differences in logit space
  alt_dorms = "dorm_alt",   # var for the alternative def/method
  ref_dorms = "dorm_ref",   # var for the reference def/method
  covs = list("year_start"),            # list of (potential) covariate column names
  study_id = "id"          # var for random intercepts; i.e. (1|study_id)
)

fit <- cw$CWModel(
  cwdata = dat,           # result of CWData() function call
  obs_type = "diff_logit",   # must be "diff_logit" or "diff_log"
  cov_models = list(       # specify covariate details
    cw$CovModel("intercept")
    #,cw$CovModel(cov_name = "year_start")
  ),
  gold_dorm = gold_def 
)

fit$fit() 
cw_result <- fit$create_result_df()

preds <- fit$adjust_orig_vals(
  df = mean_distinct,
  orig_dorms = "var",
  orig_vals_mean = "mean",
  orig_vals_se = "standard_error"
  #data_id = "match_id"   # optional argument to add a user-defined ID to the predictions;
  # name of the column with the IDs
)

mean_distinct[, 
              c("meanvar_adjusted", "sdvar_adjusted", 
                "pred_logit", "pred_se_logit", "data_id")] <- preds

#Revert recoded 0s and 1s back
mean_distinct <- mean_distinct %>%
  mutate(mean = case_when(mean==recode_one ~ 1, 
                          mean==recode_zero ~ 0, TRUE ~ mean), 
         meanvar_adjusted = ifelse(var== gold_def, mean, meanvar_adjusted))

ggplot(mean_distinct, aes(x = mean, y = meanvar_adjusted,  color = var)) + geom_point() +
  geom_abline(slope = 1, intercept=0) +
  labs(x="Original mean", y = "Adjusted mean", title = 'Adjusted proportion of interventions completed', color = 'Definition') + 
  theme_bw() + 
  theme(text = element_text(size = 18))

write.csv(mean_distinct, paste0(output_path,"anc_mean_comp.csv"))

#Prep for bundles
bin_distinct<- read.csv(paste0(output_path,"anc_bin_comp.csv")) %>%
  mutate(var = "anc_bin_comp")
mean_distinct<- read.csv(paste0(output_path,"anc_mean_comp.csv")) %>%
  mutate(var = "anc_mean_comp")

anc_comp<- rbind(bin_distinct, mean_distinct) %>%
  select(-X, -match_id, -pred_logit, -pred_se_logit, -data_id, -count)

write.csv(anc_comp, paste0(output_path,"anc_xwalk_vars.csv"))

