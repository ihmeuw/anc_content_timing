#Mark outliers for ANC quality
invisible(sapply(list.files("/share/cc_resources/libraries/current/r/", full.names = T), source))
require(dplyr); require(xlsx)
#Iron supplementation
anc_qual<- get_crosswalk_version(48356)
anc_qual<- anc_qual %>% 
  mutate(is_outlier = case_when(nid==95336 & year_id %in% c(2009, 2010) ~ 1, 
                                nid==21024 & year_id ==2007 ~ 1, 
                                nid==160781 & year_id==2010 ~ 1, 
                                nid==142186 & year_id==1995 ~ 1,
                                nid==141913 & year_id %in% c(1999, 2000) ~ 1, 
                                nid==459865 & year_id %in% c(2018, 2019) ~ 1, 
                                nid==7618 & year_id==1999 ~ 1, 
                                nid==21409 & year_id==2007 ~ 1, 
                                nid==264955 & year_id %in% c(2015,2016) ~ 1,
                                nid==21173 & year_id %in% c(2006, 2007) ~ 1,
                                nid==450419 & year_id %in% c(2017, 2018) ~ 1,
                                nid==21331 & year_id %in% c(2009, 2010) ~ 1,
                                nid==21163 & year_id %in% c(2004, 2005) ~ 1,
                                nid==450419 & year_id %in% c(2017, 2018) ~1,
                                nid==264955 & year_id %in% c(2015, 2016) ~1,
                                nid == 20567 & year_id %in% c(2002) & location_id %in% c(25327, 25328) ~ 1,
                                TRUE ~ is_outlier))
write.xlsx(anc_qual, "/share/covariates/maternal/data/bundle/anc_iron_prop_outliers.xlsx", sheetName="extraction")
save_crosswalk_version(bundle_version_id = 50154, 
                       data_filepath="/share/covariates/maternal/data/bundle/anc_iron_prop_outliers.xlsx",
                       description="More iron outliers")
#Weighed
anc_qual<- get_crosswalk_version(47583)
anc_qual<- anc_qual %>% 
  mutate(is_outlier = case_when(nid==19431 & year_id==1998 ~ 1, 
                                nid==19656 & year_id==1997 ~ 1, 
                                nid==26919 & year_id==2004 ~ 1, 
                                nid==219201 & year_id %in% c(2011, 2012) ~ 1, 
                                nid==687 & year_id==2001 ~ 1, 
                                nid==155335 & year_id %in% c(2006, 2007) ~ 1,
                                nid==24006 & year_id %in% c(2008, 2009) ~1,
                                TRUE ~ is_outlier))
write.xlsx(anc_qual, "/share/covariates/maternal/data/bundle/anc_weight_prop_outliers.xlsx", sheetName="extraction")
save_crosswalk_version(bundle_version_id = 49030, 
                       data_filepath="/share/covariates/maternal/data/bundle/anc_weight_prop_outliers.xlsx",
                       description="Initial outliers")

#Urine sample
anc_qual<- get_crosswalk_version(47951)
anc_qual<- anc_qual %>% 
  mutate(is_outlier = case_when(nid==156268 & year_id %in% c(2012, 2013) ~1, 
                                nid==19656 & year_id ==1997 ~1,
                                nid==26919 & year_id ==2004 ~1,
                                nid==30394 & year_id %in% c(2007, 2008) ~1,
                                nid==91508 & year_id ==2010 ~1,
                                nid==20167 & year_id ==2004 ~1,
                                nid==55992 & year_id ==2009 ~1,
                                nid==466891 & year_id %in% c(2018, 2019) ~1,
                                nid==21173 & year_id %in% c(2006, 2007) ~1,
                                nid==125591 & year_id %in% c(2009, 2010) ~ 1,
                                nid==155335 & year_id %in% c(2006, 2007) ~ 1,
                                nid==95336 & year_id %in% c(2009,2010) ~1,
                                nid==1039 & year_id %in% c(2005) ~1,
                                nid==335994 & year_id %in% c(2016) ~1,
                                nid==214734 & year_id %in% c(2012) ~1,
                                nid==149906 & year_id %in% c(2011) ~1,
                                nid==150576 & year_id %in% c(2006, 2007) ~1,
                                TRUE ~ is_outlier))
write.xlsx(anc_qual, "/share/covariates/maternal/data/bundle/anc_urine_prop_outliers.xlsx", row.names = FALSE, sheetName="extraction")
save_crosswalk_version(bundle_version_id = 49741, 
                       data_filepath="/share/covariates/maternal/data/bundle/anc_urine_prop_outliers.xlsx",
                       description="Initial outliers")

#Blood sample
anc_qual<- get_crosswalk_version(47952)
anc_qual<- anc_qual %>% 
  mutate(is_outlier = case_when(nid==19656 & year_id %in% c(1997) ~1,
                                nid==160781 & year_id %in% c(2010) ~1,
                                nid==21811 & year_id %in% c(2002) ~1,
                                nid==21653 & year_id %in% c(2002) ~1,
                                nid==21785 & year_id %in% c(2003) ~1,
                                nid==21692 & year_id %in% c(2002, 2003) ~1,
                                nid==21535 & year_id %in% c(2002) ~1,
                                nid==155335 & year_id %in% c(2006, 2007) ~1,
                                nid==21713 & year_id %in% c(2003) ~1,
                                nid==91508 & year_id %in% c(2010, 2011) ~1,
                                nid==21946 & year_id %in% c(2002, 2003) ~1,
                                nid==21888 & year_id %in% c(2003) ~1,
                                nid==21502 & year_id %in% c(2002) ~1,
                                nid==21510 & year_id %in% c(2003) ~1,
                                nid==21864 & year_id %in% c(2001) ~1,
                                nid==21543 & year_id %in% c(2002, 2003) ~1,
                                nid==21173 & year_id %in% c(2006, 2007) ~1,
                                nid==21622 & year_id %in% c(2003) ~1,
                                nid==56241 & year_id %in% c(2009, 2010) ~1,
                                nid==20888 & year_id %in% c(2002, 2003) ~1, 
                                nid==21274 & year_id %in% c(2008, 2009) ~1,
                                TRUE ~ is_outlier))
write.xlsx(anc_qual, "/share/covariates/maternal/data/bundle/anc_bloodsample_prop_outliers.xlsx", row.names = FALSE, sheetName="extraction")
save_crosswalk_version(bundle_version_id = 49028, 
                       data_filepath="/share/covariates/maternal/data/bundle/anc_bloodsample_prop_outliers.xlsx",
                       description="Initial outliers")

#Blood pressure
anc_qual<- get_crosswalk_version(47842)
anc_qual<- get_bundle_version(49697)
anc_qual<- anc_qual %>% 
  mutate(is_outlier = case_when(nid==19656 & year_id %in% c(1997) ~1,
                                nid==160781 & year_id %in% c(2010) ~1,
                                nid==21653 & year_id %in% c(2002) ~1,
                                nid==21468 & year_id %in% c(2003) ~1,
                                nid==21692 & year_id %in% c(2002, 2003) ~1,
                                nid==21819 & year_id %in% c(2002,2003) ~1,
                                nid==21938 & year_id %in% c(2001) ~1,
                                nid==155335 & year_id %in% c(2006, 2007) ~1,
                                nid==21713 & year_id %in% c(2003) ~1,
                                nid==24143 & year_id %in% c(2006) ~1,
                                nid==21946 & year_id %in% c(2002) ~1,
                                nid==21864 & year_id %in% c(2001) ~1,
                                nid==21888 & year_id %in% c(2003) ~1,
                                nid==35493 & year_id %in% c(2009) ~1, 
                                nid==21502 & year_id %in% c(2001, 2002) ~1,
                                nid==466891 & year_id %in% c(2018, 2019) ~1,
                                nid==21729 & year_id %in% c(2003) ~1,
                                nid==270627 & year_id %in% c(2008, 2009) ~1,
                                nid==687 ~1,
                                TRUE ~ is_outlier))
write.xlsx(anc_qual, "/share/covariates/maternal/data/bundle/anc_bp_prop_outliers.xlsx", row.names = FALSE, sheetName="extraction")
save_crosswalk_version(bundle_version_id = 49697, 
                       data_filepath="/share/covariates/maternal/data/bundle/anc_bp_prop_outliers.xlsx",
                       description="Initial outliers")

#ANC first three months 
anc_qual<- get_crosswalk_version(47587)
anc_qual<- anc_qual %>% 
  mutate(is_outlier = case_when(nid==19720 & year_id %in% c(2005) ~1,
                                nid==10948 & year_id %in% c(1998, 1999) ~1,
                                nid==19670 & year_id %in% c(1998) ~1,
                                nid==19683 & year_id %in% c(2005) ~1,
                                nid==69761 & year_id %in% c(2011) ~1,
                                nid==396957 & year_id %in% c(2017, 2018) ~1,
                                nid==264955 & year_id %in% c(2015, 2016) ~1,
                                nid==440151 & year_id %in% c(2017,2018) ~1,
                                nid==264955 & year_id %in% c(2015, 2016) ~1,
                                TRUE ~ is_outlier))
write.xlsx(anc_qual, "/share/covariates/maternal/data/bundle/anc1_first3months_prop_outliers.xlsx", row.names = FALSE, sheetName="extraction")
save_crosswalk_version(bundle_version_id = 49122, 
                       data_filepath="/share/covariates/maternal/data/bundle/anc1_first3months_prop_outliers.xlsx",
                       description="Initial outliers")

#Mean number of ANC times
anc_qual<- get_crosswalk_version(48032)
anc_qual<- anc_qual %>% 
  mutate(is_outlier = case_when(nid==21676 & year_id %in% c(2001) ~1,
                                nid==189048 & year_id %in% c(2011, 2012) ~1,
                                nid==189045 & year_id %in% c(2011, 2012) ~1,
                                nid==77518 & year_id %in% c(2011, 2012) ~1,
                                nid==150527 & year_id %in% c(2012, 2013) ~1,
                                nid==21635 & year_id %in% c(2002, 2003) ~1,
                                nid==10224 & year_id %in% c(2003) ~1,
                                nid==21811 & year_id %in% c(2002) ~1,
                                nid==56099 & year_id %in% c(2009, 2010) ~1,
                                nid==159617 & year_id %in% c(2012, 2013) ~1,
                                nid==20351 & year_id %in% c(1994, 1995) ~1,
                                nid==21803 & year_id %in% c(2003) ~1,
                                nid==21653 & year_id %in% c(2002, 2003) ~1,
                                nid==334706 & year_id %in% c(2001, 2002) ~1,
                                nid==21880 & year_id %in% c(2002, 2003) ~1,
                                nid==21527 & year_id %in% c(2002) ~1,
                                nid==7401 & year_id %in% c(2007, 2008) ~1,
                                nid==21591 & year_id %in% c(2002, 2003) ~1,
                                nid==125594 & year_id %in% c(2011, 2012) ~1,
                                nid==21713 & year_id %in% c(2002, 2003) ~1,
                                nid==91508 & year_id %in% c(2010, 2011) ~1,
                                nid==24143 & year_id %in% c(2006) ~1,
                                nid==157065 & year_id %in% c(2013, 2014) ~1,
                                nid==27924 & year_id %in% c(1999, 2000) ~1,
                                nid==21777 & year_id %in% c(2003) ~1,
                                nid==313076 & year_id %in% c(2011) ~1,
                                nid==21864 & year_id %in% c(2001) ~1,
                                nid==21543 & year_id %in% c(2002,2003) ~1,
                                nid==56241 & year_id %in% c(2009, 2010) ~1,
                                nid==21622 & year_id %in% c(2002, 2003) ~1,
                                nid==21729 & year_id %in% c(2002, 2003) ~1,
                                nid==50426 & year_id %in% c(2006, 2007) ~1,
                                nid==50441 & year_id %in% c(2008) ~1,
                                nid==264955 & year_id %in% c(2015, 2016) ~1,
                                nid==248532 & year_id %in% c(2013, 2014) ~1,
                                nid==440151 & year_id %in% c(2017,2018) ~1,
                                nid == 165498 & year_id %in% c(2010, 2011) ~ 1,
                                nid == 9422 & year_id == 2000 ~ 1,
                                TRUE ~ is_outlier))
write.xlsx(anc_qual, "/share/covariates/maternal/data/bundle/anc_times_mean_outliers.xlsx", row.names = FALSE, sheetName="extraction")
save_crosswalk_version(bundle_version_id = 49843, 
                       data_filepath="/share/covariates/maternal/data/bundle/anc_times_mean_outliers.xlsx",
                       description="Initial outliers")

#Prop who recieved all key interventions during ANC (anc binary composite)
anc_qual<- get_crosswalk_version(47589)
anc_qual <- anc_qual |>
    mutate(is_outlier = case_when(nid==12608 & year_id %in% c(2004,2005) ~1,
                                  nid==452894 & year_id %in% c(2019) ~1,
                                  nid==125596 & year_id %in% c(2010,2011) ~1,
                                  nid==19656 & year_id %in% c(1997) ~1,
                                  nid==264590 & year_id %in% c(2014,2015) ~1,
                                  nid==56830 & year_id %in% c(2009,2010) ~1,
                                  nid==159617 & year_id %in% c(2012,2013) ~1,
                                  nid==7688 & year_id %in% c(2004,2005) ~1,
                                  nid==76708 & year_id %in% c(2010,2011) ~1,
                                  nid==91508 & year_id %in% c(2010,2011) ~1,
                                  nid==313076 & year_id %in% c(2011) ~1,
                                  nid==460813 & year_id %in% c(2018,2019) ~1,
                                  nid==527726 & year_id %in% c(2021,2022) ~1,
                                  nid==529525 & year_id %in% c(2019,2020) ~1,
                                  nid==7340 & year_id %in% c(2005,2006) ~1,
                                  nid==149906 & year_id %in% c(2011,2012) ~1,
                                  TRUE ~ is_outlier))
write.xlsx(anc_qual, "/share/covariates/maternal/data/bundle/anc_comp_bin_outliers.xlsx", row.names = FALSE, sheetName="extraction")
save_crosswalk_version(bundle_version_id = 49400,
                       data_filepath="/share/covariates/maternal/data/bundle/anc_comp_bin_outliers.xlsx",
                       description="Initial outliers")

#Mean prop who recieved all key interventions during ANC (anc mean composite)
anc_qual <- get_crosswalk_version(47590)
anc_qual <- anc_qual %>%
    mutate(is_outlier = case_when(nid==19656 & year_id %in% c(1997) ~1,
                                  nid==56830 & year_id %in% c(2009,2010) ~1,
                                  nid==91508 & year_id %in% c(2010,2011) ~1,
                                  nid==7688 & year_id %in% c(2004,2005) ~1,
                                  nid==76708 & year_id %in% c(2010,2011) ~1,
                                  nid==460813 & year_id %in% c(2018,2019) ~1,
                                  nid==313076 & year_id %in% c(2011) ~1,
                                  nid==527726 & year_id %in% c(2021,2022) ~1,
                                  nid==529525 & year_id %in% c(2019,2020) ~1,
                                  TRUE ~ is_outlier))
write.xlsx(anc_qual, "/share/covariates/maternal/data/bundle/anc_comp_mean_outliers.xlsx", row.names = FALSE, sheetName="extraction")
save_crosswalk_version(bundle_version_id = 49402,
                       data_filepath="/share/covariates/maternal/data/bundle/anc_comp_mean_outliers.xlsx",
                       description="Initial outliers")

run_id<- 221160
stage_1<- read.csv(paste0("/ihme/covariates/ubcov/model/output/", run_id, "/stage1_summary.csv"))