################################################################################################### 
## Figure 4 and health outcomes analysis for supplement
## Anna Gage, annagage@uw.edu
## August 20, 2025
################################################################################################### 

rm(list=ls())
library(lme4)
library(stargazer)
library(ggplot2)
library(sjPlot)
library(ggeffects)
library(ggpubr)
library(dplyr)
library(relaimpo)
df<- read.csv("/mnt/share/scratch/projects/hssa/pcp/anc_quality/data/health_outcomes.csv") 
df_demean<- read.csv("/mnt/share/scratch/projects/hssa/pcp/anc_quality/data/rover_input.csv") 
df_2023<- subset(df, year_id==2023)

#Plots of binary vs number of visits
df_2023<- left_join(df_2023, locsdf) %>%
  mutate(label = case_when(ihme_loc_id %in% c("SOM", "SSD", "BDI", "MDG", "KIR", "ETH", "ARM", 
                                              "IDN", "TZA", "LAO", "TJK", "SYR", "CAF", "HTI", 
                                              "PAK", "GEO", "TON", "MEX", "MNG", "UKR", "MAR",
                                              "CUB", "MUS", "THA", "GHA", "GTM", "TUN", "ECU",
                                              "ARG", "COL", "NAM", "PER", "CHN", "IRN", "PRY",
                                              "MNE", "RWA", "BGD", "CAF", "COL", "IND", 
                                              "BRA", "MEX", "NGA", "DRC", "ALB", "NPL", 
                                              "TCD", "YEM", "HND", "AZE", "MWI", "KHM", 
                                              "EGY", "BLR") ~ location_name_short, 
                           TRUE ~ NA), 
         Region = case_when(super_region_name=="Central Europe, Eastern Europe, and Central Asia" ~ "Central Europe,\nEastern Europe, and\nCentral Asia",
                            super_region_name %in% c("Latin America and Caribbean", "High-income") ~ "Latin America \nand Caribbean", 
                            super_region_name=="North Africa and Middle East" ~ "North Africa \nand Middle East", 
                            super_region_name=="Southeast Asia, East Asia, and Oceania" ~ "Southeast Asia, \nEast Asia, and \nOceania",
                            super_region_name=="Sub-Saharan Africa" ~ "Sub-Saharan\nAfrica", 
                            TRUE ~ super_region_name))

plot1<- ggplot(df_2023, aes(x = anc_times, y = anc_bin, color = Region, label = label)) + 
  geom_point(size = 1) + 
  geom_text(size = 3, hjust=.2, vjust=-.5) +
  ylim(0,1) +
  theme_bw() + labs(x = "Mean antenatal care visits", y = "Antenatal care content proportion") +
  theme(legend.position="bottom")
plot2<- ggplot(df_2023, aes(x = anc_early, y = anc_bin, color = Region, label = ihme_loc_id)) + 
  geom_text(size = 3) +
  ylim(0,1) +
  theme_bw() + labs(x = "Proportion early antenatal care initiation", y = "Antenatal care content proportion") +
  theme(legend.position="bottom", legend.box="vertical")
plot3<-ggplot(df_2023, aes(x = anc_times, y = anc_mean, color = Region, label = ihme_loc_id)) + 
  geom_text(size = 3) +
  theme_bw() + labs(x = "Mean antenatal care visits", y = "Antenatal care content mean") +
  theme(legend.position="bottom", legend.box="vertical")
plot4<-ggplot(df_2023, aes(x = anc1, y = anc_bin, color = Region, label = ihme_loc_id)) + 
  geom_text(size = 3) +
  theme_bw() + labs(x = "Proportion attended any ANC", y = "Antenatal care content proportion") +
  theme(legend.position="bottom", legend.box="vertical") +
  geom_abline(slope = 1, 0)
pdf("/mnt/share/scratch/projects/hssa/pcp/anc_quality/figures/ANCtimes_vs_ANCbin.pdf")
print(plot1)
dev.off()

pdf("/mnt/share/scratch/projects/hssa/pcp/anc_quality/figures/Supplement_scatters.pdf")
print(plot2)
print(plot3)
print(plot4)

dev.off()

#Number plugs:
df_2023$abstract1<- ifelse(df_2023$anc_times>4 & df_2023$anc_bin<0.75, 1, 0)
table(df_2023$abstract1)

#Correlation
rho1<- cor.test(df_demean$mmr, df_demean$anc4)
rho2<- cor.test(df_demean$mmr, df_demean$anc_mean)
rho3<- cor.test(df_demean$nmr, df_demean$anc4)
rho4<- cor.test(df_demean$nmr, df_demean$anc_mean)
rho5<- cor.test(df_demean$sbr, df_demean$anc4)
rho6<- cor.test(df_demean$sbr, df_demean$anc_mean)

#Using predictors identified through Rover
m1<- lm(nmr ~ haq + ifd + over35 + adol_asfr + anc4, data = df_demean) 
m2<- lm(nmr ~ haq + ifd + over35 + adol_asfr + anc_mean, data = df_demean) 
m3<- lm(nmr ~ haq + ifd + over35 + adol_asfr + anc_mean + anc_bp + anc_weight, data = df_demean) 
m4<- lm(mmr ~ haq + sba + over35 + hiv + hosp_beds + anc4, data = df_demean) 
m5<- lm(mmr ~ haq + sba + over35 + hiv + hosp_beds + anc_mean, data = df_demean)

m6<- lm(sbr ~ mat_edu + sdi + sba + hosp_beds + adol_asfr + anc4, data = df_demean)
m7<- lm(sbr ~ mat_edu + sdi + sba + hosp_beds + adol_asfr + anc_mean, data = df_demean)
m8<- lm(sbr ~ mat_edu + sdi + sba + hosp_beds + adol_asfr + anc_bp, data = df_demean)

stargazer(m1, m2, m3, m4, m5, type = "text", 
          dep.var.labels = c("Neonatal mortality rate", "Maternal mortality ratio"),
          covariate.labels = c("HAQ", "Fac delivery", "SBA", "% births over 35", "Adolescent ASFR", "HIV mort", "Hosp. beds", "ANC4 coverage", "ANC mean composite", "Blood pressure", "Weight"),
          omit.stat = c("ser","f"), no.space = TRUE)
stargazer(m6, m7, m8, type = "text",
          dep.var.labels = "Stillbirths per 1000 live births",
          covariate.labels = c("Maternal Edu.", "SDI", "SBA", "Hosp. beds", "Adolescent ASFR", "ANC4 coverage", "ANC mean composite", "Blood pressure"),
          omit.stat = c("ser","f"), no.space = TRUE)

#Decomp
output1<- boot.relimp(m5, b=100)
booteval.relimp(output1)
plot(booteval.relimp(output1))

#Lag year sensitivity analysis
m1<- lm(nmr ~ haq + ifd + over35 + adol_asfr + lag1_anc4, data = df_demean) 
m2<- lm(nmr ~ haq + ifd + over35 + adol_asfr + lag1_anc_mean, data = df_demean) 
m3<- lm(nmr ~ haq + ifd + over35 + adol_asfr + lag1_anc_mean + lag1_anc_bp + lag1_anc_weight, data = df_demean) 
m4<- lm(mmr ~ haq + sba + over35 + hiv + hosp_beds + lag1_anc4, data = df_demean) 
m5<- lm(mmr ~ haq + sba + over35 + hiv + hosp_beds + lag1_anc_mean, data = df_demean)

stargazer(m1, m2, m3, m4, m5, type = "text", 
          dep.var.labels = c("Neonatal mortality rate", "Maternal mortality ratio"),
          covariate.labels = c("HAQ", "Fac delivery", "SBA", "% births over 35", "Adolescent ASFR", "HIV mort", "Hosp. beds", "Lag ANC4 coverage", "Lag ANC mean composite", "Lag Blood pressure", "Lag Iron Supp.", "Lag Weight"),
          omit.stat = c("ser","f"), no.space = TRUE)

#Identify best models
mmr<- read.csv("/mnt/share/scratch/projects/hssa/pcp/anc_quality/rover/learner_mmr_6_17.csv")
nmr<- read.csv("/mnt/share/scratch/projects/hssa/pcp/anc_quality/rover/learner_nmr_6_17.csv")
sbr<- read.csv("/mnt/share/scratch/projects/hssa/pcp/anc_quality/rover/learner_sbr_covars_8_22.csv")

mmr_sort<- subset(mmr, mu_anc4<=0 & mu_ldi<=0 & mu_tfr>=0 & mu_mat_edu<=0 & mu_edu<=0 & mu_haq<=0 & mu_sdi<=0 & mu_ifd<=0 & mu_sba<=0 &
                    mu_hiv>=0 & (mu_over35==0 | mu_over40==0) & mu_hosp_beds<=0)
nmr_sort<- subset(nmr, mu_anc4<=0 & mu_ldi<=0 & mu_tfr>=0 & mu_mat_edu<=0 & mu_edu<=0 & mu_haq<=0 & mu_sdi<=0 & mu_ifd<=0 & mu_sba<=0 &
                    mu_hiv>=0 & (mu_over35==0 | mu_over40==0) & mu_hosp_beds<=0)
sbr_sort<- subset(sbr, mu_anc4<=0 & mu_ldi<=0 & mu_tfr>=0 & mu_mat_edu<=0 & mu_edu<=0 & mu_haq<=0 & mu_sdi<=0 & mu_ifd<=0 & mu_sba<=0 &
                    mu_hiv>=0 & (mu_over35==0 | mu_over40==0) & mu_hosp_beds<=0)

mmr_anc<- read.csv("/mnt/share/scratch/projects/hssa/pcp/anc_quality/rover/learner_mmr_6_23.csv")
nmr_anc<- read.csv("/mnt/share/scratch/projects/hssa/pcp/anc_quality/rover/learner_nmr_6_23.csv")
sbr_anc<- read.csv("/mnt/share/scratch/projects/hssa/pcp/anc_quality/rover/learner_sbr_anc_8_22.csv")

mmr_anc_sort<- subset(mmr_anc, mu_anc_mean<=0 & mu_anc_times<=0 & mu_anc_early<=0 & mu_anc_iron<=0 & mu_anc_blood<=0 & 
                        mu_anc_bp<=0 & mu_anc_urine<=0 & mu_anc_weight<=0)
nmr_anc_sort<- subset(nmr_anc, mu_anc_mean<=0 & mu_anc_times<=0 & mu_anc_early<=0 & mu_anc_iron<=0 & mu_anc_blood<=0 & 
                        mu_anc_bp<=0 & mu_anc_urine<=0 & mu_anc_weight<=0)
sbr_anc_sort<- subset(sbr_anc, mu_anc_mean<=0 & mu_anc_times<=0 & mu_anc_early<=0 & mu_anc_iron<=0 & mu_anc_blood<=0 & 
                        mu_anc_bp<=0 & mu_anc_urine<=0 & mu_anc_weight<=0)
