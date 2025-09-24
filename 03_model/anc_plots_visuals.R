#####################################################
# Other Visuals for ANC paper
######################################################

pacman::p_load(data.table, ggplot2, gtools, tidyverse, haven, labelled, tidyselect, sf, weights, survey, scales, viridis, ggrepel, ggpubr,patchwork,stringr,readxl,cowplot)
#source("/ihme/code/st_gpr/central/src/stgpr/api/public.R")

#### setting filepaths ####
indir <- file.path("/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/aggregates/among_livebirths/paper/")
outdir <- file.path("/ihme/scratch/projects/hssa/pcp/anc_quality/figures/")


#### Defining variables - we need amongst anc1 for bar plot
VERSION <- "2025-06-11" ## version of weighted aggregates st-gpr results
date <- Sys.Date()

# #Want all MEs: anc_urine_prop, anc_bp_prop, anc_bloodsample_prop, anc_iron_prop, anc_weight_prop, anc1_first3months_prop, anc_times_mean, anc_hiv_prop, anc_tt_prop, anc_comp_prop, anc_comp_mean
anc_urine_prop <- read_csv(file.path(indir, paste0("anc_urine_prop_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### creating a me_id variable so we know which results correspond to each
  dplyr:: mutate(me_id = "anc_urine_prop")
anc_bp_prop <- read_csv(file.path(indir, paste0("anc_bp_prop_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### creating a me_id variable so we know which results correspond to each
  dplyr:: mutate(me_id = "anc_bp_prop")

anc_bloodsample_prop <- read_csv(file.path(indir, paste0("anc_bloodsample_prop_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### creating a me_id variable so we know which results correspond to each
  dplyr:: mutate(me_id = "anc_bloodsample_prop")

anc_iron_prop <- read_csv(file.path(indir, paste0("anc_iron_prop_st-gpr_results_aggregates_scaled_lmic",VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
 #### creating a me_id variable so we know which results correspond to each
  dplyr:: mutate(me_id = "anc_iron_prop")

anc_weight_prop <- read_csv(file.path(indir, paste0("anc_weight_prop_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### creating a me_id variable so we know which results correspond to each
  dplyr:: mutate(me_id = "anc_weight_prop")

anc1_first3months_prop <- read_csv(file.path(indir, paste0("anc1_first3months_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### creating a me_id variable so we know which results correspond to each
  dplyr:: mutate(me_id = "anc1_first3months_prop")

anc_times_mean <- read_csv(file.path(indir, paste0("anc_times_mean_st-gpr_results_aggregates_scaled_lmic", VERSION, ".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### creating a me_id variable so we know which results correspond to each
  dplyr:: mutate(me_id = "anc_times_mean")


anc1_ever_2 = read_csv(file.path("/ihme/scratch/projects/hssa/pcp/anc_quality/stgpr_results/anc1_ever_results_plain_2025-05-21.csv"))  %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### creating a me_id variable so we know which results correspond to each
  dplyr:: mutate(me_name = "anc1_ever_mean") 

anc_binary <- read_csv(file.path(indir,paste0("anc_bin_comp_st-gpr_results_aggregates_scaled_lmic",VERSION,".csv"))) %>%
  #### keeping only variables that we need to simplify things
  dplyr::select(year_id, age_group_id, sex_id, location_id, mean, lower, upper) %>%
  #### creating a me_id variable so we know which results correspond to each
  dplyr:: mutate(me_id = "anc_binary")

# creating one dataset to create figure
df <- bind_rows(anc_urine_prop,anc_bp_prop,anc_bloodsample_prop,anc_iron_prop,anc_weight_prop,anc_times_mean,anc1_first3months_prop, anc_binary) %>%
  ## pivoting wider 
  pivot_wider(names_from = "me_id", values_from = c("mean", "lower", "upper"))

## read in location data
source('/ihme/cc_resources/libraries/current/r/get_location_metadata.R')
locs <- get_location_metadata(release_id = 16, location_set_id = 35)
## merge location data to delivery location aggregates
df <- left_join(df, locs, by = "location_id")

## pivot longer again
super_regions <- df %>%
  filter(location_type == "superregion") %>%
  #filter(super_region_id != 64) %>%
  #filter(year_id == 2023) %>%
 filter(year_id >= 1995 & year_id <= 2024) %>%
  ## selecting only variables we need to simplify things
  dplyr::select(year_id, location_id, level, location_name, mean_anc_urine_prop,mean_anc_bp_prop,mean_anc_bloodsample_prop,mean_anc_iron_prop,mean_anc_weight_prop,mean_anc_times_mean,mean_anc1_first3months_prop,mean_anc_binary) %>%
  pivot_longer(cols = c("mean_anc_urine_prop","mean_anc_bp_prop","mean_anc_bloodsample_prop","mean_anc_iron_prop","mean_anc_weight_prop","mean_anc_times_mean","mean_anc1_first3months_prop","mean_anc_binary"), names_to = "me_id") %>%
  mutate(me_id = factor(me_id, levels = c("mean_anc_urine_prop","mean_anc_bp_prop","mean_anc_bloodsample_prop","mean_anc_iron_prop","mean_anc_weight_prop","mean_anc_times_mean","mean_anc1_first3months_prop","mean_anc_binary")))

# ##Super region time trend plot. line plots of the six types of me_ids from 1995-2024 without non facility
# super_regions_plot_dat = super_regions %>% filter(me_id != "mean_anc_times_mean") %>% filter(location_name != "High-income")
#   # left_join(locs) %>%
#   # left_join(wb_groups, by = c("ihme_loc_id" = "Code")) %>%
#   # filter(`Income group` %in% c("Low income", "Lower middle income", "Upper middle income")) %>%
#   # group_by(super_region_name,year_id,me_id) %>%
#   # dplyr::summarise(value = mean(value, na.rm = TRUE))
# 
# cairo_pdf(paste0(outdir, "super_region_time_trend", date, ".pdf"), width=10, height=12, onefile = TRUE)
# p = ggplot(super_regions_plot_dat,aes(x = year_id, y = value)) +
#   geom_line(aes(color = me_id),linewidth = 0.25) +
#   facet_wrap(~location_name) +
#   theme_bw() +
#   theme(plot.title = element_text(size = 20),
#         axis.title = element_text(size = 15),
#         axis.text = element_text(size = 12),
#         legend.title = element_text(size = 15),
#         legend.text = element_text(size = 15),
#         legend.position = "bottom", # Move legend to the bottom
#         panel.grid.major = element_blank(), # Remove major gridlines
#         panel.grid.minor = element_blank(), # Remove minor gridlines
#   ) +
#   labs(y = "Proportion",
#        x = "Time (years)",
#        title = "ANC indicators among women with a\n live birth in each super-region from 1995 to 2023",
#        color = "Indicator") +
#   scale_color_discrete(
#                      labels = c("mean_anc_urine_prop" = "Urine",
#                                 "mean_anc_bp_prop" = "Blood pressure",
#                                 "mean_anc_bloodsample_prop" = "Blood sample",
#                                 "mean_anc_iron_prop" = "Iron supplement",
#                                 "mean_anc_weight_prop" = "Weight",
#                                 "mean_anc1_first3months_prop" = "ANC in 1st trimester",
#                                 "mean_anc_binary_mean" = "ANC Binary",
#                                 "mean_anc1_ever_mean" = "ANC1")) 
#   # guides(color = guide_legend(nrow = 2)) # Arrange legend items into two rows
# 
# print(p)
# dev.off()
# #same as above but reversed
super_regions_plot_dat = super_regions %>% filter(year_id %in%(1995:2023)) %>% filter(location_name != "High-income")
location_labels <- c("mean_anc_urine_prop" = "Urine sample",
"mean_anc_bp_prop" = "Blood pressure measured",
"mean_anc_bloodsample_prop" = "Blood sample",
"mean_anc_iron_prop" = "Iron supplementation",
"mean_anc_weight_prop" = "Weight measured",
"mean_anc1_first3months_prop" = "Early ANC initiation",
"mean_anc_binary" = "ANC content proportion",
"mean_anc_times_mean" = "Mean ANC visits")

super_regions_plot_dat <- super_regions_plot_dat %>%
  mutate(scale_type = ifelse(me_id == "mean_anc_times_mean", "visits", "proportion"))
prop_dat <- super_regions_plot_dat %>% filter(scale_type == "proportion")
prop_dat <- droplevels(prop_dat)
visit_dat <- super_regions_plot_dat %>% filter(scale_type == "visits")
visit_min <- 2
visit_max <- 10
# Build individual proportion plots
proportion_plots <- prop_dat %>%
  split(.$me_id) %>%
  lapply(function(df) {
    ggplot(df, aes(x = year_id, y = value)) +
      geom_line(aes(color = location_name), linewidth = 0.5) +
      scale_y_continuous(limits = c(0.1, 1)) +
      labs(y = "Proportion", x = NULL, title = location_labels[df$me_id[1]]) +
      theme_bw() +
      theme(
        plot.title = element_text(size = 12),
        axis.title = element_text(size = 10),
        axis.text = element_text(size = 10),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "none"
      )
  })
desired_order <- c(
  "mean_anc_urine_prop",
  "mean_anc_bp_prop",
  "mean_anc_bloodsample_prop",
  "mean_anc_iron_prop",
  "mean_anc_weight_prop",
  "mean_anc_binary",              # move complete content earlier
  "mean_anc1_first3months_prop"   # move early initiation after
)

# Reorder proportion_plots
proportion_plots <- proportion_plots[desired_order]
# Build visits plot
visit_plot <- ggplot(visit_dat, aes(x = year_id, y = value)) +
  geom_line(aes(color = location_name), linewidth = 0.5) +
  labs(y = "Visits", x = NULL, title = "Mean ANC visits") +
  theme_bw() +
  theme(
    plot.title = element_text(size = 12),
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 10),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = element_blank()
  )
all_plots <- c(proportion_plots, list(visit_plot))
combined_grid <- wrap_plots(all_plots, ncol = 3)
final_plot <- plot_grid(combined_grid, ncol = 1, rel_heights = c(1, 0.1))
print(final_plot)
ggsave(paste0(outdir, "Figure_2", date, ".pdf"), final_plot, width = 14, height = 12)

# p = ggplot(super_regions_plot_dat,aes(x = year_id, y = value)) +
#   geom_line(aes(color = location_name),linewidth = 0.5) +
#   facet_wrap(~me_id,labeller = labeller(me_id = location_labels),scales = "free") +
#   labs(y = "Proportion",
#        x = "Time (years)",
#        title = "ANC indicator proportions among women with a\n live birth in each super region, 1995-2023",
#        color = "") +
#   theme_bw()+
#   theme(plot.title = element_text(size = 20),
#         axis.title = element_text(size = 15),
#         axis.text = element_text(size = 12),
#         legend.title = element_text(size = 15),
#         panel.grid.major = element_blank(),
#         panel.grid.minor = element_blank(),
#         legend.text = element_text(size = 15),
#         legend.position = "bottom",
#   ) +
# scale_color_discrete(
#   labels = c("mean_anc_urine_prop" = "Urine",
#              "mean_anc_bp_prop" = "Blood pressure",
#              "mean_anc_bloodsample_prop" = "Blood sample",
#              "mean_anc_iron_prop" = "Iron supplement",
#              "mean_anc_weight_prop" = "Weight",
#              "mean_anc1_first3months_prop" = "ANC in 1st trimester",
#              "mean_anc_binary_mean" = "ANC Binary"))
#   #guides(color = guide_legend(nrow = 2)) # Arrange legend items into two rows
# 
# print(p)
# dev.off()
# # 
# # ###barplot with indicators next to each other
# super_regions_plot_dat = super_regions %>% filter(year_id %in%(2023) & me_id != "mean_anc_times_mean" & me_id != "mean_anc1_ever_mean") %>% filter(location_name != "High-income") %>%
#   mutate(me_id = case_when(me_id == "mean_anc_urine_prop" ~ "Urine",
#                             me_id == "mean_anc_bp_prop" ~ "Blood pressure",
#                             me_id == "mean_anc_bloodsample_prop" ~ "Blood sample",
#                             me_id == "mean_anc_iron_prop" ~ "Iron supplement",
#                             me_id == "mean_anc_weight_prop" ~ "Weight",
#                             me_id == "mean_anc1_first3months_prop" ~ "ANC in 1st trimester",
#                             me_id == "mean_anc_binary" ~ "ANC Binary",
#                            me_id == "mean_anc1_ever_mean" ~ "ANC1"))
# cairo_pdf(paste0(outdir, "super_region_barplot", date, ".pdf"), width=17, height=8.5, onefile = TRUE)
# p = ggplot(super_regions_plot_dat,aes(x = location_name, y = value*100)) +
#   geom_bar(stat = "identity", aes(fill = factor(me_id,level = c("Blood sample","Weight","Urine","Blood pressure","ANC in 1st trimester","Iron supplement","ANC Binary"))), position = "dodge") +
#   theme_bw() +
#   theme(plot.title = element_text(size = 20),
#         axis.title = element_text(size = 15),
#         axis.text = element_text(size = 10),
#         legend.title = element_text(size = 15),
#         legend.text = element_text(size = 15),
#         legend.position = "bottom", # Move legend to the bottom
#         panel.grid.major = element_blank(), # Remove major gridlines
#         panel.grid.minor = element_blank(), # Remove minor gridlines
#   ) +
#   labs(y = "Percent",
#        x = "Super region",
#        title = "ANC indicator proportions among women with a\n live birth in each super region, 2023",
#        fill = "") +
#   scale_fill_discrete(
#     labels = c("mean_anc_urine_prop" = "Urine",
#                "mean_anc_bp_prop" = "Blood pressure",
#                "mean_anc_bloodsample_prop" = "Blood sample",
#                "mean_anc_iron_prop" = "Iron supplement",
#                "mean_anc_weight_prop" = "Weight",
#                "mean_anc1_first3months_prop" = "ANC in 1st trimester",
#                "mean_anc_binary" = "ANC Binary"))
# p
# dev.off()

# #make all three visuals only for mean_anc_times_mean and arrange on a page
# super_regions_plot_dat = super_regions %>% filter(year_id %in%(1995:2023) & me_id == "mean_anc_times_mean") %>% filter(location_name != "High-income") %>%
#   mutate(me_id = case_when(me_id == "mean_anc_urine_prop" ~ "Urine",
#                             me_id == "mean_anc_bp_prop" ~ "Blood pressure",
#                             me_id == "mean_anc_bloodsample_prop" ~ "Blood sample",
#                             me_id == "mean_anc_iron_prop" ~ "Iron supplement",
#                             me_id == "mean_anc_weight_prop" ~ "Weight",
#                             me_id == "mean_anc_times_mean" ~ "Mean number of ANC visits",
#                             me_id == "mean_anc1_first3months_prop" ~ "ANC in 1st trimester",
#                             me_id == "mean_anc_binary" ~ "ANC Binary")) 
# cairo_pdf(paste0(outdir, "mean_anc_times_visuals", date, ".pdf"), width=17, height=8.5, onefile = TRUE)
# p1 = ggplot(super_regions_plot_dat,aes(x = year_id, y = value)) +
#   geom_line(aes(color = location_name),linewidth = 1) +
#   #facet_wrap(~location_name) +
#   theme_bw() +
#   theme(plot.title = element_text(size = 20),
#         axis.title = element_text(size = 15),
#         axis.text = element_text(size = 12),
#         legend.title = element_text(size = 15),
#         legend.text = element_text(size = 12),
#         legend.position = "none", # Move legend to the bottom
#         panel.grid.major = element_blank(), # Remove major gridlines
#         panel.grid.minor = element_blank(), # Remove minor gridlines
#   ) +
#   labs(y = "Mean number of ANC visits",
#        x = "Time (years)",
#        title = "Mean number of ANC visits among women with a\n live birth in each super region from 1995 to 2023",
#        color = "")
# 
# #barplot for 2023
# p2 = ggplot(super_regions_plot_dat %>% filter(year_id == 2023),aes(x = me_id, y = value)) +
#   geom_bar(stat = "identity", aes(fill = location_name), position = "dodge") +
#   theme_bw() +
#   theme(plot.title = element_text(size = 20),
#         axis.title = element_text(size = 15),
#         axis.text = element_text(size = 12),
#         legend.title = element_text(size = 15),
#         legend.text = element_text(size = 12),
#         legend.position = "none", # Move legend to the bottom
#         panel.grid.major = element_blank(), # Remove major gridlines
#         panel.grid.minor = element_blank(), # Remove minor gridlines
#   ) +
#   labs(y = "",
#        x = "",
#        #title = "Mean number of ANC visits among women with a\n live birth in each super region, 2023",
#        fill = "")+
#   guides(fill = "none")
# #arrange plots
# final = p1|p2
# final = (final+plot_layout(guides = "collect") & theme(legend.position = "bottom"))
# print(final)
# dev.off()
# 

# #import anc1, take inverse, make bar plot where that is grey and the difference between anc1 and the anc indiciators is another color by super region
#  anc1_ever_data = anc1_ever_2 %>% mutate(value_inverse = 1-mean) %>%
#    left_join(locs, by = "location_id") %>%
#     filter(location_type == "superregion") %>%
#    filter(year_id == 2023) %>%
#    filter(location_name != "High-income") %>%
#    mutate(me_id = "No ANC1") %>%
#    select(year_id, location_id, level, location_name, me_id,value_inverse)
# 
# super_regions_plot_dat = super_regions %>% filter(year_id %in%(2023) & me_id != "mean_anc_times_mean" & me_id != "mean_anc1_ever_mean") %>% filter(location_name != "High-income") %>%
#   mutate(value_inverse = 1-value) %>%
#   select(-value) %>%
#   mutate(me_id = case_when(
#                             me_id == "mean_anc_urine_prop" ~ "Urine",
#                             me_id == "mean_anc_bp_prop" ~ "Blood pressure",
#                             me_id == "mean_anc_bloodsample_prop" ~ "Blood sample",
#                             me_id == "mean_anc_iron_prop" ~ "Iron supplement",
#                             me_id == "mean_anc_weight_prop" ~ "Weight",
#                             me_id == "mean_anc1_first3months_prop" ~ "ANC in 1st trimester"))
# 
# together = rbind(super_regions_plot_dat, anc1_ever_data) %>%
#   mutate(me_id = factor(me_id, levels = c("ANC1","Urine","Blood pressure","Blood sample","Iron supplement","Weight","ANC in 1st trimester","HIV test")))
# 
# # Get No ANC values (ANC1 = didn't receive any ANC)
# df_no_anc <- together %>%
#   filter(me_id == "ANC1") %>%
#   select(location_name, no_anc = value_inverse)
# 
# # Get missed services, and join in repeated no_anc
# df_services <- together %>%
#   filter(me_id != "ANC1") %>%
#   select(location_name, service_label = me_id, missed_service = value_inverse) %>%
#   left_join(df_no_anc, by = "location_name")
# 
# # Reshape for stacking: one row per location x service x component (no anc or missed service)
# df_plot <- df_services %>%
#   pivot_longer(cols = c(no_anc, missed_service),
#                names_to = "component", values_to = "proportion") %>%
#   mutate(
#     component = recode(component,
#                        "no_anc" = "No ANC",
#                        "missed_service" = "Missed Service")
 # )
# cairo_pdf(paste0(outdir, "missing_anc", date, ".pdf"), width=17, height=8.5, onefile = TRUE)
# ggplot(df_plot, aes(x = service_label, y = proportion, fill = component)) +
#   geom_bar(stat = "identity") +
#   facet_wrap(~location_name, scales = "free_x") +
#   labs(
#     x = "",
#     y = "Women who had a live birth",
#     title = "Missed ANC Services and No ANC by Location"
#   ) +
#   scale_fill_manual(
#     values = c(
#       "No ANC" = "#91bfdb",
#       "Missed Service" = "gray70"
#     ),
#     labels = c(
#       "No ANC" = "No ANC visit",
#       "Missed Service" = "Had ANC visit but missed service"
#     )
#   )+
#   theme_minimal() +
#   theme(
#     legend.title = element_blank(),
#     axis.text.x = element_text(angle = 45, hjust = 1),
#     strip.text = element_text(face = "bold")
#   )
# #same as above but flipped
# ggplot(df_plot, aes(x = location_name, y = proportion, fill = component)) +
#   geom_bar(stat = "identity", position = "stack", width = 0.6) +
#   facet_wrap(~service_label, scales = "free_x") +
#   scale_fill_manual(
#     values = c("No ANC" = "#91bfdb", "Missed Service" = "#d73027"),
#     labels = c(
#       "No ANC" = "No ANC visit",
#       "Missed Service" = "Had ANC visit but missed service"
#     )
#   ) +
#   labs(
#     x = "",
#     y = "Women who had a live birth",
#     fill = "Component",
#     title = "No ANC and Missed Services by Location (Grouped by Service)"
#   ) +
#   theme_minimal() +
#   theme(
#     axis.text.x = element_text(angle = 45, hjust = 1),
#     strip.text = element_text(face = "bold")
#   )
# dev.off()

#new bar chart with no anc on the bottom
###barplot with indicators next to each other
anc1_ever_data = anc1_ever_2 %>% dplyr::mutate(value_inverse = 1-mean) %>%
  dplyr::left_join(locs, by = "location_id") %>%
  dplyr::filter(location_type == "superregion") %>%
  dplyr::filter(year_id == 2023) %>%
  dplyr::filter(location_name != "High-income") %>%
  dplyr:: mutate(me_id = "Did not attend ANC") %>%
  dplyr::select(year_id, location_id, level, location_name, me_id,value_inverse)

#this gets us 
super_regions_plot_dat = super_regions %>% dplyr::filter(year_id %in%(2023) & me_id != "mean_anc_times_mean" & me_id != "mean_anc1_ever_mean" & me_id != "mean_anc1_first3months_prop") %>%filter(location_name != "High-income") %>%
  dplyr::mutate(value_inverse = 1-value) %>%
  dplyr::select(-value) %>%
  dplyr:: mutate(me_id = case_when(
    me_id == "mean_anc_urine_prop" ~ "Urine",
    me_id == "mean_anc_bp_prop" ~ "Blood pressure",
    me_id == "mean_anc_bloodsample_prop" ~ "Blood sample",
    me_id == "mean_anc_iron_prop" ~ "Iron supplement",
    me_id == "mean_anc_weight_prop" ~ "Weight",
    me_id == "mean_anc_binary" ~ "ANC all components"))

together = rbind(super_regions_plot_dat, anc1_ever_data) %>%
  dplyr::mutate(me_id = factor(me_id, levels = c("Did not attend ANC","Urine","Blood pressure","Blood sample","Iron supplement","Weight", "ANC all components")))

no_anc_df <- together %>%
  filter(me_id == "Did not attend ANC") %>%
  select(location_name, no_anc = value_inverse)

services_df <- together %>%
  dplyr::filter(me_id != "Did not attend ANC") %>%
  dplyr::mutate(service = case_when(
    me_id == "mean_anc_urine_prop" ~ "Urine",
    me_id == "mean_anc_bp_prop" ~ "Blood pressure",
    me_id == "mean_anc_bloodsample_prop" ~ "Blood sample",
    me_id == "mean_anc_iron_prop" ~ "Iron supplement",
    me_id == "mean_anc_weight_prop" ~ "Weight",
    me_id == "mean_anc_binary" ~ "ANC all components",
    TRUE ~ me_id  # fallback in case new ones show up
  )) %>%
  dplyr::left_join(no_anc_df, by = "location_name") %>%
  dplyr::mutate(missed_service = value_inverse-no_anc) %>%
  dplyr::select(-value_inverse)

df_stack <- services_df %>%
  dplyr::select(location_name, service, no_anc, missed_service) %>%
  pivot_longer(cols = c(no_anc, missed_service),
               names_to = "component",
               values_to = "proportion") %>%
  dplyr::mutate(
    component = recode(component,
                       "no_anc" = "Did not attend ANC",
                       "missed_service" = "Missed Service"),
    # Define the fill group: No ANC1 gets its label; missed services inherit their service name
    fill_group = ifelse(component == "Did not attend ANC", "Did not attend ANC", service)
  )

services <- c("Blood pressure","Weight","Blood sample","Urine","Iron supplement","ANC all components")
df_stack <- df_stack %>%
  #filter(service != "ANC all components" & fill_group != "NA") %>%
  dplyr::mutate(
    fill_group = factor(fill_group, levels = c("Did not attend ANC", services))
  )

# 1. Build df_full as before (Received, No ANC1, Missed)
df_full <- df_stack %>%
  dplyr::filter(component %in% c("Did not attend ANC","Missed Service")) %>%
  dplyr::select(location_name, service, component, proportion) %>%
  pivot_wider(names_from   = component,
              values_from  = proportion,
              values_fill  = 0) %>%
  dplyr::mutate(`Received service` = 1 - `Did not attend ANC` - `Missed Service`) %>%
  pivot_longer(cols      = c(`Received service`, `Did not attend ANC`, `Missed Service`),
               names_to  = "component",
               values_to = "proportion") %>%
  dplyr:: mutate(
    component  = factor(component,
                        levels = c("Received service","Did not attend ANC","Missed Service")),
    fill_group = if_else(component=="Did not attend ANC","Did not attend ANC", service),
    service    = factor(service, services),
    fill_group = factor(fill_group, levels = c("Did not attend ANC", services))
  )

# 2. Split out main & overlay as before
main_df    <- df_full %>% dplyr::filter(component %in% c("Received service","Did not attend ANC"))
overlay_df <- df_full %>% dplyr::filter(component == "Missed Service")

fill_colors <- c(
  "Did not attend ANC"            = "grey70",
  "ANC content proportion" = "#FB61D7",
  "Iron supplementation"    = "#A58AFF",
  "Blood pressure measured"     = "#619CFF",
  "Urine sample"              = "#53B400",
  "Weight measured"             = "#C49A00",
  "Blood sample"       = "#F8766D"
)

# 2) Start from your df_stack (with only No ANC1 & Missed Service)
df_wide <- df_stack %>%
  dplyr::filter(component %in% c("Did not attend ANC", "Missed Service")) %>%
  dplyr::select(location_name, service, component, proportion) %>%
  pivot_wider(
    names_from   = component,
    values_from  = proportion,
    values_fill  = 0
  ) %>%
  # compute the Received slice so everything sums to 1
  dplyr:: mutate(`Received service` = 1 - `Did not attend ANC` - `Missed Service`) 
# 3) Turn it long again 
df_segments <- df_wide %>%
  pivot_longer(
    cols      = c(`Received service`, `Missed Service`, `Did not attend ANC`),
    names_to  = "component",
    values_to = "proportion"
  ) %>%
  dplyr::mutate(
    # this is purely for plotting after
    service = factor(service, services),
    # pick the fill: grey for No ANC1, otherwise the service color
    fill_group = if_else(component == "Did not attend ANC",
                         "Did not attend ANC",
                         as.character(service)),
    fill_group = factor(fill_group, levels = c("Did not attend ANC", services)),
    # alpha: only Missed is semi-transparent
    alpha_level = if_else(component == "Missed Service", 0.2, 1),
    # define the stacking order so we know which slice is first/middle/top
    stack_order = case_when(
      component == "Received service" ~ 1,
      component == "Missed Service"   ~ 2,
      component == "Did not attend ANC"          ~ 3
    )
  ) %>%
  dplyr:: arrange(location_name, service, stack_order) %>%
  dplyr:: group_by(location_name, service) %>%
   dplyr::mutate(
    ymin = cumsum(lag(proportion, default = 0)),
    ymax = ymin + proportion,
     x    = as.numeric(service)  ) %>%
  dplyr::ungroup()
#updating the names of indicators:
df_segments = df_segments %>% mutate(
  fill_group = case_when(
    fill_group == "Did not attend ANC" ~ "Did not attend ANC",
    fill_group == "ANC all components"  ~ "ANC content proportion",
    fill_group == "Iron supplement"     ~ "Iron supplementation",
    fill_group == "Blood pressure"      ~ "Blood pressure measured",
    fill_group == "Urine"               ~ "Urine sample",
    fill_group == "Weight"              ~ "Weight measured",
    fill_group == "Blood sample"        ~ "Blood sample"
  )
)
# 4) Now draw them with geom_rect
cairo_pdf(paste0(outdir, "Figure_3", date, ".pdf"), width=17, height=8.5, onefile = TRUE)
ggplot(df_segments) +
  geom_rect(aes(
    xmin  = x - 0.35,
    xmax  = x + 0.35,
    ymin  = ymin,
    ymax  = ymax,
    fill  = factor(fill_group, levels = c("Did not attend ANC","Blood pressure measured","Weight measured","Blood sample", "Urine sample","Iron supplementation","ANC content proportion")),
    alpha = alpha_level
  )) +
  facet_grid(~location_name,
             labeller = labeller(location_name = label_wrap_gen(25))) +
  scale_x_continuous(
    breaks = 1:length(services),
    labels = services,
    expand = expansion(add = 0.5)
  ) +
  scale_fill_manual(values = fill_colors,
                    guide  = guide_legend(nrow = 1, byrow = TRUE)) +
  scale_alpha_identity() +
  scale_y_continuous(
    labels = percent_format(1),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    x     = NULL,
    y     = "Percent of women with a live birth",
    fill  = NULL,
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text.x     = element_blank(),
    legend.position = "bottom",
    panel.spacing.x = unit(1, "lines")
  )
dev.off()

