
##Bring in Tag information
tag_info <- read_csv("CHPE/Data_Raw/id_info.txt")

##Join with Detections
dets_full <- left_join(data, tag_info, by = "FullId", relationship = "many-to-one")

###Separate into species
ref_sturgeon <- dets_full %>%
  filter(str_detect(Species, "Ref"))

sturgeon <- dets_full %>%
  filter(Species == "Sturgeon")

stripers <- dets_full  %>%
  filter(Species == "Striped Bass")

write_csv(sturgeon, "CHPE/Data_Processed/sturgeon_positions.csv")



# ============================================================
# SUMMARISE DEPTH BY INDIVIDUAL
# ============================================================

fish_summary <- analysis_data %>%
  group_by(FullId) %>%
  summarise(n = n(),
            min_depth = min(SensorValue, na.rm = TRUE),
            mean_depth = mean(SensorValue, na.rm = TRUE),
            median_depth = median(SensorValue, na.rm = TRUE),
            max_depth = max(SensorValue, na.rm = TRUE)) %>%
  mutate(facet_label = paste0(FullId, "\n(n = ", scales::comma(n), ")"))



# ============================================================
# HISTOGRAM FACETED BY INDIVIDUAL
# ============================================================

hist_data <- analysis_data %>%
  mutate(depth_bin = cut_width(SensorValue, width = 5, boundary = 0)) %>%
  count(FullId, depth_bin) %>%
  group_by(FullId) %>%
  mutate(percent = n / sum(n)) %>%
  left_join(select(fish_summary, FullId, facet_label), by = "FullId")

facet_depth_hist <- ggplot(hist_data, aes(x = depth_bin, y = percent)) +
  geom_col(fill = INN_COLORS["ocean_blue"], colour = "black") +
  facet_wrap(~ facet_label, scales = "free_y") +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Depth Bin (m)", y = "Percent of Detections") +
  theme_custom +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

save_plot(facet_depth_hist, "facet_depth_hist.png")

# ============================================================
# BOXPLOT OF EVERY INDIVIDUAL WITH LABEL COUNTS
# ============================================================

ind_boxplot <- ggplot(analysis_data, aes(x = FullId, y = SensorValue, fill = FullId)) +
  geom_boxplot() +
  #geom_text(data = fish_summary, aes(x = FullId, y = -4,
  #                                   label = scales::comma(n)), inherit.aes = FALSE, size = 3) +
  scale_y_reverse(limits = c(-5, 40)) +
  labs(x = NULL, y = "Depth (m)") +
  theme_custom +
  theme(axis.text.x = element_text(angle = 60, hjust = 1),
        legend.position = "none")

save_plot(ind_boxplot, "ind_boxplot_morts.png")


# ============================================================
# FUNCTIONS TO SUMMARIZE DEPTH BY VARIOUS TIME PERIODS AND PLOT
# ============================================================
# data = dataset containing TimeS, FullId, and SensorValue
# time_unit = averaging interval ("hour", "day", etc.)
# by_individual = keep individual ID (TRUE) or summarize acorss population (FALSE)
# exclude_ids = optional FullId values to exclude
# ci = calculate 95% population CI (TRUE/FALSE)

summarize_depth <- function(data, time_unit = "hour", by_individual = TRUE, exclude_ids = NULL, ci = FALSE) {
  if (!is.null(exclude_ids)) data <- data %>% filter(!FullId %in% exclude_ids)
  
  data <- data %>%
    mutate(TimeBin = floor_date(TimeS, unit = time_unit),
           TimeGroup = case_when(time_unit == "hour" ~ hour(TimeBin),
                                time_unit == "day" ~ yday(TimeBin),
                                time_unit == "week" ~ week(TimeBin),
                                time_unit == "month" ~ month(TimeBin)))

  ###RETAINS INDIVIDUAL IDs
  if (by_individual) {
    data %>%
      group_by(FullId, TimeBin, TimeGroup) %>%
      summarise(mean_depth = mean(SensorValue, na.rm = TRUE),
                sd_depth = sd(SensorValue, na.rm = TRUE),
                n = n(),
                .groups = "drop") %>%
      mutate(sd_depth = replace_na(sd_depth, 0))
  ##SUMMARIZES BY GROUP IGNORING IDs
  } else {
    depth_data <- data %>%
      group_by(FullId, TimeBin, TimeGroup) %>%
      summarise(mean_depth = mean(SensorValue, na.rm = TRUE), .groups = "drop") %>%
      group_by(TimeBin, TimeGroup) %>%
      summarise(pop_mean = mean(mean_depth, na.rm = TRUE),
                sd_depth = sd(mean_depth, na.rm = TRUE),
                n = sum(!is.na(mean_depth)),
                .groups = "drop") %>%
      rename(mean_depth = pop_mean)
    
    ###CREATES CONFIDENCE INTERVALS when data exists for 3+ fish
    if (ci) {
      depth_data <- depth_data %>%
        mutate(se_depth = sd_depth / sqrt(n),
               ci_depth = if_else(n >= 3, qt(0.975, df = n - 1) * se_depth, NA_real_),  ##two sided CI
               ci_lower = mean_depth - ci_depth,
               ci_upper = mean_depth + ci_depth)
    }
    
    depth_data
  }
}

# by_individual = plot individuals (TRUE) or population (FALSE)
# show_sd = show population SD ribbon (TRUE/FALSE)
# show_ci = show population 95% CI ribbon (TRUE/FALSE)
# exclude_ids = optional FullId values to exclude
# color_individual = colour individuals (TRUE) or plot grey (FALSE)

x_breaks <- ymd_hms(c("2023-04-01 00:00:00","2023-04-08 00:00:00","2023-04-15 00:00:00",
                      "2023-04-23 00:00:00","2023-04-30 00:00:00","2023-05-07 00:00:00",
                      "2023-05-14 00:00:00","2023-05-21 00:00:00","2023-05-28 00:00:00",
                      "2023-06-04 00:00:00","2023-06-11 00:00:00","2023-06-18 00:00:00",
                      "2023-06-25 00:00:00","2023-07-02 00:00:00","2023-07-09 00:00:00"))

x_labels <- ifelse(seq_along(x_breaks) %% 2 == 1,format(x_breaks, "%b %d"),"")

plot_depth <- function(data, time_unit = "hour", by_individual = TRUE, show_sd = FALSE, show_ci = FALSE, exclude_ids = NULL, color_individual = TRUE) {
  depth_data <- summarize_depth(data, time_unit, by_individual, exclude_ids, ci = show_ci)
  
  p <- ggplot(depth_data, aes(x = TimeBin, y = mean_depth))
  
  if (by_individual) {
    
    if (color_individual) {
      p <- p +
        geom_line(aes(group = FullId, colour = FullId), alpha = 0.4, linewidth = 0.5) +
        labs(x = "Time", y = "Mean Depth (m)", colour = "Tag")
    } else {
      p <- p +
        geom_line(aes(group = FullId), colour = "grey50", alpha = 0.1, linewidth = 0.5) +
        labs(x = "Time", y = "Mean Depth (m)")
    }
    
    p <- p +
      stat_summary(aes(group = 1), fun = mean, geom = "line", linewidth = 1.5, colour = INN_COLORS["ocean_blue"])
    
  } else {
    
    if (show_ci) {
      p <- p +
        geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper),
                    alpha = 0.15, colour = NA)
    } else if (show_sd) {
      p <- p +
        geom_ribbon(aes(ymin = mean_depth - sd_depth, ymax = mean_depth + sd_depth),
                    alpha = 0.15, colour = NA)
    }
    
    p <- p +
      geom_line(linewidth = 0.8, colour = INN_COLORS["ocean_blue"]) +
      labs(x = "Time", y = "Mean Depth (m)")+
      scale_x_datetime(limits = c(ymd_hms("2023-04-01 00:00:00"),
                                  ymd_hms("2023-07-15 00:00:00")),
                       breaks = x_breaks,
                       labels = x_labels)
  }
  
  p + scale_y_reverse() + theme_custom
}

options(datatable.week = 'sequential')
# ============================================================
# HOURLY TIME-SERIES PLOTS
# ============================================================

ts_ind_depth_colored <- plot_depth(analysis_data, "hour")
save_plot(ts_ind_depth_colored, "ts_ind_depth_colored.png")

ts_ind_depth_grey <- plot_depth(analysis_data, "hour",color_individual = F)
save_plot(ts_ind_depth_grey, "ts_ind_depth_grey.png")

ts_population_depth <- plot_depth(analysis_data, time_unit = "hour", by_individual = FALSE, show_sd = TRUE)
save_plot(ts_population_depth, "ts_population_depth_sd_ribbon.png")

#PLOT WITH CIs
ts_population_depth_ci <- plot_depth(analysis_data, by_individual = FALSE, show_ci = TRUE)
save_plot(ts_population_depth_ci, "ts_population_depth_ci_ribbon.png")


# ============================================================
# MULTIPLE TIME-SCALE PLOTS
# ============================================================
####GIVES RIBBON PLOTS
depth_plots <- lapply(time_units, \(x) plot_depth(analysis_data, x, by_individual = FALSE, show_ci = TRUE))
names(depth_plots) <- time_units

p1 <- depth_plots$hour +
  theme(axis.title.x = element_blank(),
        axis.text.x = element_blank())
p2 <- depth_plots$day +
  theme(axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        plot.margin = margin(5, 5, 25, 5))
p3 <- depth_plots$week +
  theme(axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        plot.margin = margin(5, 5, 25, 5))
p4 <- depth_plots$month +
  xlab("Date")
depth_ts <- ggarrange(p1,p2,p3,p4,nrow=4)
save_plot(depth_ts, "depth_ts.png", width = 6.5, height = 9)


####GIVES IND LINES PLOTS
depth_plots <- lapply(time_units, \(x) plot_depth(analysis_data, x))
names(depth_plots) <- time_units

# ============================================================
# DAILY BEHAVIOUR
# ============================================================

# Average considers the most amount of data (different fish have different numbers of obs - unequal contirbution
# Fish x Date x Hour
depth_hourly <- summarize_depth(analysis_data, "hour")

###FREQUENCY OF OBS PER HOUR (SHOULD BE DONE WITH FULL DETS NOT FILTERED DEPTH)
#depth_freq <- ggplot(depth_hourly, aes(x = TimeGroup, y = n)) +
#  geom_col(fill = INN_COLORS["ocean_blue"]) +
#  #facet_wrap(~ facet_label, scales = "free_y") +
#  #scale_y_continuous(labels = scales::percent) +
#  labs(x = "Depth Bin (m)", y = "Number of Detections") +
#  scale_y_break(c(1000,9000))+
#  theme_custom +
#  theme(axis.text.x = element_text(angle = 45, hjust = 1))
#save_plot(depth_freq, "hourly_depth_freq.png")


# Date x Hour
# What did the population do through time - Each fish contributes equally at each date/hour.
depth_hourly_pop <- summarize_depth(analysis_data, "hour", by_individual = FALSE)

# Fish x Hour
# One observation per fish per hour across the full study
depth_ind_hour <- depth_hourly %>%
  group_by(FullId, TimeGroup) %>%
  summarise(mean_depth = mean(mean_depth, na.rm = TRUE), .groups = "drop")


# ============================================================
# HOURLY DEPTH BOXPLOTS
# ============================================================

# Utilizes most data: Fish x Date x Hour (~1900 observations)
hourly_fish_date_hour <- ggplot(depth_hourly, aes(x = TimeGroup, y = mean_depth, group = TimeGroup)) +
  geom_boxplot(fill = INN_COLORS["forest_teal"]) +
  scale_y_reverse(limits=c(0,45)) +
  labs(x = "Hour of Day", y = "Mean Depth (m)",
       title = "Hourly Depth Variability Across Fish and Days",
       subtitle = "Fish × Day × Hour") +
  theme_custom

save_plot(hourly_fish_date_hour, "hourly_fish_date_hour.png")


# Population mean: Date x Hour (~500 observations)
hourly_population_mean <- ggplot(depth_hourly_pop, aes(x = TimeGroup, y = mean_depth, group = TimeGroup)) +
  geom_boxplot(fill = INN_COLORS["bright_teal"]) +
  scale_y_reverse(limits=c(0,45)) +
  labs(x = "Hour of Day", y = "Mean Depth (m)",
       title = "Hourly Variation in Population-Mean Depth",
       subtitle = "Day × Hour") +
  theme_custom

save_plot(hourly_population_mean, "hourly_population_mean.png")


# Equal fish contribution: Fish x Hour (~200 observations)
equal_fish_contribution <- ggplot(depth_ind_hour, aes(x = TimeGroup, y = mean_depth, group = TimeGroup)) +
  geom_boxplot(fill = INN_COLORS["bright_orange"]) +
  scale_y_reverse(limits=c(0,45)) +
  labs(x = "Hour of Day", y = "Mean Depth (m)",
       title = "Diel Variation in Depth",
       subtitle = "Fish × Hour") +
  theme_custom

save_plot(equal_fish_contribution, "diel_variation_depth.png")


# ============================================================
# COMPARE HOURLY AVERAGING METHODS
# ============================================================

depth_compare <- bind_rows(
  depth_hourly %>% mutate(Method = "Utilizes Most Data"),
  depth_ind_hour %>% mutate(Method = "Diel Variation"),
  depth_hourly_pop %>% mutate(Method = "Population Mean")
)

method_colors <- c(
  "Utilizes Most Data" = unname(INN_COLORS["forest_teal"]),
  "Diel Variation" = unname(INN_COLORS["bright_orange"]),
  "Population Mean" = unname(INN_COLORS["bright_teal"])
)

compare_hourly_boxes <- ggplot(depth_compare, aes(x = factor(TimeGroup), y = mean_depth, fill = Method)) +
  geom_boxplot(position = position_dodge(width = 0.8), alpha = 0.8) +
  scale_y_reverse(limits=c(0,45)) +
  scale_fill_manual(values = method_colors) +
  labs(x = "Hour of Day", y = "Mean Depth (m)", fill = "Averaging Method") +
  theme_custom

save_plot(compare_hourly_boxes, "compare_hourly_boxes.png")

# ============================================================
# ADD N VALUES FOR WEEKLY AND MONTHLY SUMMARIES
# ============================================================

depth_weekly <- summarize_depth(analysis_data, "week")
weekly_animals <- depth_weekly %>%
  group_by(TimeBin) %>%
  summarise(n_ids = n_distinct(FullId))

depth_monthly<- summarize_depth(analysis_data, "month")
monthly_animals <- depth_monthly %>%
  group_by(TimeBin) %>%
  summarise(n_ids = n_distinct(FullId))
  
