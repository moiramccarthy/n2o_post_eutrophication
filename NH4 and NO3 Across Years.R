library(tidyverse) 
library(dplyr)
library(lubridate)
library(ggplot2)
library(scales)
library(broom)  
library(tidyr)



############################################################
# Import Data
############################################################

nutrients <- read.csv("/Volumes/gwilkinson/Cascade/Data/GHG Data/2026/scripts/cascade_nutrients_v05.csv")

############################################################
# Initial Filtering
############################################################

nutrients <- nutrients %>%filter(lakename %in% c("Peter Lake", "Paul Lake"),
    year4 >= 2008) %>%
  filter(!(lakename == "Peter Lake" &
        year4 == 2013 &
        daynum == 175 &
        depth_id == 7)) %>%
  mutate(depth_cat = case_when(
      depth_id == -1 ~ "Epi",
      depth_id == -2 ~ "Meta",
      depth_id == 7  ~ "Hypo",
      TRUE ~ NA_character_),
    depth_cat = factor(depth_cat,
      levels = c("Epi", "Meta", "Hypo")))

############################################################
# Exploratory Plots
############################################################

# Peter NO3 by Year and Depth Category
peter_no3 = ggplot(nutrients %>%filter(lakename == "Peter Lake",
      !is.na(no23),
      !is.na(depth_cat)),
  aes(x = daynum,y = no23,
    color = depth_cat)) +
  geom_line(alpha = 0.6) + 
  geom_point(alpha = 0.7,size = 1.5) +
  facet_wrap(~year4) +
  scale_color_manual(
    values = c("Epi" = "#1b9e77","Meta" = "#7570b3", "Hypo" = "#d95f02")) +
  theme_bw() + labs(x = "Day of Year", y = expression("NO"[3]~"(µg/L)"),
  color = "Zone", title = "Peter Lake NO3")
peter_no3
ggsave("Peter_NO3_byYear.png",peter_no3,width = 12, height = 8,dpi = 300)

# Peter NH4 by Year and Depth Category
peter_nh4 = ggplot(nutrients %>%
    filter(lakename == "Peter Lake",!is.na(nh34),!is.na(depth_cat)),
  aes(x = daynum,y = nh34,
    color = depth_cat)) +
  geom_line(alpha = 0.6) + 
  geom_point(alpha = 0.7,size = 1.5) +
  facet_wrap(~year4) +
  scale_color_manual(
    values = c("Epi" = "#1b9e77","Meta" = "#7570b3","Hypo" = "#d95f02")) +
  theme_bw() + labs(x = "DOY",y = expression("NH"[4]~"(µg/L)"),
    color = "Zone",
    title = "Peter Lake NH4")
peter_nh4
ggsave("Peter_NH4_byYear.png", peter_nh4, width = 12, height = 8, dpi = 300)

# Paul NO3 by Year and Depth Category
paul_no3 = ggplot(nutrients %>%
    filter(lakename == "Paul Lake",!is.na(no23),!is.na(depth_cat)),
  aes(x = daynum,y = no23,
      color = depth_cat)) + 
  geom_line(alpha = 0.6) + 
  geom_point(alpha = 0.7,size = 1.5) +
  facet_wrap(~year4) +
  scale_color_manual(values = c("Epi" = "#1b9e77","Meta" = "#7570b3","Hypo" = "#d95f02")) +
  theme_bw() + labs(x = "DOY",y = expression("NO"[3]~"(µg/L)"),
       color = "Zone",title = "Paul Lake NO3")
paul_no3
ggsave("Paul_NO3_byYear.png", paul_no3, width = 12, height = 8, dpi = 300)


# Paul NH4 by Year and Depth Category
paul_nh4 = ggplot(nutrients %>%
    filter(lakename == "Paul Lake",!is.na(nh34),!is.na(depth_cat)),
  aes(x = daynum,y = nh34,
      color = depth_cat)) +
  geom_line(alpha = 0.6) + 
  geom_point(alpha = 0.7,size = 1.5) +
  facet_wrap(~year4) +
  scale_color_manual(values = c("Epi" = "#1b9e77","Meta" = "#7570b3","Hypo" = "#d95f02")) +
  theme_bw() +
  labs(x = "DOY",y = expression("NH"[4]~"(µg/L)"),
    color = "Zone", title = "Paul Lake NH4")
paul_nh4
ggsave("Paul_NH4_byYear.png", paul_nh4, width = 12, height = 8, dpi = 300)

############################################################
# Seasonal Patterns
############################################################

# Peter NO3 by Year
peter_no3_all_years = ggplot(nutrients %>% filter(lakename == "Peter Lake", depth_cat == "Hypo",
      !is.na(no23)),
  aes(x = daynum,
    y = no23,
    color = factor(year4),
    group = year4)) +
  geom_line(alpha = 0.7, linewidth = 0.6) +
  geom_point(
    alpha = 0.7,
    size = 1.2) +
  scale_color_viridis_d(name = "Year") +
  theme_bw() +
  labs(
    x = "DOY",
    y = expression("NO"[3]~"(µg/L)"),
    title = "Peter Lake NO3")
peter_no3_all_years
ggsave("Peter NO3 all years one plot.png", peter_no3_all_years, width = 12, height = 8, dpi = 300)


# Peter NH4 by Year
peter_nh4_all_years = ggplot(nutrients %>% filter(lakename == "Peter Lake", depth_cat == "Hypo",
                                                  !is.na(nh34)),
                             aes(x = daynum,
                                 y = nh34,
                                 color = factor(year4),
                                 group = year4)) +
  geom_line(alpha = 0.7, linewidth = 0.6) +
  geom_point(
    alpha = 0.7,
    size = 1.2) +
  scale_color_viridis_d(name = "Year") +
  theme_bw() +
  labs(
    x = "DOY",
    y = expression("NH"[4]~"(µg/L)"),
    title = "Peter Lake NH4")
peter_nh4_all_years
ggsave("Peter NH4 all years one plot.png", peter_nh4_all_years, width = 12, height = 8, dpi = 300)

#Paul NO3 by Year
paul_no3_all_years = ggplot(nutrients %>% filter(lakename == "Paul Lake", depth_cat == "Hypo",
                                                  !is.na(no23)),
                             aes(x = daynum,
                                 y = no23,
                                 color = factor(year4),
                                 group = year4)) +
  geom_line(alpha = 0.7, linewidth = 0.6) +
  geom_point(
    alpha = 0.7,
    size = 1.2) +
  scale_color_viridis_d(name = "Year") +
  theme_bw() +
  labs(
    x = "DOY",
    y = expression("NO"[3]~"(µg/L)"),
    title = "Paul Lake NO3")
paul_no3_all_years
ggsave("Paul NO3 all years one plot.png", paul_no3_all_years, width = 12, height = 8, dpi = 300)

# Paul NH4 by Year
paul_nh4_all_years = 
  ggplot(nutrients %>% filter(lakename == "Paul Lake", 
                              depth_cat == "Hypo",
                              !is.na(nh34)),
                            aes(x = daynum,
                                 y = nh34,
                                 color = factor(year4),
                                 group = year4)) +
  geom_line(alpha = 0.7, linewidth = 0.6) +
  geom_point(
    alpha = 0.7,
    size = 1.2) +
  scale_color_viridis_d(name = "Year") +
  theme_bw() +
  labs(
    x = "DOY",
    y = expression("NH"[4]~"(µg/L)"),
    title = "Paul Lake NH4")
paul_nh4_all_years
ggsave("Paul NH4 all years one plot.png", paul_nh4_all_years, width = 12, height = 8, dpi = 300)


############################################################
# Seasonal Slope Calculations
############################################################
# NO3 Slopes
no3_slopes <- nutrients %>%
  filter(depth_cat == "Hypo", !is.na(no23)) %>%
  group_by(lakename, year4) %>%
  do(tidy(lm(no23 ~ daynum, data = .))) %>%
  filter(term == "daynum") %>%
  transmute(
    lakename,
    year4,
    slope = estimate,
    p_value = p.value)

#NH4 Slopes
nh4_slopes <- nutrients %>%
  filter(depth_cat == "Hypo",!is.na(nh34)) %>%
  group_by(lakename,year4) %>%
  do(tidy(lm(nh34 ~ daynum, data = .))) %>%
  filter(term == "daynum") %>%
  transmute(
    lakename,
    year4,
    slope = estimate,
    p_value = p.value)

#Peter NO3 Slopes Plot
peter_no3_slope_plot = ggplot(no3_slopes %>%
    filter(lakename == "Peter Lake"),
  aes(year4, slope)) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey50") +
  geom_line() +
  geom_point(size = 2.5) +
  theme_bw() +
  labs(
    x = "Year",
    y = expression("NO"[3]~"slope (µg/L/day)"),
    title = "Peter Lake Hypolimnetic NO3")
peter_no3_slope_plot
ggsave("Peter NO3 slope plot.png", peter_no3_slope_plot, width = 12, height = 8, dpi = 300)

#Peter NH4 Slopes Plot
peter_nh4_slope_plot = ggplot(nh4_slopes %>%
    filter(lakename == "Peter Lake"),
  aes(year4, slope)) +
  geom_hline(yintercept = 0,
    linetype = "dashed",
    color = "grey50") +
  geom_line() +
  geom_point(size = 2.5) +
  theme_bw() +
  labs(
    x = "Year",
    y = expression("NH"[4]~"slope (µg/L/day)"),
    title = "Peter Lake Hypolimnetic NH4")
peter_nh4_slope_plot
ggsave("Peter NH4 slope plot.png", peter_nh4_slope_plot, width = 12, height = 8, dpi = 300)

#Paul NO3 Slopes Plot 
paul_no3_slope_plot = ggplot(no3_slopes %>%
    filter(lakename == "Paul Lake"),
  aes(year4, slope)) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey50") +
  geom_line() +
  geom_point(size = 2.5) +
  theme_bw() +
  labs(
    x = "Year",
    y = expression("NO"[3]~"slope (µg/L/day)"),
    title = "Paul Lake Hypolimnetic NO3")
paul_no3_slope_plot
ggsave("Paul NO3 slope plot.png", paul_no3_slope_plot, width = 12, height = 8, dpi = 300)

#Paul NH4 slopes plot 
paul_nh4_slope_plot = ggplot(nh4_slopes %>%
    filter(lakename == "Paul Lake"),
  aes(year4, slope)) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey50") +
  geom_line() +
  geom_point(size = 2.5) +
  theme_bw() +
  labs(
    x = "Year",
    y = expression("NH"[4]~"slope (µg/L/day)"),
    title = "Paul Lake Hypolimnetic NH4")
paul_nh4_slope_plot
ggsave("Paul NH4 slope plot.png", paul_nh4_slope_plot, width = 12, height = 8, dpi = 300)

############################################################
# Nutrient Addition Comparisons
############################################################
#Add addition years to no3 slopes
no3_slopes <- no3_slopes %>%
  mutate(addition = case_when(
      lakename == "Peter Lake" &
        year4 %in% c(2013, 2014, 2015, 2024) ~ "Addition",
      lakename == "Peter Lake" ~ "No Addition",
      TRUE ~ "Reference"))

#Add addition years to nh4 slopes
nh4_slopes <- nh4_slopes %>%
  mutate(addition = case_when(
      lakename == "Peter Lake" &
        year4 %in% c(2013, 2014, 2015, 2024) ~ "Addition",
      lakename == "Peter Lake" ~ "No Addition",
      TRUE ~ "Reference"))

#replot of peter no3 with addition years
peter_no3_slopes_with_nut_yrs = 
  ggplot(no3_slopes %>% filter(lakename == "Peter Lake"),
  aes(year4,slope,color = addition)) +
  geom_hline(yintercept = 0,
    linetype = "dashed", color = "grey50") +
  geom_line(color = "grey70") +
  geom_point(size = 3) +
  scale_color_manual(values = c("No Addition" = "black", "Addition" = "red")) +
  theme_bw() +
  labs(x = "Year",
    y = expression("NO"[3]~" slope (µg/L/day)"),
    color = "",
    title = "Peter Lake Hypolimnetic NO3")
peter_no3_slopes_with_nut_yrs
ggsave("Peter NO3 slope plot with Nut Add.png", peter_no3_slopes_with_nut_yrs, width = 12, height = 8, dpi = 300)

#replot peter nh4 with addition years
peter_nh4_slopes_with_nut_yrs = 
  ggplot(nh4_slopes %>%filter(lakename == "Peter Lake"),
  aes(year4,slope,color = addition)) +
  geom_hline(yintercept = 0,linetype = "dashed",color = "grey50") +
  geom_line(color = "grey70") +
  geom_point(size = 3) +
  scale_color_manual(
    values = c(
      "No Addition" = "black",
      "Addition" = "red")) +
  theme_bw() +
  labs(
    x = "Year",
    y = expression("NH"[4]~" slope (µg/L/day)"),color = "",
    title = "Peter Lake Hypolimnetic NH4")
peter_nh4_slopes_with_nut_yrs
ggsave("Peter NH4 slope plot with Nut Add.png", peter_nh4_slopes_with_nut_yrs, width = 12, height = 8, dpi = 300)
 
