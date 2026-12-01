library(tidyverse) 
library(dplyr)
library(lubridate)
library(ggplot2)
library(scales)
library(broom)  
library(tidyr)


############################
#N2O data loading and cleaning ---- skip this step going forward! its done and saved as n2o_clean
###############################
original_n2o = read.csv('/Volumes/gwilkinson/Cascade/Data/GHG Data/2026/cleaned data/n2o_concentrations_samples_from_noah.csv')

######filter out just cascade and only the columns needed
all_years_n2o <- original_n2o %>%
  filter(str_detect(gcd_name, regex("cascade", ignore_case = TRUE)) |
      str_detect(sample_id, "^VD") |
      str_detect(sample_id, "^PUMP")) %>%
        select(year,sample_id,n2o_ppmv)


# Remove slurries, rhizon, ox, Emily's Horizontal Samples
all_years_n2o <- all_years_n2o %>%
  filter(!str_detect(sample_id,regex("^(Ox|HZ|Hz)", ignore_case = TRUE)))

all_years_n2o <- all_years_n2o%>%
  filter(!str_detect(sample_id, "^Rhi_"),!str_detect(sample_id, "^S_"))

# Standardize the sample IDs
all_years_n2o <- all_years_n2o %>% mutate(sid = sample_id %>%
      str_replace_all(" ", "_") %>%
      str_replace_all("__+", "_"))

# extracting lake, date, depth, rep from sample IDs
#lake
all_years_n2o <- all_years_n2o %>%
  mutate(lake = case_when(
      str_detect(sid, "(^|_)L(_|$)") ~ "L",
      str_detect(sid, "(^|_)R(_|$)") ~ "R",
      str_detect(sid, "(^|_)T(_|$)") ~ "T",
      TRUE ~ NA_character_))

#depth
all_years_n2o <- all_years_n2o %>%
  mutate(depth = str_extract(sid,
      "\\d+\\.?\\d*(?=_?[ABC]$)") %>% as.numeric())

#rep
all_years_n2o <- all_years_n2o %>%
  mutate(rep = str_extract(sid, "[ABC]$"))

# sample type 
all_years_n2o <- all_years_n2o %>%
  mutate(sample_type = ifelse(
      str_detect(tolower(sid), "atm"),
      "Atmosphere","Water"))
#date
all_years_n2o <- all_years_n2o %>%
  mutate(date_string = str_extract(
      sid,"\\d{1,2}/\\d{1,2}(/\\d{2})?"))

# Create Date and DOY
all_years_n2o <- all_years_n2o %>%
  mutate(date = case_when(
      str_count(date_string, "/") == 2 ~
        mdy(date_string),
      str_count(date_string, "/") == 1 ~
        mdy(paste0(date_string, "/", year))),
    doy = yday(date))

#clean version 
n2o_clean <- all_years_n2o %>%
  select(year,sample_id, n2o_ppmv,lake,depth,rep,date,doy)

#save as csv
write.csv(n2o_clean,"/Volumes/gwilkinson/Cascade/Data/GHG Data/2026/scripts/n2o_clean.csv",row.names = FALSE)

########################################
#convert the headspaces in the NEON code
########################################
n2o = read.csv("/Volumes/gwilkinson/Cascade/Data/GHG Data/2026/scripts/n2o_clean.csv")

# prep for the neon code - load in the field data 
field24 = read.csv('/Volumes/gwilkinson/Cascade/Data/GHG Data/2024/Resilient Methane/Data/2024 Field Data/GHG_profiles_24.csv')
field25 = read.csv('/Volumes/gwilkinson/Cascade/Data/GHG Data/2025/data/GHG 2025 profile data.csv')
field26 = read.csv('/Volumes/gwilkinson/Cascade/Data/GHG Data/2026/Field Data/GHG 2026 profile data.csv')

#standardize field 2024
field24_std <- field24 %>%
  mutate(Year = 2024,
    DOY = yday(mdy(date)),
    Rep = case_when(
      rep == 1 ~ "A",
      rep == 2 ~ "B"),
    sampleID = NA_character_,
    Date = date,
    Lake = lake,
    Depth = as.character(depth),
    syringe_temp = waterTemp) %>%
  transmute(sampleID,
    Lake,Date,Year,DOY,Depth,
    Rep,waterTemp = lake_temp,
    water_DO,syringe_temp,gasVolume,waterVolume,
    barometricPressure,concentrationCO2Gas = NA_real_,
    concentrationCO2Air,concentrationCH4Gas = NA_real_,
    concentrationCH4Air,concentrationN2OGas = NA_real_,concentrationN2OAir)


field25_std <- field25 %>%
  mutate(Year = 2025,
    DOY = yday(mdy(date)),
    sampleID = NA_character_,
    Date = date,
    Lake = lake,
    Depth = as.character(depth),
    Rep = rep,
    gasVolume = 30,
    waterVolume = 110,
    barometricPressure = 95,
    concentrationCO2Air = 0,
    concentrationCH4Air = 0,
    concentrationN2OAir = 0) %>%
  transmute(sampleID,Lake,Date,Year,DOY,
    Depth,Rep,waterTemp = water_temp,water_DO,syringe_temp,gasVolume,waterVolume,barometricPressure,
    concentrationCO2Gas = NA_real_,concentrationCO2Air,concentrationCH4Gas = NA_real_, concentrationCH4Air,concentrationN2OGas = NA_real_, concentrationN2OAir)

# field 2026
field26_std <- field26 %>%
  filter(!if_all(everything(), is.na)) %>%
  mutate(Year = 2026)

#combine the 3 field year dataframes
field_all = bind_rows(field24_std, field25_std, field26_std)
field_all = field_all %>% mutate(Date = mdy(Date))

##n2o dataset clean
n2o_fieldjoin = n2o_clean %>% rename(Lake = lake,Date = date,Depth = depth,Rep = rep)
n2o_fieldjoin = n2o_fieldjoin %>% mutate(Depth = as.character(Depth))

#filtering out the duplicate pump and van dorn samples 
n2o_fieldjoin <- n2o_fieldjoin %>%
  mutate(method = case_when(
      str_detect(sample_id, "^PUMP") ~ "Pump",
      str_detect(sample_id, "^VD") ~ "VD",
      TRUE ~ "Standard"))
n2o_fieldjoin <- n2o_fieldjoin %>%
  mutate(
    method_rank = case_when(
      method == "Pump" ~ 1,
      method == "VD" ~ 2,
      TRUE ~ 1))
n2o_fieldjoin <- n2o_fieldjoin %>%
  arrange(Lake,Date,Depth,Rep,method_rank) %>%
  distinct(Lake,Date,Depth,Rep,
    .keep_all = TRUE) %>%
  select(-method_rank)

## merge all the field data with Noah's updated and cleaned 2026 N2O data 
all_years_neon_ready <- field_all %>%
  left_join(n2o_fieldjoin,by = c("Lake","Date","Depth","Rep"))

#clean up the full merged file
all_years_neon_ready <- all_years_neon_ready %>%
  select(-concentrationN2OGas) %>%   
  rename(concentrationN2OGas = n2o_ppmv,
    headspaceTemp = syringe_temp) %>% 
  select(-method, -sample_id,-sampleID,-year) 


### NEON Headspace code
devtools:::install_github("NEONScience/NEON-dissolved-gas/neonDissGas", force = TRUE, dependencies = TRUE)
library(neonDissGas)
library(tidyverse)
n2o_neon <- as.data.frame(all_years_neon_ready) #file must be a data.frame NOT tibble

#####Input File Format
# inputFile	Name of the data frame containing the information needed to calculate the dissolved gas concentrations. 
##If the headers are named: "gasVolume", "waterVolume", "barometricPressure", "waterTemp", "concentrationCO2Gas", "concentrationCO2Air", "concentrationCH4Gas", "concentrationCH4Air", "concentrationN2OGas", "concentrationN2OAir", respectively, no other inputs are required. Otherwise, the names of the columns containing the data must be specified.
# 
# volGas	Column name containing the data for volume of air equilibrated with water (mL)
# volH2O	Column name containing the data for volume of water equilibrated with air (mL)
# baro	Column name containing the data for barometric pressure at the time of equilibration (kPa) 
# waterTemp	Column name containing the data for temperature of the waterbody when sampled (celsius)
# headspaceTemp	Column name containing the data for temperature of the water sample during the headspace equilibration (celsius) 
# eqCO2	Column name containing the data for concentration of carbon dioxide in the equilibrated gas (ppmv) 
# sourceCO2	Column name containing the data for concentration of carbon dioxide in headspace source gas (ppmv)
# eqCH4	Column name containing the data for concentration of methane in the equilibrated gas (ppmv)
# sourceCH4	Column name containing the data for concentration methane in headspace source gas (ppmv) [string]
# eqN2O	Column name containing the data for concentration of nitrous oxide in the equilibrated gas (ppmv)
# sourceN2O	Column name containing the data for concentration of nitrous oxide in headspace source gas (ppmv) [string]

n2o_neon <- neonDissGas::def.calc.sdg.conc(inputFile = all_years_neon_ready) %>%
  mutate(dissolvedCO2 = dissolvedCO2*1000000,
         dissolvedCH4 = dissolvedCH4*1000000,
         dissolvedN2O = dissolvedN2O*1000000)

write.csv(n2o_neon,"/Volumes/gwilkinson/Cascade/Data/GHG Data/2026/scripts/NEON_converted_all_years_N2O.csv",row.names = FALSE)


#################################################
#Plotting
#################################################

lake_to_plot <- "L"
n2o_neon %>% filter(Lake == lake_to_plot,
    !is.na(dissolvedN2O),
    !is.na(DOY),
    !is.na(Depth)) %>%
  ggplot(aes(x = DOY,
    y = dissolvedN2O,
    color = as.factor(Year))) +
  geom_point(size = 2.5, alpha = 0.8) +
  facet_wrap(~Depth) +
  labs(title = paste("Dissolved N2O - Lake", lake_to_plot),
    x = "Day of Year",
    y = expression(Dissolved~N[2]*O~"("*mu*"mol/L)"),
    color = "Year") +
  theme_classic() +
  theme(strip.background = element_rect(fill = "grey90"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom")


lake_to_plot <- "R"
n2o_neon %>%
  filter(Lake == lake_to_plot,
    !is.na(dissolvedN2O),
    !is.na(DOY),
    !is.na(Depth)) %>%
  ggplot(aes(x = DOY,
             y = dissolvedN2O,
             color = as.factor(Year))) +
  geom_point(size = 2.5, alpha = 0.8) +
  facet_wrap(~Depth) +
  labs(title = paste("Dissolved N2O - Lake", lake_to_plot),
       x = "Day of Year",
       y = expression(Dissolved~N[2]*O~"("*mu*"mol/L)"),
       color = "Year") +
  theme_classic() +
  theme(strip.background = element_rect(fill = "grey90"),
        strip.text = element_text(face = "bold"),
        legend.position = "bottom")


lake_to_plot <- "T"
n2o_neon %>%
  filter(Lake == lake_to_plot,
    !is.na(dissolvedN2O),
    !is.na(DOY),
    !is.na(Depth)) %>%
  ggplot(aes(x = DOY,
             y = dissolvedN2O,
             color = as.factor(Year))) +
  geom_point(size = 2.5, alpha = 0.8) +
  facet_wrap(~Depth) +
  labs(title = paste("Dissolved N2O - Lake", lake_to_plot),
       x = "Day of Year",
       y = expression(Dissolved~N[2]*O~"("*mu*"mol/L)"),
       color = "Year") +
  theme_classic() +
  theme(strip.background = element_rect(fill = "grey90"),
        strip.text = element_text(face = "bold"),
        legend.position = "bottom")

