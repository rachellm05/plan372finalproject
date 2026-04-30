library(tidyverse)
library(dplyr)
walkability_index <- read_csv("~/Downloads/EPA_SmartLocationDatabase_V3_Jan_2021_Final.csv")
nc_walkability_index <- walkability_index %>% 
  filter(endsWith(CSA_Name, "NC")) %>% 
  filter_out(str_detect(CSA_Name, "VA-")) %>% 
  filter_out(str_detect(CSA_Name, "SC-"))
#Importing datset and filtering it to just NC
nc_transportation_info <- read_csv("~/Downloads/nc-transportation-info.csv")
nc_census_info <- read_csv("~/Downloads/census-transportation-linc.csv") %>% 
  filter(str_detect(`Area Type`, "County"))
#Filtering in other datasets, and limiting area type of 2nd to counties for consistency

nc_walkability_index <- nc_walkability_index %>% 
  select(CSA_Name, CBSA_Name, NatWalkInd)
#Selecting relevant columns

nc_means <- nc_walkability_index %>% 
  group_by(CBSA_Name) %>% 
  summarise(avg_walk_ind = mean(NatWalkInd))
#Getting average score for each city/city grouping

cumberland_info <- nc_transportation_info %>% 
  filter(str_detect(`Area Name`, "Cumberland"))
fayetteville_index <- nc_walkability_index %>% 
  filter(str_detect(CBSA_Name, "Fayetteville"))
#Filtering data specific to cumberland county and fayetteville (within cumberland)

raleigh_cary_info <- nc_transportation_info %>% 
  filter(str_detect(`Area Name`, "Wake"))
raleigh_cary_index <- nc_walkability_index %>% 
  filter(str_detect(CBSA_Name, "Raleigh-Cary"))
#Filtering info to wake county/the raleigh-cary area

cumberland_info <- cumberland_info %>% 
  mutate(percapita = (Value / 338000))
raleigh_cary_info <- raleigh_cary_info %>% 
  mutate(percapita = (Value /1129000))
#Transforming basic speeding accident numbers into being per capita

cumberland_specific_info <- cumberland_info %>% 
  filter(str_detect(Variable, "Accidents Caused by Exceeding Legal Speed"))
raleigh_cary_specific_info <- raleigh_cary_info %>% 
  filter(str_detect(Variable, "Accidents Caused by Exceeding Legal Speed"))
# Limiting data/variable to speeding accidents

ggplot(data = cumberland_specific_info, mapping = aes(x = Year, y = percapita, color = "blue"))+
  geom_line()+
  geom_line(data = raleigh_cary_specific_info,aes(x = Year, y=percapita, color = 'red'))+
  scale_color_manual(labels = c("Cumberland County", "Wake County"), values = c("red", "blue"))+
  labs(title = "Accidents Caused by Exceeding Legal Speed", color = "County")
#Plotting the change over time via line plot

wake_census_info <- nc_census_info %>% 
  filter(str_detect(`Area Name`, "Wake County"))
cumberland_census_info <- nc_census_info %>% 
  filter(str_detect(`Area Name`, "Cumberland County"))
#Limiting info from the census to wake and cumberland counties

wake_commute <- wake_census_info %>% 
  filter(str_detect(Variable, "Mean Travel Time to Work"))
cumberland_commute <- cumberland_census_info %>% 
  filter(str_detect(Variable, "Mean Travel Time to Work"))
#Filtering to focus on mean commutes

ggplot(data = cumberland_commute, mapping = aes(x = Year, y = Value, color = 'blue'))+
  geom_line()+
  geom_line(data = wake_commute, aes(x = Year, y = Value, color = 'red'))+
  scale_color_manual(labels = c("Cumberland County", "Wake County"), values = c("red", "blue"))+
  labs(title = "Mean Commute Time", y = "Minutes", color = "County")
#Graphing mean commutes

cumberland_no_vehicle <- cumberland_census_info %>% 
  filter(str_detect(Variable, "Occupied Units with No Vehicles Available"))
wake_no_vehicle <- wake_census_info %>% 
  filter(str_detect(Variable, "Occupied Units with No Vehicles Available"))

cumberland_one_vehicle <- cumberland_census_info %>% 
  filter(str_detect(Variable, "Occupied Units with One Vehicle Available"))
wake_one_vehicle <- wake_census_info %>% 
  filter(str_detect(Variable, "Occupied Units with One Vehicle Available"))

cumberland_two_vehicle <- cumberland_census_info %>% 
  filter(str_detect(Variable, "Occupied Units with Two Vehicles Available"))
wake_two_vehicle <- wake_census_info %>% 
  filter(str_detect(Variable, "Occupied Units with Two Vehicles Available"))
#Filtering for vehicle availability in households, ultimately decided to stick to using the households with no vehicles

cumberland_vehicle <- cumberland_census_info %>% 
  filter(str_starts(Variable, "Occupied Units"))
 
ggplot(data = cumberland_no_vehicle, mapping = aes(x = Year, y = Value, color = "blue"))+
  geom_line()+
  geom_line(data = wake_no_vehicle, aes(x = Year, y = Value, color = 'red'))+
  scale_color_manual(labels = c("Cumberland County", "Wake County"), values = c("red", "blue"))+
  labs(title = "Households with No Vehicles", y = "Households", color = "County")
