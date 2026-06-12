#### HEADER ####
## Author: Ashley Marranzino
## Started on: 20260121
## Purpose: Cleaning and analyzing water column video annotation data for the ASPIRE Campaign synthesis


#### SET WORKING DIRECTORY AND LOAD PACKAGES ####

#clean working environment
rm(list = ls())

#set working directory
dir <- "C:/Users/Ashley.Marranzino/Documents/ASPIRE Water Column Synthesis" 
setwd(dir)
getwd()

#load packages if needed
if(!require('tidyverse'))install.packages('tidyverse'); library('tidyverse')
#if(!require('stringr'))install.packages('stringr'); library ('stringr') #this should be turned on as a part of tidyverse. Delete if don't need it later in the code explicityly
if(!require('readr'))install.packages('readr'); library('readr')

#### READ IN DATA ####

annotations <- read.csv(paste0(dir,"/SeaTubeAnnotations_ASPIREMidwater_2025212026.csv"), na.strings = "", header = TRUE)
head(annotations)
str(annotations)

#### CLEAN DATAFRAME ####
annotations_clean <- annotations %>% 
  #remove unnecessary columns in the dataframe
  select(-c(Dive.ID, Annotation.Source, Resource.Type.ID, Resource.ID, Total.Reviews, Percent.Positive.Reviews, 
            TEMPPROBEDEEPDISCOVERERROV_23974_Temperature, TEMPPROBEDEEPDISCOVERERROV_23974_Temperature, TEMPPROBEDEEPDISCOVERERROV_23974_Temperature.Time, 
            DEEPDISCOVERERNAV01_23975_Pitch,DEEPDISCOVERERNAV01_23975_Pitch.Time, DEEPDISCOVERERNAV01_23975_Roll,
            DEEPDISCOVERERNAV01_23975_Roll.Time : SBECTD9PLUSDEEPDISCOVERER_23978_Oxidation.Reduction.Potential.Time, 
            SBECTD9PLUSDEEPDISCOVERER_23978_Turbidity, SBECTD9PLUSDEEPDISCOVERER_23978_Turbidity.Time,Natio: Unclassified,
            End.Date, Modifier.Email, DEEPDISCOVERERNAV01_23975_Latitude.Time, DEEPDISCOVERERNAV01_23975_Longitude.Time, 
            SBECTD9PLUSDEEPDISCOVERER_23978_Depth.Time, SBECTD9PLUSDEEPDISCOVERER_23978_Oxygen.Concentration.Time, SBECTD9PLUSDEEPDISCOVERER_23978_Temperature.Time,
            SBECTD9PLUSDEEPDISCOVERER_23978_Practical.Salinity.Time, Common.OBIS.Count, Common.OBIS.Test.Date, Common.Azimuth, Common.Slope,
            OER.Education.Type.of.Content, Cordell.Bank.NMS.Color)) |> 
  #reformat columns
  mutate (Cruise.ID = str_remove(Dive.Name, "_.*"))|> #add in cruise ID column here since there are mulitple expeditions - cruise ID is the first part of Dive.Name before the first underscore
  mutate (Cruise.ID = as.factor(str_remove(Cruise.ID, "-.*"))) |>  #now remove any other strings for data that is not in the standard format (e.g., EX1811) and turn the Cruise.ID into a factor
  mutate (Dive.Name = str_replace(Dive.Name, "-", "_")) |> #remove the "-" with "_" for any expeditions with incorrecto formatting
  mutate (Dive.Name = str_remove (Dive.Name, " .*")) |>  #remove any text after the dive name
  mutate (Dive.Name = as.factor (str_to_upper(Dive.Name))) |>  #make sure all text is upper case and turn field into a factor for later analyses
  mutate (Start.Date = as_datetime(Start.Date, tz = "UTC")) |>  #change date columns into date format using Lubridate package
  #rename columns to be more informative
  rename(dive_id = Dive.Name, expedition = Cruise.ID, date_time = Start.Date, review_status = To.Be.Reviewed,
         comment = Comment, latitude_decimaldegrees = DEEPDISCOVERERNAV01_23975_Latitude, longitude_decimaldegrees = DEEPDISCOVERERNAV01_23975_Longitude,
         oxygen_mgL = SBECTD9PLUSDEEPDISCOVERER_23978_Oxygen.Concentration, temp_degC = SBECTD9PLUSDEEPDISCOVERER_23978_Temperature, 
         depth_m = SBECTD9PLUSDEEPDISCOVERER_23978_Depth, salinity_psu = SBECTD9PLUSDEEPDISCOVERER_23978_Practical.Salinity, taxonomy = Taxonomy,
         taxon = Taxon, taxon_rank = Taxonomic.Rank, aphiaID = Aphia.ID, life_science_identifier = Life.Science.Identifier, common_names = Taxon.Common.Names,
         taxon_path = Taxon.Path) |> 
  #consolidate count data into a single column. In theory, only one value should be populated at a time so adding should be an easy way to combine, but need to verify this does not give us incorrect values
  mutate (count = case_when (!is.na(NOAA.Biology.Individual.Count) ~ as.integer(NOAA.Biology.Individual.Count),
                             !is.na(Common.Count) ~ as.integer(Common.Count),
                             !is.na(ONC.DS.Individual.Count) ~ as.integer(ONC.DS.Individual.Count))) |> 
  #make sure to include count value of 1 for all identified organisms
  mutate(count = if_else (Superdomain == "Biota" & is.na(count), 1, count))   #if an annotations is identified as any level of organism, it will have the Superdomain of "Biota"

#check the structure of the new dataframe
str(annotations_clean)


#check to see the values in count 
count_check <- annotations_clean |> 
  filter(count >= 1)
nrow(count_check)

#QA/QC dataset to make sure the count columns are okay for above mutations: compare count column to the other columns to make sure data is the same
count_same <- annotations_clean |> 
  select(c(Annotation.ID, count, NOAA.Biology.Individual.Count, Common.Count, ONC.DS.Individual.Count)) |> 
  mutate(Common.Count = as.integer(Common.Count)) |> 
  mutate(count_same = case_when (is.na(NOAA.Biology.Individual.Count) & is.na(Common.Count) & is.na (ONC.DS.Individual.Count) ~ NA,
                                 !is.na(NOAA.Biology.Individual.Count) & is.na(Common.Count) & is.na (ONC.DS.Individual.Count) ~ 1, #if there is only one column with NA, assign a 1
                                 is.na(NOAA.Biology.Individual.Count) & !is.na(Common.Count) & is.na (ONC.DS.Individual.Count) ~ 1, 
                                 is.na(NOAA.Biology.Individual.Count) & is.na(Common.Count) & !is.na (ONC.DS.Individual.Count) ~ 1,
                                 !is.na(NOAA.Biology.Individual.Count) & !is.na(Common.Count | ONC.DS.Individual.Count) ~ 2,
                                 !is.na(Common.Count) & !is.na(NOAA.Biology.Individual.Count | ONC.DS.Individual.Count) ~ 2,
                                 !is.na(ONC.DS.Individual.Count) & !is.na(NOAA.Biology.Individual.Count | Common.Count ) ~ 2)) |>   
  
  filter(count_same == 2)
nrow(count_same) #verify that the number of times there are no instances with values in multiple count columns

#PULL TRANSECT START AND END TIMES ####

#create a dataframe with transect start times
transect_start <- annotations_clean |> 
  filter(str_detect(comment, regex("start transect", ignore_case = T))) |> 
  select(dive_id, expedition, date_time, depth_m, latitude_decimaldegrees, longitude_decimaldegrees, comment) |> 
  mutate(transect_depth = parse_number(comment)) |> #parse out the depth based on the comment field
  mutate(transect_id = paste0(dive_id, "_", transect_depth, "m")) |>   #create a transect ID
  rename(transect_start = date_time, start_depth = depth_m, start_lat = latitude_decimaldegrees,   #rename columns so the join is cleaner
         start_long = longitude_decimaldegrees)

#create a dataframe with transect end times
transect_end <- annotations_clean |> 
  filter(str_detect(comment, regex("end transect", ignore_case = T))) |> 
  select(dive_id, expedition, date_time, depth_m, latitude_decimaldegrees, longitude_decimaldegrees, comment) |> 
  mutate(transect_depth = parse_number(comment)) |>  #parse out the depth based on the comment field
  mutate(transect_id = paste0(dive_id, "_", transect_depth, "m")) |>   #create a transect ID 
  rename(transect_end = date_time, end_depth = depth_m, end_lat = latitude_decimaldegrees,   #rename columns so the join is cleaner
         end_long = longitude_decimaldegrees) |> 
  mutate( transect_id = str_replace(string = transect_id, pattern = "EX2107_DIVE03_1005m", replacement = "EX2107_DIVE03_1010m")) #fix the transect 
#check to see if they have the same number of entries and if you have the correct number of transects for each dive

transect_start_check <- transect_start |> 
  group_by(dive_id) |> 
  summarize(n_transect_start = n()) |> 
  ungroup()

transect_end_check <- transect_end |> 
  group_by(dive_id) |> 
  summarize(n_transect_end = n()) |> 
  ungroup()

transect_check <- transect_start_check |> 
  full_join(transect_end_check) |>  #combine the start and end dataframes 
  mutate( same = (n_transect_start==n_transect_end)) |> 
  filter(same == FALSE)

transect_check
nrow(transect_check) #should equal 0 otherwise need to use the next few lines to check what is wrong and fix any issues in start/end times

#check the comments for any dives that don't align
test <- transect_end |> 
  filter(dive_id == "EX2206_DIVE03")
#remove any data rows that are incorrect
transect_end <- transect_end |> 
  filter(str_detect(comment, "m"))


#combine the start and end times into a single dataframe based on the transect id
transect_times <- transect_start |> 
  select(-c("dive_id", "expedition", "transect_depth", "comment")) |> #remove duplicated columns now for a cleaner join
  full_join(transect_end, by = join_by("transect_id")) |> 
  relocate(expedition, .before = dive_id) |> 
  relocate(transect_id, .after = dive_id) |> 
  relocate(transect_start:start_long, .after = transect_id) 

 transect_times
 
 
 # #check to make sure all of the transects have start and end times. If there were errors in the depths, IDs may need to be modified to match transects together
 # transect_end <- transect_end |> 
 #   mutate( transect_id = str_replace(string = transect_id, pattern = "EX2107_DIVE03_1005m", replacement = "EX2107_DIVE03_1010m"))
#if any changes were made, rerun the join to recreate the transect_times dataframe

 #Export the transect times as a .csv to use in the future
 
 write.csv(transect_times,"ASPIRE_Midwater_TransectTimes.csv", row.names = FALSE)
 
 #### PULL OUT ONLY THE ANNOATIONS THAT HAPPEN ON A TRANSECT ####
 
 transect_annotations <- annotations_clean |> 
   cross_join(transect_times) |>   #use cross join to join every instance of the transect_times dataframe to every instance of the annotations_clean dataframe
   mutate(on_transect = if_else(date_time >= transect_start & date_time <= transect_end, TRUE, FALSE)) |> #create a new column to calculate if the annotation time falls between any of the start and end times for transects
   filter(on_transect == TRUE) |>  #keep only annotations that fall during a transect
   select(-ends_with(".y")) |>  #remove any redundant columns created during the join
   select(-on_transect) |> 
   rename(dive_id = dive_id.x, comment = comment.x, expedition = expedition.x) #rename the redundant rows to remove the ".x" suffix
 head (transect_annotations)

 #export transect annotations as their own file to use for future analyses
 
 write.csv(transect_annotations, "ASPIRE_Midwater_Annotations_OnTransect.csv", row.names = FALSE)
 