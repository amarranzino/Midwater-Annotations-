# ASPIRE_Annotations_PlotsandAnalyses.R ####
## Author: Ashley Marranzino
## Started on: 20260123
## Purpose: Conducting data analysis and visualization of annotation data that has been exported from SeaTube and cleaned using the ASPIRE_Annotations_cleaning.R file

# NOTE: This code works with a .csv file of annotations that have already been formatted.
#      refer to the ASPIRE_Annotations_cleaning.R file to ensure data have been formatted appropriately


## SET WORKING DIRECTORY AND LOAD PACKAGES ####

# clean working environment
rm(list = ls())

# set working directory
dir <- "C:/Users/Ashley.Marranzino/Documents/ASPIRE Water Column Synthesis"
setwd(dir)
getwd()

# load packages if needed
if (!require("tidyverse")) install.packages("tidyverse")
library("tidyverse")
if (!require("vegan")) install.packages("vegan")
library("vegan")
if (!require("rstatix")) install.packages("rstatix")
library("rstatix")
if (!require("rnaturalearthdata")) install.packages("rnaturalearthdata")
library("rnaturalearthdata")


## FUNCTIONS ####
### plot_numeric_histograms ####
#' Plot histograms for all numeric columns
#'
#' @param df Data frame to plot
#' @param output_dir Output directory path (will be created if needed)
#'
plot_numeric_histograms <- function(df, output_dir) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  df_name <- deparse(substitute(df))

  numeric_cols <- df |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    names()

  purrr::walk(numeric_cols, \(col_name) {
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data[[col_name]])) +
      ggplot2::geom_histogram(bins = 30) +
      ggplot2::labs(
        title = paste("Histogram of", col_name),
        x = col_name,
        y = "Frequency"
      ) +
      ggplot2::theme_bw()

    ggplot2::ggsave(
      filename = file.path(output_dir, paste0(df_name, "_", col_name, "_histogram.png")),
      plot = p,
      width = 6,
      height = 4
    )
  })
}

### plot_character_barplots ####
#' Plot bar plots for all character columns
#'
#' @param df Data frame to plot
#' @param output_dir Output directory path (will be created if needed)
#'
plot_character_barplots <- function(df, output_dir) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  df_name <- deparse(substitute(df))

  char_cols <- df |>
    dplyr::select(tidyselect::where(is.character)) |>
    names()

  purrr::walk(char_cols, \(col_name) {
    p <- ggplot2::ggplot(
      df,
      ggplot2::aes(x = forcats::fct_infreq(.data[[col_name]]))
    ) +
      ggplot2::geom_bar() +
      ggplot2::labs(
        title = paste("Bar plot of", col_name),
        x = col_name,
        y = "Count"
      ) +
      ggplot2::theme_bw() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))

    ggplot2::ggsave(
      filename = file.path(output_dir, paste0(df_name, "_", col_name, "_barplot.png")),
      plot = p,
      width = 8,
      height = 5
    )
  })
}

## READ IN DATA ####

### Read in annotation data ####
#### read in dataframe exported from ASPIRE_Annotations_cleaning.R file #####
transect_annotations <- read.csv(paste0(dir, "/01_clean-data", "/ASPIRE_Midwater_Annotations_OnTransect.csv"), header = TRUE)

str(transect_annotations)

#### clean transect data ####
transect_annotations <- transect_annotations |> # reformat columns to be in proper format for further analyses
  mutate(
    dive_id = as.factor(dive_id),
    date_time = as_datetime(date_time),
    transect_start = as_datetime(transect_start),
    transect_end = as_datetime(transect_end),
    transect_depth = as.factor(transect_depth),
    taxonomy = as.factor(taxonomy)
  )

#### Read in dive location data ####
dive_coord <- read.csv(paste0(dir, "/00_raw-data/Aspire_MidwaterDiveCoordinates.csv.csv"), header = TRUE)

## CLEAN ANNOTATION DATAFRAME ####
levels(transect_annotations$taxonomy) # check if non-WoRMS taxonomies need to be captured

#' Next need to separate the video annotations that contain information about species identified and get rid of any additional annotations
annotations_bio <- transect_annotations |> # create a new dataframe to hold the organism annotations
  filter(taxonomy == "WoRMS") |> # filter to only keep organisms that conform to the WoRMS taxonomy - this eliminates engineering, education, and other irrelevant annotations from the dataset
  droplevels() |> # drop the unused levels from factors that have no data within the factor level
  # get rid of columns in the dataframe that are no longer necessary
  select(-c(
    Cruise.Name, Modified.Date, Creator.First.Name, Creator.Last.Name, Creator.Email, review_status,
    NOAA.Biology.Individual.Count, Common.Comment, ONC.DS.Individual.Count, Common.Action, Common.ID, Common.Description,
    Modifier.First.Name, Modifier.Last.Name, Common.Count, NOAA.Biology.Condition, Common.Life.Stage
  )) |>
  # Create a new field called "taxa_group" to categorize annotations into biologically-relevant groups. These are not all at the same taxonomic level so cannot just filter a single column. Instead manually apply taxonomic classifications of interest based on criteria below
  mutate(taxa_group = case_when(
    Class %in% c("Actinopterygii", "Actinopteri") ~ "Actinopterygii",
    Subphylum == "Crustacea" ~ "Crustacea",
    Phylum == "Chaetognatha" ~ "Chaetognatha",
    Phylum == "Ctenophora" ~ "Ctenophora",
    Infrakingdom == "Rhizaria" ~ "Rhizaria",
    Class %in% c("Appendicularia", "Larvacea") ~ "Appendicularia",
    Phylum == "Chordata" & !Class %in% c("Appendicularia", "Actinopterygii") & Subphylum != "Vertebrata" ~ "Other Tunicata",
    Order == "Siphonophorae" ~ "Siphonophorae",
    Phylum == "Cnidaria" & !Order %in% "Siphonophorae" ~ "Other Cnidaria",
    Class == "Cephalopoda" ~ "Cephalapoda",
    Phylum == "Annelida" ~ "Annelida",
    taxon_path %in% c("Biota", "Biota / Animalia") ~ "Unidentified organism",
    Class == "Holothuroidea" ~ "Holothuroidea",
    Class == "Elasmobranchii" ~ "Elasmobranchii"
  )) |>
  # if an annotation does not fit into the above classification scheme, label it as "Other"
  mutate(taxa_group = replace_na(taxa_group, "Other")) |>
  filter(!Annotation.ID == "7714690") |> # after doing QA/QC - need to delete this annotation, which is incorrect
  # Add in columns for the minimum and maximum depths associated with DSL for each dive so transects can be categorized as above, below, or within DSL for analyses later
  mutate(
    dsl_min_m = 400,
    dsl_max_m = case_when(
      dive_id == "EX1811_DIVE10" ~ 650,
      dive_id == "EX1811_DIVE17" ~ 600,
      dive_id == "EX1903L2_DIVE02" ~ 580,
      TRUE ~ 650
    )
  ) |>
  # Determine if each annotation is above, within, or below the DSL depth and categorize it accordingly
  mutate(transect_depth = as.integer(as.character(transect_depth))) |> # have to turn transect depth back into an integer to have it calculate the DSL categories
  mutate(dsl_category = case_when(
    transect_depth <= dsl_min_m ~ "above",
    transect_depth > dsl_max_m ~ "below",
    transect_depth > dsl_min_m & transect_depth < dsl_max_m ~ "within"
  )) |>
  mutate(dsl_category = as.factor(dsl_category)) |> # turn dsl_category into a factor
  mutate(dsl_category = fct_relevel(dsl_category, "above", "within", "below")) # reorganize the factor levels so plots show data in desired order
# remove the transect from EX1903L2_DIVE14 from the dataframe because it has anomoulously high level of annotations and there is only 1 transect so cannot determine if that is reflective of data for the area or not
# filter(!dive_id == "EX1903L2_DIVE14") |>
# droplevels()


# check the structure of the cleaned dataframe to make sure it looks correct
str(annotations_bio)


## NOTE: verify that the transect depths are pulling correctly. May need to make sure that the DSL depths are not on the cusp of transects otherwise the transect will pull the wrong dsl category

# test <- annotations_bio |>
#   select( c(dsl_category, transect_depth, transect_id, depth_m)) |>
#   #filter(dsl_category == "within") |>
#   filter(is.na(dsl_category)) |>
#   unique()

# check which annotations have not been captured with this grouping
test <- annotations_bio |>
  # filter(taxa_group == "Elasmobranchii") |>
  # filter(Class == "Actinopterygii") |>
  filter(is.na(taxa_group)) |>
  select(c(taxa_group, dive_id, Annotation.ID, taxon_path, Kingdom:Species)) |>
  unique()

### make QA/QC plots ####

output <- paste0(dir, "/02_plots")

plot_character_barplots(df = annotations_bio, output_dir = paste0(output, "/02.01_explore-clean/barplots"))
plot_numeric_histograms(df = annotations_bio, output_dir = paste0(output, "/02.01_explore-clean/histograms"))

## CREATE LISTS OF TAXA OBSERVED ####

# Create a table of all of the unique taxa observed overall
taxa_list <- annotations_bio |>
  select(taxa_group, taxon, taxon_path, Kingdom:Species) |>
  unique()

# Create a table of the species and if they were seen on a specific dive
taxa_list_by_dive <- annotations_bio |>
  select(dive_id, taxa_group, taxon, taxon_path, Kingdom:Species) |>
  unique() |>
  mutate(present = TRUE) |>
  pivot_wider(names_from = dive_id, values_from = present, values_fill = FALSE)


## MAKE SUMMARY DATAFRAMES ####


### Dive Summary ####
#' make a dataframe summarizing the location and number of transects for each dive
dive_stats <- annotations_bio |>
  group_by(dive_id) |>
  summarize(transects = as.character(list(unique(transect_depth)))) |>
  full_join(dive_coord, by = join_by(dive_id == Dive))

### Number of annotations per transect ####
#' make a dataframe summarizing the number of annotations for each transect
transect_stats <- annotations_bio |>
  group_by(transect_id, dive_id, expedition, transect_start, transect_end, transect_depth, dsl_category) |>
  summarize(
    annotations = sum(count, na.rm = TRUE),
    avg_salinity = mean(salinity_psu, na.rm = TRUE),
    avg_o2 = mean(oxygen_mgL, na.rm = TRUE),
    avg_temp = mean(temp_degC, na.rm = TRUE),
    avg_lat = mean(latitude_decimaldegrees, na.rm = TRUE),
    avg_long = mean(longitude_decimaldegrees, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(transect_duration_min = as.numeric(transect_end - transect_start)) |> # calculate the time on transect
  mutate(annotations_per_min = annotations / transect_duration_min) # calculate the number of annotations per minute

#' make a dataframe summarizing the average number of annotations per DSL depth category
dsl_stats <- transect_stats |>
  # group_by(dsl_category, dive_id) |>
  group_by(dsl_category) |>
  summarize(
    average_annotations_per_min = mean(annotations_per_min, na.rm = TRUE),
    min_annotations_per_min = min(annotations_per_min, na.rm = TRUE),
    max_annotations_per_min = max(annotations_per_min, na.rm = TRUE),
    sd_annotations_per_min = sd(annotations_per_min, na.rm = TRUE), .groups = "drop"
  )

### Taxonomic summaries ####
#' make a dataframe summarizing number of annotations for each transect broken down by taxa
transect_taxa_stats <- annotations_bio |>
  group_by(transect_id, dive_id, expedition, transect_start, transect_end, transect_depth, taxa_group, dsl_category) |>
  summarize(annotations = sum(count, na.rm = TRUE), .groups = "drop") |>
  mutate(transect_duration_min = as.numeric(transect_end - transect_start)) |> # calculate the time on transect
  mutate(annotations_per_min = annotations / transect_duration_min) # calculate the number of annotations per minute

#' #' Since EX1903L2_DIVE14 has an anomolously high number of annotations and only a single transect represented, may want to rule it out of the analyses
#' transect_stats_noEX1903L2_DIVE14 <- transect_stats |>
#'   filter(!dive_id == "EX1903L2_DIVE14")


#' make a dataframe summarizing frequency of taxonomic IDs to a specific taxonomic level
#' to help determine what level is most meaningful for biodiversity analyses
#'
taxa_ids <- annotations_bio |>
  group_by(taxon_rank) |>
  summarize(count = sum(count)) |>
  mutate(taxon_rank = as.factor(taxon_rank)) |>
  mutate(taxon_rank = fct_relevel(
    taxon_rank, "Superdomain", "Kingdom", "Infrakingdom", "Phylum",
    "Subphylum", "Class", "Subclass", "Infraclass", "Superorder", "Order",
    "Suborder", "Infraorder", "Family", "Subfamily", "Genus", "Species"
  ))
ggplot(taxa_ids) +
  geom_col(aes(x = taxon_rank, y = count))

#' will need to analyze at Subphylum level at a minimum in order to capture "Crustacea".
#' but for species diversity, may be best to analyze at the order or family level

unique_taxa <- annotations_bio |>
  group_by(taxon_rank) |>
  summarize(n_species = length(unlist(unique(taxon)))) |>
  mutate(taxon_rank = as.factor(taxon_rank)) |>
  mutate(taxon_rank = fct_relevel(
    taxon_rank, "Superdomain", "Kingdom", "Infrakingdom", "Phylum",
    "Subphylum", "Class", "Subclass", "Infraclass", "Superorder", "Order",
    "Suborder", "Infraorder", "Family", "Subfamily", "Genus", "Species"
  ))
ggplot(unique_taxa) +
  geom_col(aes(x = taxon_rank, y = n_species)) +
  labs(x = "Taxon Rank", y = "# Distinct Taxa")


### Taxonomic Composition ####

#' make a summary dataframe to use for taxonomic composition overall
#' decide if you want to include or exclude EX1903L2_DIVE14 data
#'
taxa_summary <- annotations_bio |>
  group_by(transect_id, dive_id, expedition, transect_start, transect_end, transect_depth, dsl_category, taxa_group) |>
  summarize(annotations = sum(count, na.rm = TRUE), .groups = "drop") |>
  mutate(transect_duration_min = as.numeric(transect_end - transect_start)) |> # calculate the time on transect
  mutate(annotations_per_min = annotations / transect_duration_min) |> # calculate the number of annotations per minute
  # simplify the output to only analyze the most abundant groups
  mutate(taxa_group = case_when(
    taxa_group %in% c("Annelida", "Holothuroidea", "Other Tunicata", "Unidentified organism", "Cephalapoda") ~ "Other",
    taxa_group %in% c("Elasmobranchii", "Actinopterygii") ~ "Fish",
    TRUE ~ taxa_group
  )) |>
  # filter out data from EX1903L2_DIVE14 if desired for analyses
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = as.factor(taxa_group)) |>
  mutate(taxa_group = fct_relevel(taxa_group, "Fish", "Crustacea", "Chaetognatha", "Ctenophora", "Siphonophorae", "Other Cnidaria", "Appendicularia", "Rhizaria", "Other"))

#' make a summary of the taxonomic composition grouped by DSL category
taxa_summary_dsl <- taxa_summary |>
  group_by(dsl_category, taxa_group, dive_id, transect_depth) |>
  summarize(
    average_annotations_per_min = mean(annotations_per_min, na.rm = TRUE),
    min_annotations_per_min = min(annotations_per_min, na.rm = TRUE),
    max_annotations_per_min = max(annotations_per_min, na.rm = TRUE),
    sd_annotations_per_min = sd(annotations_per_min, na.rm = TRUE), .groups = "drop"
  ) |>
  # filter out data from EX1903L2_DIVE14 if desired for analyses
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = as.factor(taxa_group)) |>
  mutate(taxa_group = fct_relevel(taxa_group, "Fish", "Crustacea", "Chaetognatha", "Ctenophora", "Siphonophorae", "Other Cnidaria", "Appendicularia", "Rhizaria", "Other"))

#' make a dataframe to plot taxonomic composition for dsl bins
#' need to aggregate the data or ggplot is ugly

taxa_plot <- taxa_summary |>
  mutate(taxa_group = case_when(
    taxa_group == "Rhizaria" ~ "Other",
    TRUE ~ taxa_group
  )) |>
  droplevels() |>
  group_by(dsl_category, taxa_group) |>
  summarize(
    annotations_per_min = sum(annotations_per_min, na.rm = TRUE),
    avg_annotations_per_min = mean(annotations_per_min, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(taxa_group = fct_relevel(
    taxa_group, "Fish", "Crustacea", "Chaetognatha", "Ctenophora",
    "Siphonophorae", "Other Cnidaria", "Appendicularia", "Other"
  ))


### Calculate Diversity Metrix ####

#### Shannon Index (H') ####
#' calculate the shannon index for each transect at the Phylum level
#' it may be worth calculating at other levels to see how it changes too....
#'
Shannon.phylum <- annotations_bio |>
  group_by(transect_id, Phylum) |>
  # group_by(transect_id, Phylum) |>
  summarize(count = sum(count, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(
    names_from = Phylum,
    values_from = count,
    values_fill = 0
  ) |>
  mutate(shannon_phylum = diversity(pick(where(is.numeric)), index = "shannon")) |>
  select(c(transect_id, shannon_phylum))

Shannon.genus <- annotations_bio |>
  group_by(transect_id, Genus) |>
  summarize(count = sum(count, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(
    names_from = Genus,
    values_from = count,
    values_fill = 0
  ) |>
  mutate(shannon_genus = diversity(pick(where(is.numeric)), index = "shannon")) |>
  select(c(transect_id, shannon_genus))

Shannon.class <- annotations_bio |>
  group_by(transect_id, Class) |>
  summarize(count = sum(count, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(
    names_from = Class,
    values_from = count,
    values_fill = 0
  ) |>
  mutate(shannon_class = diversity(pick(where(is.numeric)), index = "shannon")) |>
  select(c(transect_id, shannon_class))

Shannon.order <- annotations_bio |>
  group_by(transect_id, Order) |>
  summarize(count = sum(count, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(
    names_from = Order,
    values_from = count,
    values_fill = 0
  ) |>
  mutate(shannon_order = diversity(pick(where(is.numeric)), index = "shannon")) |>
  select(c(transect_id, shannon_order))


Shannon <- Shannon.phylum |>
  full_join(Shannon.genus) |>
  full_join(Shannon.class) |>
  full_join(Shannon.order) |>
  left_join(transect_stats) |>
  pivot_longer(
    names_to = "index",
    values_to = "H",
    cols = starts_with("shannon")
  )

#' plot all of the shannon indecies side-by-side to see if there is a difference
ggplot(Shannon) +
  # geom_boxplot(aes(x= dsl_category, y = H, fill = index))
  geom_point(aes(x = transect_id, y = H, color = index))

#' the shannon indeces are different when analyzed at differnt levels, but show a generally similar trend
#' since Phylum is the most inclusive of the majority of data analyzed, use the shannon index at the phylum level moving forward


#### Species Ricchness ####
#' Calculate the species richness based on the number of destinct identification

speciesnumber <- annotations_bio %>%
  # using dplyr package, group the annotations by transect.
  group_by(dive_id, transect_id, transect_depth, dsl_category) %>% # group by dive_id, transect_depth, and dsl_category keeps those columns in the summary dataframe for future analysis
  # calculate the number of unique taxa identified for each transect
  summarize(spec_richness = n_distinct(taxon, na.rm = TRUE), .groups = "drop") # drop the groups so they don't interfere with future analyses


# combine shannon index and species richness into a single dataframe
diversity <- Shannon.phylum |> # use the shannon index for phylum only
  full_join(speciesnumber, by = NULL) |> # add in the species diversity values
  left_join(transect_stats) |>
  select(-c(transect_start, transect_end)) |>
  mutate(
    species_richness_per_min = spec_richness / transect_duration_min,
    shannon_per_min = shannon_phylum / transect_duration_min
  )

## PLOTS ####
# creat directory for plots
dir.create(dirname(paste0(dir, "/Plots")))

# plot the average number of annotations per minute relative to DSL depth

ggplot(transect_stats, aes(x = dsl_category, y = annotations_per_min)) +
  geom_boxplot(aes(fill = dsl_category)) +
  geom_point(aes(color = dive_id)) +
  theme_classic() +
  ylim(0, 275) # these bounds remove an outlier in the data for EX1903L2_dive14 driven by the over abundance of myctophids

# plot average number of annotations per minute relative to DSL depth for each dive

ggplot(transect_stats, aes(x = dsl_category, y = annotations_per_min)) +
  geom_boxplot(aes(fill = dsl_category)) +
  geom_point() +
  theme_bw() +
  facet_wrap(~dive_id, scales = "free_y")

# may need to eliminate data from EX1903L2_DIVE14 since that has anomolously high annotations and there is only a single transect so cannot compare against data for other depths


ggplot(transect_stats_noEX1903L2_DIVE14, aes(x = dsl_category, y = annotations_per_min)) +
  geom_boxplot(aes(fill = dsl_category)) +
  geom_point(aes(color = dive_id)) +
  theme_classic()
ggplot(transect_stats_noEX1903L2_DIVE14, aes(x = dsl_category, y = annotations_per_min)) +
  geom_boxplot(aes(fill = dsl_category)) +
  geom_point() +
  theme_bw() +
  facet_wrap(~dive_id, scales = "free_y")

# Histogram of number of dives at each depth
ggplot(transect_stats, aes(x = transect_depth)) +
  scale_x_continuous(breaks = seq(0, 2000, by = 200)) +
  # geom_histogram(binwidth = 100, fill = "#1D3D7C", color = "white")+
  geom_histogram(
    binwidth = 100,
    # aes(fill = dsl_category),
    color = "white"
  ) +
  theme_classic() +
  scale_fill_manual(values = c("above" = "#34BFE3", "within" = "#0083BF", "below" = "#1D3D7C")) +
  labs(x = "Depth (m)", y = "Number of Transects")

ggsave(filename = paste0(dir, "/02_plots/TransectDepths_noDSL.png"), dpi = 300, width = 5, height = 3, units = "in")

ggplot(transect_stats, aes(x = dsl_category)) +
  geom_histogram(stat = "count", aes(fill = dsl_category)) +
  theme_classic() +
  scale_fill_manual(values = c("above" = "#34BFE3", "within" = "#0083BF", "below" = "#1D3D7C")) +
  labs(x = "Depth relative to DSL", y = "Number of Transects")

# plot taxonomic composition for dives
ggplot(taxa_summary_dsl, aes(x = dsl_category, y = average_annotations_per_min)) +
  geom_bar(stat = "identity", position = "fill", aes(fill = taxa_group), linewidth = 0.5, color = "black") +
  theme_bw() +
  labs(x = "Depth relative to DSL", y = "Proportion of total number of annotations per minute", fill = "Taxonomic Group") +
  facet_wrap(~dive_id)


test <- transect_stats |>
  filter(expedition %in% c("EX1903L2", "EX1811"))

# plot annotations per minute relative to depth
ggplot(filter(taxa_summary, !dive_id == "EX1903L2_DIVE14"), aes(x = transect_depth, y = annotations_per_min)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(x = "Transect Depth (m)", y = "Number of Annotations per Minute") +
  theme_bw() +
  theme(legend.position = "none")

ggplot(taxa_summary, aes(x = transect_depth, y = annotations_per_min)) +
  geom_point(aes(color = taxa_group)) +
  geom_smooth(method = "lm", aes(color = taxa_group)) +
  labs(x = "Transect Depth (m)", y = "Number of Annotations per Minute") +
  theme_bw() +
  theme(legend.position = "none") +
  facet_wrap(~taxa_group, scales = "free")

ggplot(taxa_summary, aes(x = dsl_category, y = annotations_per_min)) +
  geom_point() +
  geom_boxplot(aes(fill = taxa_group)) +
  labs(x = "Transect Depth (m)", y = "Number of Annotations per Minute") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_brewer(palette = "Dark2") +
  facet_wrap(~taxa_group, scales = "free")

ggplot(taxa_summary, aes(x = dsl_category, y = annotations_per_min)) +
  geom_boxplot(aes(fill = dsl_category)) +
  theme_minimal()
geom_point() +
  theme_bw() +
  labs(x = "Depth relative to DSL", y = "Number of Annotations per Minute") +
  facet_wrap(~taxa_group, scales = "free")


# explore difference between species diversity indices and depth/DSL layers
ggplot(diversity, aes(x = dsl_category, y = shannon_per_min)) +
  geom_boxplot() +
  geom_point() +
  theme_bw() +
  labs(x = "Depth relative to the DSL", y = "Shannon Diversity (H')")

ggplot(diversity, aes(x = transect_depth, y = shannon_per_min)) +
  # geom_boxplot()+
  geom_point() +
  geom_smooth(method = "lm") +
  theme_bw() +
  labs(x = "Depth (m)", y = "Shannon Diversity (H')")

# explore difference between species richness and depth/DSL
ggplot(diversity, aes(x = dsl_category, y = species_richness_per_min)) +
  geom_boxplot() +
  geom_point() +
  theme_bw() +
  labs(x = "Depth relative to the DSL", y = "Number of Species Identified")

ggplot(diversity, aes(x = transect_depth, y = species_richness_per_min)) +
  # geom_boxplot()+
  geom_point() +
  geom_smooth(method = "lm") +
  theme_bw() +
  labs(x = "Depth (m)", y = "Number of Species Identified")

#### Map ####
#' Make a map of dive sites

world <- rnaturalearth::ne_countries(scale = "medium", returnclas = "sf")

dive_coord <- dive_coord |>
  mutate(year = as.factor(str_sub(Date, -4)))

ggplot() +
  geom_sf(data = world, fill = "lightgrey") +
  geom_point(
    data = dive_coord,
    aes(x = Longitude, y = Latitude, color = year),
    # color = "#0083BF",
    alpha = 1,
    size = 4,
    shape = 20
  ) +
  coord_sf(
    xlim = c(
      min(dive_coord$Longitude) - 0.01 * abs(min(dive_coord$Longitude)),
      max(dive_coord$Longitude) + 0.5 * abs(max(dive_coord$Longitude))
    ),
    ylim = c(
      min(dive_coord$Latitude) - 0.01 * abs(min(dive_coord$Latitude)),
      max(dive_coord$Latitude) + 0.05 * abs(max(dive_coord$Latitude))
    )
  ) +
  scale_color_manual(values = c(
    "2022" = "#043B63",
    "2021" = "#0F659A",
    "2019" = "#4799C4",
    "2018" = "#7ECCED"
  )) +
  theme_bw() +
  theme(legend.position = "bottom")

ggsave(filename = paste0(dir, "/02_plots/DiveLocations_year.png"), width = 5, height = 4.75, units = "in", dpi = 300)

#### Diversity by DSL ####

#' plot the shannon index (H') that was calculated at the phylum level
#' bin by DSL depth category
#' use the shannon index divided by the time on transect to standardize the H' to account for variable transect times

ggplot(filter(diversity, !dive_id == "EX1903L2_DIVE14"), aes(x = dsl_category, y = shannon_per_min)) +
  geom_boxplot(aes(fill = dsl_category), color = "black") +
  scale_fill_manual(values = c("above" = "#34BFE3", "within" = "#0083BF", "below" = "#1D3D7C")) +
  geom_point() +
  labs(
    x = element_blank(),
    y = "Shannon Diversity (H') per minute"
  ) +
  theme_bw() +
  theme(
    legend.position = "none",
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  )
ggsave(filename = paste0(dir, "/02_plots/Shannon_per_min_DSL.png"), dpi = 300, width = 4, height = 3, units = "in")

#' plot the number of unique species identified on each transect (speices richness)
#' bin by DSL depth category
#' use the number of species divided by time on transect to standardize and account for variable transect times

ggplot(filter(diversity, !dive_id == "EX1903L2_DIVE14"), aes(x = dsl_category, y = species_richness_per_min)) +
  geom_boxplot(aes(fill = dsl_category), color = "black") +
  scale_fill_manual(values = c("above" = "#34BFE3", "within" = "#0083BF", "below" = "#1D3D7C")) +
  geom_point() +
  labs(
    x = element_blank(),
    y = "Number of species per minute"
  ) +
  theme_bw() +
  theme(
    legend.position = "none",
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  ) +
  ggpubr::stat_compare_means(
    label.y = 2.2
  ) +
  ggpubr::stat_pvalue_manual(
    dunn,
    label = "p.adj.signif",
    size = 7,
    hide.ns = TRUE,
    bracket.size = 0.8
  )
ggsave(filename = paste0(dir, "/02_plots/spRichness_per_min_DSL.png"), dpi = 300, width = 4, height = 3, units = "in")

ggplot(filter(diversity, !dive_id == "EX1903L2_DIVE14"), aes(x = dsl_category, y = annotations_per_min)) +
  geom_boxplot(aes(fill = dsl_category), color = "black") +
  scale_fill_manual(values = c("above" = "#34BFE3", "within" = "#0083BF", "below" = "#1D3D7C")) +
  geom_point() +
  labs(
    x = element_blank(),
    y = "Number of organisms per minute"
  ) +
  theme_bw() +
  theme(
    legend.position = "none",
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  )
ggsave(filename = paste0(dir, "/02_plots/abundance_DSL.png"), dpi = 300, width = 4, height = 3, units = "in")


#' Plot taxonomic composition between dsl levels.
#' Rhizaria has been grouped as "other"
#' Fish includes Actinopterygii and Elasmobranchii

ggplot(taxa_plot, aes(x = dsl_category, y = annotations_per_min)) +
  geom_bar(stat = "identity", position = "fill", aes(fill = taxa_group), linewidth = 0.5, color = "black") +
  theme_bw() +
  scale_fill_brewer(palette = "Dark2") +
  theme_bw() +
  theme(
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    legend.position = "bottom"
  ) +
  labs(
    x = "Depth relative to DSL",
    y = "Proportion of annotations per minute",
    fill = "Taxonomic Group"
  )
# scale_fill_manual(values = c('#2E7386', "#3C9AB2", "#78B7C5", "#E1AF00", "#EBCC2A", "#F5E593","#BC1B00", "#F22300", "#FF8571")

ggsave(filename = paste0(dir, "/02_plots/composition_DSL.png"), dpi = 300, width = 4, height = 3.5, units = "in")


ggplot(filter(taxa_summary, !dive_id == "EX1903L2_DIVE14"), aes(x = transect_depth, y = annotations_per_min)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(x = "Transect Depth (m)", y = "Number of Annotations per Minute") +
  theme_bw() +
  theme(legend.position = "none")

length(unique(annotations_bio$taxon))

sum(transect_stats$transect_duration_min) / 60

## STATISTICS ####

# Determine if there is a significant difference between number of annotations/min for each dive

# test for normality of annotations
plot(transect_stats$annotations_per_min) # to look for outliers.

plot(transect_stats_noEX1903L2_DIVE14$annotations_per_min)

# test normality of annotations_per_min for transect summary (all transects). If p < 0.05, data is non-normal.
(shapiro <- shapiro.test(transect_stats$annotations_per_min)) # encasing your entire code chunk in parentheses will automatically print to consol after completion
# print(shapiro)
# shapiro p-value is 2.2e-16. Data are non-normally distributed

shapiro.test(transect_stats_noEX1903L2_DIVE14$annotations_per_min)
# p-value is 2.037e-14 after removal of EX1903L2_DIVE14 so may be able to leave it in if we want... data still non-normal

# since data is non-normal compare means with a kruskal wallis test
# check for the difference between annotations per minute between dives
# removed EX1903L2_DIVE14 since there is only a single transect on that dive

hist(transect_stats$annotations_per_min)
kruskal <- transect_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  kruskal_test((annotations_per_min ~ dive_id))

(kruskal <- rstatix::kruskal_test(transect_stats, annotations_per_min ~ dive_id))
print(kruskal)
# p-value 0.000112 (sig diff between dives) so need to figure out which are different from other dives
# run a dunn post hoc
dunn <- transect_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  dunn_test(annotations_per_min ~ dive_id) |>
  filter(!p.adj.signif == "ns") # determine which values are significant
print(dunn)
# 1806_Dive15 is sig diff from 1903L2_DIVE02 and 1903L2_DIVE02 is sig dif than 2206_DIVE03

# check if the above/below/within values are sig different from one another
kruskal <- transect_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  # filter( dsl_category == 'above') |>
  # shapiro_test(annotations_per_min)
  kruskal_test(annotations_per_min ~ dsl_category)
print(kruskal)
# No significant difference between annotations per minute for the above (p = 0.443), within (p = 0.465), or below (p = 0.456)
# removing EX1903L2_DIVE14 does not change the p value for above data (p = 0.44 when removed)
# since no sig differences, think we can lump each group together
# data are normal for the above (p = 0.492) and below (p = 3.11) transects but not for within (p = 4.57e-10)
## NOTE : the above values are a poor metric for comparison because there is only a single value per transect - no means to compare!

# Kruskal test comparing the average annotations per minute to each dsl_category is non-significant (p = 0.12)

# check to see if log transforming annotations_per_min normalizes data:
shapiro.test(diversity_scaled$log.annotations_per_min) # yes normal so try an anova

aov <- aov(log.annotations_per_min ~ dsl_category, data = diversity_scaled) |>
  tukey_hsd()
summary(aov)
print(aov)

boxplot(diversity_scaled$log.annotations_per_min ~ diversity_scaled$dsl_category)

# check to see if the diversity indices are normal
shapiro.test(diversity$shannon_index) # p = 0.03074 - data are normal
shapiro.test(diversity$spec_richness) # p = 0.05216 - data are normal (barely)
shapiro.test(diversity$shannon_per_min) # p = 3.4953-07 - data are not normal
shapiro.test(diversity$species_richness_per_min) # p = 0.001862 - data are not normal

# compare shannon-weiner diversity metrics across dsl categories
# ~ SIGNIFICANT DIFFERENCES
anova <- aov(shannon_phylum ~ dsl_category, data = diversity) |> # F=7.843, p = 0.000967  *DATA SIGNIFICANT
  tukey_hsd()
print(anova)

# sig difference between H' above and within DSL (p = 0.000605 ***), and above and below (p = 0.0395 *),
# but no sig difference betwen H' within and below the DSL (p = 0.317)

# compare species richness between dsl categories
anova <- aov(spec_richness ~ dsl_category, data = diversity) |>
  tukey_hsd()
print(anova)

# significant difference between the number of species observed above and below the DSL (0.0241), but not between the above/within (p = 0.0912) or below/within (p = 0.637)

# does the length of time on transect matter? Check the shannon per min vs dsl depth - since non normal use a kruskal test
kruskal <- diversity |>
  kruskal_test(shannon_per_min ~ dsl_category)
print(kruskal) # p = 0.0427 (barely significant. use Dunn test to check which values differ)

dunn <- diversity |>
  dunn_test(shannon_per_min ~ dsl_category)
print(dunn) # no significant values in dunn test

kruskal <- diversity |>
  kruskal_test(species_richness_per_min ~ dsl_category)
print(kruskal) # p = 0.00188 - significant differences between spp. richness per min and dsl depth

dunn <- diversity |>
  dunn_test(species_richness_per_min ~ dsl_category) |>
  add_y_position(formula = species_richness_per_min ~ dsl_category, data = diversity)
print(dunn)
# significant diffeernece between the #of species observed per minitue above and within the DSL (p = 0.00119 **) and above and below the DSL (p = 0.432),
# but no significant difference between the number of species observed per minute within and below the DSL (p = 0.216)


hist(transect_stats$annotations_per_min)


model1 <- lm(data = transect_stats, formula = transect_depth ~ annotations_per_min)
plot(transect_stats$transect_depth, transect_stats$annotations_per_min)
summary(model1)
plot(model1)

model1 <- lm(data = transect_stats, formula = avg_o2 ~ annotations_per_min)


#' test if there are specific taxa that might be more variable than others and be driving trends


taxa_summary <- annotations_bio |>
  group_by(transect_id, dive_id, expedition, transect_start, transect_end, transect_depth, dsl_category, taxa_group) |>
  summarize(annotations = sum(count, na.rm = TRUE), .groups = "drop") |>
  mutate(transect_duration_min = as.numeric(transect_end - transect_start)) |> # calculate the time on transect
  mutate(annotations_per_min = annotations / transect_duration_min) |> # calculate the number of annotations per minute
  # simplify the output to only analyze the most abundant groups
  mutate(taxa_group = case_when(
    taxa_group %in% c("Annelida", "Holothuroidea", "Other Tunicata", "Unidentified organism", "Cephalapoda") ~ "Other",
    taxa_group %in% c("Elasmobranchii", "Actinopterygii") ~ "Fish",
    TRUE ~ taxa_group
  )) |>
  # filter out data from EX1903L2_DIVE14 if desired for analyses
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = as.factor(taxa_group)) |>
  mutate(taxa_group = fct_relevel(taxa_group, "Fish", "Crustacea", "Chaetognatha", "Ctenophora", "Siphonophorae", "Other Cnidaria", "Appendicularia", "Rhizaria", "Other"))

# check significance values for each group
kruskal.taxa <- taxa_summary |>
  group_by(taxa_group) |>
  kruskal_test(annotations_per_min ~ dsl_category) |>
  add_significance() |>
  filter()
#' there is a significant difference between abundance at different DSL depths for fish, crustacea, and siphonophorae

# run dunn test for the significant taxa to see where differences are
dunn.taxa <- taxa_summary |>
  # filter(taxa_group %in% c("Fish", "Crustacea", "Siphonophorae")) |>
  group_by(taxa_group) |>
  dunn_test(annotations_per_min ~ dsl_category, p.adjust.method = "bonferroni") |>
  add_y_position(step.increase = 0.002)

taxa_summary |>
  filter(taxa_group %in% c("Fish", "Siphonophorae")) |>
  ggplot(aes(x = dsl_category, y = annotations_per_min)) +
  geom_point() +
  geom_boxplot(aes(fill = dsl_category)) +
  labs(x = "Transect Depth (m)", y = "Number of Individuals per Minute") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_manual(values = c("above" = "#34BFE3", "within" = "#0083BF", "below" = "#1D3D7C")) +
  # scale_fill_manual(values = c("Fish" = "#1B9E77", "Siphonophorae" = "#66A61E"))+
  # ggpubr::stat_compare_means()+
  ggpubr::stat_pvalue_manual(
    dunn.taxa,
    label = "p.adj.signif",
    size = 7,
    hide.ns = TRUE,
    bracket.size = 0.8,
    tip.length = 0.01
  ) +
  facet_wrap(~taxa_group, scales = "free")
ggsave(filename = paste0(dir, "/02_plots/Fish_Siph_DSL.png"), dpi = 300, width = 4, height = 3.5, units = "in")


taxa_plot <- taxa_summary |>
  mutate(taxa_group = case_when(
    taxa_group == "Rhizaria" ~ "Other",
    TRUE ~ taxa_group
  )) |>
  droplevels() |>
  group_by(dsl_category, taxa_group) |>
  summarize(
    annotations_per_min = sum(annotations_per_min, na.rm = TRUE),
    avg_annotations_per_min = mean(annotations_per_min, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(taxa_group = fct_relevel(
    taxa_group, "Fish", "Crustacea", "Chaetognatha", "Ctenophora",
    "Siphonophorae", "Other Cnidaria", "Appendicularia", "Other"
  ))

ggplot(taxa_plot, aes(x = dsl_category, y = annotations_per_min)) +
  geom_bar(stat = "identity", position = "fill", aes(fill = taxa_group), linewidth = 0.5, color = "black") +
  theme_bw() +
  scale_fill_brewer(palette = "Dark2") +
  theme_bw() +
  theme(
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    legend.position = "none"
  ) +
  labs(x = "Depth relative to DSL", y = "Proportion of annotations per minute", fill = "Taxonomic Group")
# scale_fill_manual(values = c('#2E7386', "#3C9AB2", "#78B7C5", "#E1AF00", "#EBCC2A", "#F5E593","#BC1B00", "#F22300", "#FF8571")
ggsave(filename = paste0(dir, "/02_plots/composition_DSL_nolegend.png"), dpi = 300, width = 4, height = 3, units = "in")


## TRY MODELS FOR DATA ###

## TRY A GLM (incomplete)####

## ------- GLM for abundance data --------####
#' Want to see if depth impacts abundance
#' first plot the abundance data for each transect

plot(diversity$annotations_per_min ~ diversity$transect_depth)
#' data has a poisson distribution because there is always going to be 0+ observations -- never a negative value
# poisson distribution of data - will have counts vs depth
#' summarize the data using aggregate function

aggregate(annotations_per_min ~ transect_depth,
  data = diversity,
  function(x) round(c(mean = mean(x), sd = sd(x)), 2)
)

# visualize the data
ggplot(diversity) +
  geom_point(aes(x = transect_depth, y = annotations_per_min, color = transect_depth))

lattice::dotplot(annotations ~ transect_depth, data = diversity)

boxplot(annotations_per_min ~ transect_depth, data = diversity)
boxplot(annotations ~ transect_depth, data = diversity)
boxplot(spec_richness ~ transect_depth, data = diversity)
boxplot(shannon_phylum ~ transect_depth, data = diversity)

# examin normality of the data
hist(diversity$annotations)
qqnorm(diversity$annotations)
qqline(diversity$annotations, col = "red")

hist(diversity$spec_richness)
qqnorm(diversity$spec_richness)
qqline(diversity$spec_richness, col = "red")

hist(diversity$shannon_phylum)
qnorm(diversity$shannon_phylum)
qqline(diversity$shannon_phylum, col = "red")

# species richness may be normal but abundance and shannon diversity do not appear to have the same distributions

# determine if there is a correlation between depth and number of annotations
cor.depth.matrix <- data.frame(diversity$annotations_per_min, diversity$transect_depth)
(cor.depth <- cor(cor.depth.matrix))
#' r = -0.176 --> not a strong correlation between depth and #of annotations per minute


#' try to see if patterns in abundance can be explained by depth or other factors using a GLM
#' This will allow for accounting for the difference in transect time with offset
#' and method is okay to use for the non-parametric data

# use the glmmTMB package
# try using a poisson distribution because these are count data
glm.depth <- glmmTMB::glmmTMB(annotations ~ transect_depth,
  data = diversity,
  family = poisson(),
  offset = transect_duration_min
)
summary(glm.depth)
performance::performance(glm.depth) # check the performance of the model with the performance package
performance::check_model(glm.depth) # visualize the performance of the model
# the model does not match the predicted lines very well.... not the best predictor

plot(DHARMa::simulateResiduals(glm.depth)) # check the residuals with the DHARMa package
# create a residual QQ plot
# residuals do not look good --- not a good model fit

# check to see if data are better explained by a negative binomial dispersion
glm.depth <- glmmTMB::glmmTMB(annotations ~ transect_depth,
  data = diversity,
  family = glmmTMB::nbinom2(),
  offset = transect_duration_min
)
summary(glm.depth)
performance::performance(glm.depth) # check the performance of the model with the performance package
performance::check_model(glm.depth)
plot(DHARMa::simulateResiduals(glm.depth))

# better...but not good.

# See if adding any other variables helps to improve model
glm.depth.2 <- glmmTMB::glmmTMB(
  annotations ~ transect_depth +
    dive_id +
    avg_salinity +
    avg_o2 +
    avg_temp +
    avg_lat +
    avg_long +
    dsl_category,
  data = diversity,
  family = glmmTMB::nbinom2(link = "log"),
  offset = transect_duration_min
)
summary(glm.depth.2)
performance::performance(glm.depth.2) # check the performance of the model with the performance package
performance::check_model(glm.depth.2) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.depth.2))


#' because depth, salinity, temperature, and 02 are on drastically different scales,
#' need to scale them and try running the model again.
#' Scaled all numeric columns except Annotations

diversity_scaled <- diversity |>
  mutate(
    depth_s = scale(transect_depth),
    salinity_s = scale(avg_salinity),
    o2_s = scale(avg_o2),
    temp_s = scale(avg_temp),
    lat_s = scale(avg_lat),
    long_s = scale(avg_long),
    time_s = scale(transect_duration_min)
  ) |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  droplevels()

# remove dive EX1903L2_DIVE14 because it seems to be messing with ability to use random effect
glm.depth.2 <- glmmTMB::glmmTMB(
  annotations ~ depth_s +
    dive_id +
    salinity_s +
    o2_s +
    temp_s +
    lat_s +
    long_s +
    dsl_category,
  data = diversity_scaled,
  family = glmmTMB::nbinom2(link = "log"),
  offset = transect_duration_min
)
summary(glm.depth.2)
performance::performance(glm.depth.2) # check the performance of the model with the performance package
performance::check_model(glm.depth.2) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.depth.2))

#' scaling improved the model slightly
#' but fit is still not awesome and there is a lot of colinearity
#' Check which variables are colinear and remove them

performance::check_collinearity(glm.depth.2)

#' long_s has the highest VIF value so removing that first and rerunning model
glm.depth.3 <- glmmTMB::glmmTMB(
  annotations ~ depth_s +
    dive_id +
    salinity_s +
    o2_s +
    temp_s +
    lat_s +
    dsl_category,
  data = diversity_scaled,
  family = glmmTMB::nbinom2(link = "log"),
  offset = transect_duration_min
)
summary(glm.depth.3)
performance::check_collinearity(glm.depth.3)

# next largest adj. VIF is latitude_s so remove that next

glm.depth.3 <- glmmTMB::glmmTMB(
  annotations ~ depth_s +
    dive_id +
    salinity_s +
    o2_s +
    temp_s +
    dsl_category,
  data = diversity_scaled,
  family = glmmTMB::nbinom2(link = "log"),
  offset = transect_duration_min
)
summary(glm.depth.3)
performance::check_collinearity(glm.depth.3)

# next largest adjusted vifs are temp_s and salinity_s. Removing salinity_s because temp is more likely to be biologically relevant.
glm.depth.3 <- glmmTMB::glmmTMB(
  annotations ~ depth_s +
    dive_id +
    temp_s +
    o2_s +
    dsl_category,
  data = diversity_scaled,
  family = glmmTMB::nbinom2(link = "log"),
  offset = transect_duration_min
)
summary(glm.depth.3)
performance::check_collinearity(glm.depth.3)

# depth_s is still showing up as highligh colinear but that is the factor we are trying to study so is stays

# see if we can make dive_id a random effect now...


glm.depth.4 <- glmmTMB::glmmTMB(
  annotations ~ depth_s +
    dive_id +
    temp_s +
    o2_s +
    dsl_category,
  data = diversity_scaled,
  family = glmmTMB::nbinom2(link = "log"),
  offset = log(transect_duration_min)
) # because we are log transforming data here, need to make sure the offset is also log-transformed

summary(glm.depth.4) #
performance::performance(glm.depth.4) # check the performance of the model with the performance package
performance::check_model(glm.depth.4) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.depth.4))

# this model looks the best by far, but what if we run the same model on annotations/min without an offset?

glm.depth.5 <- glmmTMB::glmmTMB(
  annotations_per_min ~ depth_s +
    dive_id +
    temp_s +
    o2_s +
    dsl_category,
  family = glmmTMB::nbinom2(link = "log"),
  data = diversity_scaled
)
summary(glm.depth.5) #
performance::performance(glm.depth.5) # check the performance of the model with the performance package
performance::check_model(glm.depth.5) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.depth.5))
# worse...

# try log transforming the annotations_per_min field

diversity_scaled <- diversity_scaled |>
  mutate(
    log.annotations_per_min = log(annotations_per_min),
    log.annotations = log(annotations)
  )

glm.depth.6 <- glmmTMB::glmmTMB(
  log.annotations_per_min ~ depth_s +
    dive_id +
    temp_s +
    o2_s +
    dsl_category,
  data = diversity_scaled
)
summary(glm.depth.6) #
performance::performance(glm.depth.6) # check the performance of the model with the performance package
performance::check_model(glm.depth.6) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.depth.6))

bbmle::AICtab(glm.depth.3, glm.depth.4, glm.depth.5, glm.depth.6)
# compare AICs
bbmle::AICtab(
  glm.depth,
  glm.depth.2,
  glm.depth.3,
  glm.depth.4,
  glm.depth.5,
  glm.depth.6,
  glm.depth.7,
  glm.depth.8
)

# glm.depth.6 is by far the best fit!
#' see if adding in other factors improves...
#' it doesn't but the salinity and temperature variables were so similar in colinearity VIF
#' and I care more about temperature as a potential driver since it is more variable with depth
#' so I removed salinity and kept temperature instead.

glm.depth.7 <- glmmTMB::glmmTMB(
  log.annotations_per_min ~ depth_s +
    dive_id +
    o2_s +
    dsl_category +
    temp_s,
  data = diversity_scaled
)
summary(glm.depth.7)
performance::performance(glm.depth.7) # check the performance of the model with the performance package
performance::check_model(glm.depth.7) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.depth.7))

# export results
export <- coef(summary(glm.depth.7))
write.csv(export$cond, "abundance~depth_GLMresults.csv")

#' interprtation:
#' there is a negative relationship between depth and the number of annotations/min (p = 0.024)
#' there is a positive relationship between oxygen and number of annotatations/min (p =0.021)
#' there is a positive relationship between temperature and #of annotations/min (p=0.049) - but only barely significant
#' abundance is higher within than above the DSL (p = 2.46 e-07)
#' abundance is higher below than above the DSL (p = 0.004)
#' when releveled dsl_category, there is no signifigant difference in abundance between within and below
#' There are also significant differences between dives ... so that may be a confounding factor.

#' recheck for colinearity of variables
performance::check_collinearity(glm.depth.7)

#' dive ID appears to be highly correlated still,
#' but removing it does not improve the model (dAIC of 66.6) so leaving it in...

#' Just to check: does removal of EX1903L2_DIVE14 actually impact model performance?
#' check by rerunning model WITHOUT removing the data from that dive

diversity_scaled.2 <- diversity |>
  mutate(
    depth_s = scale(transect_depth),
    salinity_s = scale(avg_salinity),
    o2_s = scale(avg_o2),
    temp_s = scale(avg_temp),
    lat_s = scale(avg_lat),
    long_s = scale(avg_long)
  ) |>
  mutate(log.annotations_per_min = log(annotations_per_min))

glm.depth.8 <- glmmTMB::glmmTMB(
  log.annotations_per_min ~ depth_s +
    dive_id +
    o2_s +
    dsl_category +
    temp_s,
  data = diversity_scaled.2
)
summary(glm.depth.8)
performance::performance(glm.depth.8) # check the performance of the model with the performance package
performance::check_model(glm.depth.8) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.depth.8))

bbmle::AICtab(
  glm.depth.7,
  glm.depth.8
)
#' The models are nearly identical! AIC is only different by 1.4 (not significant) -
#' so probably best to leave in the point...
#' USE Model 8 with EX1903L2_DIVE14
#'

#' Assuming that abundance will linearly increase with increasing time spent on a transect.
#' Should verify that assumption

plot(diversity_scaled$annotations ~ diversity_scaled$transect_duration_min)
cor.matrix <- data.frame(diversity$annotations, diversity$transect_duration_min)
(cor(cor.matrix))
#' Rsquared  = 0.318 - liner relationship, but not highly correlated...
#' so try a model where we just run annotations and include time as a fixed effect
#'

glm.depth.9 <- glmmTMB::glmmTMB(
  annotations ~ depth_s +
    dive_id +
    o2_s +
    dsl_category +
    temp_s +
    time_s,
  data = diversity_scaled
)
summary(glm.depth.9)
# time has significant impact on annotations so still best to use the model standardizing for transect time.

### MODEL VALIDATION - Abundance GLM#####
n <- nrow(diversity_scaled)
jack_predict <- numeric(n)
actuals <- diversity_scaled$log.annotations_per_min
for (i in 1:n) {
  # Split: Training gets 59 rows, Test gets the 1 row we left out
  train_data <- diversity_scaled[-i, ]
  test_data <- diversity_scaled[i, ]
  # Fit your best model (using try() so one bad row doesn't stop the whole loop)
  fit <- glmmTMB::glmmTMB(
    log.annotations_per_min ~ depth_s +
      dive_id +
      o2_s +
      dsl_category +
      temp_s,
    data = diversity_scaled
  )
  # If the model worked, predict the 1 left-out point
  if (!inherits(fit, "try-error")) {
    # 'type = response' gives the actual count (e.g., 5 fish)
    jack_predict[i] <- predict(fit, newdata = test_data, type = "response")
  } else {
    jack_predict[i] <- NA
  }
}
# 3. Calculate your "Validation Error" (The Mean Absolute Error)
# This tells you: "On average, my model is off by X annotations"
mae <- mean(abs(actuals - jack_predict), na.rm = TRUE)
average <- mean(diversity_scaled$log.annotations_per_min)
# 4. Calculate the "Prediction R-Squared" (Optional but very useful)
# This shows how much variation the model explains on NEW data
sse <- sum((actuals - jack_predict)^2, na.rm = TRUE)
sst <- sum((actuals - mean(actuals))^2, na.rm = TRUE)
pred_r2 <- 1 - (sse / sst)
print(paste("Validated MAE:", round(mae, 3)))
print(paste("Predictive R-squared:", round(pred_r2, 3)))

#' Interpretation: R-squared is good - 0.828, suggesting the model has a good fit.
#' The MAE is low - 0.234.
#' Both of these suggest good predictive power of the model.
#'

#' Comparison to an ANOVA ##

# check to see if log transforming annotations_per_min normalizes data:
shapiro.test(diversity_scaled$log.annotations_per_min) # yes normal so try an anova

aov <- aov(log.annotations_per_min ~ dsl_category, data = diversity_scaled) |>
  tukey_hsd()
summary(aov)
print(aov)

boxplot(diversity_scaled$log.annotations_per_min ~ diversity_scaled$dsl_category)

#' The ANOVA only shows a significantly higher number of annotations/min within the DSL compared to below
#' Why? Does this suggest that the GLM is overfitting based on predictors??
#' Or are those predictors more important to interpret the abundance??


### Visualize model predictors ####
## plot the relative importance of variables to determine which is most important
sum_mod <- summary(glm.depth.7)$coefficients$cond
# 2. Turn it into a data frame
model_result <- data.frame(
  term = rownames(sum_mod),
  estimate = sum_mod[, "Estimate"],
  std.error = sum_mod[, "Std. Error"],
  p.value = sum_mod[, "Pr(>|z|)"]
)
# 3. Calculate 95% Confidence Intervals (1.96 * SE)
model_result$conf.low <- model_result$estimate - (1.96 * model_result$std.error)
model_result$conf.high <- model_result$estimate + (1.96 * model_result$std.error)
# 4. Filter as before
model_result <- model_result %>%
  filter(term != "(Intercept)") %>%
  filter(!grepl("dive_id", term))

ggplot(model_result, aes(x = estimate, y = reorder(term, estimate))) +
  # Add a vertical line at 0 (the "No Effect" line)
  geom_vline(xintercept = 0, linetype = "dashed", color = "red", size = 1) +
  # Add the error bars (Confidence Intervals)
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2, color = "steelblue") +
  # Add the points (The Estimates)
  geom_point(size = 3, color = "darkblue") +
  # Clean up labels
  labs(
    title = "Environmental predictors of abundance",
    subtitle = "Standardized Coefficients (95% CI)",
    x = "Effect Size (Standard Deviations)",
    y = "Predictor Variable"
  ) +
  theme_minimal()

### Visualize data ####
group1 <- c("above", "above", "within")
group2 <- c("within", "below", "below")
p <- c(p = 2.46e-07, 0.0492, 5)
p.sig <- c("***", "**", "NS")
y.position <- (c(250, 280, 0))
stat.test <- data.frame(group1, group2, p, p.sig, y.position)

ggplot(diversity, aes(x = dsl_category, y = annotations_per_min)) +
  geom_boxplot(
    aes(fill = dsl_category),
    color = "black"
  ) +
  scale_fill_manual(values = c("above" = "#34BFE3", "within" = "#0083BF", "below" = "#1D3D7C")) + # change colors of the boxplot
  geom_point() + # add in points on top of the box plots to see how each annotation/min value falls out
  labs(
    x = "Depth relative to DSL",
    y = "Abundance (# of organisms/min)"
  ) +
  theme_bw() +
  ylim(min = 0, max = 300) +
  theme(
    legend.position = "none",
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  ) +
  ggpubr::stat_pvalue_manual(
    stat.test,
    label = "p.sig",
    size = 7,
    hide.ns = TRUE,
    bracket.size = 0.8,
    tip.length = 0.01
    # y.position = 6
  ) # can add p-value directly onto ggplot here after determined which test to run
# save the plot
ggsave(filename = paste0(dir, "/02_plots/abundance_GLM.png"), dpi = 300, width = 4, height = 3.2, units = "in")

ggplot(diversity, aes(x = transect_depth, y = annotations_per_min)) +
  geom_point() +
  geom_smooth(method = "glm") +
  labs(
    x = "Depth (m)",
    y = "Abundance (# of organisms/min)"
  ) +
  ylim(0, 300) +
  theme_bw()
ggsave(filename = paste0(dir, "/02_plots/abundance_scatter.png"), dpi = 300, width = 4, height = 3.2, units = "in")


## ------- GLM for Species Richness data --------####
#' already tried a kruskal wallis - but that is a non-parametric test
#' so want to try a GLM to see if it returns similar results
#' since non-paramentric tests have limited statistical power
#' and the kruskal wallis does not account for other factors

#' first try with just the diversity data
hist(diversity_scaled$spec_richness)
hist(diversity_scaled$species_richness_per_min)

#' check if species diversity is correlated to time spent on transect
plot(diversity_scaled$spec_richness ~ diversity_scaled$transect_duration_min)
cor.matrix <- data.frame(diversity$spec_richness, diversity$transect_duration_min)
(cor(cor.matrix))
#' Rsquared = 0.77 - these are highly correlated and we need to account for this by standardizing species richness / min

#' first try raw sp. richness vs depth to see performance and use offset for variability in transect duration
glm.diversity <- glmmTMB::glmmTMB(spec_richness ~ transect_depth,
  data = diversity_scaled,
  # family = glmmTMB::nbinom2(link = "log"),
  offset = transect_duration_min
)
summary(glm.diversity)
performance::performance(glm.diversity) # check the performance of the model with the performance package
performance::check_model(glm.diversity) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.diversity))

#' not great predictions..
#' Try to use species_richness_per_min instead of offset to see if that changes the model
glm.diversity.2 <- glmmTMB::glmmTMB(species_richness_per_min ~ transect_depth,
  data = diversity_scaled
)
summary(glm.diversity.2)
performance::performance(glm.diversity.2) # check the performance of the model with the performance package
performance::check_model(glm.diversity.2) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.diversity.2))
# AIC is WAY lower for that one

# try log transformation to see if that improves the fit even more
diversity_scaled <- diversity_scaled |>
  mutate(
    log.sp_richness_per_min = log(species_richness_per_min),
    log.sp_richnes = log(spec_richness)
  )

glm.diversity.3 <- glmmTMB::glmmTMB(log.sp_richness_per_min ~ transect_depth,
  data = diversity_scaled
)
summary(glm.diversity.3)
performance::performance(glm.diversity.3) # check the performance of the model with the performance package
performance::check_model(glm.diversity.3) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.diversity.3))
#' This AIC is worse... keep non-transformed data
#' but try to add in other factors
#' use scaled variables now that adding more in with drastically different values

glm.diversity.4 <- glmmTMB::glmmTMB(
  species_richness_per_min ~ depth_s +
    dive_id +
    salinity_s +
    o2_s +
    temp_s +
    lat_s +
    long_s +
    dsl_category,
  data = diversity_scaled
)
summary(glm.diversity.4)
performance::performance(glm.diversity.4) # check the performance of the model with the performance package
performance::check_model(glm.diversity.4) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.diversity.4))

# now need to check for colinearity of variables

performance::check_collinearity(glm.diversity.4)
#' remvove longitude first since it has the highest VIF value
glm.diversity.4 <- glmmTMB::glmmTMB(
  species_richness_per_min ~ depth_s +
    dive_id +
    salinity_s +
    o2_s +
    temp_s +
    lat_s +
    dsl_category,
  data = diversity_scaled
)
performance::check_collinearity(glm.diversity.4)
# then latitude next
glm.diversity.4 <- glmmTMB::glmmTMB(
  species_richness_per_min ~ depth_s +
    dive_id +
    salinity_s +
    o2_s +
    temp_s +
    dsl_category,
  data = diversity_scaled
)
performance::check_collinearity(glm.diversity.4)
# temp has next highest followed by salinity - but care more about temp so remove salinity
glm.diversity.4 <- glmmTMB::glmmTMB(
  species_richness_per_min ~ depth_s +
    dive_id +
    o2_s +
    temp_s +
    dsl_category,
  data = diversity_scaled
)
performance::check_collinearity(glm.diversity.4)
#' dive_id is still colinear, but would like to keep that one as explanatory variable

#' now check if this performs better than original without explanatory variables
bbmle::AICctab(glm.diversity.4, glm.diversity.2)
#' model with the added variables has nower AIC so it is best model

summary(glm.diversity.4)
performance::performance(glm.diversity.4) # check the performance of the model with the performance package
performance::check_model(glm.diversity.4) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.diversity.4))

# export results
export <- coef(summary(glm.diversity.4))
write.csv(export$cond, "species_richnesspermin~depth_GLMresults.csv")

# remove insignificant drivers to see if it improves performance
glm.diversity.5 <- glmmTMB::glmmTMB(
  species_richness_per_min ~ depth_s +
    dive_id +
    dsl_category,
  data = diversity_scaled
)
summary(glm.diversity.5)
performance::performance(glm.diversity.5)
# AIC is better, but performance R2 is only marginaly better - so leaving them in to show insignificance in a way that is comparable to abundance model

# to check if there is a significant difference between below and within, relevel the dsl_category factor and re-run model
diversity_scaled.2 <- diversity_scaled |>
  mutate(dsl_category = fct_relevel(dsl_category, "within", "above", "below"))

glm.diversity.4 <- glmmTMB::glmmTMB(
  species_richness_per_min ~ depth_s +
    dive_id +
    o2_s +
    temp_s +
    dsl_category,
  data = diversity_scaled.2
)
summary(glm.diversity.4)
performance::performance(glm.diversity.4)
#' When rerun, species richness is not significantly different within or below the DSL
#' #'Model Interpretation:
#' R^2 of 0.686 and R2 adujusted of 0.536 - model is not a strong predictor
#' Dispersion estimate of 0.032 - there predictors could not explain 0.032
#' Diversity decreases with depth (p = 0.005) - for every 1 standard deviation, species_richness per min decreases by 0.144
#' #'Temperature and O2 do not significantly explain the variation in the data
#' There is a significantly higher diversity within (p = 5.19 e-05) and below (p = 0.0096) the dsl compared to above the dsl
#' all but 2 dives significantly predict the variation as well - suggesting that dives matter


# Compare to ANOVA ##
shapiro.test(diversity_scaled$species_richness_per_min) # yes normal so try an anova

aov <- aov(species_richness_per_min ~ dsl_category, data = diversity_scaled) |>
  tukey_hsd()
summary(aov)
print(aov)

boxplot(diversity_scaled$species_richness_per_min ~ diversity_scaled$dsl_category)
#' ANOVA shows only significant difference between above and within (p = 0.0335)
#' but no difference between above and below

### MODEL VALIDATION - Species Richness GLM#####
n <- nrow(diversity_scaled)
jack_predict <- numeric(n)
actuals <- diversity_scaled$species_richness_per_min

for (i in 1:n) {
  # Split: Training gets 59 rows, Test gets the 1 row we left out
  train_data <- diversity_scaled[-i, ]
  test_data <- diversity_scaled[i, ]

  # Fit your best model (using try() so one bad row doesn't stop the whole loop)
  fit <- glmmTMB::glmmTMB(
    species_richness_per_min ~ depth_s +
      dive_id +
      o2_s +
      temp_s +
      dsl_category,
    data = diversity_scaled
  )

  # If the model worked, predict the 1 left-out point
  if (!inherits(fit, "try-error")) {
    # 'type = response' gives the actual count (e.g., 5 fish)
    jack_predict[i] <- predict(fit, newdata = test_data, type = "response")
  } else {
    jack_predict[i] <- NA
  }
}
# 3. Calculate your "Validation Error" (The Mean Absolute Error)
# This tells you: "On average, my model is off by X annotations"
mae <- mean(abs(actuals - jack_predict), na.rm = TRUE)
average <- mean(diversity_scaled$species_richness_per_min)
# 4. Calculate the "Prediction R-Squared" (Optional but very useful)
# This shows how much variation the model explains on NEW data
sse <- sum((actuals - jack_predict)^2, na.rm = TRUE)
sst <- sum((actuals - mean(actuals))^2, na.rm = TRUE)
pred_r2 <- 1 - (sse / sst)

print(paste("Validated MAE:", round(mae, 3)))
print(paste("Predictive R-squared:", round(pred_r2, 3)))

#' Interpretation:
#' MAE is 0.148 but R-squared is only 0.686, suggesting that this model does not have a strong predictive power
#' But it is still much better than the model with only species_richness_per_min ~ transect depth (R^2 = 0.002, MAE = 0.257)

### Visualize model predictors ####
## plot the relative importance of variables to determine which is most important
sum_mod <- summary(glm.diversity.4)$coefficients$cond
# 2. Turn it into a data frame
model_result <- data.frame(
  term = rownames(sum_mod),
  estimate = sum_mod[, "Estimate"],
  std.error = sum_mod[, "Std. Error"],
  p.value = sum_mod[, "Pr(>|z|)"]
)
# 3. Calculate 95% Confidence Intervals (1.96 * SE)
model_result$conf.low <- model_result$estimate - (1.96 * model_result$std.error)
model_result$conf.high <- model_result$estimate + (1.96 * model_result$std.error)
# 4. Filter as before
model_result <- model_result %>%
  filter(term != "(Intercept)") %>%
  filter(!grepl("dive_id", term))

ggplot(model_result, aes(x = estimate, y = reorder(term, estimate))) +
  # Add a vertical line at 0 (the "No Effect" line)
  geom_vline(xintercept = 0, linetype = "dashed", color = "red", size = 1) +
  # Add the error bars (Confidence Intervals)
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2, color = "steelblue") +
  # Add the points (The Estimates)
  geom_point(size = 3, color = "darkblue") +
  # Clean up labels
  labs(
    title = "Environmental Drivers of Annotations",
    subtitle = "Standardized Coefficients (95% CI)",
    x = "Effect Size (Standard Deviations)",
    y = "Predictor Variable"
  ) +
  theme_minimal()

### Visualize data ####
group1 <- c("above", "above", "within")
group2 <- c("within", "below", "below")
p <- c(5.18774121268611e-05, 0.000960063, 0.19143)
p.sig <- c("***", "***", "NS")
y.position <- (c(2.0, 2.3, 0))
stat.test <- data.frame(group1, group2, p, p.sig, y.position)

ggplot(diversity, aes(x = dsl_category, y = species_richness_per_min)) +
  geom_boxplot(
    aes(fill = dsl_category),
    color = "black"
  ) +
  scale_fill_manual(values = c("above" = "#34BFE3", "within" = "#0083BF", "below" = "#1D3D7C")) + # change colors of the boxplot
  geom_point() + # add in points on top of the box plots to see how each annotation/min value falls out
  labs(
    x = "Depth relative to DSL",
    y = "Species richness"
  ) +
  theme_bw() +
  theme(
    legend.position = "none",
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  ) +
  ggpubr::stat_pvalue_manual(
    stat.test,
    label = "p.sig",
    size = 7,
    hide.ns = TRUE,
    bracket.size = 0.8,
    tip.length = 0.01
    # y.position = 6
  ) # can add p-value directly onto ggplot here after determined which test to run
# save the plot
ggsave(filename = paste0(dir, "/02_plots/species_richness_GLM.png"), dpi = 300, width = 4, height = 3.2, units = "in")

ggplot(diversity, aes(x = transect_depth, y = species_richness_per_min)) +
  geom_point() +
  geom_smooth(method = "glm") +
  labs(
    x = "Depth (m)",
    y = "Species richness"
  ) +
  theme_bw()
ggsave(filename = paste0(dir, "/02_plots/species_richness_scatter.png"), dpi = 300, width = 4, height = 3.2, units = "in")

## ------- GLM for Shannon Index data --------####

hist(diversity_scaled$shannon_phylum) # left skewed - would need to be square rooted
hist(diversity_scaled$shannon_per_min) # right skewed - may need to be log-transformed

plot(diversity_scaled$shannon_phylum ~ diversity_scaled$transect_duration_min)
cor.matrix <- data.frame(diversity$shannon_phylum, diversity$transect_duration_min)
(cor(cor.matrix))
#' Rsquared = 0.09 - there is a weak correlation between values so try adding time as a fixed effect instead


#' first try raw Shannon vs depth to see performance and use offset for variability in transect duration
glm.shannon <- glmmTMB::glmmTMB(shannon_phylum ~ transect_depth,
  data = diversity_scaled,
  # family = glmmTMB::nbinom2(link = "log"),
  offset = transect_duration_min
)
summary(glm.shannon)
performance::performance(glm.shannon) # check the performance of the model with the performance package
performance::check_model(glm.shannon) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.diversity))

# Try without the offset...
glm.shannon.2 <- glmmTMB::glmmTMB(shannon_per_min ~ transect_depth,
  data = diversity_scaled
)
summary(glm.shannon.2)
performance::performance(glm.shannon.2) # check the performance of the model with the performance package
performance::check_model(glm.shannon.2) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.diversity.2))

# try to log-transform
diversity_scaled <- diversity_scaled |>
  mutate(
    log.shannon_per_min = log(shannon_per_min),
    log.shannon = log(shannon_phylum)
  )

glm.shannon.3 <- glmmTMB::glmmTMB(log.shannon_per_min ~ transect_depth,
  data = diversity_scaled
)
summary(glm.shannon.3)
performance::performance(glm.shannon.3) # check the performance of the model with the performance package
performance::check_model(glm.shannon.3) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.diversity.3))
# Residuals look better in the log transformed data so keep that and add in predictors

glm.shannon.4 <- glmmTMB::glmmTMB(
  log.shannon_per_min ~ transect_depth +
    dive_id +
    salinity_s +
    o2_s +
    temp_s +
    lat_s +
    long_s +
    dsl_category,
  data = diversity_scaled
)
summary(glm.shannon.4)
performance::performance(glm.shannon.4) # check the performance of the model with the performance package
performance::check_model(glm.shannon.4) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.diversity.4))

# residuals look even better, but need to check for colinearity

performance::check_collinearity(glm.shannon.4)
#' as with other models, longitude has highest VIF
#' removed, re-ran, latitude has next highest VIF
#' removed, re-ran
#' Salinity and temperature have next highest - remove salinity because temperature is more likely to be explanatory
diversity_scaled.2 <- diversity_scaled |>
  mutate(dsl_category = fct_relevel(dsl_category, "within", "above", "below"))

glm.shannon.4 <- glmmTMB::glmmTMB(
  log.shannon_per_min ~ transect_depth +
    dive_id +
    o2_s +
    temp_s +
    dsl_category,
  data = diversity_scaled.2
)
performance::check_collinearity(glm.shannon.4)

summary(glm.shannon.4)
performance::performance(glm.shannon.4) # check the performance of the model with the performance package
performance::check_model(glm.shannon.4) # appears to be strong colinearity between variables - need to remove some
plot(DHARMa::simulateResiduals(glm.diversity.4))

# try time as fixed effect to see if it is a strong predictor
glm.shannon.5 <- glmmTMB::glmmTMB(
  log.shannon ~ transect_depth +
    dive_id +
    o2_s +
    temp_s +
    dsl_category +
    time_s,
  data = diversity_scaled
)
summary(glm.shannon.5)
performance::performance(glm.shannon.5)
# both models have same AIC values but the one accoutning for time has higher R2 values - so go with that one


#' Model Interrpretation:
#' Rsquared of 0.806 (adjusted of 0.714) suggests model is a fairly good predictor of shannon diversity
#' As depth increases, shannon diversity decreases (p = 0.015)
#' O2 and Temp are not significant predictors for changes to shannon diversity
#' There is significantly higher shannon divrsity within the DSL compared to above
#' There is no significant difference between above and below or within and below (based on releveling dsl_category factor)

# compare to ANOVA
shapiro.test(diversity_scaled$log.shannon_per_min) # yes normal so try an anova

aov <- aov(log.shannon_per_min ~ dsl_category, data = diversity_scaled) |>
  tukey_hsd()
print(aov)

boxplot(diversity_scaled$log.shannon_per_min ~ diversity_scaled$dsl_category)
# ANOVA shows no differences between dsl categories

### Visualize data ####
group1 <- c("above", "above", "within")
group2 <- c("within", "below", "below")
p <- c(0.047, 0.079, 0.387)
p.sig <- c("*", "NS", "NS")
y.position <- (c(2.0, 2.3, 0))
stat.test <- data.frame(group1, group2, p, p.sig, y.position)

ggplot(diversity, aes(x = dsl_category, y = species_richness_per_min)) +
  geom_boxplot(
    aes(fill = dsl_category),
    color = "black"
  ) +
  scale_fill_manual(values = c("above" = "#34BFE3", "within" = "#0083BF", "below" = "#1D3D7C")) + # change colors of the boxplot
  geom_point() + # add in points on top of the box plots to see how each annotation/min value falls out
  labs(
    x = "Depth relative to DSL",
    y = "Shannon Diversity (H'/min)"
  ) +
  theme_bw() +
  theme(
    legend.position = "none",
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  ) +
  ggpubr::stat_pvalue_manual(
    stat.test,
    label = "p.sig",
    size = 7,
    hide.ns = TRUE,
    bracket.size = 0.8,
    tip.length = 0.01
    # y.position = 6
  ) # can add p-value directly onto ggplot here after determined which test to run
# save the plot
ggsave(filename = paste0(dir, "/02_plots/diversity_GLM.png"), dpi = 300, width = 4, height = 3.2, units = "in")

ggplot(diversity, aes(x = transect_depth, y = species_richness_per_min)) +
  geom_point() +
  geom_smooth(method = "glm") +
  labs(
    x = "Depth (m)",
    y = "Shannon Diversity (H'/min)"
  ) +
  theme_bw()
ggsave(filename = paste0(dir, "/02_plots/diversit_scatter.png"), dpi = 300, width = 4, height = 3.2, units = "in")


### Visualize model predictors ####
## plot the relative importance of variables to determine which is most important
sum_mod <- summary(glm.shannon.4)$coefficients$cond
# 2. Turn it into a data frame
model_result <- data.frame(
  term = rownames(sum_mod),
  estimate = sum_mod[, "Estimate"],
  std.error = sum_mod[, "Std. Error"],
  p.value = sum_mod[, "Pr(>|z|)"]
)
# 3. Calculate 95% Confidence Intervals (1.96 * SE)
model_result$conf.low <- model_result$estimate - (1.96 * model_result$std.error)
model_result$conf.high <- model_result$estimate + (1.96 * model_result$std.error)
# 4. Filter as before
model_result <- model_result %>%
  filter(term != "(Intercept)") %>%
  filter(!grepl("dive_id", term))

ggplot(model_result, aes(x = estimate, y = reorder(term, estimate))) +
  # Add a vertical line at 0 (the "No Effect" line)
  geom_vline(xintercept = 0, linetype = "dashed", color = "red", size = 1) +
  # Add the error bars (Confidence Intervals)
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2, color = "steelblue") +
  # Add the points (The Estimates)
  geom_point(size = 3, color = "darkblue") +
  # Clean up labels
  labs(
    title = "Environmental Drivers of H'",
    subtitle = "Standardized Coefficients (95% CI)",
    x = "Effect Size (Standard Deviations)",
    y = "Predictor Variable"
  ) +
  theme_minimal()

## Cluster Analysis ####
# Try a cluster analysis to see if communities jump out from one another within DSL categories ###

# use the species_matrix dataframe below and then use half to train the cluster
train_data <- sample(1:61, 30) # generate random number of rows to pull from dataset for training
sp.matrix.2 <- species_matrix[train_data, 6:ncol(species_matrix)] # make a training datset with half the data and only use the species number columns to calculate

hc <- hclust(dist(sp.matrix.2), method = "complete")
plot(hc, hang = -1, labels = species_matrix$dsl_category[train_data]) # can see how DSL category clusters
#' DSL categories do not all cluster together... suggesting there may not be as much of a difference between communities based on dsl category
#' but maybe some groups are hanging together more than others...

## PERMANOVAS #####

### ALL taxonomic levels ####
#' Try a PERMANOVA to see if there is any difference between assemblages at different depth categories

#### Raw values #####
#' First need a dataframe with the number of counts for each taxonomic level for each transect
species_matrix <- annotations_bio |>
  # filter(!dive_id == "EX1903L2_DIVE14") |>
  group_by(transect_id, taxon) |>
  summarize(count = sum(count, na.rm = TRUE), .groups = "drop") |>
  left_join(transect_stats) |>
  mutate(count_per_min = count / transect_duration_min) |>
  select(-c(
    "expedition",
    "transect_start",
    "transect_end",
    "annotations",
    "avg_salinity",
    "avg_o2", "avg_temp",
    "annotations_per_min",
    # "log.abbundance",
    "transect_duration_min",
    "count",
    "avg_lat",
    "avg_long"
  )) |>
  pivot_wider(
    names_from = taxon,
    values_from = count_per_min,
    # id_cols = c(dive_id, dsl_category),
    values_fill = 0
  )

# create a distance matrix
distance_matrix <- species_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category")) |>
  vegdist(method = "bray")
# run PERMANOVA
# PERMANOVA on difference between DSL categories

permanova <- adonis2(distance_matrix ~ dsl_category,
  data = species_matrix,
  by = "margin"
)
print(permanova)

##### Interpretation####
#' significant difference between dsl_categories (R2 = 0.08717, p = 0.005), but low R2 suggests poor predictor of variance
#' significant differences between depths as well (R2 = 0.04942, p = 0.015), but appears to be less of a driver than dsl
#' but higher significance and R2 value for dive_id (R2 = 0.587, p = 0.001), suggests that dive_id may matter more than depth

##### NMDS #####
nmds_object <- metaMDS(distance_matrix, distance = "bray", k = 2, trymax = 100)
print(nmds_object$stress)
# nmds stress should be less than 0.2 - it is so that is good
nmds_coords <- as.data.frame(scores(nmds_object, display = "sites"))
# add the scores back into the full dataset
nmds <- cbind(species_matrix, nmds_coords)
head(nmds)

# plot the data
ggplot(nmds, aes(x = NMDS1, y = NMDS2, color = dsl_category)) +
  geom_point(size = 2, alpha = 0.8) +
  theme_bw() +
  stat_ellipse()
# NMDS plot also shows strong overlap between depth categories.

simper_data <- species_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category"))
# SIMPERs do not need a distance matrix... just normal counts
simper <- simper(simper_data, species_matrix$dsl_category)
summary(simper) |>
  map_df(~ as.data.frame(.x), .id = "contrast") |>
  filter(p < 0.05)

#### Sqrt data ####
# Try to square root the count_per_min to see if that addresses the issue
species_matrix.sqrt <- annotations_bio |>
  filter(!dive_id == "EX1903L2_DIVE14") |> # weed out the outlier of EX1903L2_DIVE14
  group_by(transect_id, taxon) |>
  summarize(count = sum(count, na.rm = TRUE), .groups = "drop") |>
  left_join(transect_stats) |>
  mutate(count_per_min = count / transect_duration_min) |>
  mutate(sqrt.count_per_min = sqrt(count_per_min)) |>
  select(-c(
    "expedition",
    "transect_start",
    "transect_end",
    "annotations",
    "avg_salinity",
    "avg_o2", "avg_temp",
    "annotations_per_min",
    "transect_duration_min",
    "count",
    "count_per_min",
    "avg_lat",
    "avg_long"
  )) |>
  pivot_wider(
    names_from = taxon,
    values_from = sqrt.count_per_min,
    values_fill = 0
  )

# create a distance matrix
distance_matrix <- species_matrix.sqrt |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category")) |>
  vegdist(method = "bray")
# run PERMANOVA
# PERMANOVA on difference between DSL categories
permanova.sqrt <- adonis2(distance_matrix ~ transect_depth,
  data = species_matrix.sqrt,
  by = "margin"
)
print(permanova.sqrt)

##### Interpretation####
#' Significant difference between communities based on DSL depth (R2 = 0.079, p = 0.001),
#' depth (R2 = 0.044, p = 0.007), but neither of these have high R2 values and do not appear to significantly explain differences
#' Higher R2 and significance based on dive_id (R2, 0.0495, p = 0.007)
#' suggesting that dive location matters more than depth
# but these levels are less significant than raw data

##### NMDS #####
nmds_object <- metaMDS(distance_matrix, distance = "bray", k = 2, trymax = 100)
print(nmds_object$stress)
# nmds stress should be less than 0.2 - it is so that is good
nmds_coords <- as.data.frame(scores(nmds_object, display = "sites"))
# add the scores back into the full dataset
nmds <- cbind(species_matrix, nmds_coords)
# plot the data
ggplot(nmds, aes(x = NMDS1, y = NMDS2, color = dsl_category)) +
  geom_point(size = 2, alpha = 0.8) +
  theme_bw() +
  stat_ellipse()
# NMDS plot also shows strong overlap between depth categories.

#### Double sqr root ####
#' Try again with a double sqrt to see if that changes output any further to further weed out the most common groups
species_matrix.dsqrt <- annotations_bio |>
  filter(!dive_id == "EX1903L2_DIVE14") |> # weed out the outlier of EX1903L2_DIVE14
  group_by(transect_id, taxon) |>
  summarize(count = sum(count, na.rm = TRUE), .groups = "drop") |>
  left_join(transect_stats) |>
  mutate(count_per_min = count / transect_duration_min) |>
  mutate(d.sqrt.count_per_min = sqrt(sqrt(count_per_min))) |>
  select(-c(
    "expedition",
    "transect_start",
    "transect_end",
    "annotations",
    "avg_salinity",
    "avg_o2",
    "avg_temp",
    "annotations_per_min",
    "transect_duration_min",
    "count",
    "count_per_min",
    "avg_lat",
    "avg_long"
  )) |>
  pivot_wider(
    names_from = taxon,
    values_from = d.sqrt.count_per_min,
    values_fill = 0
  )

# create a distance matrix
distance_matrix <- species_matrix.dsqrt |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category")) |>
  vegdist(method = "bray")
# run PERMANOVA
# PERMANOVA on difference between DSL categories
permanova.dsqrt <- adonis2(distance_matrix ~ transect_depth,
  data = species_matrix.dsqrt,
  by = "margin"
)
print(permanova.dsqrt)

##### NMDS #####
nmds_object <- metaMDS(distance_matrix, distance = "bray", k = 2, trymax = 100)
print(nmds_object$stress)
# nmds stress should be less than 0.2 - it is so that is good
nmds_coords <- as.data.frame(scores(nmds_object, display = "sites"))
# add the scores back into the full dataset
nmds <- cbind(species_matrix, nmds_coords)
# plot the data
ggplot(nmds, aes(x = NMDS1, y = NMDS2, color = dsl_category)) +
  geom_point(size = 2, alpha = 0.8) +
  theme_bw() +
  stat_ellipse()
# NMDS plot also shows strong overlap between depth categories.

##### Interpretation####
#' with double square root, can finally see more of a trend in the hist without being blown out by most frequent taxa
#' Similar trend compared to the raw and single square root of data with
#' significant differences between dsl categories (R2 = 0.07219, p = 0.001)
#' and depth (R2 = 0.0445, p = 0.002)
#' and highest R2 attributed to dive_id (R2 = 0.4632, p = 0.001)
#'
#' So which data transformation is best to use???
#' Highest R2 values for raw data...
#' maybe try to see all three against different taxonomic levels to see if more trends can be determined
#'

#' Does this change if we use taxonomic groupings instead?
# Build a data frame for the counts per minute per functional group
# use transect taxa stats

### TAXA GROUP ####
#### Raw values ####
# plot the taxonomic groups to see breakdown visually
taxa_plot <- transect_taxa_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = case_when(
    taxa_group %in% c(
      "Annelida",
      "Other Tunicata",
      "Unidentified organism",
      "Holothuroidea"
    ) ~ "Other",
    taxa_group %in% c("Actinopterygii", "Elasmobranchii") ~ "Fish",
    TRUE ~ taxa_group
  )) |>
  group_by(dsl_category, taxa_group) |>
  summarize(
    annotations_per_min = sum(annotations_per_min, na.rm = TRUE),
    avg_annotations_per_min = mean(annotations_per_min, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(taxa_group = fct_relevel(
    taxa_group,
    "Fish",
    "Crustacea",
    "Cephalapoda",
    "Chaetognatha",
    "Ctenophora",
    "Appendicularia",
    "Siphonophorae",
    "Other Cnidaria",
    "Rhizaria",
    "Other"
  ))

library(paletteer)

ggplot(taxa_plot, aes(x = dsl_category, y = annotations_per_min)) +
  geom_bar(stat = "identity", position = "fill", aes(fill = taxa_group), linewidth = 0.5, color = "black") +
  theme_bw() +
  # scale_fill_paletteer_d("ggthemes::Superfishel_Stone")+
  scale_fill_paletteer_d("ggthemes::Classic_Cyclic") +
  theme_bw() +
  theme(
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    # legend.position = "none"
  ) +
  labs(x = "Depth relative to DSL", y = "Proportion of annotations per minute", fill = "Taxonomic Group")
ggsave(filename = paste0(dir, "/02_plots/annotations_per_minDiversity.png"), dpi = 300, width = 5, height = 4.3, units = "in")

# build the species matrix
taxa_matrix <- transect_taxa_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = case_when(
    taxa_group %in% c(
      "Annelida",
      "Other Tunicata",
      "Unidentified organism",
      "Holothuroidea"
    ) ~ "Other",
    taxa_group %in% c("Actinopterygii", "Elasmobranchii") ~ "Fish",
    TRUE ~ taxa_group
  )) |>
  group_by(dsl_category, taxa_group, dive_id, transect_depth, transect_id) |>
  summarize(
    annotations_per_min = sum(annotations_per_min, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(taxa_group = fct_relevel(
    taxa_group,
    "Fish",
    "Crustacea",
    "Cephalapoda",
    "Chaetognatha",
    "Ctenophora",
    "Appendicularia",
    "Siphonophorae",
    "Other Cnidaria",
    "Rhizaria",
    "Other"
  )) |>
  pivot_wider(
    names_from = taxa_group,
    values_from = annotations_per_min,
    values_fill = 0
  )
# build a distance matrix
distance_matrix_taxa <- taxa_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category")) |>
  vegdist(method = "bray")
# run a permanova
permanova_taxa <- adonis2(distance_matrix_taxa ~ dsl_category,
  data = taxa_matrix,
  by = "margin"
)
print(permanova_taxa)

##### NMDS #####
nmds_object <- metaMDS(distance_matrix_taxa, distance = "bray", k = 2, trymax = 100)
print(nmds_object$stress)
# nmds stress should be less than 0.2 - it is so that is good
nmds_coords <- as.data.frame(scores(nmds_object, display = "sites"))
# add the scores back into the full dataset
nmds <- cbind(taxa_matrix, nmds_coords)
# plot the data
ggplot(nmds, aes(x = NMDS1, y = NMDS2, color = dsl_category)) +
  geom_point(size = 2, alpha = 0.8) +
  theme_bw() +
  stat_ellipse()
# NMDS plot also shows strong overlap between depth categories.

##### Interpretation #####
#' significant difference between dsl_categories based on taxonomic groups (R2 = 0.103, p = 0.004)
#' and transect_depth (r2 = 0.05, p = 0.026)
#' and dive_id (R = 0.55429, p = 0.001)
#' Dive ID still seems to show higher relationship to community composition than depth or DSL category
#' NMDS shows strong overlab between DSL categories still

##### SIMPER #####
#' run a simper to try and tease apart which groups show differences
simper_data <- taxa_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category"))
# SIMPERs do not need a distance matrix... just normal counts
simper <- simper(simper_data, taxa_matrix$dsl_category)
summary(simper) |>
  map_df(~ as.data.frame(.x), .id = "contrast") |>
  filter(p < 0.05)

#' Interpretation of the simper:
#' Crustacea accounts for most of assemblages at all depths
#' Actinopterygii is significantly (p = 0.026) different contributor in above compared to within
#' AND within and below (p = 0.001), with higher contributions to diversity within the DSL compared to below or above
#' Chaetognaths and "other" contribute significantly more to communities above the dsl than below (p = 0.008, p = 0.023, respectively)
#' Significantly higher contributions of rhizaria (p = 0.017), cephalapoda (p = 0.014), and unidentified organisms (p = 0.007)
#' within than below the DSL

#### Sqrt values ####
# plot the taxonomic groups to see breakdown visually
taxa_plot <- taxa_plot |>
  mutate(sqrt.count_per_min = sqrt(annotations_per_min))

ggplot(taxa_plot, aes(x = dsl_category, y = sqrt.count_per_min)) +
  geom_bar(stat = "identity", position = "fill", aes(fill = taxa_group), linewidth = 0.5, color = "black") +
  theme_bw() +
  # scale_fill_paletteer_d("ggthemes::Superfishel_Stone")+
  scale_fill_paletteer_d("ggthemes::Classic_Cyclic") +
  theme_bw() +
  theme(
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    # legend.position = "none"
  ) +
  labs(x = "Depth relative to DSL", y = "Proportional abundance (square-root transformed)", fill = "Taxonomic Group")
ggsave(filename = paste0(dir, "/02_plots/squrt.count_per_minDiversity.png"), dpi = 300, width = 5, height = 4.3, units = "in")


# build the species matrix
taxa_matrix <- transect_taxa_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = case_when(
    taxa_group %in% c(
      "Annelida",
      "Other Tunicata",
      "Unidentified organism",
      "Holothuroidea"
    ) ~ "Other",
    taxa_group %in% c("Actinopterygii", "Elasmobranchii") ~ "Fish",
    TRUE ~ taxa_group
  )) |>
  group_by(dsl_category, taxa_group, dive_id, transect_depth, transect_id) |>
  summarize(
    annotations_per_min = sum(annotations_per_min, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(taxa_group = fct_relevel(
    taxa_group,
    "Fish",
    "Crustacea",
    "Cephalapoda",
    "Chaetognatha",
    "Ctenophora",
    "Appendicularia",
    "Siphonophorae",
    "Other Cnidaria",
    "Rhizaria",
    "Other"
  )) |>
  mutate(sqt.count_per_min = sqrt(annotations_per_min)) |>
  select(-"annotations_per_min") |>
  pivot_wider(
    names_from = taxa_group,
    values_from = sqt.count_per_min,
    values_fill = 0
  )
# build a distance matrix
distance_matrix_taxa <- taxa_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category")) |>
  vegdist(method = "bray")
# run a permanova
permanova_taxa <- adonis2(distance_matrix_taxa ~ dsl_category,
  data = taxa_matrix,
  by = "margin"
)
print(permanova_taxa)

##### NMDS #####
nmds_object <- metaMDS(distance_matrix_taxa, distance = "bray", k = 2, trymax = 100)
print(nmds_object$stress)
# nmds stress should be less than 0.2 - it is so that is good
nmds_coords <- as.data.frame(scores(nmds_object, display = "sites"))
# add the scores back into the full dataset
nmds <- cbind(species_matrix, nmds_coords)
# plot the data
ggplot(nmds, aes(x = NMDS1, y = NMDS2, color = dsl_category)) +
  geom_point(size = 2, alpha = 0.8) +
  theme_bw() +
  stat_ellipse()
# NMDS plot also shows strong overlap between depth categories.

##### Interpretation #####
#' significant differences between DSL categories (R2 = 0.1166, p = 0.001)
#' and depth (R2 = 0.0625, p = 0.004),
#' but still highest R2 attributed to dive_id (R2 = 0.528, p = 0.001)
#' R2 values are higher for the square rooted values here than the raw values
#' NMDS shows strong overlap between depths

##### SIMPER #####
#' run a simper to try and tease apart which groups show differences
simper_data <- taxa_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category"))
# SIMPERs do not need a distance matrix... just normal counts
simper <- simper(simper_data, taxa_matrix$dsl_category)
summary(simper) |>
  map_df(~ as.data.frame(.x), .id = "contrast") |>
  filter(p < 0.05)
## Interpretation of SIMPER ##
#' Crustacea is the dominant contributor at all depths
#' Actinopterygii contribute significantly more within than above (p = 0.001) or below (p =0.002) the DSL
#' Chaetognata and "other" contribute sig more above the DSL than below (p = 0.003, p = 0.027, respectively)
#' Appendicularia contribute sig more below than above the DSL (p = 0.023)
#' Rhizaria contribute sig more within than below the DSL (p = 0.014)

#### Double Sqrt values ####
# plot the taxonomic groups to see breakdown visually
taxa_plot <- taxa_plot |>
  mutate(d.sqrt.count_per_min = sqrt(sqrt.count_per_min))

ggplot(taxa_plot, aes(x = dsl_category, y = d.sqrt.count_per_min)) +
  geom_bar(stat = "identity", position = "fill", aes(fill = taxa_group), linewidth = 0.5, color = "black") +
  theme_bw() +
  # scale_fill_paletteer_d("ggthemes::Superfishel_Stone")+
  scale_fill_paletteer_d("ggthemes::Classic_Cyclic") +
  theme_bw() +
  theme(
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    # legend.position = "none"
  ) +
  labs(x = "Depth relative to DSL", y = "double square root (count per minute)", fill = "Taxonomic Group")
ggsave(filename = paste0(dir, "/02_plots/d.squrt.count_per_minDiversity.png"), dpi = 300, width = 5, height = 4.3, units = "in")


# build the species matrix
taxa_matrix <- transect_taxa_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = case_when(
    taxa_group %in% c(
      "Annelida",
      "Other Tunicata",
      "Unidentified organism",
      "Holothuroidea"
    ) ~ "Other",
    taxa_group %in% c("Actinopterygii", "Elasmobranchii") ~ "Fish",
    TRUE ~ taxa_group
  )) |>
  group_by(dsl_category, taxa_group, dive_id, transect_depth, transect_id) |>
  summarize(
    annotations_per_min = sum(annotations_per_min, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(taxa_group = fct_relevel(
    taxa_group,
    "Fish",
    "Crustacea",
    "Cephalapoda",
    "Chaetognatha",
    "Ctenophora",
    "Appendicularia",
    "Siphonophorae",
    "Other Cnidaria",
    "Rhizaria",
    "Other"
  )) |>
  mutate(d.sqt.count_per_min = sqrt(sqrt(annotations_per_min))) |>
  select(-"annotations_per_min") |>
  pivot_wider(
    names_from = taxa_group,
    values_from = d.sqt.count_per_min,
    values_fill = 0
  )
# build the species matrix
distance_matrix_taxa <- taxa_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category")) |>
  vegdist(method = "bray")
# run a permanova
permanova_taxa <- adonis2(distance_matrix_taxa ~ dsl_category,
  data = taxa_matrix,
  by = "margin"
)
print(permanova_taxa)

##### NMDS #####
nmds_object <- metaMDS(distance_matrix_taxa, distance = "bray", k = 2, trymax = 100)
print(nmds_object$stress)
# nmds stress should be less than 0.2 - it is so that is good
nmds_coords <- as.data.frame(scores(nmds_object, display = "sites"))
# add the scores back into the full dataset
nmds <- cbind(species_matrix, nmds_coords)
# plot the data
ggplot(nmds, aes(x = NMDS1, y = NMDS2, color = dsl_category)) +
  geom_point(size = 2, alpha = 0.8) +
  theme_bw() +
  stat_ellipse()
# NMDS plot also shows strong overlap between depth categories.

##### Interpretation #####
#' significant differences between DSL categories (R2 = 0.097, p = 0.001)
#' and depth (R2 = 0.154, p = 0.003),
#' but still highest R2 attributed to dive_id (R2 = 0.503, p = 0.001)
#' R2 values are similar between transformation type
#' NMDS shows strong overlap between depths

##### SIMPER #####
#' run a simper to try and tease apart which groups show differences
simper_data <- taxa_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category"))
# SIMPERs do not need a distance matrix... just normal counts
simper <- simper(simper_data, taxa_matrix$dsl_category)
summary(simper) |>
  map_df(~ as.data.frame(.x), .id = "contrast") |>
  filter(p < 0.05)
## Interpretation of SIMPER ##
#' sig higher contribution of actinopterygii within than above (p = 0.001) the DSL
#' Appendicularia sig higher contributor below than above dsl (p = 0.004)
#' Siphonophorae, Chaetognatha, and "other" all significantly higher contributors above than below (p = 0.035, 0.013, and 0.036, respectively)
#' Rhizaria higher contributor within than below DSL (p = 0.032)
#' Similar trends for some groups, but don't see the sig difference in Siphonophorae until double sqrt transformation
#'

## SCATTERERS vs non ####
#' What if we further condense groups into meaningful scatterers and non-scatters.
#' Probably best to keep the most dominant taxa separate either way
#' Use "fish" as Actinopterygii and Elasmos ... even though elasmos won't be scatterers either...
#' Keep Crustacea and Chaetognatha since they are dominant groups
#' Keep Siphonophorae and Cephalapoda separate since they can be scatters
#' Lump "Appendicularia, Ctenophora, Other Cnidaria as "other gelatinous taxa"
#' Lump "unidentified organism, Holothuroidea, annelida, rhizaria, and other tunicata under "other"

#### Raw values ####
# plot the taxonomic groups to see breakdown visually
taxa_plot <- transect_taxa_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = case_when(
    taxa_group %in% c("Actinopterygii", "Elasmobranchii") ~ "Fish",
    taxa_group %in% c("Appendicularia", "Ctenophora", "Other Cnidaria") ~ "Other gelatinous taxa",
    taxa_group %in% c("Rhizaria", "Annelida", "Other Tunicata", "Unidentified organism", "Holothuroidea") ~ "Other",
    TRUE ~ taxa_group
  )) |>
  group_by(dsl_category, taxa_group) |>
  summarize(
    annotations_per_min = sum(annotations_per_min, na.rm = TRUE),
    avg_annotations_per_min = mean(annotations_per_min, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(taxa_plot, aes(x = dsl_category, y = annotations_per_min)) +
  geom_bar(stat = "identity", position = "fill", aes(fill = taxa_group), linewidth = 0.5, color = "black") +
  theme_bw() +
  # scale_fill_brewer(palette = "Dark2") +
  theme_bw() +
  theme(
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    # legend.position = "none"
  ) +
  labs(x = "Depth relative to DSL", y = "Proportion of annotations per minute", fill = "Taxonomic Group")

# build the species matrix
taxa_matrix <- transect_taxa_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = case_when(
    taxa_group %in% c("Actinopterygii", "Elasmobranchii") ~ "Fish",
    taxa_group %in% c("Appendicularia", "Ctenophora", "Other Cnidaria") ~ "Other gelatinous taxa",
    taxa_group %in% c("Rhizaria", "Annelida", "Other Tunicata", "Unidentified organism", "Holothuroidea", "Other") ~ "Other",
    TRUE ~ taxa_group
  )) |>
  group_by(transect_id, dive_id, transect_depth, taxa_group, dsl_category) |>
  summarize(
    annotations_per_min = sum(annotations_per_min, na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_wider(
    names_from = taxa_group,
    values_from = annotations_per_min,
    values_fill = 0
  )
# build a distance matrix
distance_matrix_taxa <- taxa_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category")) |>
  vegdist(method = "bray")
# run a permanova
permanova_taxa <- adonis2(distance_matrix_taxa ~ transect_depth,
  data = taxa_matrix,
  by = "margin"
)
print(permanova_taxa)

##### NMDS #####
nmds_object <- metaMDS(distance_matrix_taxa, distance = "bray", k = 2, trymax = 100)
print(nmds_object$stress)
# nmds stress should be less than 0.2 - it is so that is good
nmds_coords <- as.data.frame(scores(nmds_object, display = "sites"))
# add the scores back into the full dataset
nmds <- cbind(species_matrix, nmds_coords)
# plot the data
ggplot(nmds, aes(x = NMDS1, y = NMDS2, color = dsl_category)) +
  geom_point(size = 2, alpha = 0.8) +
  theme_bw() +
  stat_ellipse()
# NMDS plot also shows strong overlap between depth categories.

##### Interpretation #####
#' significant difference between dsl_categories based on taxonomic groups (R2 = 0.107, p = 0.003)
#' and transect_depth (r2 = 0.05, p = 0.022)
#' and dive_id (R = 0.55813, p = 0.001)
#' Dive ID still seems to show higher relationship to community composition than depth or DSL category
#' NMDS shows strong overlap between DSL categories still
#' values are nearly identical to the broader functional group distinctions -- it does not appear to matter that we collapsed anything down

##### SIMPER #####
#' run a simper to try and tease apart which groups show differences
simper_data <- taxa_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category"))
# SIMPERs do not need a distance matrix... just normal counts
simper <- simper(simper_data, taxa_matrix$dsl_category)
summary(simper) |>
  map_df(~ as.data.frame(.x), .id = "contrast") |>
  filter(p < 0.05)

#' Interpretation of the simper:
#' Crustacea accounts for most of assemblages at all depths
#' Actinopterygii is significantly (p = 0.024) different contributor in above compared to within
#' AND within and below (p = 0.001), with higher contributions to diversity within the DSL compared to below or above
#' Chaetognaths contribute significantly more to communities above the dsl than below (p = 0.013)
#' Significantly higher contributions of cephalapoda (p = 0.011) within than below the DSL
#'
#' These values largely mimic what we saw for the last grouping as well, but we see less information about some groups like "rhizaria"

#### Sqrt values ####
# plot the taxonomic groups to see breakdown visually
taxa_plot <- transect_taxa_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = case_when(
    taxa_group %in% c("Actinopterygii", "Elasmobranchii") ~ "Fish",
    taxa_group %in% c("Appendicularia", "Ctenophora", "Other Cnidaria") ~ "Other gelatinous taxa",
    taxa_group %in% c("Rhizaria", "Annelida", "Other Tunicata", "Unidentified organism", "Holothuroidea") ~ "Other",
    TRUE ~ taxa_group
  )) |>
  group_by(dsl_category, taxa_group) |>
  summarize(
    annotations_per_min = sum(annotations_per_min, na.rm = TRUE),
    avg_annotations_per_min = mean(annotations_per_min, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(sqrt.count_per_min = sqrt(annotations_per_min))

ggplot(taxa_plot, aes(x = dsl_category, y = sqrt.count_per_min)) +
  geom_bar(stat = "identity", position = "fill", aes(fill = taxa_group), linewidth = 0.5, color = "black") +
  theme_bw() +
  scale_fill_brewer(palette = "Dark2") +
  theme_bw() +
  theme(
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    # legend.position = "none"
  ) +
  labs(x = "Depth relative to DSL", y = "Proportion of sqrt(annotations per minute)", fill = "Taxonomic Group")

# build the species matrix
taxa_matrix <- transect_taxa_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = case_when(
    taxa_group %in% c("Actinopterygii", "Elasmobranchii") ~ "Fish",
    taxa_group %in% c("Appendicularia", "Ctenophora", "Other Cnidaria") ~ "Other gelatinous taxa",
    taxa_group %in% c("Rhizaria", "Annelida", "Other Tunicata", "Unidentified organism", "Holothuroidea", "Other") ~ "Other",
    TRUE ~ taxa_group
  )) |>
  group_by(transect_id, dive_id, transect_depth, taxa_group, dsl_category) |>
  mutate(sqrt.count_per_min = sqrt(annotations_per_min)) |>
  summarize(
    sqrt.count_per_min = sum(sqrt.count_per_min, na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_wider(
    names_from = taxa_group,
    values_from = sqrt.count_per_min,
    values_fill = 0
  )
# build a distance matrix
distance_matrix_taxa <- taxa_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category")) |>
  vegdist(method = "bray")
# run a permanova
permanova_taxa <- adonis2(distance_matrix_taxa ~ transect_depth,
  data = taxa_matrix,
  by = "margin"
)
print(permanova_taxa)

##### NMDS #####
nmds_object <- metaMDS(distance_matrix_taxa, distance = "bray", k = 2, trymax = 100)
print(nmds_object$stress)
# nmds stress should be less than 0.2 - it is so that is good
nmds_coords <- as.data.frame(scores(nmds_object, display = "sites"))
# add the scores back into the full dataset
nmds <- cbind(species_matrix, nmds_coords)
# plot the data
ggplot(nmds, aes(x = NMDS1, y = NMDS2, color = dsl_category)) +
  geom_point(size = 2, alpha = 0.8) +
  theme_bw() +
  stat_ellipse()
# NMDS plot also shows strong overlap between depth categories.

##### Interpretation #####
#' significant differences between DSL categories (R2 = 0.12592, p = 0.001)
#' and depth (R2 = 0.05431, p = 0.015),
#' but still highest R2 attributed to dive_id (R2 = 0.55096, p = 0.001)
#' NMDS shows strong overlap between depths
#' again, these values are nearly identical to those for the last taxonomic grouping

##### SIMPER #####
#' run a simper to try and tease apart which groups show differences
simper_data <- taxa_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category"))
# SIMPERs do not need a distance matrix... just normal counts
simper <- simper(simper_data, taxa_matrix$dsl_category)
summary(simper) |>
  map_df(~ as.data.frame(.x), .id = "contrast") |>
  filter(p < 0.05)
## Interpretation of SIMPER ##
#' Crustacea is the dominant contributor at all depths
#' Fish contribute significantly more within than above (p = 0.001) or below (p =0.002) the DSL
#' Chaetognata contribute sig more above the DSL than below (p = 0.01)
#' Similar trends but lose contributions from rhizaria, ctenophora, and "other"

#### Double Sqrt values ####
# plot the taxonomic groups to see breakdown visually
taxa_plot <- transect_taxa_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = case_when(
    taxa_group %in% c("Actinopterygii", "Elasmobranchii") ~ "Fish",
    taxa_group %in% c("Appendicularia", "Ctenophora", "Other Cnidaria") ~ "Other gelatinous taxa",
    taxa_group %in% c("Rhizaria", "Annelida", "Other Tunicata", "Unidentified organism", "Holothuroidea") ~ "Other",
    TRUE ~ taxa_group
  )) |>
  group_by(dsl_category, taxa_group) |>
  summarize(
    annotations_per_min = sum(annotations_per_min, na.rm = TRUE),
    avg_annotations_per_min = mean(annotations_per_min, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(d.sqrt.count_per_min = sqrt(sqrt(annotations_per_min)))

ggplot(taxa_plot, aes(x = dsl_category, y = d.sqrt.count_per_min)) +
  geom_bar(stat = "identity", position = "fill", aes(fill = taxa_group), linewidth = 0.5, color = "black") +
  theme_bw() +
  scale_fill_brewer(palette = "Dark2") +
  theme_bw() +
  theme(
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    # legend.position = "none"
  ) +
  labs(x = "Depth relative to DSL", y = "Proportion of sqrt(sqrt(annotations per minute))", fill = "Taxonomic Group")

# build the species matrix
taxa_matrix <- transect_taxa_stats |>
  filter(!dive_id == "EX1903L2_DIVE14") |>
  mutate(taxa_group = case_when(
    taxa_group %in% c("Actinopterygii", "Elasmobranchii") ~ "Fish",
    taxa_group %in% c("Appendicularia", "Ctenophora", "Other Cnidaria") ~ "Other gelatinous taxa",
    taxa_group %in% c("Rhizaria", "Annelida", "Other Tunicata", "Unidentified organism", "Holothuroidea", "Other") ~ "Other",
    TRUE ~ taxa_group
  )) |>
  group_by(transect_id, dive_id, transect_depth, taxa_group, dsl_category) |>
  mutate(d.sqrt.count_per_min = sqrt(sqrt(annotations_per_min))) |>
  summarize(
    d.sqrt.count_per_min = sum(d.sqrt.count_per_min, na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_wider(
    names_from = taxa_group,
    values_from = d.sqrt.count_per_min,
    values_fill = 0
  )
# build a distance matrix
distance_matrix_taxa <- taxa_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category")) |>
  vegdist(method = "bray")
# run a permanova
permanova_taxa <- adonis2(distance_matrix_taxa ~ dsl_category,
  data = taxa_matrix,
  by = "margin"
)
print(permanova_taxa)

##### NMDS #####
nmds_object <- metaMDS(distance_matrix_taxa, distance = "bray", k = 2, trymax = 100)
print(nmds_object$stress)
# nmds stress should be less than 0.2 - it is so that is good
nmds_coords <- as.data.frame(scores(nmds_object, display = "sites"))
# add the scores back into the full dataset
nmds <- cbind(species_matrix, nmds_coords)
# plot the data
ggplot(nmds, aes(x = NMDS1, y = NMDS2, color = dsl_category)) +
  geom_point(size = 2, alpha = 0.8) +
  theme_bw() +
  stat_ellipse()
# NMDS plot also shows strong overlap between depth categories.

##### Interpretation #####

##### SIMPER #####
#' run a simper to try and tease apart which groups show differences
simper_data <- taxa_matrix |>
  select(-c("transect_id", "dive_id", "transect_depth", "dsl_category"))
# SIMPERs do not need a distance matrix... just normal counts
simper <- simper(simper_data, taxa_matrix$dsl_category)
summary(simper) |>
  map_df(~ as.data.frame(.x), .id = "contrast") |>
  filter(p < 0.05)
## Interpretation of SIMPER ##
#' Crustacea is the dominant contributor at all depths
#' Fish contribute significantly more within than above (p = 0.001) or below (p =0.002) the DSL
#' Chaetognata contribute sig more above the DSL than below (p = 0.01)
#' Similar trends but lose contributions from rhizaria, ctenophora, and "other"


## Initial thoughts on which to use ####
#' All of the runs provide similar significance levels so it probalby doesn't matter too much
#' Check with Al to see if it is best practice to get to a more normal distribution before running PERMANOVA
#' If so, then need to double square root
#' if not, then may opt for untransformed data because the abundant taxa are still important!
#' Did not run any SIMPERs on the full taxanomic list because it was so long...
#' but may be relevant?
#' Since the generic taxonomic groups and the groupings to lump "scatters" returned nearly identical data,
#' may be best to keep the categorization with 15 groups so we can see more details about some groups
