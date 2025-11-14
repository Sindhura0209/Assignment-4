 =============================================================================
# Script: EJ.R
# Purpose: Produce a map that shows a spatial aspect of my Atlas.ti MEPC 83 data
# Author: Sindhura
# Date: 13 November 2025
# =============================================================================
# SET UP:
# 1. Load required packages

install.packages("countrycode")
install.packages("rnaturalearthdata")

library(tidyverse)
library(readxl) # For reading Excel files
library(countrycode) # For mapping submitter names to standard country names

library(rnaturalearth)
library(sf)
 
library(ggplot2)
library(ggspatial)  # For north arrow and scale bar
# 2. Load data

country_data <- read_excel("data/raw/MEPC 83_Files names.xlsx")  # Read the Excel file into a data frame

# 3. Inspect data
names(country_data)
colnames(country_data)

# =============================================================================
# PROCESSING:
# 4. Pull the column containing the PDF filenames
files <- country_data$`File Name`  # Extract the 'File Name' column as a vector

# 5. Extract text inside parentheses (submitters/organizations)
raw_submitters <- str_extract(files, "\\((.*?)\\)") %>%  # Extract everything between '(' and ')'
  str_remove_all("[()]")                                 # Remove the parentheses themselves

# 6. Split multiple submitters separated by commas or 'and' into individual names
submitters <- raw_submitters %>%
  str_split(",|and") %>%  # Split strings by comma or 'and'
  unlist() %>%            # Flatten the list into a vector
  str_trim()              # Remove extra whitespace from names

# 7. Identify which submitters are actual countries
countries_detected <- countrycode(
  submitters,             # Vector of submitter names
  origin = "country.name", # Use country name as input
  destination = "country.name" # Standardized country name as output
)

# 8. Remove non-country entries (organizations) and sort
country_list <- countries_detected %>%
  discard(is.na) %>%  # Remove NAs (non-country submitters)
  unique() %>%        # Keep only unique country names
  sort()              # Sort alphabetically

# 9. View the final list of countries
country_list

# 10. Get world countries as sf object
world <- ne_countries(scale = "medium", returnclass = "sf")

# 11. Keep only countries in your list
countries_sf <- world %>%
  filter(admin %in% country_list)

# =============================================================================
# Visualization:

ggplot() +
  geom_sf(data = world, fill = "gray90", color = "white") +   # Base world map
  geom_sf(data = countries_sf, fill = "darkgreen", color = "black") +  # Highlight selected countries
  annotation_scale(location = "bl", width_hint = 0.3) +       # Scale bar at bottom left
  annotation_north_arrow(location = "tl", style = north_arrow_fancy_orienteering()) + # North arrow top left
  labs(title = "Countries Submitting Documents on IMO NET Zero Framework at MEPC 83",
       caption = "Data source: IMOdocs") +
  theme_minimal()

# export map

ggsave("results/img/mepc_countries_map.png", width = 8, height = 6, dpi = 300)
