#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#                PIKA SURVEYS
#       Isabel C Barrio (isabel@lbhi.is)
#                Oct 21, 2026
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# this script loads the datasets and cleans up and homogenizes 
# haypile info (labels) for pika surveys at Pika Camp

# this script retrieves information on patch/plot names and habitats,
# and patch locations (geographical coordinates)

set.seed(132)

# libraries ----
# load libraries to use in the analyses
library(tidyverse)
library(readxl)
library(lubridate)

library(data.table)
library(sf)

# load data ----
# pika trapping data 
pika_territories_raw <- read_excel("data/Haypile summary1995_2011_sync'd to GIS_FINAL_20111209_WITH_ACTIVE_HPS.xlsx", 
                                   sheet = "Base Data") |> 
  select(-GRID_LOC...5) |> # remove duplicated variable
  filter(!is.na(GRID_LOC...1))

pika_territories_raw |> filter(!GRID_LOC...1 == GRID_LOC...5)

hp_surveys_raw <- read_excel("data/haypile surveys 2011-2014 ICB.xlsx", sheet = "HP_survey_data")

    # check if there are repeated values for haypiles
    hp_surveys_raw %>% 
      count(grid_location) %>%
        filter(n > 1)
    
    # there is actually one duplicated haypile, from the ones labelled "unmarked/..."
    hp_surveys_raw2 <- hp_surveys_raw |> 
      filter(is.na(grid_location) | is.na(additional_notes) | # avoid dropping rows with NAs for both variables
               !(grid_location == "p56" & additional_notes == "unmarked/unclear/new haypiles"))

    

# useful functions ----
# create a function to fix dates
convert_date <- function(x) {
                  x <- trimws(as.character(x))
                    result <- rep(as.Date(NA), length(x))

  # identify Excel serial dates and convert to date
  is_serial <- grepl("^[0-9]+(\\.[0-9]+)?$", x) & !is.na(x) & x != ""
    result[is_serial] <- as.Date(as.numeric(x[is_serial]), origin = "1899-12-30")

  # parse dates stored as text and convert to date
  is_text <- !is_serial & !is.na(x) & x != ""
    result[is_text] <- as.Date(parse_date_time(x[is_text],
        orders = c("d-b-y", "d-b-Y", "d.m.Y", "d.m.y", "Y-m-d", "d/m/Y"),
        quiet = TRUE))

  result
}

# clean up data ----
hp_surveys <- hp_surveys_raw |> 
  # convert date columns to character for pivoting the dataset
  mutate(across(matches("^date_\\d{4}$"), as.character)) |> 
  # make longer dataset to fix columns 
  pivot_longer(cols = matches("^(actv|date|observations)_\\d{4}$"),
               names_to = c(".value", "year"),
               names_pattern = "(.*)_(\\d{4})") |> 
    mutate(year = as.integer(year),
           date_new = convert_date(hp_surveys$date)) |> 
  # fix dates that have wrong years
  mutate(date_new = update(date_new, year = year))
  

hp_surveys %>%
  filter(!is.na(date),
         trimws(as.character(date)) != "",
         is.na(date_new))


str(hp_surveys$date)
head(hp_surveys$date, 20)

hp_surveys |> distinct(grid_location)




#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# patch info data ----
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# formatting and compiling the patch_info data, including location

# function to convert UTM to WGS84 latitude/longitude
# zone = UTM zone number (e.g., 33, 35)
utm_to_wgs84 <- function(df, zone) {
  epsg <- 32600 + as.integer(zone)
  
  # use 'LAT' as Easting (X) and 'LON' as Northing (Y) because the columns are swapped in ADV_2024
  coords <- data.frame(x = df$LON, y = df$LAT)
  points_sf <- st_as_sf(coords, coords = c("x", "y"), crs = epsg)
  
  points_wgs84 <- st_transform(points_sf, crs = 4326)
  latlon <- st_coordinates(points_wgs84)
  
  # overwrite with correct WGS84 coordinates
  df$LON <- latlon[, 1]  # Longitude
  df$LAT <- latlon[, 2]  # Latitude
  
  return(df)
}

# patches refer to sampling blocks within a site 
# (generally 3 patches per habitat per site)

# formatting and compiling the patch_info data
patch_loc <- paths %>%
  map_df(~ {
    df <- read_excel(.x, sheet = "patch_info") %>%
      mutate(utm_zone = case_when(site == "ADV" ~ 33, site == "NAR" ~ 23, 
                                  TRUE ~ NA_real_))
    
    # convert UTM if LAT is likely in UTM and zone is available
    if (max(suppressWarnings(as.numeric(df$LAT)), na.rm = TRUE) > 100000 &&
        !is.na(df$utm_zone[1])) {
      df <- utm_to_wgs84(df, zone = df$utm_zone[1])
    }
    
    df %>%
      mutate(field.code.patch = as.character(field.code.patch),
             LAT = as.numeric(LAT),
             LON = as.numeric(LON),
        date = parse_date_time(date, orders = c("dmy", "ymd", "Ymd")),
        logger.installation = as.character(logger.installation),
        logger.installation = na_if(logger.installation, "NA"),
        logger.installation = na_if(logger.installation, ""),
        logger.installation = parse_date_time(logger.installation, orders = c("dmy", "d.m.Y", "ymd", "Ymd"))
      )
  }) %>% 
  # manually fix some errors
  mutate(LAT = case_when(site == "GOL" ~ LAT * -1, TRUE ~ LAT),
         LON = case_when(site == "GOL" ~ LON * -1, 
                         patch %in% c("ICE_W1", "ICE_W2", "ICE_W3") ~ LON * -1,
                           TRUE ~ LON)) %>% 
  dplyr::select(1:8) %>% 
  mutate(across(c(1:3), ~ tolower(.))) %>% 
  # keep only info on LAT/LON for merge below with patch_info
  dplyr::select(patch, LAT, LON)


patch_info <- paths %>%
  map_df(~ read_excel(.x, sheet = "patch_info") %>%
           mutate(field.code.patch = as.character(field.code.patch)) %>% 
           dplyr::select(site, patch, field.code.patch, habitat)) %>% 
  mutate(across(where(is.character), tolower)) %>% 
  rename(habitat_description = habitat) %>% 
  mutate(habitat = str_sub(patch, 1, 5)) %>% 
  # need to fix manually the habitat column for vje and kom
  mutate(habitat = case_when(
    site == "kom" & habitat_description == "meadow" ~ "kom_m",
    site == "kom" & habitat_description == "heath" ~ "kom_h",
    site == "vje" & habitat_description == "meadow" ~ "vje_m",
    site == "vje" & habitat_description == "heath" ~ "vje_h",
    TRUE ~ habitat)) %>% 
  left_join(patch_loc, by = "patch")


write.csv(patch_info, "./data/patch_info.csv", row.names = FALSE)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# plot info data ----
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# within each patch, 4 1x1 m plots were sampled (biomass, plant nutrient content)
# here we format and compile plot_info data (naming). For experimental sites
# often more plots were surveyed per patch
plot_info <- paths %>%
  map_df(~ readxl::read_excel(.x, sheet = "plot_info") %>%
           mutate(source_file = .x)) %>%
  # add column with site name
    separate(source_file, c(NA, NA, NA, "site_names"), sep = "/") %>%
    separate(site_names, c("site", NA), sep = "_") %>%
    mutate(across(where(is.character), tolower)) %>%
    relocate(site, .before = patch) %>% 
  # remove extra columns (LAT and LON added for some sites)
    dplyr::select(site, patch, plot, field.code.plot) %>% 
  # fix plot name for adv_d2 and adv_d3
  mutate(plot = case_when(
    patch == "adv_d3" ~ str_replace_all(plot, "adv_d2", "adv_d3"),
    patch == "adv_d2" ~ str_replace_all(plot, "adv_d1", "adv_d2"),
    TRUE ~ plot))

write.csv(plot_info, "./data/plot_info.csv", row.names = FALSE)
