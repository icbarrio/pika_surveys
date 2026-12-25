#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#                PIKA SURVEYS
#       Isabel C Barrio (isabel@lbhi.is)
#                Oct 21, 2026
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# this script loads the datasets and cleans up and homogenizes 
# haypile info (labels) for pika surveys at Pika Camp

# Qs for Dave
# 1) are vacant territories recorded in 1995-2011? if a haypile has no row in a given year, 
#    was it empty or not monitored?
# 2) how did haypiles enter the study? If they were added only when occupied, 
#    early occupancy will look inflated and can create a false decline.

set.seed(132)

# libraries ----
# load libraries to use in the analyses
library(tidyverse)
library(readxl)
library(lubridate)
library(janitor)
library(glmmTMB)


# useful functions ----
# remove all spaces and convert to upper case
clean_id <- function(x) str_to_upper(str_remove_all(x, "\\s"))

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


# load data ----
## 1) pika trapping data (1995-2011) ----
pika_territories_raw <- read_excel("data/haypile_summary_1995-2011.xlsx", 
                                   sheet = "Base Data") |> 
  select(-GRID_LOC...5) |>        # remove duplicated variable
  filter(!is.na(GRID_LOC...1)) |> # remove empty rows
  clean_names() |>                # clean column names
    rename(grid_loc = grid_loc_1) |> 
  mutate(grid_loc = clean_id(grid_loc)) # clean grid_loc

# do haypiles and pika territories correspond one-to-one? zero rows in both = yes
pika_territories_raw |> distinct(grid_loc, pika_terr) |> count(grid_loc) |> filter(n > 1)
pika_territories_raw |> distinct(grid_loc, pika_terr) |> count(pika_terr) |> filter(n > 1) 
    # 124 territories have multiple haypiles
  
# some of the 124 may just be haypiles used in different years
pika_territories_raw |>
    distinct(year, pika_terr, grid_loc) |>
    count(year, pika_terr) |> filter(n > 1) # shows 234 cases


## 2) haypile summary for 2010 ----
hp_summary_2010 <- read_excel("data/haypile_summary_2010.xlsx") |> 
  clean_names() |> 
    rename(grid_loc = grid_location,
           active_2008 = active_in_2008) |> 
  mutate(grid_loc = clean_id(grid_loc)) # clean grid_loc

# haypiles in the 2010 file that are missing from the main one
anti_join(hp_summary_2010, pika_territories_raw, by = "grid_loc") # 107 haypiles missing from main database

# cross calibration (2010 vs 1995-2011)
hp2010_long <- hp_summary_2010 |>
  select(grid_loc, active_2008:active_2010) |>
  pivot_longer(-grid_loc, names_to = "year", names_prefix = "active_",
               names_transform = list(year = as.integer),
               values_to = "status")

terr <- pika_territories_raw |>
  distinct(grid_loc, year) |>
  mutate(in_terr = TRUE)

hp2010_long |>
  left_join(terr, by = c("grid_loc", "year")) |>
  mutate(in_terr = coalesce(in_terr, FALSE)) |>
  count(year, status, in_terr)

## 3) haypile surveys 2011-2015 and 2024 ----
hp_surveys_raw <- read_excel("data/haypile_surveys_2011-2015_2024_ICB.xlsx", sheet = "HP_survey_data") |> 
  clean_names() |> 
  mutate(grid_loc = clean_id(grid_loc)) # clean grid_loc

    # check if there are repeated values for haypiles
    hp_surveys_raw |> count(grid_location) |> filter(n > 1)

hp_surveys <- hp_surveys_raw |> 
  # convert date columns to character for pivoting the dataset
  mutate(across(matches("^date_\\d{4}$"), as.character)) |> 
  # make longer dataset to fix columns 
  select(-additional_notes, -gps_point_2024, -matching) |> 
  pivot_longer(cols = matches("^(actv|date|observations)_\\d{4}$"),
               names_to = c(".value", "year"),
               names_pattern = "(.*)_(\\d{4})") |> 
    mutate(year = as.integer(year),
           date_new = convert_date(date)) |> 
  # fix dates that have wrong years
  mutate(date_new = update(date_new, year = year))
 

 
glimpse(pika_territories_raw)
glimpse(hp_summary_2010)
glimpse(hp_surveys)




# plot haypile timeline ----
records <- bind_rows(
  pika_territories_raw |>
    mutate(grid_loc = clean_id(grid_loc)) |>
    distinct(grid_loc, section, year) |>
    mutate(status = "active", method = "territory"),
  hp_surveys |>
    filter(!is.na(actv)) |>
    transmute(grid_loc = clean_id(grid_location), section, year,
              status = if_else(actv == 1, "active", "inactive"),
              method = "haypile"))

keep <- unique(pika_territories_raw$section)

# check the rows with no section before they get dropped
hp_surveys |> filter(is.na(section)) |> distinct(grid_location)

records_core <- records |> filter(section %in% keep)

(p <- records_core |>
  mutate(grid_loc = fct_reorder(grid_loc, year, .fun = min, .desc = TRUE)) |>
  ggplot(aes(year, grid_loc)) +
  geom_line(aes(group = grid_loc), colour = "grey80") +
  geom_point(aes(colour = method, shape = status)) +
  scale_shape_manual(values = c(active = 16, inactive = 1)) +
  facet_grid(section ~ ., scales = "free_y", space = "free_y"))

ggsave("haypile_timeline.png", p, width = 10, height = 40, limitsize = FALSE)

# How many haypiles first appear in each year?
records |>
  group_by(grid_loc) |>
  summarise(first_year = min(year)) |>
  count(first_year) |> print(n= 25)

records_core |>
  group_by(grid_loc) |>
  summarise(first_year = min(year),
            first_status = if_else(any(status[year == min(year)] == "active"),
                           "active", "inactive")) |>
  count(first_year, first_status) |> print(n= 25)



# some preliminary analysis ----
# keeping the two periods separate at first
# 1) build yearly 0/1 table 
# for 1995-2011 we assume that once a haypile first appears, it was checked 
# every year through 2011, so a missing record means inactive --> TO BE CONFIRMED
# also, we drop each haypile's first year, which is active by definition.
terr_rec <- records_core |> filter(method == "territory")

period1 <- terr_rec |>
  # find the first year in which haypile was recorded
  group_by(grid_loc, section) |> 
    summarise(first = min(year), .groups = "drop") |>
  # drop haypiles only recorded in 2011 (once)
  filter(first < 2011) |>
  # for each haypile give sequence of years except first year
  # for example for first = 2007, it gives 2008, 2009, 2010 and 2011.
  # map() applies a function to each value and returns a list, 
  # then unnest spreads the list into one row per year
  mutate(year = map(first, \(f) seq(f + 1, 2011))) |>
    unnest(year) |>
  # attach records that exist, a matching record gives 1, otherwise 0 
  left_join(select(terr_rec, grid_loc, year, status), by = c("grid_loc", "year")) |>
  mutate(occupied = as.integer(!is.na(status)),
         year_f = factor(year))

period2 <- records_core |>
  filter(method == "haypile", 
         grid_loc %in% period1$grid_loc) |> # keep only haypiles that were surveyed in the first period
  mutate(occupied = as.integer(status == "active"))

period2_all <- records_core |>
  filter(method == "haypile") |> # keep all haypiles
  mutate(occupied = as.integer(status == "active"))


# 2) plot before modelling
bind_rows(mutate(period1, method = "territories"),
          mutate(period2_all, method = "haypiles")) |>
  group_by(method, section, year) |>
  summarise(prop = mean(occupied, na.rm = TRUE), n = n(), .groups = "drop") |>
  ggplot(aes(year, prop, colour = method)) +
  geom_point(aes(size = n)) +
  geom_line() +
  scale_colour_manual(values = c(territories = "#6A3D9A", haypiles = "#C99700")) +
  facet_wrap(~ section)

# check 2011 in the two periods
inner_join(period1 |> filter(year == 2011) |> select(grid_loc, territory = occupied),
           period2 |> filter(year == 2011) |> select(grid_loc, haypile = occupied),
  by = "grid_loc") |>
  count(territory, haypile)
# reading the table (0 = inactive, 1 = active), as detected in period 1 and period2
# the two periods agree for all 246 haypiles - suspiciously perfect! are the two datasets independent?
# the higher occupancy rates in 2011 are probably because of haypiles in period1 that were not surveyed in 2011

missing <- setdiff(period1$grid_loc,
                   period2$grid_loc[period2$year == 2011])

# are they in the survey file at all?
table(missing %in% clean_id(hp_surveys$grid_location))

# when were they last recorded in the territory data?
terr_rec |>
  filter(grid_loc %in% missing) |>
  group_by(grid_loc) |>
  summarise(last_year = max(year)) |>
  count(last_year)

terr_rec |>
  filter(grid_loc %in% missing) |>
  group_by(grid_loc, section) |>
  summarise(last_year = max(year), .groups = "drop") |>
  count(section, last_year) |>
  pivot_wider(names_from = section, values_from = n, values_fill = 0) |>
  arrange(last_year)

terr_rec |>
  count(section, year) |>
  ggplot(aes(year, n)) +
  geom_col() +
  geom_vline(xintercept = 2003.5, linetype = "dashed") +
  facet_wrap(~ section)

# hp_summary_2010 can help here too
hp_summary_2010 |>
  mutate(grid_loc = clean_id(grid_loc)) |>
  filter(grid_loc %in% missing) |>
  count(active_2008, active_2009, active_2010)

# 3) model each period
m1 <- glmmTMB(occupied ~ I(year - 2003) + section +
                (1 | grid_loc) + (1 | year_f),
              family = binomial, data = period1)

m2 <- glmmTMB(occupied ~ factor(year) + section + (1 | grid_loc),
              family = binomial, data = period2)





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
