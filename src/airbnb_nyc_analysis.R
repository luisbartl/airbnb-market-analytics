# =============================================================================
# Programming for Data Analytics (WS 2026/27) - NYC Airbnb Price Gap Decomposition (Portfolio Pipeline)
# Airbnb listings in New York City: Is Manhattan expensive because of where it is
# or because of what it offers?
#
# This file contains the complete code of the report:
#   PART 1  Data cleaning, new variables and analysis sample
#   PART 2  All figures, tables and numbers of the report, in the order of the report
#
# How to run: open "AirBnB Assignment.Rproj" in RStudio first. This sets the
# working directory to the project folder, which contains
#   code/            this script
#   data/            airbnb_data.csv (raw data) and nyc_borough_outlines.csv
#                    (borough outlines for the map)
#   Latex_Template/  the LaTeX report (this is the folder that is zipped)
# Figures (PDF) and tables (.tex) are written directly into
# Latex_Template/Figures/ and Latex_Template/Tables/, so that the LaTeX folder
# is complete on its own. Everything LaTeX does not need (PNG previews, CSV
# versions of the tables, key_numbers.csv) is written to output/.
# The whole file runs in under a minute.
# Packages: tidyverse, sandwich, lmtest, knitr
# =============================================================================

# -----------------------------------------------------------------------------
# PATHS - every file and folder path of this script, in one place.
# All paths are relative to the project folder (working directory).
# Nothing below this block contains a hard-coded path.
# -----------------------------------------------------------------------------
# Input
path_raw_data     <- "data/airbnb_data.csv"            # raw Airbnb listings
path_outlines     <- "data/nyc_borough_outlines.csv"   # borough outlines for the map

# Output for LaTeX: the report includes exactly these two folders
dir_latex_figures <- "Latex_Template/Figures"          # figure PDFs
dir_latex_tables  <- "Latex_Template/Tables"           # tables as .tex

# Output that LaTeX does not need
dir_output        <- "output"
dir_figures_png   <- file.path(dir_output, "figures_png")   # PNG previews with title
dir_tables_csv    <- file.path(dir_output, "tables_csv")    # CSV versions of the tables
path_key_numbers  <- file.path(dir_output, "key_numbers.csv")   # numbers quoted in the text

# Working directory check: all paths are relative to the project folder
if (!file.exists(path_raw_data)) {
  stop("Wrong working directory: ", path_raw_data, " not found. ",
       "Open 'AirBnB Assignment.Rproj' in RStudio (or use setwd() to go to the project folder).")
}


# #############################################################################
# PART 1: DATA CLEANING
# #############################################################################

# =============================================================================
# DATA CLEANING
# Merged cleaning code of three team members (identifiers and location; offer
# variables; supplementary variables).
#
# Structure
#   1-3  Load the raw data and clean every variable (check -> clean -> control)
#   4    New variables, built from the cleaned data (one block per variable)
#   5    Analysis sample (filter rules)
# Result:
#   airbnb_clean   all listings, cleaned, plus the new variables from section 4
#   airbnb_sample  analysis sample after the filter rules in section 5
# The raw CSV is only read, never changed.
# =============================================================================


# 0 Packages ----
# Packages of the whole script (knitr is called directly as knitr::kable)
# install.packages(c("tidyverse", "sandwich", "lmtest", "knitr"))   # once per computer
library(tidyverse)
library(sandwich)   # clustered standard errors
library(lmtest)     # coefficient tests with these standard errors


# 1 Load data ----
# IDs are read as text: they are labels, not quantities.
# Empty cells become NA.
airbnb_raw <- read_csv(path_raw_data,
                       col_types = cols(id = col_character(),
                                        host_id = col_character(),
                                        .default = col_guess()),
                       na = c("", "NA"),
                       show_col_types = FALSE)

# Parsing problems (e.g. text in a numeric column)? Empty table = none
problems(airbnb_raw)


# 2 First overview ----

## 2.1 Size, structure, summary statistics ----
dim(airbnb_raw)       # rows and columns
glimpse(airbnb_raw)   # columns, data types, first values
summary(airbnb_raw)

## 2.2 Missing values ----
# NAs per column (only columns with NAs)
na_counts <- colSums(is.na(airbnb_raw))
na_counts[na_counts > 0]


# 3 Pre-processing ----

## 3.1 id: check ----
sum(is.na(airbnb_raw$id))                                   # missing ids
sum(duplicated(airbnb_raw$id))                              # duplicated ids
sum(is.na(suppressWarnings(as.numeric(airbnb_raw$id))))     # non-numeric ids
sum(duplicated(airbnb_raw))                                 # exact duplicate rows

## 3.1 id: clean ----
# Remove exact duplicate rows and rows without a unique id
airbnb_clean <- airbnb_raw %>%
  distinct() %>%
  filter(!is.na(id)) %>%
  distinct(id, .keep_all = TRUE)

## 3.1 id: control ----
nrow(airbnb_raw) - nrow(airbnb_clean)   # removed rows


## 3.2 name and host_name: check ----
sum(is.na(airbnb_raw$name))                                               # missing
sum(airbnb_raw$name != str_squish(airbnb_raw$name), na.rm = TRUE)         # double spaces
sum(is.na(airbnb_raw$host_name))
sum(airbnb_raw$host_name != str_squish(airbnb_raw$host_name), na.rm = TRUE)

## 3.2 name and host_name: clean ----
# Remove double spaces, empty strings become NA.
# Listings without a name are kept: names are not used in the analysis.
airbnb_clean <- airbnb_clean %>%
  mutate(name      = na_if(str_squish(name), ""),
         host_name = na_if(str_squish(host_name), ""))

## 3.2 name and host_name: control ----
sum(is.na(airbnb_clean$name))
sum(is.na(airbnb_clean$host_name))


## 3.3 host_id: check ----
sum(is.na(airbnb_raw$host_id))
sum(is.na(suppressWarnings(as.numeric(airbnb_raw$host_id))))   # non-numeric
n_distinct(airbnb_raw$host_id)                                 # number of hosts
# host_id stays text (label, no clean-up needed)


## 3.4 neighbourhood_group (borough): check ----
table(airbnb_raw$neighbourhood_group, useNA = "ifany")
sum(!airbnb_raw$neighbourhood_group %in%
      c("Manhattan", "Brooklyn", "Queens", "Bronx", "Staten Island"))   # invalid entries

## 3.4 neighbourhood_group: factorise ----
# Renamed to borough. Manhattan first = reference group in regressions,
# so every borough is compared with Manhattan.
airbnb_clean <- airbnb_clean %>%
  mutate(borough = factor(str_squish(neighbourhood_group),
                          levels = c("Manhattan", "Brooklyn", "Queens", "Bronx",
                                     "Staten Island"))) %>%
  select(-neighbourhood_group) %>%
  relocate(borough, .before = neighbourhood)

## 3.4 neighbourhood_group: control ----
# Same counts as above and no NAs = nothing lost
table(airbnb_clean$borough, useNA = "ifany")


## 3.5 neighbourhood: check ----
sum(is.na(airbnb_raw$neighbourhood))
sum(airbnb_raw$neighbourhood != str_squish(airbnb_raw$neighbourhood))
n_distinct(airbnb_raw$neighbourhood)

## 3.5 neighbourhood: factorise ----
airbnb_clean <- airbnb_clean %>%
  mutate(neighbourhood = factor(str_squish(neighbourhood)))

## 3.5 neighbourhood: control ----
nlevels(airbnb_clean$neighbourhood)


## 3.6 latitude and longitude: check ----
summary(airbnb_raw$latitude)
summary(airbnb_raw$longitude)
sum(is.na(airbnb_raw$latitude) | is.na(airbnb_raw$longitude))

# Coordinates outside a box around New York City
sum(!between(airbnb_raw$latitude, 40.4, 41.0) |
      !between(airbnb_raw$longitude, -74.3, -73.6))

# Distribution per borough: each borough should form its own block
ggplot(airbnb_raw, aes(x = longitude, fill = neighbourhood_group)) +
  geom_histogram(bins = 100) +
  labs(x = "Longitude", y = "Number of listings", fill = "Borough")

ggplot(airbnb_raw, aes(x = latitude, fill = neighbourhood_group)) +
  geom_histogram(bins = 100) +
  labs(x = "Latitude", y = "Number of listings", fill = "Borough")

## 3.6 latitude and longitude: clean ----
# Keep only listings inside the box (removes nothing in the raw file)
airbnb_clean <- airbnb_clean %>%
  filter(between(latitude, 40.4, 41.0),
         between(longitude, -74.3, -73.6))

## 3.6 latitude and longitude: control ----
nrow(airbnb_clean)

## 3.6 Coordinates vs. borough (optional) ----
# Does the borough in the data match the borough the coordinates lie in?
# Needs the packages sf and tigris and an internet connection (borough
# borders are downloaded from the US Census Bureau). Does not change the data.
# Switched off by default because of the download.
run_borough_check <- FALSE   # set to TRUE to run the check

if (run_borough_check &&
    requireNamespace("sf", quietly = TRUE) &&
    requireNamespace("tigris", quietly = TRUE)) {

  # Borders of the five boroughs (county codes of New York State)
  boroughs_geo <- tigris::counties(state = "NY", cb = FALSE, progress_bar = FALSE) %>%
    filter(COUNTYFP %in% c("005", "047", "061", "081", "085")) %>%
    mutate(borough_geo = recode(COUNTYFP,
                                "005" = "Bronx",
                                "047" = "Brooklyn",
                                "061" = "Manhattan",
                                "081" = "Queens",
                                "085" = "Staten Island")) %>%
    sf::st_transform(4326)

  # Listings as points (longitude = x, latitude = y)
  listings_geo <- sf::st_as_sf(airbnb_clean,
                               coords = c("longitude", "latitude"),
                               crs = 4326, remove = FALSE) %>%
    sf::st_join(boroughs_geo["borough_geo"], join = sf::st_within)

  # Cross table: borough in the data vs. borough of the coordinates
  print(table(listings_geo$borough, listings_geo$borough_geo, useNA = "ifany"))

  borough_mismatch <- listings_geo %>%
    sf::st_drop_geometry() %>%
    filter(is.na(borough_geo) | as.character(borough) != borough_geo)
  nrow(borough_mismatch)

  # Map of the mismatches, to see whether they are large or only listings
  # close to a borough border (JW). Inside the check, because it needs the
  # borders downloaded above.
  cols <- c(Manhattan = "#e41a1c", Brooklyn = "#377eb8", Queens = "#4daf4a",
            Bronx = "#984ea3", "Staten Island" = "#ff7f00")

  print(ggplot() +
          geom_sf(data = boroughs_geo, aes(fill = borough_geo), alpha = 0.25, colour = "grey40") +
          geom_point(data = borough_mismatch, aes(longitude, latitude, colour = borough), size = 1.5) +
          scale_fill_manual(values = cols) +
          scale_colour_manual(values = cols) +
          labs(fill = "Borough", colour = "Borough"))
}

## 3.7 room_type: check ----
sum(is.na(airbnb_raw$room_type))
airbnb_raw %>%
  group_by(room_type) %>%
  summarise(n         = n(),
            share_pct = round(100 * n() / nrow(airbnb_raw), 1))

## 3.7 room_type: factorise ----
# Unordered factor; largest group first = reference group in regressions
airbnb_clean <- airbnb_clean %>%
  mutate(room_type = factor(room_type,
                            levels = c("Entire home/apt", "Private room", "Shared room")))

## 3.7 room_type: control ----
table(airbnb_clean$room_type, useNA = "ifany")


## 3.8 price: check ----
sum(is.na(airbnb_raw$price))
summary(airbnb_raw$price)   # mean far above median = right-skewed
quantile(airbnb_raw$price, probs = c(0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99))
sum(airbnb_raw$price == 0)      # implausible
sum(airbnb_raw$price > 1000)    # possible outliers

# Cheapest listings: plausible given room type and borough?
airbnb_raw %>%
  arrange(price) %>%
  select(name, room_type, neighbourhood_group, price, minimum_nights) %>%
  head(20)

## 3.8 price: result ----
# No changes: no NAs, only whole numbers. Listings with a price of 0 stay in
# airbnb_clean and are removed from the analysis sample in section 5.


## 3.9 room_size_category: check ----
sum(is.na(airbnb_raw$room_size_category))
airbnb_raw %>%
  group_by(room_size_category) %>%
  summarise(n         = n(),
            min_price = min(price),
            max_price = max(price))

# Does the category follow from the price? 0 mismatches = pure price class
airbnb_raw %>%
  mutate(expected_category = case_when(price <= 80  ~ "Small",
                                       price <= 150 ~ "Medium",
                                       TRUE         ~ "Large")) %>%
  summarise(mismatches = sum(expected_category != room_size_category))
# Result: the category is a price class (USD 0-80 / 81-150 / 151+).
# Never use it to explain prices (circular reasoning).

## 3.9 room_size_category: factorise ----
airbnb_clean <- airbnb_clean %>%
  mutate(room_size_category = factor(room_size_category,
                                     levels = c("Small", "Medium", "Large")))

## 3.9 room_size_category: control ----
table(airbnb_clean$room_size_category, useNA = "ifany")


## 3.10 minimum_nights: check ----
sum(is.na(airbnb_raw$minimum_nights))
summary(airbnb_raw$minimum_nights)
quantile(airbnb_raw$minimum_nights, probs = c(0.5, 0.9, 0.95, 0.99))
sum(airbnb_raw$minimum_nights < 1)       # impossible
sum(airbnb_raw$minimum_nights >= 30)     # 30+ nights (NYC limit for short stays)
sum(airbnb_raw$minimum_nights > 365)     # more than one year
sort(airbnb_raw$minimum_nights[airbnb_raw$minimum_nights > 365])

## 3.10 minimum_nights: clean ----
# Whole numbers -> integer. Stays above one year are unusual but possible and
# stay in the data (flag in section 4).
airbnb_clean <- airbnb_clean %>%
  mutate(minimum_nights = as.integer(minimum_nights))


## 3.11 number_of_reviews: check ----
sum(is.na(airbnb_raw$number_of_reviews))
summary(airbnb_raw$number_of_reviews)
sum(airbnb_raw$number_of_reviews != round(airbnb_raw$number_of_reviews))   # decimals
sum(airbnb_raw$number_of_reviews < 0)                                     # negative
sum(airbnb_raw$number_of_reviews == 0)                                    # no review

# Listings with the most reviews: plausible?
airbnb_raw %>%
  arrange(desc(number_of_reviews)) %>%
  select(name, room_type, neighbourhood_group, price, number_of_reviews) %>%
  head(10)

## 3.11 number_of_reviews: clean ----
airbnb_clean <- airbnb_clean %>%
  mutate(number_of_reviews = as.integer(number_of_reviews))


## 3.12 reviews_per_month: check ----
sum(is.na(airbnb_raw$reviews_per_month))

# Is the value missing exactly when there are no reviews?
# Only TRUE/TRUE and FALSE/FALSE filled = NA means "no reviews"
table(is.na(airbnb_raw$reviews_per_month),
      airbnb_raw$number_of_reviews == 0,
      dnn = c("rpm missing", "0 reviews"))

summary(airbnb_raw$reviews_per_month)
sum(airbnb_raw$reviews_per_month > 30, na.rm = TRUE)   # more than one review per day

# More reviews per month than stays are possible (max. 30 / minimum_nights)?
airbnb_raw %>%
  filter(!is.na(reviews_per_month)) %>%
  group_by(min_stay_30_plus = minimum_nights >= 30) %>%
  summarise(n          = n(),
            violations = sum(reviews_per_month > 30 / minimum_nights))
# Almost all cases have a minimum stay of 30+ nights. minimum_nights is the
# current setting, reviews cover the whole lifetime of the listing: hosts
# probably switched to 30+ nights later (NYC rule against short-term rentals).
# Not a data error -> flagged in section 4, not removed.

## 3.12 reviews_per_month: clean ----
# NA does not mean "unknown" but "no reviews" (see cross table) -> 0.
airbnb_clean <- airbnb_clean %>%
  mutate(reviews_per_month = if_else(is.na(reviews_per_month), 0, reviews_per_month))

## 3.12 reviews_per_month: control ----
sum(is.na(airbnb_clean$reviews_per_month))


## 3.13 calculated_host_listings_count: check ----
sum(is.na(airbnb_raw$calculated_host_listings_count))
summary(airbnb_raw$calculated_host_listings_count)
sum(airbnb_raw$calculated_host_listings_count < 1)   # impossible

# Does the value match the number of rows per host_id? 0 = yes
airbnb_raw %>%
  group_by(host_id) %>%
  mutate(n_in_data = n()) %>%
  ungroup() %>%
  summarise(mismatches = sum(calculated_host_listings_count != n_in_data))

# Hosts with the most listings
airbnb_raw %>%
  group_by(host_id, host_name) %>%
  summarise(listings = first(calculated_host_listings_count), .groups = "drop") %>%
  arrange(desc(listings)) %>%
  head(10)

## 3.13 calculated_host_listings_count: clean ----
# Whole numbers -> integer. The count refers to the raw data, so after the
# filters in section 5 it can be slightly higher than a host's rows in the sample.
airbnb_clean <- airbnb_clean %>%
  mutate(calculated_host_listings_count = as.integer(calculated_host_listings_count))


## 3.14 availability_365: check ----
sum(is.na(airbnb_raw$availability_365))
summary(airbnb_raw$availability_365)
sum(airbnb_raw$availability_365 < 0 | airbnb_raw$availability_365 > 365)   # impossible
sum(airbnb_raw$availability_365 == 0)                                      # never available

# 0 days = fully booked or inactive? Inactive listings have fewer reviews.
airbnb_clean %>%
  group_by(available_0_days = availability_365 == 0) %>%
  summarise(n               = n(),
            share_no_review = round(100 * mean(number_of_reviews == 0), 1),
            median_rpm      = median(reviews_per_month))

## 3.14 availability_365: clean ----
# Meaning of 0 is unclear (booked out or inactive) and concerns about a third
# of the listings -> kept, flagged in section 4.
airbnb_clean <- airbnb_clean %>%
  mutate(availability_365 = as.integer(availability_365))


## 3.15 property_type: check ----
sum(is.na(airbnb_raw$property_type))
table(airbnb_raw$property_type)

# Share (%) of property types within each room type
airbnb_raw %>%
  group_by(room_type, property_type) %>%
  summarise(n = n(), .groups = "drop_last") %>%
  mutate(share_pct = round(100 * n / sum(n), 1)) %>%
  select(-n) %>%
  pivot_wider(names_from = property_type, values_from = share_pct)
# Result: the same shares in every room type, e.g. many private and shared rooms
# labelled "Studio" -> column apparently assigned at random. Not used to
# explain prices, only reported as a data quality issue.

## 3.15 property_type: factorise ----
airbnb_clean <- airbnb_clean %>%
  mutate(property_type = factor(property_type,
                                levels = c("Apartment", "House", "Loft", "Studio")))

## 3.15 property_type: control ----
table(airbnb_clean$property_type, useNA = "ifany")


## 3.16 instant_bookable: check ----
sum(is.na(airbnb_raw$instant_bookable))
table(airbnb_raw$instant_bookable, useNA = "ifany")

## 3.16 instant_bookable: clean ----
# TRUE/FALSE instead of text, so that mean() gives the share directly
airbnb_clean <- airbnb_clean %>%
  mutate(instant_bookable = tolower(as.character(instant_bookable)) == "true")

## 3.16 instant_bookable: control ----
table(airbnb_clean$instant_bookable, useNA = "ifany")


## 3.17 host_experience_years: check ----
sum(is.na(airbnb_raw$host_experience_years))
table(airbnb_raw$host_experience_years)

# Hosts with several listings should have one experience value
airbnb_raw %>%
  distinct(host_id, host_experience_years) %>%
  count(host_id) %>%
  summarise(hosts_inconsistent = sum(n > 1))

## 3.17 host_experience_years: clean ----
airbnb_clean <- airbnb_clean %>%
  mutate(host_experience_years = as.integer(host_experience_years))


## 3.18 guest_satisfaction_score: check ----
sum(is.na(airbnb_raw$guest_satisfaction_score))
summary(airbnb_raw$guest_satisfaction_score)

# check distribution
ggplot(airbnb_raw, aes(x = guest_satisfaction_score)) +
  geom_histogram(binwidth = 1) +
  labs(x = "Guest satisfaction score", y = "Number of listings")

# Score on host or listing level? Share of hosts with several listings whose
# listings have different scores (close to 1 = listing level)
airbnb_raw %>%
  group_by(host_id) %>%
  filter(n() > 1) %>%
  summarise(differs = n_distinct(guest_satisfaction_score) > 1) %>%
  summarise(share_differs = mean(differs))

# Score without any review: implausible
sum(airbnb_raw$number_of_reviews == 0 & !is.na(airbnb_raw$guest_satisfaction_score))

## 3.18 guest_satisfaction_score: result ----
# No changes: no NAs, all values between 60 and 100. Scores without reviews are
# flagged in section 4.

### 3.18 guest_satisfaction_score: scores with and without reviews (JW) ----
# Do listings without any review have different scores? If the score were
# real, they should have none at all. has_reviews is created here for the
# check only; the flag used later is built in section 4.4.
satisfaction_check <- airbnb_clean %>%
  mutate(has_reviews = number_of_reviews > 0,
         year_added_factor = factor(year_added))

satisfaction_check %>%
  filter(!has_reviews) %>%
  ggplot(aes(guest_satisfaction_score)) +
  geom_histogram(binwidth = 1)

# Key figures per group (FALSE = no review, TRUE = at least one review)
satisfaction_check %>%
  group_by(has_reviews) %>%
  summarise(n_total = n(),
            n_score = sum(!is.na(guest_satisfaction_score)),
            m       = mean(guest_satisfaction_score, na.rm = TRUE),
            s       = sd(guest_satisfaction_score, na.rm = TRUE),
            min     = min(guest_satisfaction_score, na.rm = TRUE),
            q25     = quantile(guest_satisfaction_score, 0.25, na.rm = TRUE),
            median  = median(guest_satisfaction_score, na.rm = TRUE),
            q75     = quantile(guest_satisfaction_score, 0.75, na.rm = TRUE),
            max     = max(guest_satisfaction_score, na.rm = TRUE),
            skew    = mean((guest_satisfaction_score - m)^3, na.rm = TRUE) / s^3)

# Tests for a difference between the two groups (location and whole distribution).
# ks.test warns about ties; this is expected, because the scores are whole numbers.
wilcox.test(guest_satisfaction_score ~ has_reviews, data = satisfaction_check)
ks.test(satisfaction_check$guest_satisfaction_score[!satisfaction_check$has_reviews],
        satisfaction_check$guest_satisfaction_score[satisfaction_check$has_reviews])

# Visual comparison (densities, because the groups differ in size)
ggplot(satisfaction_check, aes(guest_satisfaction_score, fill = has_reviews)) +
  geom_density(alpha = 0.4)

# Host experience by year added, with and without reviews
satisfaction_check %>%
  group_by(year_added_factor, has_reviews) %>%
  summarise(mean_exp = mean(host_experience_years, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(year_added_factor, mean_exp, fill = has_reviews)) +
  geom_col(position = "dodge")

## 3.19 amenities_count: check ----
sum(is.na(airbnb_raw$amenities_count))
summary(airbnb_raw$amenities_count)

# Entire homes should have more amenities than shared rooms
airbnb_raw %>%
  group_by(room_type) %>%
  summarise(mean_amenities = mean(amenities_count))

## 3.19 amenities_count: clean ----
airbnb_clean <- airbnb_clean %>%
  mutate(amenities_count = as.integer(amenities_count))


## 3.20 year_added: check ----
sum(is.na(airbnb_raw$year_added))
# Real platform growth would give uneven years; equal shares are a warning sign
airbnb_raw %>%
  count(year_added) %>%
  mutate(share_pct = round(100 * n / sum(n), 1))

## 3.20 year_added: clean ----
airbnb_clean <- airbnb_clean %>%
  mutate(year_added = as.integer(year_added))


## 3.21 Final control of the cleaned data ----
# Same 22 columns as the raw data (neighbourhood_group renamed to borough),
# correct data types, NAs only in name and host_name
glimpse(airbnb_clean)
colSums(is.na(airbnb_clean))[colSums(is.na(airbnb_clean)) > 0]


# 4 New variables ----
# Every new variable is built from the cleaned data in its own block:
# why we need it -> build it -> control. The original columns stay unchanged.

## 4.1 log_price ----
# Prices are right-skewed (mean far above median). On the log scale the
# distribution is roughly symmetric, and regression coefficients can be read as
# percentage differences. Only defined for positive prices.
airbnb_clean <- airbnb_clean %>%
  mutate(log_price = if_else(price > 0, log(price), NA_real_))

summary(airbnb_clean$log_price)   # NAs = listings with a price of 0
sum(is.na(airbnb_clean$log_price))


## 4.2 min_stay_group ----
# Minimum stay in four groups: single nights, short stays, weekly stays, and
# monthly rentals (30+ nights, the NYC limit for short-term rentals).
# Unordered factor: an ordered factor would get polynomial contrasts in lm().
airbnb_clean <- airbnb_clean %>%
  mutate(min_stay_group = case_when(minimum_nights == 1  ~ "1 night",
                                    minimum_nights <= 6  ~ "2-6 nights",
                                    minimum_nights <= 29 ~ "7-29 nights",
                                    TRUE                 ~ "30+ nights"),
         min_stay_group = factor(min_stay_group,
                                 levels = c("1 night", "2-6 nights",
                                            "7-29 nights", "30+ nights")))

# Each listing in exactly one group, ranges as intended
airbnb_clean %>%
  group_by(min_stay_group) %>%
  summarise(n   = n(),
            min = min(minimum_nights),
            max = max(minimum_nights))


## 4.3 host_group ----
# Host portfolio: private hosts (1 listing), small hosts (2-5) and
# professional hosts (6+)
airbnb_clean <- airbnb_clean %>%
  mutate(host_group = case_when(calculated_host_listings_count == 1 ~ "1 listing",
                                calculated_host_listings_count <= 5 ~ "2-5 listings",
                                TRUE                                ~ "6+ listings"),
         host_group = factor(host_group,
                             levels = c("1 listing", "2-5 listings", "6+ listings")))

airbnb_clean %>%
  group_by(host_group) %>%
  summarise(n   = n(),
            min = min(calculated_host_listings_count),
            max = max(calculated_host_listings_count))


## 4.4 Flags for unusual values ----
# TRUE/FALSE columns that mark listings found in section 3. Nothing is removed
# here; the flags are used for filters and robustness checks.
airbnb_clean <- airbnb_clean %>%
  mutate(
    price_zero            = price == 0,                    # log price undefined
    min_nights_above_year = minimum_nights > 365,          # unusually long stay
    has_reviews           = number_of_reviews > 0,         # at least one review
    rpm_implausible       = reviews_per_month > 30 / minimum_nights,  # see 3.12
    zero_availability     = availability_365 == 0,         # booked out or inactive
    satisfaction_without_reviews = !has_reviews & !is.na(guest_satisfaction_score)
  )

# Number of flagged listings per flag
airbnb_clean %>%
  summarise(across(c(price_zero, min_nights_above_year, has_reviews,
                     rpm_implausible, zero_availability,
                     satisfaction_without_reviews), sum))


## 4.5 Location variables ----
# The borough is only a coarse description of location. To measure how central
# a listing is, we compute its distance to the city centers.
#
# Problem: New York has more than one center. Midtown (Times Square, Grand
# Central, Empire State Building) and Lower Manhattan (Wall Street) are both
# major business and tourist areas. The points within Midtown lie only 1-2 km
# apart and give almost the same distances, so one point per area is enough.
# Solution used in urban economics for cities with several centers: compute the
# distance to each center and, in addition, the distance to the NEAREST center.
#
# Centers (chosen by their role in the city, not by prices):
#   Times Square  - Midtown: main tourist area and largest business district
#   Wall Street   - Lower Manhattan: financial district
centers <- tibble(
  center = c("Times Square", "Wall Street"),
  lat    = c(40.7580, 40.7069),
  lon    = c(-73.9855, -74.0113)
)
centers

### 4.5.1 Distance function ----
# Great-circle distance in km between two points (haversine formula). It
# accounts for the curvature of the earth; at the scale of New York the result
# differs from a flat-map calculation by less than 0.1 %.
distance_km <- function(lat1, lon1, lat2, lon2) {
  to_rad <- pi / 180
  dlat <- (lat2 - lat1) * to_rad
  dlon <- (lon2 - lon1) * to_rad
  a <- sin(dlat / 2)^2 + cos(lat1 * to_rad) * cos(lat2 * to_rad) * sin(dlon / 2)^2
  2 * 6371 * asin(sqrt(a))   # 6371 km = mean radius of the earth
}

# Check with a known distance: Times Square to Wall Street is about 6 km
distance_km(40.7580, -73.9855, 40.7069, -74.0113)

### 4.5.2 Distance to each center ----
airbnb_clean <- airbnb_clean %>%
  mutate(dist_times_square_km = distance_km(latitude, longitude,
                                            centers$lat[1], centers$lon[1]),
         dist_wall_street_km  = distance_km(latitude, longitude,
                                            centers$lat[2], centers$lon[2]))

### 4.5.3 Distance to the nearest Manhattan center ----
# pmin() takes the smaller of the two distances for every listing.
# nearest_center says which of the two centers is closer.
airbnb_clean <- airbnb_clean %>%
  mutate(dist_nearest_center_km = pmin(dist_times_square_km, dist_wall_street_km),
         nearest_center = if_else(dist_times_square_km <= dist_wall_street_km,
                                  "Times Square", "Wall Street"),
         nearest_center = factor(nearest_center,
                                 levels = c("Times Square", "Wall Street")))

### 4.5.4 Control ----
# No NAs, plausible ranges per borough (Manhattan closest, Staten Island furthest)
sum(is.na(airbnb_clean$dist_times_square_km))
airbnb_clean %>%
  group_by(borough) %>%
  summarise(n                   = n(),
            median_times_square = round(median(dist_times_square_km), 1),
            median_wall_street  = round(median(dist_wall_street_km), 1),
            median_nearest      = round(median(dist_nearest_center_km), 1),
            max_times_square    = round(max(dist_times_square_km), 1))

# Which center is nearest, per borough
table(airbnb_clean$borough, airbnb_clean$nearest_center)


# 5 Analysis sample ----
# Filter rules. Removed are listings with a price of 0 and incomplete records
# without a listing or host name (team decision). Unusual but possible values
# stay in the sample and are examined in robustness checks (section 3.5).

price_lower_limit <- 1   # a price of 0 has no log price

nrow(airbnb_clean)   # before

# Incomplete records: listing or host name missing (16 + 21 listings)
sum(is.na(airbnb_clean$name) | is.na(airbnb_clean$host_name))

airbnb_sample <- airbnb_clean %>%
  filter(!is.na(name),
         !is.na(host_name),
         price >= price_lower_limit)

nrow(airbnb_sample)  # after
nrow(airbnb_clean) - nrow(airbnb_sample)   # removed listings
summary(airbnb_sample$price)


# #############################################################################
# PART 2: ANALYSIS FOR THE REPORT
# #############################################################################

# =============================================================================
# MAIN CODE OF THE REPORT
# PART 2 creates exactly the figures and tables of the report and the numbers
# quoted in its text, in the order of the report (Sections 2 and 3).
#
# Question of the report, from broad to narrow:
#   Part A  Which factors are associated with the price of a listing?
#   Part B  Is Manhattan expensive because of where it is or because of what
#           it offers (room types, hosts, minimum stays)?
# All results describe associations in observational data, not causal effects.
#
# Order of the report (and of this part):
#   2.1  Summary statistics of all raw variables (Table 1)
#   3.1  Data quality and explanatory variables: data quality, distributions,
#        associations between the variables, supplementary columns
#   3.2  Exploration of the price itself
#   3.3  The price by location and offer (descriptive)
#   3.4  Regression models: all factors (Part A), models M1-M4 (Part B)
#   3.5  Robustness and choice of the distance measure
#
# Needs data/airbnb_data.csv (raw data) and data/nyc_borough_outlines.csv
# (borough outlines for the map, NYC Department of City Planning).
# Output: Latex_Template/Figures/  (figure PDFs, included by the report)
#         Latex_Template/Tables/   (tables as .tex, included by the report)
#         output/figures_png/      (PNG with title to look at)
#         output/tables_csv/       (CSV versions of the tables)
#         output/key_numbers.csv   (numbers quoted in the text)
# =============================================================================


# 0 Setup ----------------------------------------------------------------------

## 0.1 Packages ----
# Loaded at the top of PART 1 (section 0 Packages).

## 0.2 Data ----
# Cleaning, new variables and analysis sample (48,847 listings) are done in
# PART 1 above, which creates airbnb_clean (all listings) and airbnb_sample.

## 0.3 Plot style and colours ----
theme_set(
  theme_minimal(base_size = 10) +
    theme(plot.title.position   = "plot",
          plot.caption.position = "plot",
          plot.title    = element_text(face = "bold", size = rel(1.2), margin = margin(b = 4)),
          plot.subtitle = element_text(colour = "grey30", lineheight = 1.1, margin = margin(b = 10)),
          plot.caption  = element_text(colour = "grey50", size = rel(0.75), hjust = 0,
                                       margin = margin(t = 10)),
          axis.title    = element_text(colour = "grey30", size = rel(0.9)),
          axis.text     = element_text(colour = "grey30"),
          panel.grid.major = element_line(colour = "grey90", linewidth = 0.3),
          panel.grid.minor = element_blank(),
          strip.text    = element_text(face = "bold", hjust = 0, size = rel(0.95),
                                       margin = margin(b = 4)),
          legend.position      = "top",
          legend.justification = "left",
          legend.title  = element_text(colour = "grey30", size = rel(0.9)),
          legend.text   = element_text(size = rel(0.9)),
          legend.key.size = unit(0.35, "cm"),
          legend.margin = margin(0, 0, 0, 0),
          plot.margin   = margin(8, 12, 8, 8))
)
update_geom_defaults("text", list(size = 2.8, colour = "grey20"))

# Only the grid lines that help reading values off the plot
grid_horizontal <- theme(panel.grid.major.x = element_blank())
grid_vertical   <- theme(panel.grid.major.y = element_blank())

# Fixed colours (Okabe-Ito, readable with colour vision deficiency)
borough_colors <- c("Manhattan" = "#D55E00", "Brooklyn" = "#0072B2",
                    "Queens" = "#009E73", "Bronx" = "#E69F00",
                    "Staten Island" = "#CC79A7")
borough_shapes <- c("Manhattan" = 16, "Brooklyn" = 17, "Queens" = 15,
                    "Bronx" = 18, "Staten Island" = 4)
room_colors    <- c("Entire home/apt" = "#0072B2", "Private room" = "#E69F00",
                    "Shared room" = "#009E73")
main_colour    <- "#3B5568"

dollar    <- scales::label_dollar(accuracy = 1)
data_note <- paste0("Data: Airbnb listings in New York City, analysis sample (n = ",
                    scales::comma(nrow(airbnb_sample)), ").")
raw_note  <- paste0("Data: Airbnb listings in New York City, cleaned raw data (n = ",
                    scales::comma(nrow(airbnb_clean)), "), without the price.")

## 0.4 Save functions ----
# What the LaTeX report includes goes directly into the LaTeX folder
# (dir_latex_figures, dir_latex_tables). Everything else (PNG previews, CSV
# versions of the tables, key numbers) goes to dir_output, so that the LaTeX
# folder contains only what the report needs. All paths are set in the PATHS
# block at the top of this file; here the folders are only created.
for (d in c(dir_latex_figures, dir_latex_tables, dir_figures_png, dir_tables_csv)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# Figure as PDF for LaTeX (without title, the report has its own captions) and
# as PNG with title, subtitle and data note (to look at, e.g. on GitHub).
# 16 cm is about the text width of the report.
save_plot <- function(plot, name, title = NULL, subtitle = NULL, caption = data_note,
                      width = 16, height = 10) {
  ggsave(file.path(dir_latex_figures, paste0(name, ".pdf")), plot,
         width = width, height = height, units = "cm")
  subtitle_lines <- if (is.null(subtitle)) 0 else str_count(subtitle, "\n") + 1
  caption_lines  <- str_count(caption, "\n") + 1
  extra_height   <- 0.9 * !is.null(title) + 0.5 * subtitle_lines + 0.4 * caption_lines + 0.3
  ggsave(file.path(dir_figures_png, paste0(name, ".png")),
         plot + labs(title = title, subtitle = subtitle, caption = caption),
         width = width, height = height + extra_height, units = "cm",
         dpi = 200, bg = "white")
}

# Table as LaTeX (booktabs style, for \input{} in the report) and as CSV.
# Numbers get a thousands separator (48,847).
# align: optional column alignment, e.g. "lrr" (default: text left, numbers right)
save_table <- function(table, name, align = NULL) {
  write_csv(table, file.path(dir_tables_csv, paste0(name, ".csv")))
  writeLines(knitr::kable(table, format = "latex", booktabs = TRUE, linesep = "",
                          align = align, format.args = list(big.mark = ",")),
             file.path(dir_latex_tables, paste0(name, ".tex")))
}


# 1 Variables for the analysis ---------------------------------------------------
# Distance to the nearer center (Times Square or Wall Street) in bands. The
# models use the distance continuously (linear and squared); the bands are only
# an alternative functional form in the robustness check (3.5).
distance_breaks <- c(0, 2, 4, 6, 8, 10, 15, Inf)
distance_labels <- c("0-2 km", "2-4 km", "4-6 km", "6-8 km", "8-10 km",
                     "10-15 km", "15+ km")

analysis <- airbnb_sample %>%
  mutate(
    distance_band = cut(dist_nearest_center_km, breaks = distance_breaks,
                        labels = distance_labels, right = FALSE),
    # availability in groups: 0 days (booked out or inactive) to always available
    availability_group = cut(availability_365, breaks = c(-1, 0, 90, 180, 364, 365),
                             labels = c("0 days", "1-90", "91-180", "181-364", "365 days"))
  )

# Every listing has a band; Manhattan dominates the bands close to the center
table(analysis$distance_band, analysis$borough)


# 2.1 General description: summary statistics of all raw variables (Table 1) ----

# create table on summary statistics across variables

# define variables included (all of them)
vars <- c("id", "name", "host_id", "host_name", "neighbourhood_group",
          "neighbourhood", "latitude", "longitude", "room_type", "price",
          "minimum_nights", "number_of_reviews", "reviews_per_month",
          "calculated_host_listings_count", "availability_365",
          "room_size_category", "host_experience_years", "instant_bookable",
          "guest_satisfaction_score", "amenities_count", "property_type",
          "year_added")

# define variables for which descriptive statistics are calculated
num_vars <- c("price",
              "minimum_nights", "number_of_reviews", "reviews_per_month",
              "calculated_host_listings_count", "availability_365", "host_experience_years",
              "guest_satisfaction_score", "amenities_count", "year_added")

# variables measured at host level -> one observation per host, not per listing
# host_experience_years is NOT one of them: 4,836 of the 5,154 hosts with
# several listings carry different values, so the column cannot be aggregated
# to the host (section 3.1, supplementary columns).
host_vars <- c("calculated_host_listings_count")

# One row per host
airbnb_hosts <- airbnb_raw[!duplicated(airbnb_raw$host_id), ]

# Formatting per variable:
#   decimals  for median, minimum and maximum (counts and years are whole
#             numbers, prices and scores are not). The mean always gets at
#             least two decimals, because the mean of a count is not whole.
#   big_mark  thousands separator; empty for the year, which is not a quantity.
decimals <- c(price                          = 2,
              minimum_nights                 = 0,
              number_of_reviews              = 0,
              reviews_per_month              = 2,
              calculated_host_listings_count = 0,
              availability_365               = 0,
              host_experience_years          = 0,
              guest_satisfaction_score       = 2,
              amenities_count                = 0,
              year_added                     = 0)

big_marks <- c(price                          = ",",
               minimum_nights                 = ",",
               number_of_reviews              = ",",
               reviews_per_month              = ",",
               calculated_host_listings_count = ",",
               availability_365               = ",",
               host_experience_years          = ",",
               guest_satisfaction_score       = ",",
               amenities_count                = ",",
               year_added                     = "")


# Table construction
var_summary <- data.frame()

for (v in vars) {
  # choose level of observation
  if (v %in% host_vars) {
    x <- airbnb_hosts[[v]]
  } else {
    x <- airbnb_raw[[v]]
  }
  # empty text fields count as missing, as in the cleaning (section 3.2)
  if (is.character(x)) x <- na_if(str_squish(x), "")

  summary_row <- data.frame(
    Variable = v,
    N        = sum(!is.na(x)),
    Missing  = sum(is.na(x)),
    Unique   = length(unique(x[!is.na(x)])),
    Mean     = NA_real_,
    Median   = NA_real_,
    Min      = NA_real_,
    Max      = NA_real_,
    Decimals = NA_integer_,
    BigMark  = NA_character_
  )

  # calculate summary statistics only for variables for which it makes sense
  if (v %in% num_vars) {
    summary_row$Mean     <- mean(x, na.rm = TRUE)
    summary_row$Median   <- median(x, na.rm = TRUE)
    summary_row$Min      <- min(x, na.rm = TRUE)
    summary_row$Max      <- max(x, na.rm = TRUE)
    summary_row$Decimals <- decimals[[v]]
    summary_row$BigMark  <- big_marks[[v]]
  }

  var_summary <- rbind(var_summary, summary_row)
}


# Output with empty cells instead of NA. The statistics become text here, so
# the big.mark of save_table() no longer applies to them and formatC adds the
# separator itself.
var_print  <- var_summary
stat_columns <- c("Mean", "Median", "Min", "Max")

var_print[stat_columns] <- lapply(stat_columns, function(column) {
  values <- var_summary[[column]]
  # the mean of a count is not a whole number, so it keeps two decimals
  digits_column <- if (column == "Mean") pmax(var_summary$Decimals, 2) else var_summary$Decimals
  out <- mapply(function(value, digits, mark) {
    if (is.na(value)) "" else formatC(value, format = "f", digits = digits, big.mark = mark)
  }, values, digits_column, var_summary$BigMark)
  unname(out)
})

var_print$Decimals <- NULL
var_print$BigMark  <- NULL

print(var_print, row.names = FALSE)

save_table(var_print, "tab_var_summary",
           align = c("l", rep("r", 7)))


# 3.1 Data quality and explanatory variables (Table 2, Figures 1-2) ------------
# What we found in the cleaning and how each issue is treated. Counts refer to
# all 48,895 listings of the raw data (airbnb_clean). The two excluded groups
# do not overlap, so 11 + 37 = 48 listings are removed (48,847 remain).
# The last two rows concern whole columns, not single listings ("All").
n_price_zero    <- sum(airbnb_clean$price == 0)
n_name_missing  <- sum(is.na(airbnb_clean$name) | is.na(airbnb_clean$host_name))
n_both          <- sum(airbnb_clean$price == 0 &
                         (is.na(airbnb_clean$name) | is.na(airbnb_clean$host_name)))
n_both   # 0 = no overlap between the two excluded groups

data_quality <- tribble(
  ~Issue,                                     ~`Listings affected`,                             ~Treatment,
  "Price of zero (log price undefined)",      n_price_zero,                                     "Excluded from the sample",
  "Listing or host name missing",             n_name_missing,                                   "Excluded from the sample",
  "Price above USD 1,000",                    sum(airbnb_clean$price > 1000),                   "Kept; robustness check",
  "Minimum stay of 30 nights or more",        sum(airbnb_clean$minimum_nights >= 30),           "Kept; own group",
  "No reviews (reviews per month missing)",   sum(airbnb_clean$number_of_reviews == 0),         "Reviews per month set to 0",
  "Zero availability in the next year",       sum(airbnb_clean$availability_365 == 0),          "Kept",
  "Size category derived from price",         NA,                                               "Not used (circular)",
  "Supplementary columns implausible",        NA,                                               "Not interpreted"
) %>%
  mutate(`Listings affected` = if_else(is.na(`Listings affected`), "All",
                                       scales::comma(`Listings affected`)))
data_quality
save_table(data_quality, "tab_data_quality", align = "lrl")


## Distributions of the explanatory variables (Figure 1a and 1b) ----
# Exploration of the cleaned raw data (all 48,895 listings), still without the
# price. Each panel shows one variable; dashed lines mark the cut points of the
# groups used in the models (minimum stay, host listings, availability), so that
# the reader sees why the groups are cut where they are. The distance enters the
# models continuously and therefore has no cut points.
# (a) Count variables with long right tails: log axis (+1 for zero reviews).
# (b) Bounded variables on a linear axis.
skewed_long <- airbnb_clean %>%
  transmute(`Minimum nights` = minimum_nights,
            `Number of reviews` = number_of_reviews,
            `Listings of the host` = calculated_host_listings_count) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
  mutate(variable = factor(variable, levels = c("Minimum nights", "Number of reviews",
                                                "Listings of the host")))
cut_points_a <- tibble(variable = factor(c("Minimum nights", "Minimum nights", "Minimum nights",
                                           "Listings of the host", "Listings of the host"),
                                         levels = levels(skewed_long$variable)),
                       value = c(2, 7, 30, 2, 6))

fig_dist_skewed <- ggplot(skewed_long, aes(x = value + 1)) +
  geom_histogram(bins = 35, fill = main_colour, colour = "white", linewidth = 0.1) +
  geom_vline(data = cut_points_a, aes(xintercept = value + 1), linetype = "dashed",
             colour = "#D55E00", linewidth = 0.4) +
  scale_x_log10(labels = function(x) scales::comma(x - 1), breaks = c(1, 2, 11, 31, 101, 1001)) +
  scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.05))) +
  facet_wrap(~ variable, scales = "free", nrow = 1) +
  labs(x = "Value (log axis)", y = "Number of listings", tag = "(a)") +
  grid_horizontal +
  theme(panel.spacing.x = unit(0.5, "cm"), plot.tag = element_text(size = rel(1), face = "bold"))
fig_dist_skewed
save_plot(fig_dist_skewed, "fig_dist_skewed", height = 5.2,
          title = "Count variables are strongly right-skewed",
          subtitle = "Dashed: cut points of the groups (minimum stay 2, 7, 30 nights; hosts 2, 6 listings)",
          caption = raw_note)

bounded_long <- airbnb_clean %>%
  transmute(`Available days` = availability_365,
            `Reviews per month` = if_else(number_of_reviews > 0,
                                          reviews_per_month, NA_real_),
            `Distance (km)` = dist_nearest_center_km) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
  filter(!is.na(value)) %>%
  mutate(variable = factor(variable, levels = c("Available days", "Reviews per month",
                                                "Distance (km)")))
# reviews per month above 10 (0.1 % of the listings with reviews) are cut off
n_rpm_above_10 <- sum(bounded_long$variable == "Reviews per month" & bounded_long$value > 10)
n_rpm_above_10
# Availability groups 0 / 1-90 / 91-180 / 181-364 / 365 days: lines between the
# groups (x.5, so that each line lies between two whole days)
cut_points_b <- tibble(variable = factor("Available days", levels = levels(bounded_long$variable)),
                       value = c(90.5, 180.5, 364.5))

fig_dist_bounded <- bounded_long %>%
  filter(!(variable == "Reviews per month" & value > 10)) %>%
  ggplot(aes(x = value)) +
  geom_histogram(bins = 40, fill = main_colour, colour = "white", linewidth = 0.1) +
  geom_vline(data = cut_points_b, aes(xintercept = value), linetype = "dashed",
             colour = "#D55E00", linewidth = 0.4) +
  scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.05))) +
  facet_wrap(~ variable, scales = "free", nrow = 1) +
  labs(x = NULL, y = "Number of listings", tag = "(b)") +
  grid_horizontal +
  theme(panel.spacing.x = unit(0.5, "cm"), plot.tag = element_text(size = rel(1), face = "bold"))
fig_dist_bounded
save_plot(fig_dist_bounded, "fig_dist_bounded", height = 5.2,
          title = "Availability piles up at 0 and 365 days",
          subtitle = "Dashed: cut points of the availability groups (0, 1-90, 91-180, 181-364, 365 days)",
          caption = raw_note)

# Numbers quoted in the text
# Spike at exactly 30 nights: New York law (Multiple Dwelling Law 4(8)(a), since
# 2010) forbids renting out an apartment for fewer than 30 consecutive days
# unless the permanent resident is present, so 30 nights is the shortest legal
# stay for an entire apartment. This is why the minimum stay is grouped into
# 1, 2-6, 7-29 (one week up to the limit) and 30+ nights (monthly rentals).
# Host groups: single-listing hosts (most likely private people), small hosts
# (2-5 listings) and hosts with 6+ listings (few hosts, some with 300+
# listings, i.e. commercial operators)
# All numbers of the paragraph below Figure 1, in the order of the text
# (shares in % of all 48,895 listings; also written to key_numbers.csv):
share_max_3_nights   <- round(100 * mean(airbnb_clean$minimum_nights <= 3))    # "two thirds" (66 %)
n_exactly_30_nights  <- sum(airbnb_clean$minimum_nights == 30)                 # spike: 3,760 listings
share_no_review      <- round(100 * mean(airbnb_clean$number_of_reviews == 0)) # "a fifth" (21 %)
share_single_host    <- round(100 * mean(airbnb_clean$calculated_host_listings_count == 1))  # "two thirds" (66 %)
max_host_listings    <- max(airbnb_clean$calculated_host_listings_count)       # "more than 300" (327)
share_available_0    <- round(100 * mean(airbnb_clean$availability_365 == 0))  # 36 %
c(share_max_3_nights, n_exactly_30_nights, share_no_review,
  share_single_host, max_host_listings, share_available_0)

# Distance to the center (paragraph "Distance to the Center"): great-circle
# distance with the haversine formula (Sinnott, 1984), function distance_km()
# in the cleaning, section 4.5.1. Two centers, because Manhattan has two
# business centers, Midtown and Lower Manhattan (Barr, Tassier & Trendafilov, 2011).
distance_between_centers <- round(distance_km(centers$lat[1], centers$lon[1],
                                              centers$lat[2], centers$lon[2]), 1)  # about 6 km
distance_median <- round(median(airbnb_clean$dist_nearest_center_km), 1)   # 5.2 km
distance_max    <- round(max(airbnb_clean$dist_nearest_center_km))         # 30 km
c(distance_between_centers, distance_median, distance_max)


## Associations between the variables (Figure 2a and 2b) ----
# (a) Numeric variables: Spearman rank correlations, because most of them are
#     strongly skewed and a few extreme values would dominate Pearson's r.
#     The log price is added as the first column for reference (discussed in
#     3.3). It is undefined for the 11 listings with a price of zero, so each
#     pair uses all listings with both values (log price: 48,884 listings).
#     The values equal those on the analysis sample in 3.3 to three decimals.
# (b) Categorical variables: Cramer's V (0 = no association, 1 = one variable
#     determines the other), computed from the cross table of two variables.
# The size category is left out: it is a price class (Table 2).
correlation_vars <- c("log_price", "dist_nearest_center_km", "minimum_nights",
                      "number_of_reviews", "reviews_per_month",
                      "calculated_host_listings_count", "availability_365",
                      "host_experience_years", "guest_satisfaction_score",
                      "amenities_count", "year_added")
correlation_names <- c("Log price", "Distance to center", "Minimum nights",
                       "Reviews", "Reviews per month", "Host listings",
                       "Availability", "Host experience*", "Satisfaction*",
                       "Amenities*", "Year added*")
correlation_matrix <- airbnb_clean %>%
  select(all_of(correlation_vars)) %>%
  cor(method = "spearman", use = "pairwise.complete.obs")
rownames(correlation_matrix) <- colnames(correlation_matrix) <- correlation_names
round(correlation_matrix, 2)

# Lower triangle as a heatmap (the matrix is symmetric, the diagonal is 1)
association_heatmap <- function(m, legend_name, signed, tag) {
  fill_scale <- if (signed) {
    scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                         limits = c(-1, 1), name = legend_name)
  } else {   # Cramer's V lies between 0 and 1
    scale_fill_gradient(low = "white", high = "#B2182B", limits = c(0, 1), name = legend_name)
  }
  as.data.frame(as.table(m)) %>%
    rename(var1 = Var1, var2 = Var2, value = Freq) %>%
    filter(as.numeric(var1) < as.numeric(var2)) %>%
    ggplot(aes(x = var1, y = fct_rev(var2), fill = value)) +
    geom_tile(colour = "white", linewidth = 0.5) +
    geom_text(aes(label = str_replace(sprintf("%.2f", value), "^-0.00$", "0.00")), size = 2.3) +
    fill_scale +
    guides(fill = guide_colourbar(title.position = "top", title.hjust = 0.5)) +
    labs(x = NULL, y = NULL, tag = tag) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust= 1),
          panel.grid.major = element_blank(),
          legend.position = "top",
          legend.key.width = unit(0.9, "cm"),
          plot.tag = element_text(size = rel(1), face = "bold"))
}
fig_correlations <- association_heatmap(correlation_matrix, "Spearman's rho", TRUE, "(a)")
fig_correlations
save_plot(fig_correlations, "fig_correlations", width = 10, height = 10,
          title = "Supplementary columns are unrelated to everything",
          subtitle = "Spearman rank correlations, log price and numeric variables; * supplementary column",
          caption = raw_note)

# Cramer's V for every pair of categorical variables
cramers_v <- function(x, y) {
  tab <- table(x, y)
  chi2 <- suppressWarnings(chisq.test(tab, correct = FALSE)$statistic)
  unname(sqrt(chi2 / (sum(tab) * (min(dim(tab)) - 1))))
}
categorical_vars <- c("Borough" = "borough", "Room type" = "room_type",
                      "Host group" = "host_group", "Min. stay group" = "min_stay_group",
                      "Property type*" = "property_type", "Instant bookable*" = "instant_bookable")
cramer_matrix <- outer(categorical_vars, categorical_vars, Vectorize(function(a, b)
  cramers_v(airbnb_clean[[a]], airbnb_clean[[b]])))
dimnames(cramer_matrix) <- list(names(categorical_vars), names(categorical_vars))
round(cramer_matrix, 2)

fig_cramer <- association_heatmap(cramer_matrix, "Cramer's V", FALSE, "(b)") +
  theme(plot.margin = margin(8, 30, 8, 8))   # room for the last rotated label
fig_cramer
save_plot(fig_cramer, "fig_cramers_v", width = 8, height = 10,
          title = "Property type says nothing",
          subtitle = "Instant booking follows the host group\nCramer's V; * supplementary column",
          caption = raw_note)

# Instant booking vs. host group (V = 0.38, text below Figure 2): share of
# instantly bookable listings per host group, a step from one listing to more
instant_by_host <- airbnb_clean %>%
  group_by(host_group) %>%
  summarise(listings = n(), instant_share = round(100 * mean(instant_bookable)))
instant_by_host   # 1 listing 40 %, 2-5 listings 80 %, 6+ listings 79 %
instant_share <- set_names(instant_by_host$instant_share, instant_by_host$host_group)


## Satisfaction score without reviews (text below Figure 2) ----
# A satisfaction score needs guest reviews, yet listings without any review have
# scores with the same mean as reviewed listings: a further sign that the
# supplementary columns are not real data, so they are not interpreted.
satisfaction_by_reviews <- airbnb_clean %>%
  group_by(has_reviews) %>%
  summarise(listings = n(), mean_score = round(mean(guest_satisfaction_score), 1))
satisfaction_by_reviews   # no review: 10,052 listings, mean 85.0; reviewed: 84.9
satisfaction_no_review <- satisfaction_by_reviews$mean_score[!satisfaction_by_reviews$has_reviews]
satisfaction_review    <- satisfaction_by_reviews$mean_score[satisfaction_by_reviews$has_reviews]


# 3.2 Exploratory analysis of the price (Figure 3a and 3b) ----------------------
# Two panels side by side in the report:
#   (a) linear price axis: shows how strongly right-skewed prices are (mean far
#       above the median). Only prices up to USD 1,000 are drawn (the 99.5 %
#       quantile); the 239 listings above would stretch the axis to USD 10,000
#       and squeeze all other bars into the first few bins. Median and mean
#       are computed from ALL listings.
#   (b) log price axis, all listings: almost symmetric, which is why the models
#       use the log price. The room types form three overlapping price levels.
# Both stacked by room type with the same colours.
summary(analysis$price)
price_median <- median(analysis$price)
price_mean   <- mean(analysis$price)
# Text below Figure 3: share of listings between USD 50 and 200 (both included)
# and the end of the long right tail
share_50_200 <- round(100 * mean(between(analysis$price, 50, 200)))   # 73 %
price_max    <- max(analysis$price)                                     # USD 10,000
# Median price per room type (colours in both panels): 160 / 70 / 45 USD
room_type_medians <- analysis %>%
  group_by(room_type) %>%
  summarise(n = n(), median_price = median(price))
room_type_medians
sum(analysis$price > 1000)                      # 239, not shown in panel (a)
price_q995 <- unname(quantile(analysis$price, 0.995))   # exactly USD 1,000

fig_price_linear <- analysis %>%
  filter(price <= 1000) %>%
  ggplot(aes(x = price, fill = room_type)) +
  geom_histogram(binwidth = 20, boundary = 0, colour = "white", linewidth = 0.1) +
  geom_vline(xintercept = price_median, linetype = "dashed", colour = "grey20") +
  geom_vline(xintercept = price_mean, linetype = "dotted", colour = "grey20") +
  # both labels right of the mean line, so that nothing is cut off at the left
  annotate("text", x = price_mean + 15, y = Inf, vjust = c(1.5, 3.2), hjust = 0,
           label = c(paste("Median", dollar(price_median), "(dashed)"),
                     paste("Mean", dollar(price_mean), "(dotted)"))) +
  scale_x_continuous(labels = dollar, breaks = c(0, 250, 500, 750, 1000)) +
  scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.05))) +
  scale_fill_manual(values = room_colors, name = NULL) +
  labs(x = "Price per night (linear scale, up to USD 1,000)", y = "Number of listings",
       tag = "(a)") +
  grid_horizontal +
  theme(legend.position = c(0.98, 0.62), legend.justification = c(1, 1),
        plot.tag = element_text(size = rel(1), face = "bold"))
fig_price_linear
save_plot(fig_price_linear, "fig_price_linear", width = 8, height = 7,
          title = "Prices are strongly right-skewed",
          subtitle = "Nightly prices up to USD 1,000, stacked by room type")

fig_price <- ggplot(analysis, aes(x = price, fill = room_type)) +
  geom_histogram(bins = 45, colour = "white", linewidth = 0.1) +
  geom_vline(xintercept = price_median, linetype = "dashed", colour = "grey20") +
  annotate("text", x = price_median * 1.12, y = Inf, vjust = 1.5, hjust = 0,
           label = paste("Median", dollar(price_median))) +
  scale_x_log10(labels = dollar, breaks = c(10, 100, 1000, 10000)) +
  scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.05))) +
  scale_fill_manual(values = room_colors, guide = "none") +
  labs(x = "Price per night (log scale, all listings)", y = "Number of listings",
       tag = "(b)") +
  grid_horizontal +
  theme(plot.tag = element_text(size = rel(1), face = "bold"))
fig_price
save_plot(fig_price, "fig_price_distribution", width = 8, height = 7,
          title = "On a log scale, prices are almost symmetric",
          subtitle = "All nightly prices, stacked by room type, logarithmic price axis")


# 3.3 The price by location and offer (Figures 4-6) -----------------------------

## Rank correlations with the log price (numbers in the text) ----
# The associations between the variables themselves are in Figure 2 (3.1).
# Here only the correlation of each numeric variable with the log price.
spearman <- analysis %>%
  summarise(across(c(dist_nearest_center_km, minimum_nights, number_of_reviews,
                     reviews_per_month, calculated_host_listings_count,
                     availability_365, host_experience_years,
                     guest_satisfaction_score, amenities_count, year_added),
                   ~ cor(log_price, .x, method = "spearman"))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "rho") %>%
  arrange(rho)
spearman

# Pearson vs. Spearman for the host listings: Pearson is driven by a few very
# large hosts (quoted in the text)
cor(analysis$log_price, analysis$calculated_host_listings_count)
cor(analysis$log_price, analysis$calculated_host_listings_count, method = "spearman")


## Same room type: how much of the gap is the room-type mix? (numbers in the text) ----
# Manhattan has more entire homes. If every borough had the same room-type mix
# as the whole sample, how large would the price gap be? (direct standardisation)
# Step 1: mean log price per borough and room type
# Step 2: difference to Manhattan within each room type
# Step 3: weighted average of these differences, weights = room-type shares
room_shares <- analysis %>%
  count(room_type) %>%
  mutate(weight = n / sum(n))

mean_log_price <- analysis %>%
  group_by(borough, room_type) %>%
  summarise(mean_log = mean(log_price), .groups = "drop")

manhattan_log <- mean_log_price %>%
  filter(borough == "Manhattan") %>%
  select(room_type, manhattan_log = mean_log)

room_mix <- mean_log_price %>%
  filter(borough != "Manhattan") %>%
  left_join(manhattan_log, by = "room_type") %>%
  left_join(room_shares, by = "room_type") %>%
  group_by(borough) %>%
  summarise(gap_same_mix = sum(weight * (manhattan_log - mean_log)))

base_gap <- analysis %>%
  group_by(borough) %>%
  summarise(mean_log = mean(log_price)) %>%
  mutate(gap_base = mean_log[borough == "Manhattan"] - mean_log) %>%
  filter(borough != "Manhattan") %>%
  select(borough, gap_base)

# Log differences converted to % premiums: 100 * (exp(gap) - 1)
room_mix_premium <- base_gap %>%
  left_join(room_mix, by = "borough") %>%
  mutate(`Raw premium (%)`           = round(100 * (exp(gap_base) - 1), 1),
         `Same room-type mix (%)`    = round(100 * (exp(gap_same_mix) - 1), 1),
         `Explained by room mix (%)` = round(100 * (gap_base - gap_same_mix) / gap_base, 1)) %>%
  select(Borough = borough, `Raw premium (%)`, `Same room-type mix (%)`, `Explained by room mix (%)`)
room_mix_premium
save_table(room_mix_premium, "tab_room_mix")

## Price by borough within each room type (Figure 4) ----
# Point = median, line = middle 50% of listings. Groups with fewer than 30
# listings are not shown (shared rooms on Staten Island).
price_by_group <- analysis %>%
  group_by(room_type, borough) %>%
  summarise(n      = n(),
            q25    = quantile(price, 0.25),
            median = median(price),
            q75    = quantile(price, 0.75),
            .groups = "drop")
price_by_group

fig_within_room <- price_by_group %>%
  filter(n >= 30) %>%
  ggplot(aes(x = median, xmin = q25, xmax = q75, y = borough, colour = borough)) +
  geom_linerange(linewidth = 0.9, alpha = 0.6) +
  geom_point(size = 2.2) +
  geom_text(aes(label = dollar(median)), vjust = -0.8, colour = "grey20") +
  scale_x_log10(labels = dollar, breaks = c(30, 100, 300)) +
  coord_cartesian(xlim = c(25, 320)) +
  scale_y_discrete(limits = rev(levels(analysis$borough)),
                   expand = expansion(add = 0.8)) +
  scale_colour_manual(values = borough_colors, guide = "none") +
  facet_wrap(~ room_type) +
  labs(x = "Price per night (log scale)", y = NULL) +
  grid_vertical +
  theme(panel.spacing.x = unit(0.8, "cm"),
        aspect.ratio = 1.3)   # Höhe/Breite pro Panel, kleiner = flacher
fig_within_room
save_plot(fig_within_room, "fig_price_by_borough_and_room_type",
          height = 6.5,
          title = "Manhattan stays the most expensive borough within each room type",
          subtitle = "Median nightly price (point) and middle 50% of listings (line), groups with at least 30 listings")

## Where prices are high: map (Figure 5) ----
# Median price per cell of about 340 m (0.004 x 0.003 degrees), cells with at
# least 3 listings. Shoreline and borough borders from data/nyc_borough_outlines.csv
# (NYC Department of City Planning). Labels placed by looking at the map.
# Only the two centers that define the distance variable are marked. The
# colour scale is capped at $40 and $400 (shares of the cells outside in
# key_numbers.csv), so that single extreme cells do not compress all other colours.
outlines <- read_csv(path_outlines, show_col_types = FALSE)

centers_map <- tibble(center    = c("Times Square", "Wall Street"),
                      lat       = c(40.7580, 40.7069),
                      lon       = c(-73.9855, -74.0113),
                      label_lat = c(40.782, 40.722),
                      label_lon = c(-74.065, -74.075))
borough_labels <- tibble(label = c("MANHATTAN", "BRONX", "QUEENS", "BROOKLYN", "STATEN ISLAND"),
                         lon   = c(-74.045, -73.80, -73.73, -74.005, -74.18),
                         lat   = c(40.835, 40.905, 40.82, 40.553, 40.57))
scale_bar <- tibble(lon = -73.79, lat = 40.515, length = 5 / 84.6)   # 5 km

median_if_enough <- function(x) if (length(x) >= 3) median(x) else NA_real_

fig_map <- ggplot(analysis, aes(x = longitude, y = latitude, z = price)) +
  geom_polygon(data = outlines, aes(x = longitude, y = latitude, group = group),
               fill = "grey93", colour = NA, inherit.aes = FALSE) +
  stat_summary_2d(fun = median_if_enough, binwidth = c(0.004, 0.003)) +
  geom_polygon(data = outlines, aes(x = longitude, y = latitude, group = group),
               fill = NA, colour = "grey55", linewidth = 0.25, inherit.aes = FALSE) +
  geom_text(data = borough_labels, aes(x = lon, y = lat, label = label),
            inherit.aes = FALSE, colour = "grey35", fontface = "bold", size = 2.6) +
  geom_segment(data = scale_bar, aes(x = lon, xend = lon + length, y = lat, yend = lat),
               inherit.aes = FALSE, linewidth = 0.6, colour = "grey20") +
  geom_text(data = scale_bar, aes(x = lon + length / 2, y = lat, label = "5 km"),
            inherit.aes = FALSE, vjust = -0.6) +
  geom_segment(data = centers_map, aes(x = label_lon + 0.003, xend = lon, y = label_lat, yend = lat),
               inherit.aes = FALSE, colour = "grey20", linewidth = 0.3) +
  geom_point(data = centers_map, aes(x = lon, y = lat), inherit.aes = FALSE,
             shape = 21, fill = "white", colour = "grey10", size = 2, stroke = 0.8) +
  geom_text(data = centers_map, aes(x = label_lon, y = label_lat, label = center),
            inherit.aes = FALSE, hjust = 1, fontface = "bold") +
  scale_fill_viridis_c(option = "magma", direction = -1, trans = "log10",
                       limits = c(40, 400), oob = scales::squish,
                       breaks = c(40, 100, 200, 400),
                       labels = c("$40 or less", "$100", "$200", "$400+"),
                       na.value = NA, name = "Median price per night",
                       guide = guide_colourbar(title.position = "top")) +
  coord_quickmap(xlim = c(-74.27, -73.69), ylim = c(40.49, 40.92), expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(), panel.grid.major = element_blank(),
        legend.key.width = unit(1.2, "cm"))
fig_map
save_plot(fig_map, "fig_map_median_price", width = 14, height = 13.5,
          title = "Prices are highest around the two Manhattan centers",
          subtitle = "Median nightly price per cell of about 340 m, cells with at least 3 listings",
          caption = paste0(data_note, "\nBorough outlines: NYC Department of City Planning."))

## Price gradient by borough and room type (Figure 6) ----
# Median price per 1-km ring of the distance to the nearer center, separately
# for entire homes and private rooms (shared rooms are too few for rings).
# Only rings with at least 50 listings, so that single listings create no spikes.
# Lines connect neighbouring rings only: where a ring is missing, the line is
# interrupted instead of drawing a straight line over the gap (segment).
gradient_room <- analysis %>%
  filter(room_type != "Shared room") %>%
  mutate(ring = floor(dist_nearest_center_km) + 0.5) %>%
  group_by(room_type, borough, ring) %>%
  summarise(n = n(), median_price = median(price), .groups = "drop") %>%
  filter(n >= 50) %>%
  group_by(room_type, borough) %>%
  mutate(segment = cumsum(c(1, diff(ring) > 1))) %>%
  ungroup()

fig_gradient <- ggplot(gradient_room, aes(x = ring, y = median_price, colour = borough)) +
  geom_line(aes(group = interaction(borough, segment)), linewidth = 1) +
  geom_point(size = 1.5, show.legend = FALSE) +
  scale_colour_manual(values = borough_colors) +
  scale_y_continuous(labels = dollar, breaks = seq(0, 200, 50)) +
  scale_x_continuous(breaks = seq(0, 25, 5)) +
  facet_wrap(~ room_type) +
  labs(x = "Distance to the nearer center (km, 1-km rings)",
       y = "Median price", colour = NULL, shape = NULL) +
  theme(panel.spacing.x = unit(0.8, "cm"))
fig_gradient
save_plot(fig_gradient, "fig_price_gradient",
          title = "At the same distance, most of the gap between the boroughs disappears",
          subtitle = "Median nightly price per 1-km ring, rings with at least 50 listings")

# 3.4 Regression models ----

## Regressions M1-M4 calculation ----
# Clustered standard errors by neighbourhood
analysis$dist_nearest_center_km_2 <- analysis$dist_nearest_center_km^2
analysis$number_of_reviews_2  <- analysis$number_of_reviews^2

m1 <- lm(log_price ~ borough, data = analysis)

m2 <- lm(log_price ~ borough + host_group + availability_group + min_stay_group + number_of_reviews + 
           number_of_reviews_2 + room_type, 
         data = analysis)
m3 <- lm(log_price ~ host_group + availability_group + min_stay_group + number_of_reviews + 
           number_of_reviews_2 + room_type + dist_nearest_center_km  + dist_nearest_center_km_2,
         data = analysis)
m4 <- lm(log_price ~ borough + host_group + availability_group + min_stay_group + number_of_reviews + 
           number_of_reviews_2 + room_type + dist_nearest_center_km  + dist_nearest_center_km_2, 
         data = analysis)


# defining table parameters
stars <- function(p) case_when(p < 0.001 ~ "***", p < 0.01 ~ "**",
                               p < 0.05 ~ "*", TRUE ~ "")

# Coefficients with significance stars; standard errors are clustered by
# neighbourhood but not reported in the table.
coef_column <- function(model) {
  ct <- coeftest(model, vcov = vcovCL(model, cluster = ~ neighbourhood))
  tibble(term  = rownames(ct),
         value = paste0(sprintf("%.3f", ct[, 1]), stars(ct[, 4])))
}

# Readable labels for the coefficient names of lm(), e.g. 'boroughBrooklyn' ->
# 'Borough: Brooklyn'.
pretty_term <- function(x) {
  strip_prefix <- function(p) {
    p <- str_replace(p, "^\\(Intercept\\)$", "Constant")
    p <- str_replace(p, "^borough", "")
    p <- str_replace(p, "^room_type", "")
    p <- str_replace(p, "^host_group", "")
    p <- str_replace(p, "^availability_group", "")
    p <- str_replace(p, "^min_stay_group", "")
    p <- str_replace(p, "^number_of_reviews_2$", "Reviews squared")
    p <- str_replace(p, "^number_of_reviews$", "Number of reviews")
    p <- str_replace(p, "^dist_nearest_center_km_2$", "Distance squared")
    p <- str_replace(p, "^dist_nearest_center_km$", "Distance to center")
    p
  }
  with_prefix <- function(p) {
    if (str_detect(p, "^borough"))             return(paste0("Borough: ", strip_prefix(p)))
    if (str_detect(p, "^room_type"))           return(paste0("Room type: ", strip_prefix(p)))
    if (str_detect(p, "^host_group"))          return(paste0("Host size: ", strip_prefix(p)))
    if (str_detect(p, "^availability_group"))  return(paste0("Availability: ", strip_prefix(p)))
    if (str_detect(p, "^min_stay_group"))      return(paste0("Minimum stay: ", strip_prefix(p)))
    strip_prefix(p)
  }
  unname(vapply(x, with_prefix, character(1)))
}

join_two <- function(a, b, name) full_join(a, b %>% rename(!!name := value),
                                           by = "term")

regression_table <- coef_column(m1) %>% rename(M1 = value) %>%
  join_two(coef_column(m2), "M2") %>%
  join_two(coef_column(m3), "M3") %>%
  join_two(coef_column(m4), "M4") %>%
  mutate(across(M1:M4, ~ replace_na(.x, "")),
         Variable = pretty_term(term)) %>%
  select(Variable, M1:M4) %>%
  bind_rows(tibble(
    Variable = c("Adj. R-squared", "Observations"),
    M1 = c(sprintf("%.3f", summary(m1)$adj.r.squared), format(nobs(m1), big.mark = ",")),
    M2 = c(sprintf("%.3f", summary(m2)$adj.r.squared), format(nobs(m2), big.mark = ",")),
    M3 = c(sprintf("%.3f", summary(m3)$adj.r.squared), format(nobs(m3), big.mark = ",")),
    M4 = c(sprintf("%.3f", summary(m4)$adj.r.squared), format(nobs(m4), big.mark = ","))))

print(regression_table, n = Inf)
save_table(regression_table, "tab_regressions")

## Values of the note of Table 3 ----
# Two numbers of the note are written by hand in LaTeX and are not produced
# anywhere else in this script.
# 1) Number of clusters of the clustered standard errors.
# 2) The reviews coefficients, which the table rounds to 0.000. 
n_clusters           <- n_distinct(droplevels(analysis$neighbourhood))
reviews_coef_linear  <- signif(coef(m4)[["number_of_reviews"]], 4)
reviews_coef_squared <- signif(coef(m4)[["number_of_reviews_2"]], 3)
c(n_clusters, reviews_coef_linear, reviews_coef_squared)


## Deconstruction of Price differences between boroughs: offer vs. distance ----
        
offer_block <- "room_type"
loc_block   <- "dist_nearest_center_km + I(dist_nearest_center_km^2)"
baseline    <- paste("borough + host_group + min_stay_group + availability_group +",
                     "number_of_reviews + number_of_reviews_2")

fit <- function(...) lm(as.formula(paste("log_price ~", paste(c(...), collapse = " + "))),
                        data = analysis)

d_base  <- fit(baseline)                           # no block yet
d_offer <- fit(baseline, offer_block)              # + offer
d_loc   <- fit(baseline, loc_block)                # + location
d_full  <- fit(baseline, offer_block, loc_block)   # + both

# Gap as a positive number: how much cheaper than Manhattan, in log points.
log_gap <- function(model) {
  g <- -coef(model)[str_starts(names(coef(model)), "borough")]
  setNames(g, str_remove(names(g), "borough"))
}
gap_base   <- log_gap(d_base)
gap_offer <- log_gap(d_offer)
gap_loc   <- log_gap(d_loc)
gap_full  <- log_gap(d_full)

# Each block once added first, once added last, then averaged.
offer_first <- gap_base - gap_offer     # offer added to the baseline
offer_last  <- gap_loc - gap_full      # offer added on top of location
loc_first   <- gap_base - gap_loc
loc_last    <- gap_offer - gap_full

decomposition <- tibble(
  borough   = names(gap_base),
  base_gap  = gap_base,
  Offer     = (offer_first + offer_last) / 2,
  Location  = (loc_first + loc_last) / 2,
  Remaining = gap_full)

# Control: The three parts must reproduce the raw gap exactly - stop if they do not.
stopifnot(all(abs(rowSums(decomposition[c("Offer","Location","Remaining")])
                  - decomposition$base_gap) < 1e-10))

decomposition <- decomposition %>%
  mutate(across(c(Offer, Location, Remaining), ~ .x / base_gap * 100,
                .names = "{.col}_pct"))
print(decomposition %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf)

## fig 7: Borough difference decomposition ----

# calculate manhatten premium of raw borough difference
plot_data <- decomposition %>%
  select(borough, base_gap, Offer, Location, Remaining) %>%
  mutate(total_pct = 100 * (1 - exp(-base_gap))) %>%
  pivot_longer(c(Offer, Location, Remaining),
               names_to = "component", values_to = "value") %>%
  group_by(borough) %>%
  mutate(pp = total_pct * value / base_gap) %>%
  ungroup() %>%
  mutate(component = factor(component, levels = c("Remaining", "Offer", "Location")),
         # same order as the regression table; fct_rev puts the first level on top
         borough   = fct_rev(factor(borough, levels = levels(analysis$borough))),
         borough   = droplevels(borough))

totals <- decomposition %>% select(borough, base_gap) %>%
  mutate(borough   = factor(borough, levels = levels(plot_data$borough)),
         total_pct = 100 * (1 - exp(-base_gap)),
         label     = sprintf("%.0f%%", total_pct))

fig_decomposition <- ggplot(plot_data, aes(x = pp, y = borough, fill = component)) +
  geom_col(position = position_stack(reverse = TRUE),
           width = 0.65, colour = "white", linewidth = 0.6) +
  # percentage points of the discount; same style for every segment
  geom_text(aes(label = if_else(abs(pp) >= 1.5, sprintf("%.0f", pp), "")),
            position = position_stack(reverse = TRUE, vjust = 0.5),
            colour = "white", size = 3.1, fontface = "bold") +
  geom_text(data = totals, aes(x = total_pct, y = borough, label = label),
            inherit.aes = FALSE, hjust = 0, nudge_x = 1,
            size = 3.1, colour = "grey30") +
  scale_fill_manual(values = c(Remaining = "#8a8984",   # neutral: not explained
                               Offer     = "#2a78d6",
                               Location  = "#eb6834"),
                    breaks = c("Offer", "Location", "Remaining"),
                    labels = c(Offer = "Room type", Location = "Location", Remaining = "Remaining")) +
  # headroom on the right so the total label sits outside the bar
  scale_x_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Price discount relative to Manhattan (percentage points)",
       y = NULL, fill = NULL) +
  theme(legend.position = "top")

fig_decomposition

save_plot(fig_decomposition, "fig_gap_decomposition", height = 6,
          title = "Location explains more of the borough gap than the room types",
          subtitle = paste0("Price gap to Manhattan that remains after controlling for host ",
                            "size, minimum stay, availability\nand reviews. Each block's ",
                            "contribution is averaged over both entry orders and rescaled to ",
                            "percentage\npoints of that gap. The grey segment is the part ",
                            "neither block explains."))

# 3.5 robustness -----------
                                                                     
# function: Manhattan premium over each borough with 95% CI
# premium calculation: 100 * (exp(-b) - 1)
# confidence interval calcualation: 100 * (exp(-b +/- 1.96 * se) - 1)                                                           
# Standard errors clustered by neighbourhood (as in the regression table).
borough_premium <- function(model, model_name) {
  V  <- vcovCL(model, cluster = ~ neighbourhood)
  b  <- coef(model)[str_starts(names(coef(model)), "borough")]
  se <- sqrt(diag(V))[names(b)]
  tibble(model   = model_name,
         borough = str_remove(names(b), "borough"),
         premium = 100 * (exp(-b) - 1),
         low     = 100 * (exp(-b - 1.96 * se) - 1),
         high    = 100 * (exp(-b + 1.96 * se) - 1),
         p_value = 2 * pnorm(-abs(b / se)))
}

# The Manhattan premium over Brooklyn (best represented boroughs in data) in model M4,
# estimated again with other samples or specification
brooklyn_premium <- function(fit, variant) {
  borough_premium(fit, variant) %>%
    filter(borough == "Brooklyn") %>%
    mutate(listings = nobs(fit))
}

# variable blocks and functions for different specifications
controls  <- paste("host_group + availability_group + min_stay_group +",
                   "number_of_reviews + number_of_reviews_2")
dist_quad <- "dist_nearest_center_km + I(dist_nearest_center_km^2)"

# controls_used: the letting conditions held constant (default: all of them)
spec <- function(room_type = TRUE, distance = dist_quad, controls_used = controls) {
  as.formula(paste("log_price ~ borough",
                   if (room_type) "+ room_type" else "",
                   "+", controls_used, "+", distance))
}
# Availability and reviews may themselves depend on the price (expensive
# listings are booked less often), so one variant leaves them out
controls_without_av_rev <- "host_group + min_stay_group"
f_m4    <- spec()                    # main specification
                   
## Table 4: robustness ----
robustness <- bind_rows(
  brooklyn_premium(m4, "Main specification (M4)"),
  brooklyn_premium(lm(spec(distance = "log(dist_nearest_center_km + 0.001)"), data = analysis),
                   "Log distance instead of quadratic distance"),
  brooklyn_premium(lm(spec(distance = "distance_band"), data = analysis),
                   "Distance bands instead of quadratic distance"),
  brooklyn_premium(lm(spec(controls_used = controls_without_av_rev), data = analysis),
                   "Without availability and reviews"),
  brooklyn_premium(lm(f_m4, data = filter(analysis, minimum_nights < 30)),
                   "Without monthly rentals (30+ nights)"),
  brooklyn_premium(lm(f_m4, data = filter(analysis, price >= quantile(price, 0.01),
                                          price <= quantile(price, 0.99))),
                   "Without the 1% cheapest and 1% most expensive"),
  brooklyn_premium(lm(f_m4, data = filter(analysis, availability_365 > 0,
                                          number_of_reviews > 0)),
                   "Only active listings (available and reviewed)"),
  # Common support: Manhattan dominates below 2 km, the outer boroughs beyond
  # 10 km. Between 2 and 10 km both boroughs have thousands of listings.
  brooklyn_premium(lm(f_m4, data = filter(analysis, dist_nearest_center_km >= 2,
                                          dist_nearest_center_km < 10)),
                   "Only listings 2-10 km from a center")
) %>%
  transmute(Variant = model, Listings = listings,
            `Premium over Brooklyn (%)` = sprintf("%.1f", premium),
            `95% CI (%)` = paste0("[", sprintf("%.1f", low), ", ", sprintf("%.1f", high), "]"),
            `p-value` = if_else(p_value < 0.001, "< 0.001", sprintf("%.3f", p_value)))
robustness
save_table(robustness, "tab_robustness",
           align = c("L{6.4cm}", "R{1.4cm}", "R{1.9cm}", "R{1.9cm}", "R{1.3cm}"))


# 4 Numbers quoted in the text ----------------------------------------------------
# Collected in one table, so that the text can be checked against the code.
n_raw_variables <- ncol(airbnb_raw)                  # 22 columns in the raw data
key_numbers <- tibble(
  number = c("Listings in the analysis sample", "Median price (USD)", "Mean price (USD)",
             "Explained by room-type mix, Brooklyn (%)",
             "Listings in the raw data", "Excluded: price of zero", "Excluded: name missing",
             "Listings above USD 1,000 (not shown in Figure 3a)",
             "Spearman rho, log price and distance to center",
             "Minimum stay of at most 3 nights (% of raw data)",
             "Minimum stay exactly 30 nights (raw data)",
             "Listings without any review (% of raw data)",
             "Listings of single-listing hosts (% of raw data)",
             "Largest number of listings of one host",
             "Listings available on no day (% of raw data)",
             "Distance Times Square - Wall Street (km)",
             "Distance to center: median (km)", "Distance to center: maximum (km)",
             "Instant bookable: hosts with 1 listing (% of raw data)",
             "Instant bookable: hosts with 2-5 listings (% of raw data)",
             "Instant bookable: hosts with 6+ listings (% of raw data)",
             "Satisfaction score: mean, listings without review",
             "Satisfaction score: mean, listings with reviews",
             "Price between USD 50 and 200 (% of analysis sample)",
             "Highest price (USD)", "99.5% quantile of the price (USD)",
             "Median price: entire home/apt (USD)", "Median price: private room (USD)",
             "Median price: shared room (USD)",
             "Variables in the raw data",
             "Reviews per month above 10 (not shown in Figure 1b)"),
  value = c(nrow(analysis), median(analysis$price), round(mean(analysis$price), 2),
            room_mix_premium$`Explained by room mix (%)`[room_mix_premium$Borough == "Brooklyn"],
            nrow(airbnb_clean), n_price_zero, n_name_missing,
            sum(analysis$price > 1000),
            round(spearman$rho[spearman$variable == "dist_nearest_center_km"], 2),
            share_max_3_nights, n_exactly_30_nights, share_no_review,
            share_single_host, max_host_listings, share_available_0,
            distance_between_centers, distance_median, distance_max,
            instant_share[["1 listing"]], instant_share[["2-5 listings"]],
            instant_share[["6+ listings"]],
            satisfaction_no_review, satisfaction_review,
            share_50_200, price_max, price_q995,
            room_type_medians$median_price,
            n_raw_variables, n_rpm_above_10)
)

# Regression numbers (sections 3.4 and 3.5), appended as name-value pairs so
# that names and values cannot get out of step.
# M3 contains no borough, so it has no Manhattan premium.
premiums <- bind_rows(borough_premium(m1, "M1"),
                      borough_premium(m2, "M2"),
                      borough_premium(m4, "M4"))
brooklyn <- function(m, column) {
  round(premiums[[column]][premiums$model == m & premiums$borough == "Brooklyn"], 1)
}

bk <- decomposition %>% filter(borough == "Brooklyn")
b  <- coef(m4)
# Predicted price difference at d km from the center relative to d = 0 (M4)
dist_effect <- function(d) {
  round(100 * (exp(b[["dist_nearest_center_km"]] * d +
                   b[["dist_nearest_center_km_2"]] * d^2) - 1), 1)
}
rob_premiums <- as.numeric(robustness$`Premium over Brooklyn (%)`)

key_numbers <- bind_rows(key_numbers, tribble(
  ~number,                                                     ~value,
  "Manhattan premium over Brooklyn, M1 (%)",                   brooklyn("M1", "premium"),
  "M2 (%)",                                                    brooklyn("M2", "premium"),
  "M4 (%)",                                                    brooklyn("M4", "premium"),
  "M4 95% CI low (%)",                                         brooklyn("M4", "low"),
  "M4 95% CI high (%)",                                        brooklyn("M4", "high"),
  "Adj. R2 of M4",                                             round(summary(m4)$adj.r.squared, 3),
  "Decomposition: starting gap Brooklyn, premium (%)",         round(100 * (exp(bk$base_gap) - 1), 1),
  "Brooklyn gap: Room Type added first (%)",                       round(100 * offer_first[["Brooklyn"]] / bk$base_gap, 1),
  "Brooklyn gap: Room Type added last (%)",                        round(100 * offer_last[["Brooklyn"]] / bk$base_gap, 1),
  "Brooklyn gap: Room Type share, average of both orders (%)",     round(bk$Offer_pct, 1),
  "Brooklyn gap: location share, average of both orders (%)",  round(bk$Location_pct, 1),
  "Brooklyn gap: remaining share (%)",                         round(bk$Remaining_pct, 1),
  "M4: private room vs. entire home (%)",                      round(100 * (exp(b[["room_typePrivate room"]]) - 1), 1),
  "M4: price at 5 km vs. center (%)",                          dist_effect(5),
  "M4: price at 10 km vs. center (%)",                         dist_effect(10),
  "M4: turning point of the distance parabola (km)",           round(-b[["dist_nearest_center_km"]] / (2 * b[["dist_nearest_center_km_2"]]), 1),
  "Robustness: lowest premium over Brooklyn (%)",              min(rob_premiums),
  "Robustness: highest premium over Brooklyn (%)",             max(rob_premiums),
  "Robustness: without availability and reviews (%)",          rob_premiums[robustness$Variant == "Without availability and reviews"]
))

# Further numbers of section 3.4. Most of them are a one-line formula on a
# coefficient of Table 3; they are computed here so that a change of the
# specification does not leave the text behind.

# Manhattan premium over the boroughs other than Brooklyn (M1: "87% to 113%",
# M4: "The other boroughs end at 18%")
premium_others <- function(model_name) {
  p <- premiums$premium[premiums$model == model_name & premiums$borough != "Brooklyn"]
  round(range(p))
}

# Price difference between two distances. dist_effect() above compares with
# d = 0 km, the text compares 5 km and 9 km with 1 km, so the difference enters
# both the linear and the squared term.
dist_effect_between <- function(d_from, d_to) {
  round(100 * (exp(b[["dist_nearest_center_km"]]   * (d_to - d_from) +
                   b[["dist_nearest_center_km_2"]] * (d_to^2 - d_from^2)) - 1), 1)
}

# Significant coefficients in M4, with the clustered standard errors of Table 3
ct_m4     <- coeftest(m4, vcov = vcovCL(m4, cluster = ~ neighbourhood))
n_coef_m4 <- nrow(ct_m4) - 1                   # without the constant
n_sig_m4  <- sum(ct_m4[-1, 4] < 0.05)
rownames(ct_m4)[-1][ct_m4[-1, 4] >= 0.05]      # the exceptions (text: host size)

# Single coefficients of M4 as percentage differences
pct <- function(coefficient) round(100 * (exp(b[[coefficient]]) - 1), 1)

# Availability, 365 days compared with 1-90 days (direct comparison of the
# two groups, text: 50%)
avail_365_rel <- round(100 * (exp(b[["availability_group365 days"]] -
                                    b[["availability_group1-90"]]) - 1), 1)

# Number of reviews: turning point of the parabola and the effect of 20 reviews
reviews_turning_point <- round(-b[["number_of_reviews"]] /
                                 (2 * b[["number_of_reviews_2"]]))
reviews_p99    <- round(unname(quantile(analysis$number_of_reviews, 0.99)))
reviews_effect <- function(n) {
  round(100 * (exp(b[["number_of_reviews"]] * n +
                     b[["number_of_reviews_2"]] * n^2) - 1), 1)
}

# Decomposition: the boroughs other than Brooklyn, and Staten Island's listings
location_share_others <- round(range(decomposition$Location_pct[
  decomposition$borough != "Brooklyn"]), 1)
n_staten_island <- sum(analysis$borough == "Staten Island")

# Distance: share of listings beyond the minimum of the predicted price, and
# Brooklyn's discount relative to Manhattan as shown at the bar end in Figure 7
dist_turning_point         <- -b[["dist_nearest_center_km"]] / (2 * b[["dist_nearest_center_km_2"]])
share_beyond_turning_point <- round(100 * mean(analysis$dist_nearest_center_km > dist_turning_point), 1)
brooklyn_discount          <- round(100 * (1 - exp(-bk$base_gap)), 1)

key_numbers <- bind_rows(key_numbers, tribble(
  ~number,                                                  ~value,
  "M1 premium over the other boroughs: lowest (%)",         premium_others("M1")[1],
  "M1 premium over the other boroughs: highest (%)",        premium_others("M1")[2],
  "M4 premium over the other boroughs: lowest (%)",         premium_others("M4")[1],
  "M4 premium over the other boroughs: highest (%)",        premium_others("M4")[2],
  "M4: price at 5 km vs. 1 km (%)",                         dist_effect_between(1, 5),
  "M4: price at 9 km vs. 1 km (%)",                         dist_effect_between(1, 9),
  "M4: coefficients without the constant",                  n_coef_m4,
  "M4: of these significant at the 5% level",               n_sig_m4,
  "M4: shared room vs. entire home (%)",                    pct("room_typeShared room"),
  "M4: available 365 days vs. 1-90 days (%)",               avail_365_rel,
  "M4: minimum stay 30+ nights vs. 1 night (%)",            pct("min_stay_group30+ nights"),
  "M4: turning point of the reviews parabola",              reviews_turning_point,
  "99th percentile of the number of reviews",               reviews_p99,
  "M4: price with 20 reviews vs. none (%)",                 reviews_effect(20),
  "Location share, other boroughs: lowest (%)",             location_share_others[1],
  "Location share, other boroughs: highest (%)",            location_share_others[2],
  "Listings on Staten Island",                              n_staten_island,
  "Listings beyond the minimum of the predicted price (%)",  share_beyond_turning_point,
  "Brooklyn's discount relative to Manhattan, Figure 7 (%)", brooklyn_discount,
  "Clusters of the standard errors (Table 3 note)",         n_clusters,
  "M4: reviews coefficient, linear (Table 3 note)",         reviews_coef_linear,
  "M4: reviews coefficient, squared (Table 3 note)",        reviews_coef_squared
))

# Further numbers of sections 3.1, 3.3 and 3.5. They come from objects created
# above (correlation matrices of Figure 2, the medians behind Figures 4 and 6,
# the map of Figure 5) or are simple shares of the analysis sample.

# 3.1, Figure 2: single correlations and the largest absolute values of groups
rho <- function(a, b) round(correlation_matrix[a, b], 2)
others_with_price <- setdiff(rownames(correlation_matrix), c("Log price", "Distance to center"))
max_rho_price_others <- round(max(abs(correlation_matrix["Log price", others_with_price])), 2)
# pairs that involve at least one supplementary column (*), without the diagonal
supplementary <- str_detect(rownames(correlation_matrix), "\\*$")
supplementary_pairs <- outer(supplementary, supplementary, "|") & !diag(length(supplementary))
max_rho_supplementary <- round(max(abs(correlation_matrix[supplementary_pairs])), 2)
max_v_property_type <- round(max(cramer_matrix["Property type*",
                                               colnames(cramer_matrix) != "Property type*"]), 2)
# 3.1: the size category is a pure price class (USD 0-80 / 81-150 / 151+)
size_class_mismatches <- sum(case_when(airbnb_raw$price <= 80  ~ "Small",
                                       airbnb_raw$price <= 150 ~ "Medium",
                                       TRUE                    ~ "Large") !=
                               airbnb_raw$room_size_category)

# 3.3: Manhattan and Brooklyn compared
manhattan_brooklyn <- analysis %>%
  filter(borough %in% c("Manhattan", "Brooklyn")) %>%
  group_by(borough) %>%
  summarise(median_price  = median(price),
            share_entire  = round(100 * mean(room_type == "Entire home/apt")),
            share_within4 = round(100 * mean(dist_nearest_center_km < 4)),
            median_dist   = round(median(dist_nearest_center_km), 1),
            share_entire_6_8 = round(100 * mean(room_type[dist_nearest_center_km >= 6 &
                                                            dist_nearest_center_km < 8] ==
                                                  "Entire home/apt")),
            .groups = "drop")
manhattan_brooklyn
mb <- function(column, b) manhattan_brooklyn[[column]][manhattan_brooklyn$borough == b]

# 3.3: share of entire homes in Manhattan close to and far from a center
manhattan_entire <- analysis %>%
  filter(borough == "Manhattan") %>%
  summarise(within_4 = round(100 * mean(room_type[dist_nearest_center_km < 4] == "Entire home/apt")),
            beyond_8 = round(100 * mean(room_type[dist_nearest_center_km >= 8] == "Entire home/apt")))

# 3.3, Figure 4: medians by borough within each room type
group_median <- function(rt, b) price_by_group$median[price_by_group$room_type == rt &
                                                        price_by_group$borough == b]
n_shared_staten_island <- price_by_group$n[price_by_group$room_type == "Shared room" &
                                             price_by_group$borough == "Staten Island"]

# 3.3, Figure 6: Manhattan and Brooklyn in the same 1-km ring
ring_compare <- gradient_room %>%
  filter(borough %in% c("Manhattan", "Brooklyn")) %>%
  select(room_type, borough, ring, median_price) %>%
  pivot_wider(names_from = borough, values_from = median_price) %>%
  filter(!is.na(Manhattan), !is.na(Brooklyn))
rings_private <- filter(ring_compare, room_type == "Private room")
rings_entire_beyond_4 <- filter(ring_compare, room_type == "Entire home/apt", ring > 4)
ring_4_5 <- filter(ring_compare, room_type == "Entire home/apt", ring == 4.5)

# 3.3, Figure 5: cells outside the capped colour scale (cells with at least
# three listings; the second layer of the map is the cell layer)
map_cells <- layer_data(fig_map, 2) %>% filter(!is.na(value))
share_cells_40_or_less <- round(100 * mean(map_cells$value <= 40), 1)
share_cells_above_400  <- round(100 * mean(map_cells$value > 400), 1)

# 3.5: share of all listings in Manhattan and Brooklyn
share_manhattan_brooklyn <- round(100 * mean(analysis$borough %in% c("Manhattan", "Brooklyn")))

key_numbers <- bind_rows(key_numbers, tribble(
  ~number,                                                          ~value,
  "Spearman rho, reviews and reviews per month",                    rho("Reviews", "Reviews per month"),
  "Spearman rho, minimum nights and reviews per month",             rho("Minimum nights", "Reviews per month"),
  "Spearman rho, availability and host listings",                   rho("Availability", "Host listings"),
  "Cramer's V, host group and minimum stay group",                  round(cramer_matrix["Host group", "Min. stay group"], 2),
  "Largest |rho| with the log price, other numeric variables",      max_rho_price_others,
  "Largest |rho| of a supplementary column",                        max_rho_supplementary,
  "Largest Cramer's V of the property type",                        max_v_property_type,
  "Size category: listings not matching the price classes",         size_class_mismatches,
  "Median price, Manhattan (USD)",                                  mb("median_price", "Manhattan"),
  "Median price, Brooklyn (USD)",                                   mb("median_price", "Brooklyn"),
  "Entire homes, Manhattan (%)",                                    mb("share_entire", "Manhattan"),
  "Entire homes, Brooklyn (%)",                                     mb("share_entire", "Brooklyn"),
  "Median entire home, Manhattan (USD)",                            group_median("Entire home/apt", "Manhattan"),
  "Median entire home, Brooklyn (USD)",                             group_median("Entire home/apt", "Brooklyn"),
  "Median private room, Manhattan (USD)",                           group_median("Private room", "Manhattan"),
  "Median private room, Brooklyn (USD)",                            group_median("Private room", "Brooklyn"),
  "Shared rooms on Staten Island (not in Figure 4)",                n_shared_staten_island,
  "Map cells with a median of USD 40 or less (%)",                  share_cells_40_or_less,
  "Map cells with a median above USD 400 (%)",                      share_cells_above_400,
  "Listings within 4 km of a center, Manhattan (%)",                mb("share_within4", "Manhattan"),
  "Listings within 4 km of a center, Brooklyn (%)",                 mb("share_within4", "Brooklyn"),
  "Median distance to the nearer center, Manhattan (km)",           mb("median_dist", "Manhattan"),
  "Median distance to the nearer center, Brooklyn (km)",            mb("median_dist", "Brooklyn"),
  "Private rooms: rings compared, Manhattan and Brooklyn",          nrow(rings_private),
  "Private rooms: rings with Manhattan more expensive",             sum(rings_private$Manhattan > rings_private$Brooklyn),
  "Entire homes beyond 4 km: rings compared",                       nrow(rings_entire_beyond_4),
  "Entire homes beyond 4 km: rings with a difference below 7%",     sum(abs(rings_entire_beyond_4$Manhattan / rings_entire_beyond_4$Brooklyn - 1) < 0.07),
  "Entire homes, ring 4-5 km: median Manhattan (USD)",              ring_4_5$Manhattan,
  "Entire homes, ring 4-5 km: median Brooklyn (USD)",               ring_4_5$Brooklyn,
  "Entire homes at 6-8 km, Manhattan (%)",                          mb("share_entire_6_8", "Manhattan"),
  "Entire homes at 6-8 km, Brooklyn (%)",                           mb("share_entire_6_8", "Brooklyn"),
  "Entire homes in Manhattan within 4 km of a center (%)",          manhattan_entire$within_4,
  "Entire homes in Manhattan 8 km or more from a center (%)",       manhattan_entire$beyond_8,
  "Listings in Manhattan and Brooklyn (%)",                         share_manhattan_brooklyn
))

key_numbers %>% print(n = Inf)
write_csv(key_numbers, path_key_numbers)
