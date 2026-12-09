# =============================================================================
# WQD7004 Group Project - Stage 1: Structural, Numeric & Row-Level Cleaning
# Owner   : Person 1 (Arina)
# Input   : raw_napic_data.csv  (NAPIC Open Transaction Data, UTF-16, tab-separated)
# Output  : stage1_clean.rds    (hand over to Person 2 with this script)
# =============================================================================

# ---- 0. Packages ------------------------------------------------------------
# install.packages(c("readr", "dplyr", "tidyr", "stringr", "lubridate", "janitor"))
library(readr)      # fast file reading
library(dplyr)      # data manipulation
library(tidyr)      # tidy helpers
library(stringr)    # string cleaning
library(lubridate)  # date parsing
library(janitor)    # clean_names(), remove_empty(), get_dupes(), tabyl()

raw_file <- "raw_napic_data.csv"   # <- change to your file name/path

# A small log that records how many rows each step removes (useful for the report)
clean_log <- tibble(step = character(), rows_before = integer(),
                    rows_after = integer(), rows_removed = integer())
log_step <- function(step, before, after) {
  clean_log <<- add_row(clean_log, step = step, rows_before = before,
                        rows_after = after, rows_removed = before - after)
  message(sprintf("%-40s %7d -> %7d  (removed %d)", step, before, after, before - after))
}


# ---- 1. Load & Rename -------------------------------------------------------
# The file is UTF-16 LE and tab-separated, so read.csv() with defaults will fail.
# Read everything as character first; we convert types ourselves in Step 4.
raw <- read_tsv(raw_file,
                locale    = locale(encoding = "UTF-16LE"),
                col_types = cols(.default = col_character()),
                na        = character(),     # don't auto-convert anything to NA yet
                trim_ws   = TRUE)

dim(raw)          # expect 115,890 rows x 14 columns
names(raw)        # note: 'Unit' appears twice, trailing spaces, empty 14th column

# Drop the empty 14th column (created by the trailing tab on every line)
raw <- raw %>% select(-14)
# (alternative: raw <- janitor::remove_empty(raw, which = "cols"))

# Standardize names: clean_names() -> snake_case, then give clearer names
df <- raw %>%
  clean_names() %>%
  setNames(c("property_type", "district", "mukim", "scheme_name", "road_name",
             "month_year", "tenure", "land_area", "land_area_unit",
             "floor_area", "floor_area_unit", "unit_level", "price"))

# Trim stray spaces in every text column and turn blank strings into NA
df <- df %>%
  mutate(across(everything(), str_squish),
         across(everything(), ~ na_if(.x, "")))

glimpse(df)
n_raw <- nrow(df)
log_step("1. Raw file loaded", n_raw, n_raw)


# ---- 2. Scope Filter: Selangor (9 districts), 2021-2026 ---------------------
selangor_districts <- c("Gombak", "Hulu Langat", "Hulu Selangor", "Klang",
                        "Kuala Langat", "Kuala Selangor", "Petaling",
                        "Sabak Bernam", "Sepang")

# Parse "August 2021" into a real date, then extract year and month
df <- df %>%
  mutate(txn_date = my(month_year),          # lubridate: month-year -> 1st of month
         year     = year(txn_date),
         month    = month(txn_date))

sum(is.na(df$txn_date))                      # should be 0; check if not
tabyl(df, district)                          # confirm only the 9 districts appear

before <- nrow(df)
df <- df %>%
  filter(district %in% selangor_districts,
         between(year, 2021, 2026))
log_step("2. Scope filter (Selangor, 2021-2026)", before, nrow(df))


# ---- 3. Duplicates ----------------------------------------------------------
# Inspect them first (janitor), then remove exact duplicate rows
dupes <- get_dupes(df)          # all columns
nrow(dupes)

before <- nrow(df)
df <- distinct(df)
log_step("3. Remove exact duplicates", before, nrow(df))


# ---- 4. Numeric Parsing -----------------------------------------------------
# Remove "RM" and thousands commas; "-" becomes NA; convert to numeric
to_num <- function(x) {
  x <- str_remove_all(x, "RM|,")
  x <- na_if(str_trim(x), "-")
  as.numeric(x)
}

df <- df %>%
  mutate(price      = to_num(price),
         land_area  = to_num(land_area),
         floor_area = to_num(floor_area),
         across(c(floor_area_unit, unit_level), ~ na_if(.x, "-")))

summary(df[, c("price", "land_area", "floor_area")])

# Check all area units are sq.m (rows with no floor area have no floor unit)
tabyl(df, land_area_unit)
tabyl(df, floor_area_unit)
stopifnot(all(df$land_area_unit == "sq.m", na.rm = TRUE),
          all(df$floor_area_unit == "sq.m", na.rm = TRUE))

# Units are all sq.m, so the unit columns carry no information -> drop them
df <- df %>% select(-land_area_unit, -floor_area_unit)


# ---- 5. Missing Values ------------------------------------------------------
# Count missing values in every column (for the report)
missing_summary <- df %>%
  summarise(across(everything(), ~ sum(is.na(.x)))) %>%
  pivot_longer(everything(), names_to = "column", values_to = "n_missing") %>%
  arrange(desc(n_missing))
print(missing_summary)

# Drop rows missing the key fields only. Keep rows missing floor_area / unit_level
# (these are naturally blank for landed houses or flats respectively).
key_cols <- c("price", "land_area", "district", "property_type")
before <- nrow(df)
df <- df %>% drop_na(all_of(key_cols))
log_step("5. Drop rows missing key fields", before, nrow(df))


# ---- 6. Outliers ------------------------------------------------------------
# 6a. Impossible values
before <- nrow(df)
df <- df %>% filter(price > 1000, land_area > 0)
log_step("6a. Remove price <= 1000 or area <= 0", before, nrow(df))

# 6b. Extreme values: 3 x IQR fence on log(price) and log(land_area),
#     computed separately within each property type
iqr_flag <- function(x, k = 3) {
  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  fence <- k * (q[2] - q[1])
  x < q[1] - fence | x > q[2] + fence
}

df <- df %>%
  group_by(property_type) %>%
  mutate(log_price     = log(price),
         log_land_area = log(land_area),
         outlier_price = iqr_flag(log_price),
         outlier_area  = iqr_flag(log_land_area)) %>%
  ungroup()

# How many outliers per property type (for the report)
df %>%
  group_by(property_type) %>%
  summarise(n = n(),
            price_outliers = sum(outlier_price),
            area_outliers  = sum(outlier_area),
            removed        = sum(outlier_price | outlier_area)) %>%
  arrange(desc(removed)) %>%
  print()

before <- nrow(df)
df <- df %>%
  filter(!outlier_price, !outlier_area) %>%
  select(-outlier_price, -outlier_area)
log_step("6b. Remove 3xIQR extremes (log, by type)", before, nrow(df))


# ---- 7. Completeness Check --------------------------------------------------
monthly_counts <- df %>%
  count(year, month, name = "n_transactions") %>%
  arrange(year, month)

# Flag months with fewer than half the median monthly count
median_n <- median(monthly_counts$n_transactions)
monthly_counts <- monthly_counts %>%
  mutate(low_month = n_transactions < 0.5 * median_n)

print(monthly_counts, n = Inf)
filter(monthly_counts, low_month)    # compare these with the NAPIC portal

# Yearly view
df %>% count(year, name = "n_transactions") %>% print()
# NOTE: If NAPIC has added records for the low months (especially late 2024
# onwards), download the updated file and rerun this whole script.


# ---- 8. Final tidy-up & Save ------------------------------------------------
df <- df %>%
  mutate(across(c(property_type, district, mukim, tenure), as.factor)) %>%
  select(property_type, district, mukim, scheme_name, road_name,
         txn_date, year, month, tenure,
         land_area, floor_area, unit_level, price, log_price, log_land_area)

glimpse(df)
print(clean_log)

saveRDS(df, "stage1_clean.rds")
write_csv(clean_log, "stage1_cleaning_log.csv")   # optional: for the report
message("Saved stage1_clean.rds with ", nrow(df), " rows and ", ncol(df), " columns.")
