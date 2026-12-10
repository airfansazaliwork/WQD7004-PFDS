# ---------------- install package ----------------
# install.packages(c("dplyr", "stringr", "lubridate", "tidyr", "janitor"))
library(dplyr); 
library(stringr); 
library(lubridate); 
library(tidyr); 
library(janitor);

# ---------------- 1.load data from part 1 ----------------
df <- readRDS("stage1_clean.rds")
glimpse(df)
dim(df) # 113,973 rows x 15 columns 

# ---------------- 2. Text cleanup ----------------
# (a) property_type, district, tenure should have no near-duplicate labels
sapply(df[c("property_type", "district", "mukim", "tenure")],
       function(x) n_distinct(x) - n_distinct(str_to_lower(x)))   # expect all 0
tabyl(df, tenure)
tabyl(df, district)

# (b) scheme_name / road_name are free text: unify case so "JLN" and "Jln" match
df <- df %>% mutate(across(c(scheme_name, road_name), ~ str_to_upper(str_squish(.x))))

# (c) mukim and district: title case for presentation only
df <- df %>% mutate(across(c(district, mukim), ~ factor(str_to_title(as.character(.x)))))

## ---------------- 3. Floor level bands ----------------
# unit_level is only filled for strata homes. Landed homes get their own level.
strata_types <- c("Condominium/Apartment", "Flat", "Low-Cost Flat", "Town House")

df <- df %>%
  mutate(
    lvl      = str_to_upper(unit_level),
    lvl      = if_else(lvl %in% c("G", "LG", "UG"), "0", lvl),
    floor_no = as.numeric(str_extract(lvl, "^\\d+")),    # "3A" -> 3, "2&3" -> 2
    level_band = case_when(
      !(property_type %in% strata_types) ~ "Landed",
      is.na(floor_no)                    ~ "Unknown",
      floor_no == 0                      ~ "Ground",
      floor_no <= 5                      ~ "1-5",
      floor_no <= 10                     ~ "6-10",
      TRUE                               ~ "11+"),
    level_band = factor(level_band, levels = c("Landed", "Ground", "1-5", "6-10", "11+", "Unknown"))
  ) %>%
  select(-lvl, -floor_no)

count(df, level_band)     # expect roughly: Landed 73k, Ground 2.8k, 1-5 23.5k, 6-10 7k, 11+ 7k, , Unknown  27

## ----------------  4. Q1 dataset (regression, one row per transaction) ----------------
# Target: log_price. Predictors: property_type, district, size, level, tenure.
q1 <- df %>%
  select(log_price, price, property_type, district, log_land_area, land_area,
         level_band, tenure, year) %>%
  mutate(tenure = droplevels(tenure))

stopifnot(!anyNA(q1))
str(q1)
summary(q1)

##  ----------------  5. Q2 dataset (clustering, one row per district)  ---------------- 

yearly <- df %>%
  mutate(price_per_sqm = price / land_area) %>%
  group_by(district, year) %>%
  summarise(n = n(), median_psm = median(price_per_sqm), .groups = "drop")

print(yearly, n = Inf)       # check counts per year; see the completeness note below

make_q2 <- function(start_year, end_year) {
  yearly %>%
    group_by(district) %>%
    summarise(
      volume = sum(n),
      price_growth = (median_psm[year == end_year] /
                        median_psm[year == start_year])^
        (1 / (end_year - start_year)) - 1,
      .groups = "drop") %>%
    mutate(log_volume    = log(volume),
           volume_scaled = as.numeric(scale(log_volume)),
           growth_scaled = as.numeric(scale(price_growth)))
}

q2 <- make_q2(2021, 2025)      # main version (the planned 2021-2025 window)
q2_alt <- make_q2(2022, 2024)  # check: only years with fairly complete months
stopifnot(!anyNA(q2$price_growth))
print(arrange(q2, desc(volume)))
print(arrange(q2_alt, desc(volume)))

##  ----------------  6. Before/after summary  ---------------- 
s1_log <- read.csv("stage1_cleaning_log.csv")
print(s1_log)
raw_rows <- s1_log$rows_before[1]

count_na <- function(d) sum(is.na(d))
summary_tbl <- tibble(
  dataset = c("Raw (after reading)", "Stage 1 clean", "Q1 final", "Q2 final"),
  rows    = c(raw_rows, nrow(readRDS("stage1_clean.rds")), nrow(q1), nrow(q2)),
  columns = c(13, ncol(readRDS("stage1_clean.rds")), ncol(q1), ncol(q2)),
  missing_cells = c(NA, count_na(readRDS("stage1_clean.rds")),
                    count_na(q1), count_na(q2)))
print(summary_tbl)
summary(q1$price)


## Save --------------------------------------------------------------------
saveRDS(q1, "q1_regression.rds");  write.csv(q1, "q1_regression.csv", row.names = FALSE)
saveRDS(q2, "q2_district.rds");    write.csv(q2, "q2_district.csv", row.names = FALSE)
write.csv(yearly, "q2_yearly.csv", row.names = FALSE)
write.csv(summary_tbl, "stage2_summary.csv", row.names = FALSE)
