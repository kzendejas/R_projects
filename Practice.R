library(tidyverse)
df <- tribble(
  ~claim_id, ~patient_id, ~drug_name, ~ndc, ~fill_date, ~units, ~gross_cost, ~rebate_pct, ~plan_id, ~year,
  1, 101, "DrugA", "0001", "2021-01-05", 30, 3000, 0.15, "A1", 2021,
  2, 101, "DrugA", "0001", "2021-02-05", 30, 3000, 0.15, "A1", 2021,
  3, 102, "DrugA", "0001", "2021-03-01", 60, 6000, 0.15, "A1", 2021,
  4, 103, "DrugB", "0002", "2021-01-10", 30, 1500, 0.05, "A1", 2021,
  5, 103, "DrugB", "0002", "2022-01-10", 30, 2000, 0.05, "A1", 2022,
  6, 104, "DrugA", "0001", "2022-02-01", 30, 3300, 0.20, "A1", 2022,
  7, 104, "DrugA", "0001", "2022-03-01", 30, 3300, 0.20, "A1", 2022,
  8, 105, "DrugA", "0001", "2022-03-15", NA, 3300, 0.20, "A1", 2022,
  9, 106, "DrugB", "0002", "2022-04-01", 30, -1500, 0.05, "A1", 2022,
  10, 107, "DrugC", "0003", "2022-05-01", 30, 5000, NA, "A1", 2022,
  11, 107, "DrugC", "0003", "2022-05-01", 30, 5000, NA, "A1", 2022
)



# Concepts to be familiar with

library(tidyverse)
library(assertthat)
library(lubridate)

# Import:
df <- readr::read_csv(file = "filename")
df <- readxl::read_excel(file = "filename", sheet = "Sheet 1")

# Data manipulation commands:

View() = br
select() = keep
rename(new_name = old_name) = rename
filter() = keep if
arrange() = gsort

mutate() = gen
summarise() = collapse
group_by() = bysort

# Duplicates
distinct() = duplicates drop

keep year
duplicatates drop =
df <- df %>% distinct(year)

duplicates tag x, gen(dup) =
df <- df %>%
  group_by(x) %>%
  mutate(dup = n()) %<%
  ungroup()

# Append and merge
append using "df2" = 
df <- bind_rows(df1, df2)

use "x.dta", clear
merge 1:1 id using "y.dta" = 
x %>% inner_join(y, by = "id")

use "x.dta", clear
merge m:1 id using "y.dta" 
x %>% left_join(y, by = "id")

# select() ####################################################################
  # similar to br

  # To just look at two id columns
  df %>% select(claim_id, patient_id) 
  
  # To put two id columns in a separate df
  ids <- df %>% select(claim_id, patient_id) 

# filter() ####################################################################
  # similar to br if
  
  # To just filter at two id columns
  df %>% filter(year == 2022) 
  
  # To put two id columns in a separate df
  claims_2022 <- df %>% filter(year == 2022) 

  # Multiple conditions
  df %>% filter(year == 2022 & (drug_name == "DrugB" | drug_name == "DrugC"))
  
  
# mutate() ####################################################################
  # similar to gen
  
  # Flag when rebate_pct is greater than .1
  df <- df %>% mutate(flag_high_rebate = rebate_pct > .1)
  
  
# summarise()###################################################################
  # similar to collapse
# group_by()####################################################################
  # similar to bysort
  
  # Find cost per drug
  df %>% group_by(drug_name) %>% 
    summarise(drug_cost = sum(gross_cost))
  
  # as df
  gross_drug_cost <- df %>% group_by(drug_name) %>% 
    summarise(drug_cost = sum(gross_cost))
  
# arrange() ####################################################################
  # similar to sort
  
  # Make a new df sorted on claim_id and fill date 
  arranged <- df %>% arrange(claim_id, fill_date)
  
  # Sort the dataset on rebate_pct
  df <- df %>% arrange(rebate_pct)
  
  # Print the dataset sorter on rebate
  df %>% arrange(rebate_pct)
  
# distinct() ####################################################################
  # similar to duplicates drop/duplicates tag/dup etc.
  
  # prints unique years
  df %>% distinct(year)
  
  # new dataset with unique drug names
  drugs <- df %>% 
    distinct(drug_name)
  
  # new dataset with unique drugs and patienets
  drug_patient <- df %>% distinct(drug_name, patient_id)
  # sort it
  drug_patient <- drug_patient %>% arrange(drug_name, patient_id)
  
# count() ####################################################################
  # similar to collapse (sum)
  
  # counts number of rows in the df with these attributes/dups
  df %>% group_by(drug_name, patient_id) %>% summarise(n = n())
  
  # The same as above
  df %>% count(drug_name, patient_id)
  
# if_else()  ###################################################################
  
  # Flag when it's drug a
  df <- df %>% mutate(drug_a_claims = if_else(drug_name == "DrugA", 1, 0))
  
  # Flag high cost
  df <- df %>% mutate(high_cost = if_else(gross_cost > 2500, 1, 0))
  
# case_when() ##################################################################

  # Flag high cost
  df <- df %>% mutate(high_cost2 = case_when(gross_cost == 3000 ~ "high"))

# Merges ######################################################################
left_join()
inner_join()
right_join()
full_join()
anti_join()

# Find dups  ##################################################################

  # claim_id are unique
  df %>% 
    distinct(claim_id) %>% 
    arrange(claim_id)
  
  # patient_id are not
  df %>% 
    distinct(patient_id) %>% 
    arrange(patient_id)

  # find patient_id dups
  df %>% 
    count(patient_id) %>% 
    filter(n > 1)


# Dates ##################################################################
library(lubridate)
as.Date()
difftime()
  
  # Example
  
  mutate(days_between = as.numeric(difftime(date2, date1, units = "days")))

# lag/lead
group_by(firm) %>%
  mutate(growth = revenue / lag(revenue) - 1)

# Missing data
is.na()
replace_na()
coalesce()

library(tidyverse)
library(assertthat)
library(lubridate)
######## PRACTICE DATA SET #####################################################
set.seed(123)

n <- 5000

claims <- data.frame(
  patient_id = sample(1:1000, n, replace = TRUE),
  provider_id = sample(1:200, n, replace = TRUE),
  service_date = sample(seq(as.Date("2016-01-01"), 
                            as.Date("2018-12-31"), 
                            by="day"), n, replace = TRUE),
  diagnosis = sample(c("Diabetes", "Cancer", "Cardio", "Ortho"), n, replace = TRUE),
  drug_cost = round(runif(n, 50, 5000), 2),
  units = sample(1:10, n, replace = TRUE)
)

claims$total_cost <- claims$drug_cost * claims$units

providers <- data.frame(
  provider_id = 1:200,
  region = sample(c("Northeast", "South", "Midwest", "West"), 200, replace = TRUE),
  ownership = sample(c("Hospital", "Independent"), 200, replace = TRUE)
)
################################################################################

## OTHER ##
# Number of rows by patient id
  claims <- claims %>% mutate(counter = 1)
  claims <- claims %>% group_by(patient_id) %>% 
    mutate(num_patient_rows = sum(counter)) 
  
# Number of rows by provider id
  claims <- claims %>% group_by(provider_id) %>% 
    mutate(num_provider_rows = sum(counter)) 

# Unique diseases
  unique(claims$diagnosis)

# Unique patient_id and provider_id
  
  unique_patient_id <- claims %>% distinct(patient_id)
  unique_provider_id <- claims %>% distinct(provider_id)

  
# 1. Data validation
## a. Check if any rows have negative costs.
  claims %>% filter(drug_cost < 0) # to find out if there are and how many
  # View(claims %>% filter(drug_cost < 100)) # to browse data like in Stata
  
# Answer
  claims %>% filter(drug_cost < 0 | total_cost < 0)
  sum(claims$drug_cost < 0)
  sum(claims$total_cost < 0)
  
  
## b. Check if revenue equals cost × units.
  claims <- claims %>% mutate(revenue = drug_cost * units)
  assert_that(are_equal(claims$total_cost, claims$revenue))  
  claims <- claims %>% select(-revenue)
  
# Answer
  claims %>%
    mutate(check = drug_cost * units - total_cost) %>%
    filter(abs(check) > 1e-6)
  

## c. Check if any patient appears twice on the same day.
  duplicates <- claims %>% 
    count(patient_id, service_date) %>%
    filter(n > 1)

# Answer (wihtout making a new df)
  claims %>%
    count(patient_id, service_date) %>%
    filter(n > 1)

  
# 2. Annual spending
  # a. Total spending per year
  
  claims <- claims %>% mutate(service_year = year(service_date))
  year_spend <- claims %>% group_by(service_year) %>% 
                                    summarise(year_spend = sum(total_cost))
  
# Answer (same but in one go)
  claims %>%
    mutate(year = year(service_date)) %>%
    group_by(year) %>%
    summarise(total_spending = sum(total_cost, na.rm = TRUE))
  
  
  # b. Total spending per diagnosis per year
  year_spend_diag <- claims %>% group_by(service_year, diagnosis) %>% 
    summarise(year_spend = sum(total_cost))
  
  year_spend_diag_wide  <- year_spend_diag %>%
    pivot_wider(
      names_from  = service_year,
      values_from = year_spend)
  
# Answer
  claims %>%
    mutate(year = year(service_date)) %>%
    group_by(year, diagnosis) %>%
    summarise(total_spending = sum(total_cost, na.rm = TRUE),
              .groups = "drop")
  
  
# 3. Patient-Level Aggregation
  # For each patient:
  # a. Total spending
  patient_spend <- claims %>% group_by(patient_id) %>% 
                                summarise(patient_spend = sum(total_cost))
  # check unique patients
  unique_count <- claims %>% 
    summarise(count = n_distinct(patient_id))
  
  # b. First service date
  patient_first_service <- claims %>% group_by(patient_id) %>% 
    summarise(first_date = min(service_date))
  
  # c. Number of visits
  patient_num_visits <- claims %>% group_by(patient_id) %>% 
    summarise(n = n())
  ## THese two are the exact same!
  patient_num_visits <- claims %>% 
    count(patient_id)
  
# Answer (all in one)
  claims %>%
    group_by(patient_id) %>%
    summarise(
      total_spending = sum(total_cost, na.rm = TRUE),
      first_service = min(service_date),
      num_visits = n(),
      .groups = "drop"
    )

# 4. Readmission Flag
  
  # For each patient:
  # a. Flag if they had another visit within 30 days.
  # group_by(patient_id)
  # arrange(service_date)
  # lag(service_date)
  # 
  # claims <- claims %>%
  #   group_by(patient_id) %>%
  #   mutate(
  #     days_diff_prev = as.numeric(difftime(service_date, lag(service_date), units = "days")), # Calculate difference from previous visit
  #     flag_within_30 = ifelse(is.na(days_diff_prev), FALSE, days_diff_prev <= 30) # Flag if difference <= 30
  #   )
  # 
  # claims <- claims %>%
  #   group_by(patient_id) %>% 
  #   mutate(
  #     days_diff_visits = difftime(service_date, lag(service_date), units = "days"))
  # 
  # claims <- claims %>%
  #   group_by(patient_id) %>% 
  #   mutate(
  #     days_diff_visits_num = as.numeric(difftime(service_date, lag(service_date), units = "days")))
  # 
  # claims <- claims %>%
  #   arrange(patient_id, .by_group = TRUE) %>% 
  #   mutate(
  #     days_diff_visits_num = as.numeric(difftime(service_date, lag(service_date), units = "days")))
  
# Answer
  claims %>%
    arrange(patient_id, service_date) %>%
    group_by(patient_id) %>%
    mutate(
      prev_date = lag(service_date),
      days_since_last = as.numeric(service_date - prev_date),
      readmit_30 = if_else(!is.na(days_since_last) & 
                             days_since_last <= 30, 1, 0)
    )
  
# 5. Joins
  
  # Join providers to claims.
  unique(providers$provider_id) # unique on this id field
  
  claims_providers_data <- providers %>% 
    left_join(claims, by = "provider_id", relationship = "many-to-one")

# Answer
  claims_joined <- claims %>%
    left_join(providers, by = "provider_id")
  nrow(claims)
  nrow(claims_joined)
  # alternative
  anti_join(claims, providers, by = "provider_id")
  
  # Then compute: 
  #   Average cost by region
  avg_region_spend <- claims_providers_data %>% group_by(region) %>% 
    summarise(avg_cost = mean(total_cost))
  
# Answer
  claims_joined %>%
    group_by(region) %>%
    summarise(avg_cost = mean(total_cost, na.rm = TRUE))
  

  #   Total spending by ownership type
  total_ownership_spend <- claims_providers_data %>% group_by(ownership) %>% 
    summarise(total_spend = sum(total_cost))
  
# Answer 
  claims_joined %>%
    group_by(ownership) %>%
    summarise(total_spending = sum(total_cost, na.rm = TRUE))
  
# 6. Growth Rates
  
  # Compute annual spending by region.
  annual_region_spend <- claims_providers_data %>% group_by(region, service_year) %>% 
    summarise(spend = sum(total_cost), .groups = "drop")
  
  # make wide
  # both ways work
    wide_annual_region_spend <- annual_region_spend %>% pivot_wider(
      names_from = region,
      values_from = spend
    )
    wide_annual_region_spend <- annual_region_spend %>% pivot_wider(
      names_from = service_year,
      values_from = spend
    )
  
# Answer
    region_year <- claims_joined %>%
      mutate(year = year(service_date)) %>%
      group_by(region, year) %>%
      summarise(total_spending = sum(total_cost), .groups = "drop")
    
  # Then calculate year-over-year growth for each region.
  annual_region_growth <- claims_providers_data %>% 
    group_by(region, service_year) %>% 
    
#answer
    region_year %>%
    arrange(region, year) %>%
    group_by(region) %>%
    mutate(growth = total_spending / lag(total_spending) - 1)
  
# 7. Weighted Average Cost
  
  # Compute weighted average drug cost per diagnosis (weighted by units).
 # weighted <- claims_providers_data %>% group_by(diagnosis) %>% summarise(avg = weighted.mean(drug_cost))

# Answer
  claims %>%
    group_by(diagnosis) %>%
    summarise(weighted_avg_cost = 
                weighted.mean(drug_cost, units))
  
# 8. High-Cost Flag
  
  # Create a variable ths is High cost = total_cost > 3000
  # Then compute percentage of high-cost claims by region.
# Answer
  claims_joined %>%
    mutate(high_cost = if_else(total_cost > 3000, 1, 0)) %>%
    group_by(region) %>%
    summarise(percent_high_cost = mean(high_cost))
  
  # To-study (lag and sorting)
  # Always use na.rm = TRUE
  # Check joins for row multiplication
  # Sort before lag
  # Use weighted.mean correctly
  # Explain grouping logic clearly
    
  
  