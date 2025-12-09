# Load libraries and install ----
pkgs = c("tidyverse", "magrittr", "tidycensus", "stringr")
for(pkg in pkgs){
  if(!require(pkg, quietly = TRUE, character.only = TRUE)){
    install.packages(pkg, quiet = TRUE)
    require(pkg, quietly = TRUE, character.only = TRUE)
  }
}

# Set up ACS pull ----
load_all_vars <- function(year){
  
  ## Load 3 variable sets
  bc_vars <- load_variables(year, "acs5", cache = TRUE)
  dp_vars <- load_variables(year, "acs5/profile", cache = TRUE)
  s_vars <- load_variables(year, "acs5/subject", cache = TRUE)
  
  ## Drop geography column from bc_vars
  bc_vars <- subset(bc_vars, select = -c(geography))
  
  return(bind_rows(bc_vars, dp_vars, s_vars))
}

# year <- 2015 # latest 5-year ACS currently available
bg_2010 <- c("250173501043", "250173514031", "250173514033",
             "250173514035", "250173514032", "250173514034",
             "250173514042", "250173514043", "250173514044",
             "250173514041")
bg_2020 <- c("250173501071", "250173514034", "250173514032",
             "250173514033", "250173514031", "250173514035",
             "250173514041", "250173514043", "250173514042",
             "250173514044")

# Load API key
census_api_key("7d60299ca136e7d629f8a4367b988aa571bc6991")

# RACE & ETHNICITY ----

# Set up table
race_ethnicity_acs_5yr <- data.frame()

# For each year... 2013-2019
for(year in 2013:2019) {
  
  ## Pull ACS data
  raw_race <- get_acs(
    survey      = "acs5",
    geography   = "block group",
    state       = "MA",
    table       = "B03002",     # Hispanic or Latino origin by race
    year        = year,
    cache_table = TRUE,
    output      = "tidy"
  )
  
  ## Add variable labels 
  vars <- load_all_vars(year) %>% 
    select(name, label)
  
  raw_race_labeled <- raw_race %>%
    left_join(vars, by = c("variable" = "name"))
  
  ## Keep only East Somerville block groups 
  ## Labels look like: "Estimate!!Total!!Population 5 years and over" etc.
  race_acs_table_bg <- raw_race_labeled %>%
    filter(
      GEOID %in% bg_2010,
      variable %in% c("B03002_001", "B03002_003", "B03002_004", "B03002_005",
                      "B03002_006", "B03002_007", "B03002_008", "B03002_009",
                      "B03002_012")
    ) %>%
    mutate(
      year = year,
      description = str_remove(label, "^Estimate!!")
    ) %>%
    select(year, variable, description, estimate, moe, NAME)
  
  ## Aggregate all East Somerville tracts
  race_acs_table <- race_acs_table_bg %>%
    group_by(year, variable, description) %>%
    summarize_at(vars(estimate, moe), sum, na.rm = TRUE)
  
  ## Add to table
  race_ethnicity_acs_5yr <- race_ethnicity_acs_5yr %>% bind_rows(race_acs_table)
}