################################################################################
#                                                                              #
#   DATA CLEANING AND PREPARATION                                              #
#   Countries: France (FR), Spain (ES), Italy (IT)                             #
#                                                                              #
################################################################################

library(tidyverse)
library(dplyr)
library(tidyr)
library(lubridate)
library(purrr)
library(readxl)
library(stringr)
library(readxl)
library(readr)
library(lubridate)
library(purrr)
library(openxlsx)
library(writexl)

#===============================================================================
# PHASE 1: Importing Energy Datasets
#===============================================================================
df_0509 <- read_xlsx("Energy 2005-2015.xlsx", sheet = "MDV 2005-2009")
df_1013 <- read_xlsx("Energy 2005-2015.xlsx", sheet = "MDV 2010-2013")
df_1415 <- read_xlsx("Energy 2005-2015.xlsx", sheet = "MDV 2014-2015")
df_1618 <- read_xlsx("Energy 2016-2018.xlsx")
df_19 <- read_xlsx("Energy 2019.xlsx")
df_20 <- read_xlsx("Energy 2020.xlsx")
df_21 <- read_xlsx("Energy 2021.xlsx")
df_22 <- read_xlsx("Energy 2022.xlsx")
df_23 <- read_xlsx("Energy 2023.xlsx")
df_24 <- read_xlsx("Energy 2024.xlsx")
df_25 <- read_xlsx("Energy 2025.xlsx")

cols_to_keep <- c("Country", "month", "year", "prod_hy", "prod_tn", 
                  "prod_fossil_fuel", "lignite", "hard_coal", "gas", "oil", 
                  "fossil_other", "mixed_fuels", "prod_other_renew", 
                  "wind", "prod_not_clearly", "exg_saldo", "cons_total")

target_countries <- c("IT", "ES", "FR")

list_of_dfs <- list(df_0509, df_1013, df_1415)

df_0515 <- bind_rows(
  lapply(list_of_dfs, function(df) {
    df %>%
      select(any_of(cols_to_keep)) %>% 
      filter(Country %in% target_countries)
  })
)

# 1. Clean 2005-2009
clean_0509 <- df_0509 %>%
  select(
    country = Country, month, year,
    hydro = prod_hy,
    nuclear = prod_tn,
    fossil_total = prod_fossil_fuels,
    lignite = `-> of which lignite`,
    hard_coal = `-> of which hard coal`,
    gas = `-> of which gas`,
    oil = `-> of which oil`,
    fossil_other = `-> of which not attribuable`,
    mixed_fuels = `-> of which mixed fuels`,
    renew_other = prod_other_renew,
    wind = `-> of which wind`,
    unclear = prod_not_clearly,
    exg_saldo = exg_saldo,
    consumption = cons_total
  ) %>%
  filter(country %in% target_countries) %>%
  mutate(solar = NA_real_, biomass = NA_real_, 
         hydro_renew = NA_real_, hydro_other = NA_real_, 
         fossil_other = NA_real_) %>%
  mutate(across(c(hydro, nuclear, fossil_total, lignite, hard_coal, gas, oil, 
                fossil_other, mixed_fuels, renew_other, wind, solar, 
                biomass, unclear, exg_saldo, consumption), 
              ~ as.numeric(gsub(",", "", .))),
         renew_total = renew_other)

# 2. Clean 2010-2013 (Adding solar and biomass)
clean_1013 <- df_1013 %>%
  select(
    country = Country, month, year,
    hydro = prod_hy,
    nuclear = prod_tn,
    fossil_total = prod_fossil_fuels,
    lignite = `-> of which lignite`,
    hard_coal = `-> of which hard coal`,
    gas = `-> of which gas`,
    oil = `-> of which oil`,
    mixed_fuels = `-> of which mixed fuels`,
    renew_other = prod_other_renew,
    wind = `-> of which wind`,
    solar = `-> of which solar`,
    biomass = `-> of which biomass`,
    unclear = prod_not_clearly,
    exg_saldo = exg_saldo,
    consumption = cons_total
  ) %>%
  filter(country %in% target_countries) %>%
  mutate(hydro_renew = NA_real_, hydro_other = NA_real_, fossil_other = NA_real_) %>%
  mutate(across(c(hydro, nuclear, fossil_total, lignite, hard_coal, gas, oil, 
                mixed_fuels, renew_other, wind, solar, 
                biomass, unclear, exg_saldo, consumption), 
              ~ as.numeric(gsub(",", "", .))),
         renew_total = renew_other)

# 3. Clean 2014-2015
clean_1415 <- df_1415 %>%
  select(
    country = Country, month, year,
    hydro = net_gen_hydro,
    hydro_renew = `-> of_which_renew`,
    hydro_other = `-> of_which_other_hydro`,
    nuclear = net_gen_nuclear,
    fossil_total = prod_fossil_fuels,       
    lignite = `-> of which lignite`,      
    hard_coal = `-> of which hard coal`,   
    gas = `-> of which gas`,
    oil = `-> of which oil`,
    mixed_fuels = `-> of which mixed fuels`,
    fossil_other = `-> of_which_other_fossil_fuels`,
    wind = `-> of which wind`,
    solar = `-> of which solar`,                        
    biomass = `-> of which biomass`,                  
    renew_other = `-> of_which_other_renewable`,
    unclear = net_gen_not_clearly,
    exg_saldo = exg_saldo,
    consumption = consumption
  ) %>%
  filter(country %in% target_countries) %>%
  mutate(across(c(hydro, nuclear, fossil_total, lignite, hard_coal, gas, oil, 
                  mixed_fuels, renew_other, wind, solar, 
                  biomass, unclear, exg_saldo, consumption), 
                ~ as.numeric(gsub(",", "", .))),
         renew_total = wind + solar + biomass + renew_other + hydro)

# 4. Bind the harmonized dataframes
clean_0515 <- bind_rows(clean_0509, clean_1013, clean_1415)


# Function for all post-2015 datasets
process_modern_entsoe <- function(df) {
  df %>%
    filter(Country %in% target_countries) %>%
    mutate(Category = str_replace_all(Category, "_", " ")) %>%
    mutate(ProvidedValue = suppressWarnings(as.numeric(str_remove_all(ProvidedValue, ",")))) %>%
    group_by(Country, Month, Year, Category) %>%
    summarise(ProvidedValue = sum(ProvidedValue, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = Category, values_from = ProvidedValue) %>%
    mutate(
      country = Country,
      month = Month,
      year = Year,
      
      hydro = rowSums(across(any_of(c("Hydro RunOfRiver and poundage", "Hydro Marine"))), na.rm = TRUE),
      nuclear = rowSums(across(any_of("Nuclear")), na.rm = TRUE),
      lignite = rowSums(across(any_of(c("Fossil Brown coal Lignite", "Fossil Brown coal/Lignite"))), na.rm = TRUE),
      mixed_fuels = rowSums(across(any_of("Fossil Mixed fuels")), na.rm = TRUE),
      fossil_other = rowSums(across(any_of("Fossil Other")), na.rm = TRUE),
      hard_coal = rowSums(across(any_of(c("Fossil Hard coal", "Fossil Coal derived gas"))), na.rm = TRUE),
      fossil_gas = rowSums(across(any_of("Fossil Gas")), na.rm = TRUE),
      biogas = rowSums(across(any_of("Biogas")), na.rm = TRUE),
      oil = rowSums(across(any_of(c("Fossil Oil", "Fossil Oil shale", "Fossil Peat"))), na.rm = TRUE),
      geothermal = rowSums(across(any_of("Geothermal")), na.rm = TRUE),
      renew_other = rowSums(across(any_of("Other renewable")), na.rm = TRUE),
      unclear = rowSums(across(any_of("Non identified net gen")), na.rm = TRUE),
      wind = rowSums(across(any_of(c("Wind Onshore", "Wind Offshore"))), na.rm = TRUE),
      solar = rowSums(across(any_of(c("Solar PV", "Solar Thermal"))), na.rm = TRUE),
      waste_rw = rowSums(across(any_of("Waste renewable")), na.rm = TRUE),
      waste = rowSums(across(any_of("Waste non renewable")), na.rm = TRUE),
      nonrenew_other = rowSums(across(any_of("Other non renewable")), na.rm = TRUE),
      biomass = rowSums(across(any_of("Biomass")), na.rm = TRUE),
      imports = rowSums(across(any_of("Imports")), na.rm = TRUE),
      exports = rowSums(across(any_of("Exports")), na.rm = TRUE)
    ) %>%

    mutate(
      gas = rowSums(across(any_of(c("fossil_gas", "biogas"))), na.rm = TRUE),
      fossil_total = rowSums(across(any_of(c("lignite", "mixed_fuels", "fossil_other", "hard_coal", "fossil_gas", "oil", "nonrenew_other"))), na.rm = TRUE),
      renew_total = rowSums(across(any_of(c("hydro", "biogas", "geothermal", "renew_other", "wind", "solar", "waste_rw", "biomass"))), na.rm = TRUE),
      exg_saldo = rowSums(across(any_of("imports")), na.rm = TRUE) - rowSums(across(any_of("exports")), na.rm = TRUE)
    ) %>%
    
    select(country, month, year, hydro, nuclear, lignite, hard_coal, gas, oil, wind, solar, biomass, mixed_fuels,
           fossil_other, fossil_total, geothermal, renew_total, renew_other, unclear, exg_saldo, nonrenew_other, waste) 
}

# Apply it to your dataframes
clean_1618 <- process_modern_entsoe(df_1618)

target_countries <- c("IT", "ES", "FR")

standardize_long <- function(df) {
  df %>%
    rename(country_standard = any_of(c("Country", "Area"))) %>%
    select(country_standard, Month, Year, Category, ProvidedValue) %>%
    mutate(ProvidedValue = suppressWarnings(as.numeric(str_remove_all(ProvidedValue, ",")))) %>%
    mutate(Category = str_replace_all(Category, "_", " ")) %>%
    mutate(Category = str_replace(Category, "^Export$", "Exports"))
}

# Apply this to all 7 raw dataframes and bind them
long_1925 <- bind_rows(
  standardize_long(df_19),
  standardize_long(df_20),
  standardize_long(df_21),
  standardize_long(df_22),
  standardize_long(df_23),
  standardize_long(df_24),
  standardize_long(df_25)
) %>%
  filter(country_standard %in% target_countries)

#===============================================================================
# PHASE 2: Filter, Pivot, and Map
#===============================================================================

clean_1925 <- long_1925 %>%
  group_by(country_standard, Month, Year, Category) %>%
  summarise(ProvidedValue = sum(ProvidedValue, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = Category, values_from = ProvidedValue) %>%
  mutate(
    country = country_standard,
    month = Month,
    year = Year,
    
    hydro = rowSums(across(any_of(c("Hydro RunOfRiver and poundage", "Hydro Water Reservoir", "Marine"))), na.rm = TRUE),
    nuclear = rowSums(across(any_of("Nuclear")), na.rm = TRUE),
    lignite = rowSums(across(any_of(c("Fossil Brown coal Lignite", "Fossil Brown coal/Lignite"))), na.rm = TRUE),
    mixed_fuels = rowSums(across(any_of("Fossil Mixed fuels")), na.rm = TRUE),
    fossil_other = rowSums(across(any_of("Fossil Other")), na.rm = TRUE),
    hard_coal = rowSums(across(any_of(c("Fossil Hard coal", "Fossil Coal-derived gas"))), na.rm = TRUE),
    fossil_gas = rowSums(across(any_of("Fossil Gas")), na.rm = TRUE),
    biogas = rowSums(across(any_of("Biogas")), na.rm = TRUE),
    oil = rowSums(across(any_of(c("Fossil Oil", "Fossil Oil shale", "Fossil Peat"))), na.rm = TRUE),
    geothermal = rowSums(across(any_of("Geothermal")), na.rm = TRUE),
    renew_other = rowSums(across(any_of("Other renewable")), na.rm = TRUE),
    unclear = rowSums(across(any_of(c("Non identified net gen", "Other"))), na.rm = TRUE),
    wind = rowSums(across(any_of(c("Wind Onshore", "Wind Offshore"))), na.rm = TRUE),
    solar = rowSums(across(any_of(c("Solar", "Solar Thermal", "Solar PV"))), na.rm = TRUE), 
    waste_rw = rowSums(across(any_of("Waste renewable")), na.rm = TRUE),
    waste = rowSums(across(any_of(c("Waste non renewable", "Waste"))), na.rm = TRUE),
    nonrenew_other = rowSums(across(any_of("Other non renewable")), na.rm = TRUE),
    biomass = rowSums(across(any_of("Biomass")), na.rm = TRUE),
    imports = rowSums(across(any_of("Imports")), na.rm = TRUE),
    exports = rowSums(across(any_of("Exports")), na.rm = TRUE)
  ) %>%
  mutate(
    gas = rowSums(across(any_of(c("fossil_gas", "biogas"))), na.rm = TRUE),
    fossil_total = rowSums(across(any_of(c("lignite", "mixed_fuels", "fossil_other", "hard_coal", "fossil_gas", "oil", "nonrenew_other"))), na.rm = TRUE),
    renew_total = rowSums(across(any_of(c("hydro", "biogas", "geothermal", "renew_other", "wind", "solar", "waste_rw", "biomass"))), na.rm = TRUE),
    exg_saldo = rowSums(across(any_of("imports")), na.rm = TRUE) - rowSums(across(any_of("exports")), na.rm = TRUE)
  ) %>%
  
  select(country, month, year, hydro, nuclear, lignite, hard_coal, gas, oil, wind, solar, biomass, mixed_fuels,
         fossil_other, fossil_total, geothermal, renew_total, renew_other, unclear, exg_saldo, nonrenew_other, waste)


df_energy_notrade <- bind_rows(clean_0515, clean_1618, clean_1925) %>%
  arrange(country, year, month)


clean_eurostat_xlsx <- function(file_path, sheet_name, variable_name) {
  raw_data <- suppressMessages(read_excel(file_path, sheet = sheet_name, skip = 9, col_names = FALSE))
  date_row <- as.character(raw_data[1, ])
  dates <- date_row[grepl("^\\d{4}-\\d{2}", date_row)]
  extract_country <- function(country_name, iso_code) {
    c_row <- raw_data %>% filter(...1 == country_name)
    if(nrow(c_row) == 0) return(NULL)
    vals_raw <- as.character(c_row[1, -1])
    vals <- vals_raw[seq(1, length(vals_raw), by = 2)]
    vals <- vals[1:length(dates)]
    vals[vals == ":"] <- NA
    vals <- suppressWarnings(as.numeric(vals))
    tibble(
      country = iso_code,
      date = dates,
      !!variable_name := vals
    )
  }
  
  bind_rows(
    extract_country("Spain", "ES"),
    extract_country("France", "FR"),
    extract_country("Italy", "IT")
  ) %>%
    separate(date, into = c("year", "month"), sep = "-") %>%
    mutate(
      year = as.numeric(year),
      month = as.numeric(month)
    )
}

# Importing Data for Energy Trade
file_path <- ""

clean_imports <- clean_eurostat_xlsx(file_path, "Sheet 1", "imports")
clean_exports <- clean_eurostat_xlsx(file_path, "Sheet 2", "exports")
eurostat_trade <- full_join(clean_imports, clean_exports, by = c("country", "year", "month")) %>%
  mutate(eurostat_saldo = imports - exports) %>%
  select(country, year, month, eurostat_saldo)

# Importing Cost of Energy (day-ahed spot price €/KWh)
# Italy
pun_1 <- read_xlsx("PUN 2005-2014.xlsx")
pun_2 <- read_xlsx("PUN 2015-2024.xlsx")
pun_3 <- read_xlsx("PUN 2025.xlsx")
df_pun <- bind_rows(pun_1, pun_2, pun_3) %>%
  rename(date_raw = Data, en_price_it = 2) %>%
  mutate(
    clean_date = as.Date(parse_date_time(date_raw, orders = c("ymd", "ym", "dmy", "my", "mY"))),
    year = year(clean_date),
    month = month(clean_date)
  ) %>%
  select(year, month, en_price_it) %>%
  mutate(
    en_price_it = as.character(en_price_it),
    en_price_it = str_replace_all(en_price_it, ",", "."),
    en_price_it = as.numeric(en_price_it)
  ) %>%
  arrange(year, month) %>%
  drop_na(year, month)

# Spain
omie_raw <- read_csv("Omie_spain_final.csv")
df_omie_clean <- omie_raw %>%
  select(-CONCEPT, -H25) %>%
  mutate(Date = as.Date(DATE)) %>%
  pivot_longer(
    cols = starts_with("H"), 
    names_to = "hour", 
    values_to = "hourly_price"
  ) %>%
  filter(!is.na(hourly_price)) %>%
  mutate(
    year = year(Date),
    month = month(Date)
  ) %>%
  group_by(year, month) %>%
  summarise(en_price_es = mean(hourly_price, na.rm = TRUE), .groups = "drop") %>%
  arrange(year, month)

# France
df_epex <- read_xlsx("France price 2015-2025.xlsx")

clean_epex <- df_epex %>%
  mutate(
    year = year(Date),
    month = month(Date)
  ) %>%
  group_by(year, month) %>%
  summarise(en_price_fr = mean(Price, na.rm = TRUE), .groups = "drop")

df_med_energy <- df_pun %>%
  full_join(df_omie_clean, by = c("year", "month")) %>%
  full_join(clean_epex, by = c("year", "month")) %>%
  arrange(year, month)

# Germany
df_eex <- read_xlsx("Germany_Wholesale_Electricity_2006_2025.xlsx")
clean_eex <- df_eex %>%
  mutate(
    year = year(Date),
    month = month(Date)
  ) %>%
  rename(en_price_grm = eex_base) %>%
  select(year, month, en_price_grm) %>%
  arrange(year, month)

#Importing Retail Energy Prices from Eurostat 

#Prices for non-household observations 
df_retail_prices <- read_xlsx("Semstral Retail Price.xlsx")
clean_retail_pr <- df_retail_prices %>%
  rename(country = TIME) %>%
  filter(country != "GEO") %>%
  mutate(
    country = str_trim(country),
    country = case_when(
      country == "France" ~ "FR",
      country == "Spain"  ~ "ES",
      country == "Italy"  ~ "IT",
      TRUE                ~ country 
    )
  ) %>%
  select(-starts_with("...")) %>%
  mutate(across(-country, as.character)) %>%
  pivot_longer(
    cols = -country,
    names_to = "semester",
    values_to = "price_raw"
  ) %>%
  mutate(
    price_clean = if_else(str_trim(price_raw) == ":", NA_character_, price_raw),
    price = as.numeric(price_clean)
  ) %>%
  group_by(country, semester) %>%
  summarise(semestral_avg = mean(price, na.rm = TRUE), .groups = "drop") %>%
  separate(semester, into = c("year_str", "semester_code"), sep = "-") %>%
  mutate(
    year = as.numeric(year_str),
    month = if_else(semester_code == "S1", 6, 12)
  ) %>%
  select(country, year, month, en_ret_price = semestral_avg)


# Prices household observations
df_retail_priceshh <- read_xlsx("Semestral Retail HH.xlsx")
clean_retail_prhh <- df_retail_priceshh %>%
  rename(country = TIME) %>%
  filter(country != "GEO") %>%
  mutate(
    country = str_trim(country),
    country = case_when(
      country == "France" ~ "FR",
      country == "Spain"  ~ "ES",
      country == "Italy"  ~ "IT",
      TRUE                ~ country 
    )
  ) %>%
  select(-starts_with("...")) %>%
  mutate(across(-country, as.character)) %>%
  pivot_longer(
    cols = -country,
    names_to = "semester",
    values_to = "price_raw"
  ) %>%
  mutate(
    price_clean = if_else(str_trim(price_raw) == ":", NA_character_, price_raw),
    price = as.numeric(price_clean)
  ) %>%
  group_by(country, semester) %>%
  summarise(semestral_avg = mean(price, na.rm = TRUE), .groups = "drop") %>%
  separate(semester, into = c("year_str", "semester_code"), sep = "-") %>%
  mutate(
    year = as.numeric(year_str),
    month = if_else(semester_code == "S1", 6, 12)
  ) %>%
  select(country, year, month, en_ret_pricehh = semestral_avg)



#----------------------Complete the Merge---------------------------------------
df_energy <- df_energy_notrade %>%
  select(-any_of("consumption")) %>%
  left_join(eurostat_trade, by = c("country", "year", "month")) %>%
  mutate(exg_saldo = coalesce(eurostat_saldo, exg_saldo)) %>%
  select(-eurostat_saldo) %>%
  left_join(df_med_energy, by = c("year", "month")) %>%
  left_join(clean_eex, by = c("year", "month")) %>% 
  left_join(clean_retail_pr, by = c("country", "year", "month")) %>%
  left_join(clean_retail_prhh, by = c("country", "year", "month")) %>%
  mutate(
    en_price = case_when(
      country == "IT" ~ en_price_it,
      country == "ES" ~ en_price_es,
      country == "FR" ~ en_price_fr,
    )
  ) %>%
  select(-c("en_price_it", "en_price_es", "en_price_fr")) %>%
  arrange(country, year, month)

# ==============================================================================
# PHASE 3:Importing Macroeconomic Datasets
# ==============================================================================

# function to extract data from Eurostat Datasets cleanly
clean_eurostat_monthly_v2 <- function(file_path, sheet_name = 1, variable_name) {
  
  preview <- suppressMessages(read_excel(file_path, sheet = sheet_name, col_names = FALSE))
  header_row_index <- which(str_detect(preview$...1, "^TIME|^GEO"))[1]
  
  if(is.na(header_row_index)) stop("Could not find the TIME/GEO header row in this file.")
  
  date_row <- as.character(preview[header_row_index, ])
  dates <- date_row[grepl("^\\d{4}-\\d{2}", date_row)]
  
  extract_country <- function(target_iso, possible_names) {
    c_row <- preview %>% 
      filter(row_number() > header_row_index) %>%
      filter(str_detect(...1, paste(paste0("^", possible_names), collapse = "|")))
    
    if(nrow(c_row) == 0) return(NULL)
    
    vals_raw <- as.character(c_row[1, -1])
    vals <- vals_raw[seq(1, length(vals_raw), by = 2)] # Skip flag columns
    vals <- vals[1:length(dates)]
    
    vals[vals == ":"] <- NA
    vals <- suppressWarnings(as.numeric(vals))
    
    tibble(
      country = target_iso,
      date = dates,
      !!variable_name := vals
    )
  }
    bind_rows(
    extract_country("ES", c("Spain")),
    extract_country("FR", c("France", "France \\(metropolitan\\)")),
    extract_country("IT", c("Italy"))
  ) %>%
    separate(date, into = c("year", "month"), sep = "-") %>%
    mutate(
      year = as.numeric(year),
      month = as.numeric(month)
    )
}


# Importing from Eurostat Data
clean_unemployment <- clean_eurostat_monthly_v2("Unemployment Rate.xlsx", 1 , "unemployment")
clean_hicp <- clean_eurostat_monthly_v2("Consumer Price Index (HICP).xlsx", 2, "hicp")
clean_ppi <- clean_eurostat_monthly_v2("Producer Price index.xlsx", 2, "ppi")
clean_industryprod <- clean_eurostat_monthly_v2("Industry Production.xlsx", 2,  "industryprod")
clean_industryprod_manif <- clean_eurostat_monthly_v2("Industry Production.xlsx", 1.2, "industryprod_manif")
clean_industryprod_elect <- clean_eurostat_monthly_v2("Industry Production.xlsx", 2.2, "industryprod_elect")
clean_bop <- clean_eurostat_monthly_v2("Current Balance of Payments.xlsx", 1, "bop")
clean_retail <- clean_eurostat_monthly_v2("Retail Trade.xlsx", 2, "retail")
clean_bond <- clean_eurostat_monthly_v2("10 Bond Yield.xlsx", 1, "bond")

# Import and clean from ECB Portal Data
df_eurostoxx <- read_xlsx("Euro STOXX Index.xlsx")
df_euribor <- read_xlsx("Euribor.xlsx")
df_itnfc <- read_xlsx("Loans to Italy NFC.xlsx")
df_esnfc <- read_xlsx("Loans to Spain NFC.xlsx")
df_frnfc <- read_xlsx("Loans to France NFC.xlsx")
df_ithh <- read_xlsx("Loans to household Italy.xlsx")
df_eshh <- read_xlsx("Loans to household Spain.xlsx")
df_frhh <- read_xlsx("Loans to household France.xlsx")

clean_ecb_dates <- function(df) {
  df %>%
    mutate(
      year = as.numeric(substr(DATE, 1, 4)),
      month = as.numeric(substr(DATE, 6, 7))
    ) %>%
    filter(year >= 2005) %>%
    select(-DATE, -any_of("TIME PERIOD"))
}
clean_euribor <- clean_ecb_dates(df_euribor) %>% rename(euribor = "Euribor 1-month - Historical close, average of observations through period (FM.M.U2.EUR.RT.MM.EURIBOR1MD_.HSTA)")
clean_eurostoxx <- clean_ecb_dates(df_eurostoxx) %>% rename(eurostoxx = "EURO STOXX 50 Equity Index - Historical close, average of observations through period (FM.M.U2.EUR.DS.EI.DJES50I.HSTA)")
clean_itnfc <- clean_ecb_dates(df_itnfc) %>% rename(loans_it_nfc = "Adjusted loans to euro area NFCs granted by MFIs excluding NCB, Transactions (BSI.M.IT.N.A.A20T.A.4.U2.2240.Z01.E)")
clean_ithh <- clean_ecb_dates(df_ithh) %>% rename(loans_it_hh = "Adjusted loans to euro area households granted by MFIs excluding NCB, Transactions (BSI.M.IT.N.A.A20T.A.4.U2.2250.Z01.E)")
clean_esnfc <- clean_ecb_dates(df_esnfc) %>% rename(loans_es_nfc ="Adjusted loans to euro area NFCs granted by MFIs excluding NCB, Transactions (BSI.M.ES.N.A.A20T.A.4.U2.2240.Z01.E)")
clean_eshh <- clean_ecb_dates(df_eshh) %>% rename(loans_es_hh = "Adjusted loans to euro area households granted by MFIs excluding NCB, Transactions (BSI.M.ES.N.A.A20T.A.4.U2.2250.Z01.E)")
clean_frnfc <- clean_ecb_dates(df_frnfc) %>% rename(loans_fr_nfc = "Adjusted loans to euro area NFCs granted by MFIs excluding NCB, Transactions (BSI.M.FR.N.A.A20T.A.4.U2.2240.Z01.E)")
clean_frhh <- clean_ecb_dates(df_frhh) %>% rename(loans_fr_hh = "Adjusted loans to euro area households granted by MFIs excluding NCB, Transactions (BSI.M.FR.N.A.A20T.A.4.U2.2250.Z01.E)")

clean_loans_nfc <- bind_rows(
  clean_itnfc %>% rename(loans_nfc = loans_it_nfc) %>% mutate(country = "IT"),
  clean_esnfc %>% rename(loans_nfc = loans_es_nfc) %>% mutate(country = "ES"),
  clean_frnfc %>% rename(loans_nfc = loans_fr_nfc) %>% mutate(country = "FR")
)

clean_loans_hh <- bind_rows(
  clean_ithh %>% rename(loans_hh = loans_it_hh) %>% mutate(country = "IT"),
  clean_eshh %>% rename(loans_hh = loans_es_hh) %>% mutate(country = "ES"),
  clean_frhh %>% rename(loans_hh = loans_fr_hh) %>% mutate(country = "FR")
)


# Import and clean Wu & Xia Shadow Rate from their site
df_shadow <- read_xlsx(" WuXia Shadow Rate.xlsx")
clean_shadow <- df_shadow %>%
  mutate(
    Date = as.character(Date),
    year = as.numeric(str_sub(Date, 1, 4)),
    month = as.numeric(str_sub(Date, 5, 6))
  ) %>%
  select(-Date)

# Import and clean VSTOXX volatility index from STOXX.com website
df_vstoxx <- read_xlsx(" VSTOXX.xlsx")
clean_vstoxx <- df_vstoxx %>%
  mutate(Date = ymd(Date)) %>%
  group_by(year = year(Date), month = month(Date)) %>%
  summarise(vstoxx = mean(Indexvalue, na.rm = TRUE), .groups = "drop")


# Import and clean TFF futures from Investing.com website
df_tff <- read_csv("TFF future index 2010-2025 daily.csv")
clean_tff <- df_tff %>%
  mutate(Date = mdy(Date)) %>% 
  group_by(year = year(Date), month = month(Date)) %>%
  summarise(tff = mean(Price, na.rm = TRUE), .groups = "drop")

# Import and clean the Real Effective Exchange Rate based on consumer prices from IMF
df_raw_eer <- read_csv("Effective Exchanging Rate (EER).csv", show_col_types = FALSE)
clean_eer <- df_raw_eer %>%
  filter(str_detect(INDICATOR, "(?i)Real effective exchange rate.*consumer prices")) %>%
  select(COUNTRY, starts_with("20")) %>%
  mutate(
    country = case_when(
      str_detect(COUNTRY, "(?i)France") ~ "FR",
      str_detect(COUNTRY, "(?i)Spain") ~ "ES",
      str_detect(COUNTRY, "(?i)Italy") ~ "IT",
      TRUE ~ COUNTRY
    )
  ) %>%
  select(-COUNTRY) %>%
  pivot_longer(
    cols = -country,
    names_to = "date",
    values_to = "eer"
  ) %>%
  mutate(
    year = as.numeric(str_extract(date, "^\\d{4}")),
    month = as.numeric(str_extract(date, "\\d{2}$"))
  ) %>%
  filter(!is.na(year) & !is.na(month) & !is.na(eer)) %>%
  select(country, year, month, eer) %>%
  arrange(country, year, month)


# Combine country-specific data
macro_country <- clean_unemployment %>%
  left_join(clean_ppi, by = c("country", "year", "month")) %>%
  left_join(clean_industryprod_manif, by = c("country", "year", "month")) %>%
  left_join(clean_industryprod, by = c("country", "year", "month")) %>%
  left_join(clean_industryprod_elect, by = c("country", "year", "month")) %>%
  left_join(clean_retail, by = c("country", "year", "month")) %>%
  left_join(clean_bop, by = c("country", "year", "month")) %>%
  left_join(clean_hicp, by = c("country", "year", "month")) %>%
  left_join(clean_bond, by = c("country", "year", "month")) %>%
  left_join(clean_eer, by = c("country", "year", "month")) %>%
  left_join(clean_loans_nfc, by = c("country", "year", "month")) %>%
  left_join(clean_loans_hh, by = c("country", "year", "month"))

# Combine Euro-wide data
macro_europe <- clean_shadow %>%
  left_join(clean_vstoxx, by = c("year", "month")) %>%
  left_join(clean_tff, by = c("year", "month")) %>%
  left_join(clean_euribor, by = c("year", "month")) %>%
  left_join(clean_eurostoxx, by = c("year", "month"))


df <- df_energy %>%
  left_join(macro_country, by = c("country", "year", "month")) %>%
  left_join(macro_europe, by = c("year", "month")) %>%
  mutate(across(
    where(is.numeric), 
    ~ if_else(is.nan(.x), NA_real_, .x)
  )) %>% 
  arrange(country, year, month)

write_xlsx(df, " Final Macro Energy Dataset.xlsx")