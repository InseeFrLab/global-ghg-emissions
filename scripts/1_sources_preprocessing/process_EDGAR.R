# CURRENT VERSION OF THE SOURCE (as of July 2026) ******************************

# SOURCE CONTENT : EDGAR_2025_GHG database, 2025 release, coverage 1970-2024

# HOW TO UPDATE THIS SOURCE ?

# link : https://edgar.jrc.ec.europa.eu/dataset_ghg2025

# In "Annual totals by sector and country (1970-2024)", download the following files (.xlsx) :
# - IEA-EDGAR CO2                    -> IEA_EDGAR_CO2_1970_2024.xlsx
# - EDGAR CH4                        -> EDGAR_CH4_1970_2024.xlsx
# - EDGAR N2O                        -> EDGAR_N2O_1970_2024.xlsx
# - EDGAR F-gases grouped in CO2eq   -> EDGAR_AR5g_F-gases_1990_2024.xlsx

# CAUTION 1 - heterogeneous coverage : the F-gases file starts in 1990, the
#   three others in 1970. The bind_rows() below therefore leaves NAs over
#   1970-1989 for F-gases, which the sum(na.rm = TRUE) of the aggregation
#   converts into structural zeros rather than missing values.

# CAUTION 2 - quality of the last year : in the 2025 release, IEA fuel
#   combustion CO2 is surveyed up to 2023 only, 2024 being extended by a
#   Fast-Track methodology. The last year is therefore of lower quality than
#   the rest of the series.

# CAUTION 3 - when updating, check the last year actually populated in the
#   sheet before extending GLOBAL_estimation_years. File names carry a year
#   range, but nothing guarantees the matching column is filled.


# PREVIOUS VERSIONS OF THE SOURCE **********************************************

# EDGAR_2024_GHG, coverage 1970-2023 : https://edgar.jrc.ec.europa.eu/dataset_ghg2024
#   In "Annual totals by sector and country (1970-2023)".
# EDGAR v8.0, coverage 1970-2022 : https://edgar.jrc.ec.europa.eu/dataset_ghg80
#   In "Time series (1970-2022)", F-gases not grouped in CO2eq.

# ******************************************************************************


# ------------------------------ NOMENCLATURE ----------------------------------

df_edgar_countries <- read_xlsx("resources/nomenclatures.xlsx", "edgar_countries") %>%
  select(Country_code_A3, country_code_figaro)

# ------------------------------ LOAD SOURCE -----------------------------------

df_edgar_emissions_CO2 <- read_xlsx(paste0(local_path_sources, "/EDGAR/IEA_EDGAR_CO2_1970_2024.xlsx"),
                                    sheet = "IPCC 2006", skip = 9)
df_edgar_emissions_CH4 <- read_xlsx(paste0(local_path_sources, "/EDGAR/EDGAR_CH4_1970_2024.xlsx"),
                                    sheet = "IPCC 2006", skip = 9)
df_edgar_emissions_N2O <- read_xlsx(paste0(local_path_sources, "/EDGAR/EDGAR_N2O_1970_2024.xlsx"),
                                    sheet = "IPCC 2006", skip = 9)
df_edgar_emissions_GF <- read_xlsx(paste0(local_path_sources, "/EDGAR/EDGAR_AR5g_F-gases_1990_2024.xlsx"),
                                   sheet = "IPCC 2006", skip = 9)

df_edgar_emissions_raw <- bind_rows(df_edgar_emissions_CO2,
                                    df_edgar_emissions_CH4,
                                    df_edgar_emissions_N2O,
                                    df_edgar_emissions_GF)

# ------------------------------ FORMATTING ------------------------------------

df_edgar_emissions <- df_edgar_emissions_raw %>%
  filter(fossil_bio == "fossil") %>%
  select(Country_code_A3, ipcc_code_2006 = ipcc_code_2006_for_standard_report,
         gas_type = Substance,
         starts_with("Y_")) %>%
  # FIGARO country nomenclature
  left_join(df_edgar_countries, by = "Country_code_A3") %>%
  group_by(country_code_figaro, ipcc_code_2006, gas_type) %>%
  summarise(across(where(is.numeric), ~ sum(.x, na.rm = TRUE))) %>%
  ungroup() %>%
  rename(emis_country = country_code_figaro) %>%
  # recode F-gases names
  mutate(gas_type = if_else(grepl("GWP_100_AR5_", gas_type), paste0(str_sub(gas_type, 13), "_CO2E"), gas_type),
         gas_type = if_else(gas_type == "HCFC_CO2E", "HFC_CO2E", gas_type)) %>%
  # agregation NF3 + SF6
  mutate(gas_type = if_else(gas_type %in% c("NF3_CO2E", "SF6_CO2E"), "NF3_SF6_CO2E", gas_type)) %>%
  group_by(emis_country, ipcc_code_2006, gas_type) %>%
  summarise(across(where(is.numeric), ~ sum(.x, na.rm = TRUE))) %>%
  ungroup() %>%
  # pivot to a longer table (years in row instead of columns)
  pivot_longer(where(is.numeric), names_to = "time_period", values_to = "ghg_emission") %>%
  mutate(time_period = str_sub(time_period, 3))
  

# ---------------------------------- SAVE --------------------------------------

write_rds(df_edgar_emissions, paste0(path_frmt_source, "/edgar_emissions.rds"))
