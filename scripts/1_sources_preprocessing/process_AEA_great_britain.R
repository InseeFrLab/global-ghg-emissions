# SOURCE CONTENT : official Air Emission Accounts for the UK


# HOW TO UPDATE THIS SOURCE ? **************************************************

# link : https://www.ons.gov.uk/economy/environmentalaccounts/datasets/ukenvironmentalaccountsatmosphericemissionsgreenhousegasemissionsbyeconomicsectorandgasunitedkingdom

# Dataset : Atmospheric emissions: greenhouse gases by industry and gas

# As of January 2025, the name of the file is "provisionalatmoshpericemissionsghg.xlsx"
#  but the name may vary depending on wether the dataset is provisional or definitive

# PLEASE NOTE that the source file format changed between June 2024 (time series as rows)
#   and October 2024 (time series as columns)
# The load function below accommodates the new format
# The script may need further adjustments in the future if the source format changes again !

# ******************************************************************************


# ------------------------------- PARAMETERS -----------------------------------

vc_gas_types_detailled_2025_June_version <- c("CO2", "CH4", "N2O", "HFC", "PFC", "NF3", "SF6")
vc_xlsx_ranges_2025_June_version <- c("AA7:FC42", "AA8:FC43", "AA8:FC43", "AA8:FC43", "AA8:FC43", "AA8:FC43", "AA8:FC43")

vc_gas_types_detailled_2026_version <- c("CO2", "CH4", "N2O", "HFC", "PFC", "SF6", "NF3")
vc_xlsx_ranges_2026_version <- rep("AA7:FC43", 7)
# vc_gas_types_detailled_2024_October_version <- c("Co2", "CH4", "N2O", "HFC", "PFC", "NF3", "SF6") # only difference was the lowercase 'o' in Co2

ch4_gwp_gb_official_aea <- 28
n2o_gwp_gb_official_aea <- 265


# ------------------ BRIDGE FROM ONS SOURCE FILE TO A64 ------------------------

df_bridge_a64_to_AEA_uk <- read_xlsx("resources/bridge_a64_to_AEA_uk.xlsx")


# ----------------------- LOAD FUNCTION (from XLSX) ----------------------------

# June 2025 file : the table of interest starts at row 7, column 27 

load_gb_official_aea_from_xlsx_2025_June_version <- function(gas_type_g, xlsx_range_r) {
  
  df_gb_official_aea <- read_xlsx(paste0(local_path_sources, "/AEA_great_britain/05atmoshpericemissionsghg.xlsx"),
                                  sheet = gas_type_g,
                                  range = xlsx_range_r) %>%
    # basic formatting
    rename(time_period = `SIC(07) group`) %>%
    filter(time_period != "Industry name") %>%
    # pivot ISIC groups to rows
    mutate(across(!time_period, as.character)) %>%
    pivot_longer(!time_period, names_to = "sic_07_group", values_to = "ghg_emission") %>%
    mutate(ghg_emission = as.numeric(ghg_emission),
           ghg_emission = replace_na(ghg_emission, 0), # Here we interpret 'low' as 0
           sic_a88 = case_when(sic_07_group %in% c("100", "101") ~ sic_07_group,
                               TRUE ~ str_sub(sic_07_group, 1, 2))) %>%
    # add gas_type information
    mutate(gas_type = toupper(gas_type_g))
  
}

# October 2024 file : the table of interest starts at row 44, column 1

load_gb_official_aea_from_xlsx_2024_October_version <- function(gas_type_g) {
  
  df_gb_official_aea <- read_xlsx(paste0(local_path_sources, "/AEA_great_britain/05atmoshpericemissionsghg.xlsx"),
                                  sheet = gas_type_g,
                                  skip = 44) %>%
    # basic formatting
    rename(time_period = `SIC(07) group`) %>%
    filter(time_period != "Industry name") %>%
    # pivot ISIC groups to rows
    mutate(across(!time_period, as.character)) %>%
    pivot_longer(!time_period, names_to = "sic_07_group", values_to = "ghg_emission") %>%
    mutate(ghg_emission = as.numeric(ghg_emission),
           sic_a88 = case_when(sic_07_group %in% c("100", "101") ~ sic_07_group,
                               TRUE ~ str_sub(sic_07_group, 1, 2))) %>%
    # add gas_type information
    mutate(gas_type = toupper(gas_type_g))
  
}

# ------------------------------- LOAD CALL ------------------------------------

# df_gb_official_aea_raw <- map2(vc_gas_types_detailled_2025_June_version,
#                                vc_xlsx_ranges_2025_June_version,
#                                load_gb_official_aea_from_xlsx_2025_June_version) %>%
#   list_rbind()


df_gb_official_aea_raw <- map2(vc_gas_types_detailled_2026_version,
                               vc_xlsx_ranges_2026_version,
                               load_gb_official_aea_from_xlsx_2025_June_version) %>%
  list_rbind()

# ------------------------------ FORMATTING ------------------------------------

df_gb_official_aea <- df_gb_official_aea_raw  %>%
  select(gas_type, time_period, sic_a88, ghg_emission) %>%
  # adding A64 nace level
  left_join(df_bridge_a64_to_AEA_uk %>%
              select(emis_industry, sic_a88) %>%
              distinct(),
            by = "sic_a88") %>%
  filter(!is.na(emis_industry)) %>%
  # regrouping NF3-SF6
  mutate(gas_type = if_else(gas_type %in% c("NF3", "SF6"), "NF3_SF6", gas_type)) %>%
  # agregation : emis_industry -> A64 and gas_type -> NF3-SF6
  group_by(gas_type, time_period, emis_industry) %>%
  summarise(ghg_emission = sum(ghg_emission)) %>%
  ungroup() %>%
  # convert CH4 and N2O from CO2 equivalent back to masses of each gas
  mutate(ghg_emission = case_when(gas_type == "CH4" ~ ghg_emission / ch4_gwp_gb_official_aea,
                                  gas_type == "N2O" ~ ghg_emission / n2o_gwp_gb_official_aea,
                                  TRUE ~ ghg_emission)) %>%
  # recoding F-gases names
  mutate(gas_type = if_else(gas_type %in% c("HFC", "PFC", "NF3_SF6"),
                            paste0(gas_type, "_CO2E"), gas_type)) %>%
  # adding country information
  mutate(emis_country = "GB")

# ---------------------------------- SAVE --------------------------------------

write_rds(df_gb_official_aea, paste0(path_frmt_source, "/gb_official_aea.rds"))
