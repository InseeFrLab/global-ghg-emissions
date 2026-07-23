# ------------------------------------------------------------------------------
# ---------------------------- LOADING SOURCES ---------------------------------
# ------------------------------------------------------------------------------

# AEAs estimated by EUROSTAT ---------------------------------------------------

df_global_aea_estimated_by_eurostat <- read_rds(paste0(path_frmt_source, "/global_aea_estimated_by_eurostat.rds")) %>%
  filter(time_period <= GLOBAL_last_eurostat_year) %>%
  rename(obs = ghg_emission)

# AEAs estimated in this project -----------------------------------------------

df_global_aea_replication <- read_rds(paste0(path_results,"/global_aea_replicate_eurostat.rds")) %>%
  rename(estimate = ghg_emission)


# ------------------------------------------------------------------------------
# -------------------- EXTENSION OF EUROSTAT'S ESTIMATE ------------------------
# ------------------------------------------------------------------------------

# Chainlinking in YoY % change
df_global_aea_estimated_by_eurostat_extended <- full_join(df_global_aea_estimated_by_eurostat,
                                                          df_global_aea_replication,
                                                          by = join_by(gas_type, time_period, emis_country, emis_industry)) %>%
  arrange(gas_type, emis_country, emis_industry, time_period) %>%
  group_by(gas_type, emis_country, emis_industry) %>%
  mutate(chain_numerator = sum(obs * (time_period == GLOBAL_last_eurostat_year), na.rm = TRUE),
         chain_denominator = sum(estimate * (time_period == GLOBAL_last_eurostat_year)),
         n_obs_base = sum(!is.na(obs) & time_period == GLOBAL_last_eurostat_year),
         chained = if_else(!is.na(chain_denominator) & chain_denominator > 0,
                           estimate * chain_numerator / chain_denominator,
                           NA_real_),
         ghg_emission = case_when(
           !is.na(obs)                                   ~ obs,
           n_obs_base != 1                               ~ NA_real_,
           chain_numerator == 0                          ~ 0,
           !is.na(chained) & chained * chain_numerator >= 0 ~ chained,
           TRUE                                          ~ chain_numerator),
         extension_mode = case_when(
           !is.na(obs)                                   ~ "observed",
           n_obs_base != 1                               ~ "dropped_no_base",
           chain_numerator == 0                          ~ "zero_base",
           !is.na(chained) & chained * chain_numerator >= 0 ~ "chained",
           TRUE                                          ~ "carried_forward")) %>%
  ungroup()


# Control 0 : mode d'obtention de chaque cellule des annees d'extension
print(as.data.frame(df_global_aea_estimated_by_eurostat_extended %>%
                      filter(as.integer(time_period) > GLOBAL_last_eurostat_year) %>%
                      count(extension_mode)), row.names = FALSE)

print(as.data.frame(df_global_aea_estimated_by_eurostat_extended %>%
                      filter(extension_mode == "carried_forward", ghg_emission != 0) %>%
                      arrange(desc(abs(ghg_emission))) %>%
                      select(gas_type, time_period, emis_country, emis_industry, ghg_emission) %>%
                      head(20)), row.names = FALSE)

# Control 1 : no NAs
df_CTRL_eurostat_global_aea_extended_NA <- df_global_aea_estimated_by_eurostat_extended %>%
  filter(is.na(ghg_emission), estimate > 0.001)

# Control 2 : result = 0 in T+1 whereas the last observed value in T is non zero
#  Result : a small glitch in NF3_SF6 / GB / O84 in 2023 ? but otherwise OK
df_CTRL_eurostat_global_aea_extended_by_0 <- df_global_aea_estimated_by_eurostat_extended %>%
  filter(time_period %in% c(GLOBAL_last_eurostat_year, GLOBAL_last_eurostat_year + 1)) %>%
  arrange(gas_type, emis_country, emis_industry, time_period) %>%
  group_by(gas_type, emis_country, emis_industry) %>%
  mutate(zero_extension = (time_period == GLOBAL_last_eurostat_year + 1 & ghg_emission == 0 & lag(obs) > 0)) %>%
  filter(any(zero_extension)) %>%
  ungroup()

# Control 3 : series which have not been extended
#   Result : very small amounts, notably in CH - we can live with it
nb_year_obs <- length(unique(df_global_aea_estimated_by_eurostat$time_period))
df_CTRL_eurostat_global_aea_non_extended_series <- df_global_aea_estimated_by_eurostat_extended %>%
  add_count(gas_type, emis_country, emis_industry, name = "nb_years_series") %>%
  filter(nb_years_series == nb_year_obs)

# Final formatting
df_global_aea_estimated_by_eurostat_extended <- df_global_aea_estimated_by_eurostat_extended %>%
  select(gas_type, time_period, emis_country, emis_industry, ghg_emission) %>%
  filter(!is.na(ghg_emission))


# ----------------------------------- SAVE -------------------------------------

write_rds(df_global_aea_estimated_by_eurostat_extended,
          paste0(path_results,"/global_aea_estimated_by_eurostat_extended.rds"))
