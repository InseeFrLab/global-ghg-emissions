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
#   A NA here is a cell that the replication did estimate but that the extension
#   could not carry : its mass is silently lost at the final filter(!is.na()).
#   None at millesime 2026_07, the only path to NA being n_obs_base != 1, which
#   is empty on the extension year. The threshold is therefore strict : any
#   occurrence is a regression, not a known debt.
df_CTRL_eurostat_global_aea_extended_NA <- df_global_aea_estimated_by_eurostat_extended %>%
  filter(is.na(ghg_emission), estimate > 0.001)

if (nrow(df_CTRL_eurostat_global_aea_extended_NA) > 0) {
  print(as.data.frame(df_CTRL_eurostat_global_aea_extended_NA %>%
                        count(emis_country, sort = TRUE)), row.names = FALSE)
  stop(paste0(nrow(df_CTRL_eurostat_global_aea_extended_NA),
              " cells estimated by the replication but dropped by the extension"))
}

# Control 2 : result = 0 in T+1 whereas the last observed value in T is non zero
#   Mechanism : the base year being observed and non zero, chain_numerator is non
#   zero too, so the cell goes through 'chained' and can only reach zero if the
#   replication itself estimates zero in T+1. The chaining faithfully propagates
#   a zero coming from the source : this flags a coverage change upstream, not a
#   chaining defect. Hence the display of obs and estimate side by side below.
#
#   RATCHET : the threshold does not block the current campaign but forbids any
#   aggravation. Lower it as cells get fixed, down to 0.

KNOWN_ZERO_EXTENSIONS <- 3   # millesime 2026_07 : N2O/LU/S95, PFC_CO2E/SI/C24, PFC_CO2E/SK/C23

df_CTRL_eurostat_global_aea_extended_by_0 <- df_global_aea_estimated_by_eurostat_extended %>%
  filter(time_period %in% c(GLOBAL_last_eurostat_year, GLOBAL_last_eurostat_year + 1)) %>%
  arrange(gas_type, emis_country, emis_industry, time_period) %>%
  group_by(gas_type, emis_country, emis_industry) %>%
  mutate(zero_extension = (time_period == GLOBAL_last_eurostat_year + 1 & ghg_emission == 0 & lag(obs) > 0)) %>%
  filter(any(zero_extension)) %>%
  ungroup()

nb_zero_extensions <- nrow(distinct(df_CTRL_eurostat_global_aea_extended_by_0,
                                    gas_type, emis_country, emis_industry))

if (nb_zero_extensions > KNOWN_ZERO_EXTENSIONS) {
  print(as.data.frame(df_CTRL_eurostat_global_aea_extended_by_0 %>%
                        select(gas_type, time_period, emis_country, emis_industry,
                               obs, estimate, ghg_emission)), row.names = FALSE)
  stop(paste0(nb_zero_extensions, " series extended by 0 on a non zero base, against ",
              KNOWN_ZERO_EXTENSIONS, " known at millesime 2026_07"))
}

if (nb_zero_extensions > 0) {
  message(paste0(nb_zero_extensions,
                 " series extended by 0 on a non zero base (known debt, ticket p27) :"))
  print(as.data.frame(df_CTRL_eurostat_global_aea_extended_by_0 %>%
                        select(gas_type, time_period, emis_country, emis_industry,
                               obs, estimate, ghg_emission)), row.names = FALSE)
}

# Control 3 : series which have not been extended
#   These are the series the replication does not produce on the extension year
#   at all : the full_join creates no T+1 row, so the series stops one year short.
#   They are structurally absent rather than dropped by the chaining, and do not
#   overlap with the 'dropped_no_base' mode.
#
#   RATCHET : same rule as control 2, on the number of series.

KNOWN_NON_EXTENDED_SERIES <- 1990   # millesime 2026_07, out of 17 940 series in the grid

nb_year_obs <- length(unique(df_global_aea_estimated_by_eurostat$time_period))
df_CTRL_eurostat_global_aea_non_extended_series <- df_global_aea_estimated_by_eurostat_extended %>%
  add_count(gas_type, emis_country, emis_industry, name = "nb_years_series") %>%
  filter(nb_years_series == nb_year_obs)

nb_non_extended_series <- nrow(distinct(df_CTRL_eurostat_global_aea_non_extended_series,
                                        gas_type, emis_country, emis_industry))

if (nb_non_extended_series > KNOWN_NON_EXTENDED_SERIES) {
  print(as.data.frame(df_CTRL_eurostat_global_aea_non_extended_series %>%
                        distinct(gas_type, emis_country, emis_industry) %>%
                        count(emis_country, sort = TRUE)), row.names = FALSE)
  stop(paste0(nb_non_extended_series, " series absent from the extension year, against ",
              KNOWN_NON_EXTENDED_SERIES, " known at millesime 2026_07"))
}

if (nb_non_extended_series > 0) {
  message(paste0(nb_non_extended_series,
                 " series absent from the extension year (known debt, ticket p27) :"))
  print(as.data.frame(df_CTRL_eurostat_global_aea_non_extended_series %>%
                        distinct(gas_type, emis_country, emis_industry) %>%
                        count(emis_country, sort = TRUE) %>%
                        head(10)), row.names = FALSE)
}

# Final formatting
df_global_aea_estimated_by_eurostat_extended <- df_global_aea_estimated_by_eurostat_extended %>%
  select(gas_type, time_period, emis_country, emis_industry, ghg_emission) %>%
  filter(!is.na(ghg_emission))


# ----------------------------------- SAVE -------------------------------------

write_rds(df_global_aea_estimated_by_eurostat_extended,
          paste0(path_results,"/global_aea_estimated_by_eurostat_extended.rds"))
