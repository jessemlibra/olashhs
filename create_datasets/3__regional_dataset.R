# ============================================================
#  OLAS — REGIONAL POPULATION-WEIGHTED AGGREGATION
#  Full integrated script
#
#  Method:
#   - Denominator = level_final / value_final (survey-weighted
#     total households in subgroup), guarded against instability
#   - Regional value = sum(level_final) / sum(denominator)
#   - No extrapolation (MAX_EXTRAP_FWD = 0, JMP approach)
#   - Compositional renormalization applied post-aggregation
#   - Population coverage tracking per indicator × region × year
#   - Regions: LAC overall + 4 IDB subregions
#   - All dimension strata + Total slice
#
#  Output columns (regional rows):
#   - agg_region, area, quintile, ethnicity, sex, indicator, year
#   - value_final, level_final
#   - n_countries, n_observed, n_interpolated
#   - countries_included, status_region
#   - hh_contributing, hh_potential, n_countries_potential
#   - pct_population_covered
# ============================================================

library(dplyr)
library(tidyr)

# ------------------------------------------------------------
# A) IDB SUBREGION LOOKUP
# ------------------------------------------------------------
subregion_lookup <- tribble(
  ~isoalpha3, ~subregion,
  "BOL", "Andean",
  "COL", "Andean",
  "ECU", "Andean",
  "PER", "Andean",
  "VEN", "Andean",
  "ARG", "Southern Cone",
  "BRA", "Southern Cone",
  "CHL", "Southern Cone",
  "PRY", "Southern Cone",
  "URY", "Southern Cone",
  "CRI", "Central America and Mexico",
  "GTM", "Central America and Mexico",
  "HND", "Central America and Mexico",
  "MEX", "Central America and Mexico",
  "NIC", "Central America and Mexico",
  "PAN", "Central America and Mexico",
  "SLV", "Central America and Mexico",
  "BHS", "Caribbean",
  "BLZ", "Caribbean",
  "GUY", "Caribbean",
  "HTI", "Caribbean",
  "JAM", "Caribbean",
  "SUR", "Caribbean",
  "TTO", "Caribbean",
  "DOM", "Caribbean"
)

lac_isos     <- subregion_lookup$isoalpha3
region_levels <- c("LAC", "Andean", "Southern Cone",
                   "Central America and Mexico", "Caribbean")

# ------------------------------------------------------------
# B) COMPUTE DENOMINATOR
#    denom = level_final / value_final = total households
#    in subgroup (survey-weighted)
#    Guard: value_final < 0.001 → unstable, set NA
# ------------------------------------------------------------
MIN_VALUE_FOR_DENOM <- 0.001
data_interpolated<-read.csv("results/datasets/interpolated_linear_20260309.csv")
# For value_final == 0 (e.g. nulo indicators correctly zeroed out in script 2),
# denom cannot be derived from level/value. We use country_hh_totals median
# denominator for those rows, joined in after country_hh_totals is built.
# For all other rows: denom = level_final / value_final as before.
data_with_denom <- data_interpolated %>%
  mutate(
    denom = case_when(
      is.na(level_final)                ~ NA_real_,
      is.na(value_final)                ~ NA_real_,
      value_final < MIN_VALUE_FOR_DENOM ~ NA_real_,  # includes value_final == 0
      TRUE                              ~ level_final / value_final
    ),
    denom = ifelse(is.finite(denom) & denom > 0, denom, NA_real_)
  )

cat("Share of rows with valid denominator:",
    round(100 * mean(!is.na(data_with_denom$denom)), 1), "%\n")

# ------------------------------------------------------------
# C) DERIVE COUNTRY-YEAR HOUSEHOLD TOTALS
#    Use median denominator across all indicators for a given
#    country x area x quintile x ethnicity x sex x year
#    (more stable than any single indicator's level/value)
# ------------------------------------------------------------
country_hh_totals <- data_with_denom %>%
  filter(
    isoalpha3 %in% lac_isos,
    !is.na(denom)
  ) %>%
  group_by(isoalpha3, area, quintile, ethnicity, sex, year) %>%
  summarise(
    hh_total    = median(denom, na.rm = TRUE),
    n_inds_used = n(),
    .groups     = "drop"
  ) %>%
  filter(is.finite(hh_total), hh_total > 0)

cat("\nCountry-year household totals derived:\n")
cat("  Rows:      ", nrow(country_hh_totals), "\n")
cat("  Countries: ", n_distinct(country_hh_totals$isoalpha3), "\n")

# For rows where value_final == 0 (e.g. nulo indicators correctly zeroed in
# script 2), denom = level/value is undefined. Fill their denom using the
# median household total for that country x stratum x year so they still
# contribute the correct denominator to the regional weighted average —
# their sum_level contribution is correctly 0, but they must be in sum_denom.
data_with_denom <- data_with_denom %>%
  left_join(
    country_hh_totals %>%
      select(isoalpha3, area, quintile, ethnicity, sex, year, hh_total),
    by = c("isoalpha3","area","quintile","ethnicity","sex","year")
  ) %>%
  mutate(
    denom = case_when(
      !is.na(denom)                              ~ denom,
      !is.na(value_final) & value_final == 0 &
        !is.na(hh_total)                         ~ hh_total,
      TRUE                                       ~ NA_real_
    )
  ) %>%
  select(-hh_total)

# ------------------------------------------------------------
# D) COMPUTE SUBREGION POTENTIAL TOTALS
#    For each region x stratum x year: sum of hh_total across
#    ALL member countries that have ANY household data that year
# ------------------------------------------------------------
lac_potential <- country_hh_totals %>%
  filter(isoalpha3 %in% lac_isos) %>%
  group_by(area, quintile, ethnicity, sex, year) %>%
  summarise(
    hh_potential          = sum(hh_total, na.rm = TRUE),
    n_countries_potential = n_distinct(isoalpha3),
    .groups               = "drop"
  ) %>%
  mutate(agg_region = "LAC")

subregion_potential <- country_hh_totals %>%
  inner_join(subregion_lookup, by = "isoalpha3") %>%
  group_by(subregion, area, quintile, ethnicity, sex, year) %>%
  summarise(
    hh_potential          = sum(hh_total, na.rm = TRUE),
    n_countries_potential = n_distinct(isoalpha3),
    .groups               = "drop"
  ) %>%
  rename(agg_region = subregion)

potential_totals <- bind_rows(lac_potential, subregion_potential)

# ------------------------------------------------------------
# E) CORE AGGREGATION FUNCTION
#
#  For compositional groups, a country with only one group member
#  present (value = 1.0) cannot be combined with other countries
#  that have multiple members — it breaks the group sum. We
#  exclude such countries from group indicator aggregation by
#  only keeping countries with >= 2 group members present per
#  stratum x year. Countries outside all groups are unaffected.
#
#  Denominator is the total households across ALL countries with
#  survey data for that stratum x year — not just countries that
#  have a value for that specific indicator. This ensures e.g.
#  aguafembotcon_ch from BLZ is divided by the full LAC household
#  count (COL + URY + BLZ + ...), not just BLZ's households.
#  hh_totals must be pre-filtered to the relevant country set
#  (lac_isos or subregion members) before passing in.
# ------------------------------------------------------------
aggregate_to_region <- function(df, group_list = NULL, hh_totals) {

  if (!is.null(group_list)) {
    # For each group, flag countries with >= 2 members present
    valid_country_group <- lapply(group_list, function(grp) {
      active <- intersect(grp, unique(df$indicator))
      if (length(active) < 2) return(NULL)

      df %>%
        filter(indicator %in% active,
               !is.na(value_final), !is.na(denom)) %>%
        group_by(isoalpha3, area, quintile, ethnicity, sex, year) %>%
        filter(n_distinct(indicator) >= 2) %>%
        ungroup() %>%
        distinct(isoalpha3, area, quintile, ethnicity, sex, year) %>%
        crossing(indicator = active)
    })

    valid_df <- bind_rows(valid_country_group)
    indicators_in_groups <- unlist(group_list)

    df <- df %>%
      left_join(valid_df %>% mutate(valid = TRUE),
                by = c("isoalpha3","area","quintile","ethnicity",
                       "sex","year","indicator")) %>%
      filter(!(indicator %in% indicators_in_groups) | valid == TRUE) %>%
      select(-valid)
  }

  # Join hh_total from country_hh_totals onto contributing rows so each
  # country uses its correct total household count as its weight —
  # not level/value which can be unstable for rare indicators.
  # sum_denom is then the sum of hh_total across only the countries
  # that actually contribute level_final for that indicator.
  df %>%
    filter(!is.na(value_final), !is.na(level_final)) %>%
    left_join(hh_totals %>%
                select(isoalpha3, area, quintile, ethnicity, sex, year, hh_total),
              by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
    group_by(agg_region, area, quintile, ethnicity, sex, indicator, year) %>%
    summarise(
      sum_level          = sum(level_final, na.rm = TRUE),
      sum_denom          = sum(hh_total,    na.rm = TRUE),
      n_countries        = n_distinct(isoalpha3),
      n_observed         = sum(status_value == "observed"),
      n_interpolated     = sum(status_value == "interpolated"),
      countries_included = paste(sort(unique(isoalpha3)), collapse = ","),
      .groups            = "drop"
    ) %>%
    mutate(
      value_final   = sum_level / sum_denom,
      level_final   = sum_level,
      status_region = case_when(
        n_observed == n_countries                  ~ "all_observed",
        n_observed > 0 & n_interpolated > 0        ~ "mixed",
        n_interpolated > 0 & n_observed == 0       ~ "all_interpolated",
        TRUE                                       ~ "all_imputed"
      )
    ) %>%
    filter(is.finite(value_final), value_final >= 0, value_final <= 1) %>%
    select(
      agg_region, area, quintile, ethnicity, sex, indicator, year,
      value_final, level_final,
      n_countries, n_observed, n_interpolated,
      countries_included, status_region
    )
}

# ------------------------------------------------------------
# F) RUN AGGREGATION
# ------------------------------------------------------------

# Extend group_list with nosan_inds for aggregation only.
# At the country level, nosan_inds are excluded from group_list because
# they sum to sinsan_ch (not 1) and are renormed separately in script 2.
# Here we add them so the >= 2 members filter in aggregate_to_region
# excludes countries where nosandesc_ch is the only nosan indicator
# present (i.e. nosandesc_ch == sinsan_ch, no real breakdown available).
# This aligns the nosan contributing country set with sinsan_ch, which
# is what makes the post-aggregation renorm in section H work correctly.
group_list_for_agg <- c(group_list, list(nosan_inds))

# LAC overall
lac_hh_totals <- country_hh_totals %>%
  filter(isoalpha3 %in% lac_isos)

lac_regional <- data_with_denom %>%
  filter(isoalpha3 %in% lac_isos) %>%
  mutate(agg_region = "LAC") %>%
  aggregate_to_region(group_list_for_agg, hh_totals = lac_hh_totals)

# IDB subregions — pass each subregion's own hh_totals as denominator
subregion_regional <- bind_rows(lapply(
  unique(subregion_lookup$subregion),
  function(sr) {
    sr_isos     <- subregion_lookup$isoalpha3[subregion_lookup$subregion == sr]
    sr_hh       <- country_hh_totals %>% filter(isoalpha3 %in% sr_isos)
    data_with_denom %>%
      filter(isoalpha3 %in% sr_isos) %>%
      mutate(agg_region = sr) %>%
      aggregate_to_region(group_list_for_agg, hh_totals = sr_hh)
  }
))

regional_all <- bind_rows(lac_regional, subregion_regional)

cat("\nRegional rows generated:\n")
regional_all %>% count(agg_region) %>% print()

# ------------------------------------------------------------
# G) RENORMALIZE REGIONAL COMPOSITIONAL GROUPS
#
#  Regional values are population-weighted averages. Coverage gaps
#  mean different indicators are averaged over different country sets
#  so group sums != 1 even when all values are observed.
#
#  All group members including unknown categories are renormed together.
#  Groups 3, 4, 5 are recomputed by summing renormed parent components.
# ------------------------------------------------------------

# Compute group sums upfront from pre-renorm values for groups 1, 2, 6
renorm_groups <- list(group1_inds, group2_inds, group6_inds)

group_sum_lookup <- bind_rows(
  lapply(seq_along(renorm_groups), function(i) {
    grp    <- renorm_groups[[i]]
    active <- intersect(grp, unique(regional_all$indicator))
    if (length(active) == 0) return(NULL)

    regional_all %>%
      filter(indicator %in% active, !is.na(value_final)) %>%
      group_by(agg_region, area, quintile, ethnicity, sex, year) %>%
      summarise(group_sum = sum(value_final, na.rm = TRUE),
                .groups   = "drop") %>%
      filter(group_sum > 0) %>%
      mutate(group_idx = i)
  })
)

# Apply renorm for groups 1, 2, 6
for (i in seq_along(renorm_groups)) {
  grp    <- renorm_groups[[i]]
  active <- intersect(grp, unique(regional_all$indicator))
  if (length(active) == 0) next

  sums_i <- group_sum_lookup %>%
    filter(group_idx == i) %>%
    select(agg_region, area, quintile, ethnicity, sex, year, group_sum)

  regional_all <- regional_all %>%
    left_join(sums_i,
              by = c("agg_region","area","quintile","ethnicity","sex","year")) %>%
    mutate(
      value_final = ifelse(
        indicator %in% active &
          !is.na(value_final) &
          !is.na(group_sum)   &
          group_sum > 0,
        value_final / group_sum,
        value_final
      )
    ) %>%
    select(-group_sum)
}

recompute_summary <- function(df, component_inds, summary_ind) {
  if (!summary_ind %in% unique(df$indicator)) return(df)
  active <- intersect(component_inds, unique(df$indicator))
  if (length(active) == 0) return(df)

  new_vals <- df %>%
    filter(indicator %in% active, !is.na(value_final)) %>%
    group_by(agg_region, area, quintile, ethnicity, sex, year) %>%
    summarise(new_value = sum(value_final, na.rm = TRUE), .groups = "drop")

  df %>%
    left_join(new_vals,
              by = c("agg_region","area","quintile","ethnicity","sex","year")) %>%
    mutate(
      value_final = ifelse(
        indicator == summary_ind & !is.na(new_value),
        new_value,
        value_final
      )
    ) %>%
    select(-new_value)
}

# group3: recompute from renormed group1 members
mejora_water_inds   <- c("aguafred_ch","aguafpublico_ch","aguafembotellada_ch",
                         "aguafpozoprot_ch","aguaflluvia_ch","aguafcamion_ch",
                         "aguafotramej_ch")
nomejora_water_inds <- c("aguafsuperficial_ch","aguafotranm_ch")

regional_all <- recompute_summary(regional_all, mejora_water_inds,   "aguafmejorada_ch")
regional_all <- recompute_summary(regional_all, nomejora_water_inds, "aguafnomejorada_ch")

# group4: recompute from renormed group2 members
mejora_san_inds   <- c("sanred_ch","sanseptic_ch","sanotramejorado_ch")
nomejora_san_inds <- c("sanotranm_ch","sanambiente_ch")

regional_all <- recompute_summary(regional_all, mejora_san_inds,   "sanmejorado_ch")
regional_all <- recompute_summary(regional_all, nomejora_san_inds, "sannomejorado_ch")

# group5: recompute from renormed group6 members
mejora_con_inds   <- c("aguafredcon_ch","aguafpublicocon_ch","aguafembotcon_ch",
                       "aguafpozoprotcon_ch","aguaflluviacon_ch",
                       "aguafcamioncon_ch","aguafotramejcon_ch")
nomejora_con_inds <- c("aguafsupercon_ch","aguafotranmcon_ch")

regional_all <- recompute_summary(regional_all, mejora_con_inds,   "aguafmejoradacon_ch")
regional_all <- recompute_summary(regional_all, nomejora_con_inds, "aguafnmcon_ch")

# ------------------------------------------------------------
# H) NOSAN SUBGROUP RENORMALIZATION ON REGIONAL ESTIMATES
#
#  nosanvecino_ch + nosandesc_ch + nosanairelibre_ch = sinsan_ch
#  Must run AFTER group_list loop so sinsan_ch is already
#  normalized as part of group2.
#  nosandesc_ch is treated as a residual (mirrors script 2 section J):
#  renorm real members to sinsan_ch, then recompute nosandesc_ch
#  as the remainder.
#
#  This works correctly because group_list_for_agg includes nosan_inds,
#  so the >= 2 members filter in aggregate_to_region has already excluded
#  countries with only nosandesc_ch. The contributing country set for
#  the nosan indicators therefore matches sinsan_ch, making the
#  proportional scaling to sinsan_ch valid.
# ------------------------------------------------------------
renorm_nosan_subgroup_regional <- function(df) {

  real_nosan_inds <- c("nosanvecino_ch", "nosanairelibre_ch")

  if (!all(nosan_inds %in% unique(df$indicator))) {
    message("Warning: not all nosan indicators present in regional data — skipping.")
    return(df)
  }
  if (!"sinsan_ch" %in% unique(df$indicator)) {
    message("Warning: sinsan_ch not present in regional data — skipping.")
    return(df)
  }

  sinsan_vals <- df %>%
    filter(indicator == "sinsan_ch", !is.na(value_final)) %>%
    select(agg_region, area, quintile, ethnicity, sex, year,
           sinsan_target = value_final)

  # Step 1: renorm real nosan indicators proportionally to sinsan_ch
  real_sums <- df %>%
    filter(indicator %in% real_nosan_inds, !is.na(value_final)) %>%
    group_by(agg_region, area, quintile, ethnicity, sex, year) %>%
    summarise(real_sum = sum(value_final, na.rm = TRUE), .groups = "drop") %>%
    filter(real_sum > 0)

  renorm_keys <- real_sums %>%
    left_join(sinsan_vals,
              by = c("agg_region","area","quintile","ethnicity","sex","year")) %>%
    filter(!is.na(sinsan_target))

  df <- df %>%
    left_join(renorm_keys %>%
                select(agg_region, area, quintile, ethnicity, sex,
                       year, real_sum, sinsan_target),
              by = c("agg_region","area","quintile","ethnicity","sex","year")) %>%
    mutate(
      value_final = case_when(
        indicator %in% real_nosan_inds &
          !is.na(value_final)          &
          !is.na(sinsan_target)        &
          !is.na(real_sum)             &
          real_sum > 0
        ~ value_final * (sinsan_target / real_sum),
        TRUE ~ value_final
      )
    ) %>%
    select(-real_sum, -sinsan_target)

  # Step 2: recompute nosandesc_ch as remainder
  new_real_sums <- df %>%
    filter(indicator %in% real_nosan_inds, !is.na(value_final)) %>%
    group_by(agg_region, area, quintile, ethnicity, sex, year) %>%
    summarise(new_real_sum = sum(value_final, na.rm = TRUE), .groups = "drop")

  df %>%
    left_join(sinsan_vals,
              by = c("agg_region","area","quintile","ethnicity","sex","year")) %>%
    left_join(new_real_sums,
              by = c("agg_region","area","quintile","ethnicity","sex","year")) %>%
    mutate(
      value_final = case_when(
        indicator == "nosandesc_ch" &
          !is.na(sinsan_target)     &
          !is.na(new_real_sum)
        ~ pmax(0, sinsan_target - new_real_sum),
        TRUE ~ value_final
      )
    ) %>%
    select(-sinsan_target, -new_real_sum)
}

regional_all <- renorm_nosan_subgroup_regional(regional_all)
cat("Nosan subgroup renormalization complete.\n")

# ------------------------------------------------------------
# CLAMP: cap interpolated values that slightly exceed 1.0
#  Interpolation can produce values marginally above 1 (e.g. 1.002)
#  due to floating point or renorm rounding. Cap these to 1.0
#  provided they are within 5pp of 1 — larger overshoots are left
#  as-is so they surface in validation as genuine data issues.
# ------------------------------------------------------------
OOB_CLAMP_TOL <- 0.05

regional_all <- regional_all %>%
  mutate(
    value_final = case_when(
      !is.na(value_final) &
        value_final > 1   &
        value_final <= 1 + OOB_CLAMP_TOL
      ~ 1,
      TRUE ~ value_final
    )
  )

cat("OOB clamp applied (values between 1.0 and 1.05 capped to 1.0).\n")

#    For each region x indicator x stratum x year:
#    sum of hh_total for countries that actually contributed
# ------------------------------------------------------------
contributing_hh <- regional_all %>%
  filter(!is.na(countries_included)) %>%
  mutate(country_list = strsplit(countries_included, ",")) %>%
  tidyr::unnest(country_list) %>%
  rename(isoalpha3 = country_list) %>%
  left_join(
    country_hh_totals,
    by = c("isoalpha3", "area", "quintile", "ethnicity", "sex", "year")
  ) %>%
  group_by(agg_region, indicator, area, quintile, ethnicity, sex, year) %>%
  summarise(
    hh_contributing = sum(hh_total, na.rm = TRUE),
    .groups         = "drop"
  )

# ------------------------------------------------------------
# I) JOIN COVERAGE ONTO REGIONAL ESTIMATES
# ------------------------------------------------------------
regional_all <- regional_all %>%
  left_join(
    contributing_hh,
    by = c("agg_region", "indicator", "area",
           "quintile", "ethnicity", "sex", "year")
  ) %>%
  left_join(
    potential_totals %>%
      select(agg_region, area, quintile, ethnicity, sex, year,
             hh_potential, n_countries_potential),
    by = c("agg_region", "area", "quintile", "ethnicity", "sex", "year")
  ) %>%
  mutate(
    pct_population_covered = round(100 * hh_contributing / hh_potential, 1),
    pct_population_covered = ifelse(
      is.finite(pct_population_covered),
      pct_population_covered,
      NA_real_
    )
  )

# ------------------------------------------------------------
# J) COMBINE COUNTRY + REGIONAL INTO ONE DATASET
# ------------------------------------------------------------
country_formatted <- data_interpolated %>%
  mutate(
    agg_region             = isoalpha3,
    n_countries            = 1L,
    n_observed             = as.integer(status_value == "observed"),
    n_interpolated         = as.integer(status_value == "interpolated"),
    countries_included     = isoalpha3,
    status_region          = status_value,
    hh_contributing        = NA_real_,
    hh_potential           = NA_real_,
    n_countries_potential  = NA_integer_,
    pct_population_covered = 100
  ) %>%
  select(
    agg_region, area, quintile, ethnicity, sex, indicator, year,
    value_final, level_final,
    n_countries, n_observed, n_interpolated,
    countries_included, status_region,
    hh_contributing, hh_potential, n_countries_potential,
    pct_population_covered,
    # Audit columns retained for country rows
    value_original, level_original, se_original,
    value_smooth, level_smooth,
    status_value, status_level
  )

regional_formatted <- regional_all %>%
  mutate(
    value_original = NA_real_,
    level_original = NA_real_,
    se_original    = NA_real_,
    value_smooth   = NA_real_,
    level_smooth   = NA_real_,
    status_value   = status_region,
    status_level   = NA_character_
  )

data_final <- bind_rows(country_formatted, regional_formatted) %>%
  arrange(agg_region, indicator, area, quintile, ethnicity, sex, year)

cat("\nFinal dataset summary:\n")
data_final %>%
  mutate(type = ifelse(
    agg_region %in% c("LAC", unique(subregion_lookup$subregion)),
    "regional", "country"
  )) %>%
  count(type, agg_region)

# ------------------------------------------------------------
# K) SANITY CHECKS
# ------------------------------------------------------------

# 1. Value bounds
cat("\nValue_final out of bounds (regional):\n")
regional_all %>%
  summarise(
    n_oob   = sum(value_final < -1e-8 | value_final > 1 + 1e-8),
    min_val = round(min(value_final, na.rm = TRUE), 4),
    max_val = round(max(value_final, na.rm = TRUE), 4)
  ) %>% print()

# 2. Country coverage by region and year (Total slice only)
cat("\nCountry coverage by region (Total slice):\n")
regional_all %>%
  filter(area == "Total", quintile == "Total",
         ethnicity == "Total", sex == "Total") %>%
  group_by(agg_region, year) %>%
  summarise(n = mean(n_countries), .groups = "drop") %>%
  group_by(agg_region) %>%
  summarise(
    min_countries  = round(min(n),  1),
    mean_countries = round(mean(n), 1),
    max_countries  = round(max(n),  1),
    .groups        = "drop"
  ) %>% print()

# 3. Population coverage summary by region
cat("\nPopulation coverage summary by region (Total slice):\n")
regional_all %>%
  filter(area == "Total", quintile == "Total",
         ethnicity == "Total", sex == "Total") %>%
  group_by(agg_region) %>%
  summarise(
    mean_pct_covered = round(mean(pct_population_covered, na.rm = TRUE), 1),
    min_pct_covered  = round(min(pct_population_covered,  na.rm = TRUE), 1),
    max_pct_covered  = round(max(pct_population_covered,  na.rm = TRUE), 1),
    n_below_50pct    = sum(pct_population_covered < 50,   na.rm = TRUE),
    n_below_75pct    = sum(pct_population_covered < 75,   na.rm = TRUE),
    .groups          = "drop"
  ) %>% print()

# 4. Compositional group sums on regional estimates
check_regional_group_sums <- function(df, group_inds, group_name, tol = 0.01) {
  active_members <- intersect(group_inds, unique(df$indicator))
  df %>%
    filter(
      indicator %in% active_members,
      area == "Total", quintile == "Total",
      ethnicity == "Total", sex == "Total",
      !is.na(value_final)
    ) %>%
    group_by(agg_region, area, quintile, ethnicity, sex, year) %>%
    summarise(
      group_sum  = round(sum(value_final, na.rm = TRUE), 4),
      n_members  = n_distinct(indicator),
      dev        = round(abs(sum(value_final, na.rm = TRUE) - 1), 4),
      .groups    = "drop"
    ) %>%
    filter(dev > tol) %>%
    mutate(group = group_name)
}

cat("\nRegional compositional group check:\n")
regional_group_flags <- bind_rows(
  check_regional_group_sums(regional_all, group1_inds, "Group 1: Water Sources"),
  check_regional_group_sums(regional_all, group2_inds, "Group 2: Sanitation Types"),
  check_regional_group_sums(regional_all, group3_inds, "Group 3: Water Improved"),
  check_regional_group_sums(regional_all, group4_inds, "Group 4: San Improved"),
  check_regional_group_sums(regional_all, group5_inds, "Group 5: Water for consumption"),
  check_regional_group_sums(regional_all, group6_inds, "Group 6: Water on premises sources")
)

if (nrow(regional_group_flags) == 0) {
  cat("No flags — all regional group sums within tolerance.\n")
} else {
  print(regional_group_flags, n = 50)
}

# Nosan subgroup check on regional estimates
cat("\nNosan subgroup check — regional (nosanvecino + nosandesc + nosanairelibre should = sinsan_ch):\n")
regional_all %>%
  filter(
    indicator %in% c(nosan_inds, "sinsan_ch"),
    area == "Total", quintile == "Total",
    ethnicity == "Total", sex == "Total",
    !is.na(value_final)
  ) %>%
  pivot_wider(
    id_cols    = c(agg_region, year),
    names_from = indicator, values_from = value_final
  ) %>%
  mutate(
    nosan_sum = rowSums(across(any_of(nosan_inds)), na.rm = TRUE),
    dev       = round(abs(nosan_sum - sinsan_ch), 4)
  ) %>%
  filter(dev > 0.001) %>%
  select(agg_region, year, sinsan_ch, nosan_sum, dev) %>%
  { if (nrow(.) == 0) cat("No flags — nosan sub-indicators sum to sinsan_ch.\n") else print(., n = 50) }

# 5. Status distribution
cat("\nStatus distribution (regional rows, Total slice):\n")
regional_all %>%
  filter(area == "Total", quintile == "Total",
         ethnicity == "Total", sex == "Total") %>%
  count(agg_region, status_region) %>%
  pivot_wider(names_from  = status_region,
              values_from = n,
              values_fill = 0) %>%
  arrange(agg_region)

# 6. Haiti / Caribbean coverage spot check
cat("\n=== CARIBBEAN sinsan_ch COVERAGE CHECK ===\n")
data_final %>%
  filter(
    agg_region == "Caribbean",
    indicator  == "sinsan_ch",
    area == "Total", quintile == "Total",
    ethnicity == "Total", sex == "Total"
  ) %>%
  select(year, value_final, n_countries, countries_included,
         hh_contributing, hh_potential, pct_population_covered,
         status_region) %>%
  mutate(across(where(is.numeric), ~round(., 2))) %>%
  arrange(year) 

# ------------------------------------------------------------
# L) SAVE
# ------------------------------------------------------------
write.csv(data_final,
          "results/datasets/olas_final_with_regional_20260309.csv",
          row.names = FALSE)

cat("\nDone. Final dataset saved.\n")
cat("Total rows:               ", nrow(data_final), "\n")
cat("Unique regions/countries: ", n_distinct(data_final$agg_region), "\n")
