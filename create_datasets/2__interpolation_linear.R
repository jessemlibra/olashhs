# ============================================================
#  OLAS INTERPOLATION — LINEAR + COMPOSITIONAL RENORM
#
#  Key logic:
#   - Linear interpolation between observed years only (no backfill)
#   - Forward extrapolation max MAX_EXTRAP_FWD years from last observed
#   - aguafconnulo_ch is the only true nulo (never interpolated, NA in
#     non-survey years) — it is a pure survey-structure artifact
#   - All other indicators including unknown/residual categories
#     (aguafdesconocido_ch, sandesconocido_ch, aguafdesconcon_ch) are
#     interpolated and renormed together with the substantive members
#   - nosandesc_ch is interpolated but then recomputed as the nosan
#     subgroup remainder in section J (sums to sinsan_ch, not 1)
#   - Compositional renorm of interpolated years
#   - value_original / level_original preserved as audit columns
#   - no_data rows dropped before saving
# ============================================================

rm(list = ls())

library(dplyr)
library(tidyr)
library(data.table)

# ------------------------------------------------------------
# A) TESTING SWITCHES
# ------------------------------------------------------------
TEST_ISOS      <- NULL
TEST_INDS      <- NULL
TEST_YEARS     <- 2003:2025
MAX_EXTRAP_FWD <- 0       # max years to extrapolate forward
GROUP_SUM_TOL  <- 0.01    # tolerance for compositional group sums

# ------------------------------------------------------------
# B) LOAD DATA
# ------------------------------------------------------------
setwd("C:/Users/jesse/Inter-American Development Bank Group/RG-T3538 OLAS - Datos OLAS/enaho_inescl")
DF <- read.csv("results/datasets/indicators_inescl_R_260225.csv")

DF <- bind_rows(
  dplyr::filter(DF, isoalpha3 != "VEN"),
  dplyr::filter(DF, isoalpha3 == "VEN" & year > 2015)
)

DF <- DF %>%
  filter(migration == "Total", age == "Total", disability == "Total")

# ------------------------------------------------------------
# C) INDICATOR LISTS
# ------------------------------------------------------------

# All indicators to retain in the output
keep_inds <- c(
  "aguatrat_ch","aguared_ch","aguafredcon_ch","aguafpublicocon_ch","aguafembotcon_ch",
  "aguafpozoprotcon_ch","aguaflluviacon_ch","aguafcamioncon_ch","aguafotramejcon_ch",
  "aguafsupercon_ch","aguafotranmcon_ch","aguafdesconcon_ch","aguafnmcon_ch",
  "aguafmejoradacon_ch","aguafconnulo_ch","aguafred_ch","aguafpublico_ch",
  "aguafembotellada_ch","aguafpozoprot_ch","aguaflluvia_ch","aguafcamion_ch",
  "aguafotramej_ch","aguafsuperficial_ch","aguafotranm_ch","aguafdesconocido_ch",
  "aguafnomejorada_ch","aguafmejorada_ch","aguadispcontinuo_ch","aguadisp_ch",
  "aguamide_ch","sinsan_ch","nosanvecino_ch","nosanairelibre_ch","nosandesc_ch",
  "sanred_ch","sanseptic_ch","sanotramejorado_ch","sanotranm_ch","sanambiente_ch",
  "sandesconocido_ch","sanmejorado_ch","sannomejorado_ch","sanexclusivo_ch"
)

# True nulo: pure survey-structure artifact, never interpolated, NA in
# non-survey years. aguafconnulo_ch is always 0% or 100% and has no
# meaningful trend to interpolate.
nulo_inds <- c(
  "aguafconnulo_ch"
)

# Indicators that get interpolated (all keep_inds except true nulos).
# This includes unknown/residual categories (aguafdesconocido_ch,
# sandesconocido_ch, aguafdesconcon_ch, nosandesc_ch) which are
# interpolated and renormed together with the substantive members.
interp_inds <- setdiff(keep_inds, nulo_inds)

if (!is.null(TEST_INDS)) {
  keep_inds   <- intersect(keep_inds,   TEST_INDS)
  interp_inds <- intersect(interp_inds, TEST_INDS)
  nulo_inds   <- intersect(nulo_inds,   TEST_INDS)
}

# Compositional groups — must include all members for sum to equal 1
group1_inds <- c("aguafred_ch","aguafpublico_ch","aguafembotellada_ch",
                 "aguafpozoprot_ch","aguaflluvia_ch","aguafcamion_ch",
                 "aguafotramej_ch","aguafsuperficial_ch",
                 "aguafotranm_ch","aguafdesconocido_ch")

group2_inds <- c("sanred_ch","sanseptic_ch","sanotramejorado_ch",
                 "sanotranm_ch","sanambiente_ch","sandesconocido_ch",
                 "sinsan_ch")

group3_inds <- c("aguafdesconocido_ch","aguafnomejorada_ch",
                 "aguafmejorada_ch")

group4_inds <- c("sandesconocido_ch","sanmejorado_ch",
                 "sannomejorado_ch","sinsan_ch")

group5_inds <- c("aguafdesconcon_ch","aguafnmcon_ch",
                 "aguafmejoradacon_ch","aguafconnulo_ch")

group6_inds <- c("aguafconnulo_ch","aguafredcon_ch","aguafpublicocon_ch",
                 "aguafembotcon_ch","aguafpozoprotcon_ch","aguaflluviacon_ch",
                 "aguafcamioncon_ch","aguafotramejcon_ch","aguafsupercon_ch",
                 "aguafotranmcon_ch","aguafdesconcon_ch")

nosan_inds  <- c("nosanvecino_ch", "nosandesc_ch", "nosanairelibre_ch")

# Note: nosan_inds renormed separately to sum to sinsan_ch (not 1).
# group2 must run before nosan renorm so sinsan_ch is already correct.
group_list <- list(
  group1_inds, group2_inds, group3_inds,
  group4_inds, group5_inds, group6_inds
)

# ------------------------------------------------------------
# D) CLEAN + FILTER
# ------------------------------------------------------------
has_se_level <- "se_level" %in% names(DF)

filtered_data <- DF %>%
  filter(
    year      %in% TEST_YEARS,
    quality_check == 1,
    indicator %in% keep_inds
  ) %>%
  mutate(
    isoalpha3 = trimws(as.character(isoalpha3)),
    area      = trimws(as.character(area)),
    quintile  = trimws(as.character(quintile)),
    ethnicity = trimws(as.character(ethnicity)),
    sex       = trimws(as.character(sex)),
    indicator = trimws(as.character(indicator)),
    year      = as.integer(year),
    value     = as.numeric(value),
    se        = as.numeric(se),
    level     = as.numeric(level),
    se_level  = if (has_se_level) as.numeric(se_level) else NA_real_
  ) %>%
  filter(is.finite(year), is.finite(value)) %>%
  filter(!(isoalpha3 == "TTO" & year == 2015))

if (!is.null(TEST_ISOS)) {
  filtered_data <- filtered_data %>% filter(isoalpha3 %in% TEST_ISOS)
}

# ------------------------------------------------------------
# E) HARD STOP ON DUPLICATES
# ------------------------------------------------------------
dup_check <- filtered_data %>%
  count(isoalpha3, area, quintile, ethnicity, sex, year, indicator, name = "n") %>%
  filter(n > 1)

if (nrow(dup_check) > 0) {
  message("DUPLICATES FOUND — stopping. First 50 shown:")
  print(dup_check, n = 50)
  stop("Fix duplicates upstream and rerun.")
}

# ------------------------------------------------------------
# F) INTERPOLATION HELPER
#
#  For a single numeric series indexed by integer years:
#  - Only interpolates between observed points (no backfill)
#  - Extrapolates forward at most MAX_EXTRAP_FWD years from last observed
#  - Returns a named vector over all requested years
# ------------------------------------------------------------
interpolate_series <- function(years_obs, values_obs, years_all, max_extrap_fwd) {

  ok         <- is.finite(years_obs) & is.finite(values_obs)
  years_obs  <- years_obs[ok]
  values_obs <- values_obs[ok]

  result <- setNames(rep(NA_real_, length(years_all)), years_all)

  if (length(years_obs) == 0) return(result)

  result[as.character(years_obs)] <- values_obs

  if (length(years_obs) < 2) {
    last_yr    <- max(years_obs)
    last_val   <- values_obs[which.max(years_obs)]
    extrap_yrs <- years_all[years_all > last_yr & years_all <= last_yr + max_extrap_fwd]
    result[as.character(extrap_yrs)] <- last_val
    return(result)
  }

  ord        <- order(years_obs)
  years_obs  <- years_obs[ord]
  values_obs <- values_obs[ord]

  first_yr <- min(years_obs)
  last_yr  <- max(years_obs)

  interp_yrs <- years_all[years_all >= first_yr & years_all <= last_yr]
  if (length(interp_yrs) > 0) {
    interp_vals <- approx(
      x      = years_obs,
      y      = values_obs,
      xout   = interp_yrs,
      method = "linear",
      rule   = 1
    )$y
    result[as.character(interp_yrs)] <- interp_vals
  }

  extrap_yrs <- years_all[years_all > last_yr & years_all <= last_yr + max_extrap_fwd]
  if (length(extrap_yrs) > 0) {
    result[as.character(extrap_yrs)] <- values_obs[length(values_obs)]
  }

  result
}

# Status helper
get_status <- function(years_obs, years_all, values_filled, max_extrap_fwd) {
  last_yr <- if (length(years_obs) > 0) max(years_obs, na.rm = TRUE) else NA_integer_

  dplyr::case_when(
    years_all %in% years_obs                                             ~ "observed",
    !is.na(values_filled) & years_all <= last_yr                        ~ "interpolated",
    !is.na(values_filled) & years_all > last_yr &
      years_all <= last_yr + max_extrap_fwd                             ~ "extrapolated",
    TRUE                                                                 ~ "no_data"
  )
}

# ------------------------------------------------------------
# G) PROCESS ONE COMBO
#
#  True nulo indicators (aguafconnulo_ch) get observed values only.
#  All other indicators including unknown categories are interpolated.
# ------------------------------------------------------------
process_one_combo <- function(data_sub) {

  keys <- data_sub %>% distinct(isoalpha3, area, quintile, ethnicity, sex)
  stopifnot(nrow(keys) == 1)

  active_inds <- sort(unique(data_sub$indicator))
  all_years   <- sort(unique(TEST_YEARS))

  result_list <- lapply(active_inds, function(ind) {

    df_ind  <- data_sub %>% filter(indicator == ind) %>% arrange(year)
    yrs_obs <- df_ind$year
    val_obs <- df_ind$value
    lvl_obs <- df_ind$level

    if (ind %in% nulo_inds) {
      # ---- Nulo: observed years only, no interpolation ----
      val_filled <- setNames(rep(NA_real_, length(all_years)), all_years)
      val_filled[as.character(yrs_obs)] <- val_obs
      val_status <- ifelse(all_years %in% yrs_obs, "observed", "no_data")

      lvl_filled <- setNames(rep(NA_real_, length(all_years)), all_years)
      lvl_filled[as.character(yrs_obs)] <- lvl_obs
      lvl_status <- val_status

    } else {
      # ---- Normal: linear interpolation ----
      val_filled <- interpolate_series(yrs_obs, val_obs, all_years, MAX_EXTRAP_FWD)
      val_status <- get_status(yrs_obs, all_years, val_filled, MAX_EXTRAP_FWD)

      lvl_filled <- interpolate_series(yrs_obs, lvl_obs, all_years, MAX_EXTRAP_FWD)
      lvl_status <- get_status(yrs_obs, all_years, lvl_filled, MAX_EXTRAP_FWD)
    }

    # SE: carry observed only; not meaningful for interpolated years
    se_obs  <- df_ind$se
    se_orig <- setNames(rep(NA_real_, length(all_years)), all_years)
    se_orig[as.character(yrs_obs[is.finite(se_obs)])] <- se_obs[is.finite(se_obs)]

    tibble(
      year           = all_years,
      indicator      = ind,
      value_original = ifelse(all_years %in% yrs_obs, val_obs[match(all_years, yrs_obs)], NA_real_),
      level_original = ifelse(all_years %in% yrs_obs, lvl_obs[match(all_years, yrs_obs)], NA_real_),
      se_original    = as.numeric(se_orig),
      value_smooth   = val_filled,
      level_smooth   = lvl_filled,
      status_value   = val_status,
      status_level   = lvl_status
    )
  })

  combo_df <- bind_rows(result_list) %>%
    mutate(
      isoalpha3   = keys$isoalpha3,
      area        = keys$area,
      quintile    = keys$quintile,
      ethnicity   = keys$ethnicity,
      sex         = keys$sex,
      value_final = ifelse(!is.na(value_original), value_original, value_smooth),
      level_final = ifelse(!is.na(level_original), level_original, level_smooth)
    )

  # For each compositional group, if the observed members already sum to 1
  # in a given year, set any interpolated members to 0 — they have no room
  # in the composition. value_smooth is preserved as an audit trail.
  for (grp in group_list) {
    active <- intersect(grp, unique(combo_df$indicator))
    if (length(active) == 0) next

    obs_sums <- combo_df %>%
      filter(indicator %in% active, !is.na(value_original)) %>%
      group_by(year) %>%
      summarise(obs_sum = sum(value_original, na.rm = TRUE), .groups = "drop")

    combo_df <- combo_df %>%
      left_join(obs_sums, by = "year") %>%
      mutate(
        value_final = ifelse(
          indicator %in% active &
            is.na(value_original)  &
            !is.na(value_final)    &
            !is.na(obs_sum)        &
            abs(obs_sum - 1) <= GROUP_SUM_TOL,
          0,
          value_final
        )
      ) %>%
      select(-obs_sum)
  }

  combo_df
}

# ------------------------------------------------------------
# H) RUN ACROSS ALL COMBOS
# ------------------------------------------------------------
combo_list <- filtered_data %>%
  group_by(isoalpha3, area, quintile, ethnicity, sex) %>%
  group_split()

cat("Processing", length(combo_list), "combos...\n")
out_list <- lapply(combo_list, process_one_combo)
data_interpolated <- bind_rows(out_list)

# ------------------------------------------------------------
# I) COMPOSITIONAL RENORMALIZATION
#
#  Only runs on years where at least one group member is interpolated.
#  Observed years already sum to 1 by construction.
#
#  All group members including unknown categories (aguafdesconocido_ch,
#  sandesconocido_ch, aguafdesconcon_ch) are renormed together so the
#  composition sums to 1. aguafconnulo_ch is NA in interpolated years
#  and therefore never enters the sum.
#
#  Only renorm detailed groups (1, 2, 5). Summary groups (3, 4, 6)
#  are recomputed by summing their already-renormed components to
#  avoid double-dividing shared indicators.
# ------------------------------------------------------------
renorm_one_group <- function(df, group_inds) {

  if (sum(df$indicator %in% group_inds) == 0) return(df)

  # Identify years where at least one group member is interpolated
  interp_years <- df %>%
    filter(
      indicator %in% group_inds,
      !is.na(value_final),
      is.na(value_original)
    ) %>%
    distinct(isoalpha3, area, quintile, ethnicity, sex, year)

  # Group sum over ALL present members for those years only
  group_sums <- df %>%
    inner_join(interp_years,
               by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
    filter(
      indicator %in% group_inds,
      !is.na(value_final)
    ) %>%
    group_by(isoalpha3, area, quintile, ethnicity, sex, year) %>%
    summarise(group_sum = sum(value_final, na.rm = TRUE), .groups = "drop")

  df %>%
    left_join(group_sums,
              by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
    mutate(
      value_final = ifelse(
        indicator %in% group_inds &
          !is.na(value_final)      &
          is.na(value_original)    &
          !is.na(group_sum)        &
          group_sum > 0,
        value_final / group_sum,
        value_final
      )
    ) %>%
    select(-group_sum)
}

# Renorm detailed groups only
for (grp in list(group1_inds, group2_inds, group5_inds)) {
  data_interpolated <- renorm_one_group(data_interpolated, grp)
}

# Recompute summary group indicators from renormed detailed members
recompute_summary_country <- function(df, component_inds, summary_ind) {
  if (!summary_ind %in% unique(df$indicator)) return(df)
  active <- intersect(component_inds, unique(df$indicator))
  if (length(active) == 0) return(df)

  # Only recompute interpolated years — observed values are correct by construction
  interp_years <- df %>%
    filter(indicator %in% active,
           !is.na(value_final),
           is.na(value_original)) %>%
    distinct(isoalpha3, area, quintile, ethnicity, sex, year)

  if (nrow(interp_years) == 0) return(df)

  new_vals <- df %>%
    inner_join(interp_years,
               by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
    filter(indicator %in% active, !is.na(value_final)) %>%
    group_by(isoalpha3, area, quintile, ethnicity, sex, year) %>%
    summarise(new_value = sum(value_final, na.rm = TRUE), .groups = "drop")

  df %>%
    left_join(new_vals,
              by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
    mutate(
      value_final = ifelse(
        indicator == summary_ind &
          is.na(value_original)  &
          !is.na(new_value),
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

data_interpolated <- recompute_summary_country(data_interpolated, mejora_water_inds,   "aguafmejorada_ch")
data_interpolated <- recompute_summary_country(data_interpolated, nomejora_water_inds, "aguafnomejorada_ch")

# group4: recompute from renormed group2 members
mejora_san_inds   <- c("sanred_ch","sanseptic_ch","sanotramejorado_ch")
nomejora_san_inds <- c("sanotranm_ch","sanambiente_ch")

data_interpolated <- recompute_summary_country(data_interpolated, mejora_san_inds,   "sanmejorado_ch")
data_interpolated <- recompute_summary_country(data_interpolated, nomejora_san_inds, "sannomejorado_ch")

# group6: recompute from renormed group5 members
mejora_con_inds   <- c("aguafredcon_ch","aguafpublicocon_ch","aguafembotcon_ch",
                       "aguafpozoprotcon_ch","aguaflluviacon_ch",
                       "aguafcamioncon_ch","aguafotramejcon_ch")
nomejora_con_inds <- c("aguafsupercon_ch","aguafotranmcon_ch")

data_interpolated <- recompute_summary_country(data_interpolated, mejora_con_inds,   "aguafmejoradacon_ch")
data_interpolated <- recompute_summary_country(data_interpolated, nomejora_con_inds, "aguafnmcon_ch")

# ------------------------------------------------------------
# J) NOSAN SUBGROUP RENORMALIZATION
#
#  nosanvecino_ch + nosandesc_ch + nosanairelibre_ch = sinsan_ch
#  Runs AFTER group_list loop so sinsan_ch is already correct.
#  Applied to interpolated years only, consistent with above.
#
#  Strategy:
#   - "Real" nosan indicators: nosanvecino_ch, nosanairelibre_ch
#     (reflect actual survey categories)
#   - nosandesc_ch is a balancing/remainder variable — not a real
#     survey category; exists only to make the nosan group sum to
#     sinsan_ch.
#
#  Case A: real indicators have observed values in other years
#    → they can be meaningfully interpolated
#    → recompute nosandesc_ch = sinsan_ch - nosanvecino_ch - nosanairelibre_ch
#      (clamp to 0; nosandesc_ch is a nulo ind so treated as remainder)
#
#  Case B: no observed values for real indicators in any year
#    → interpolating them is meaningless
#    → set value_final = NA for all nosan members in non-observed years
#      (nosandesc_ch observed values are kept as-is)
# ------------------------------------------------------------
renorm_nosan_subgroup <- function(df) {

  real_nosan_inds <- c("nosanvecino_ch", "nosanairelibre_ch")

  if (!all(nosan_inds %in% unique(df$indicator))) {
    message("Warning: not all nosan indicators present — skipping nosan renorm.")
    return(df)
  }
  if (!"sinsan_ch" %in% unique(df$indicator)) {
    message("Warning: sinsan_ch not present — skipping nosan renorm.")
    return(df)
  }

  # Identify interpolated years (at least one nosan member is interpolated)
  interp_years <- df %>%
    filter(indicator %in% nosan_inds,
           !is.na(value_final),
           is.na(value_original)) %>%
    distinct(isoalpha3, area, quintile, ethnicity, sex, year)

  if (nrow(interp_years) == 0) return(df)

  # For each combo, check whether the real indicators have ANY observed
  # values (in any year) — determines which case applies
  real_has_obs <- df %>%
    filter(indicator %in% real_nosan_inds,
           !is.na(value_original)) %>%
    distinct(isoalpha3, area, quintile, ethnicity, sex) %>%
    mutate(real_observed = TRUE)

  interp_years <- interp_years %>%
    left_join(real_has_obs,
              by = c("isoalpha3","area","quintile","ethnicity","sex")) %>%
    mutate(real_observed = coalesce(real_observed, FALSE))

  # sinsan_ch target for those years
  sinsan_vals <- df %>%
    inner_join(interp_years %>%
                 distinct(isoalpha3, area, quintile, ethnicity, sex, year),
               by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
    filter(indicator == "sinsan_ch", !is.na(value_final)) %>%
    select(isoalpha3, area, quintile, ethnicity, sex, year,
           sinsan_target = value_final)

  # ---- Case A: real indicators have observed data in other years ----
  # Renorm only the real indicators, then recompute nosandesc_ch as remainder

  case_a_years <- interp_years %>%
    filter(real_observed) %>%
    distinct(isoalpha3, area, quintile, ethnicity, sex, year)

  if (nrow(case_a_years) > 0) {

    # Sum of real (interpolated) indicators for case A years
    real_sums <- df %>%
      inner_join(case_a_years,
                 by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
      filter(indicator %in% real_nosan_inds, !is.na(value_final)) %>%
      group_by(isoalpha3, area, quintile, ethnicity, sex, year) %>%
      summarise(real_sum = sum(value_final, na.rm = TRUE), .groups = "drop")

    case_a_keys <- case_a_years %>%
      left_join(sinsan_vals,
                by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
      left_join(real_sums,
                by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
      filter(!is.na(sinsan_target))

    # Step 1: renorm the real indicators to sinsan_ch
    df <- df %>%
      left_join(
        case_a_keys %>%
          select(isoalpha3, area, quintile, ethnicity, sex,
                 year, real_sum, sinsan_target),
        by = c("isoalpha3","area","quintile","ethnicity","sex","year")
      ) %>%
      mutate(
        value_final = case_when(
          indicator %in% real_nosan_inds &
            !is.na(value_final)          &
            is.na(value_original)        &
            !is.na(sinsan_target)        &
            !is.na(real_sum)             &
            real_sum > 0
          ~ value_final * (sinsan_target / real_sum),
          TRUE ~ value_final
        )
      ) %>%
      select(-real_sum, -sinsan_target)

    # Step 2: recompute nosandesc_ch = sinsan_ch - sum(real) for case A years
    #         (nosandesc_ch is a nulo ind — treat it as the remainder)
    new_real_sums <- df %>%
      inner_join(case_a_years,
                 by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
      filter(indicator %in% real_nosan_inds, !is.na(value_final)) %>%
      group_by(isoalpha3, area, quintile, ethnicity, sex, year) %>%
      summarise(new_real_sum = sum(value_final, na.rm = TRUE), .groups = "drop")

    nosandesc_new <- case_a_years %>%
      left_join(sinsan_vals,
                by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
      left_join(new_real_sums,
                by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
      mutate(
        nosandesc_new = pmax(0, sinsan_target - coalesce(new_real_sum, 0))
      ) %>%
      select(isoalpha3, area, quintile, ethnicity, sex, year, nosandesc_new)

    df <- df %>%
      left_join(nosandesc_new,
                by = c("isoalpha3","area","quintile","ethnicity","sex","year")) %>%
      mutate(
        value_final = case_when(
          indicator == "nosandesc_ch" &
            !is.na(nosandesc_new)
          ~ nosandesc_new,   # always recompute as remainder — it is a balancing variable
          TRUE ~ value_final
        )
      ) %>%
      select(-nosandesc_new)
  }

  # ---- Case B: no observed data for real indicators ----
  # nosandesc_ch exists but nosanvecino_ch / nosanairelibre_ch were never
  # observed — interpolating them is meaningless. Set value_final to NA
  # for all nosan members in non-observed years for these combos.

  case_b_combos <- interp_years %>%
    filter(!real_observed) %>%
    distinct(isoalpha3, area, quintile, ethnicity, sex)

  if (nrow(case_b_combos) > 0) {
    df <- df %>%
      left_join(case_b_combos %>% mutate(case_b = TRUE),
                by = c("isoalpha3","area","quintile","ethnicity","sex")) %>%
      mutate(
        value_final = case_when(
          coalesce(case_b, FALSE) &
            indicator %in% nosan_inds &
            is.na(value_original)
          ~ NA_real_,
          TRUE ~ value_final
        )
      ) %>%
      select(-case_b)
  }

  df
}

data_interpolated <- renorm_nosan_subgroup(data_interpolated)
cat("Nosan subgroup renormalization complete.\n")

# ------------------------------------------------------------
# K) CLAMP INTERPOLATED VALUES SLIGHTLY ABOVE 1
#
#  Interpolation + renorm can produce values marginally above 1
#  due to floating point rounding. Cap interpolated values between
#  1.0 and 1.05 to exactly 1.0. Larger overshoots are left as-is
#  so they surface in validation as genuine data issues.
# ------------------------------------------------------------
OOB_CLAMP_TOL <- 0.05

data_interpolated <- data_interpolated %>%
  mutate(
    value_final = case_when(
      status_value %in% c("interpolated","extrapolated") &
        !is.na(value_final)  &
        value_final > 1      &
        value_final <= 1 + OOB_CLAMP_TOL
      ~ 1,
      TRUE ~ value_final
    )
  )

cat("OOB clamp applied to interpolated/extrapolated rows (1.0–1.05 → 1.0).\n")

# ------------------------------------------------------------
# L) DROP no_data ROWS
#
#  Rows where value_final is NA carry no analytical value and
#  inflate the dataset. Dropped here; implicit absence is equivalent.
# ------------------------------------------------------------
data_interpolated <- data_interpolated %>%
  filter(status_value != "no_data")

cat(sprintf("Rows after dropping no_data: %s\n",
            format(nrow(data_interpolated), big.mark = ",")))

# ------------------------------------------------------------
# M) SANITY CHECKS
# ------------------------------------------------------------
cat("\nCountries in output:\n")
print(table(data_interpolated$isoalpha3))

cat("\nStatus distribution (value):\n")
print(table(data_interpolated$status_value))

cat("\nValue_final out of bounds:\n")
data_interpolated %>%
  summarise(
    n_oob   = sum(!is.na(value_final) & (value_final < -1e-8 | value_final > 1 + 1e-8)),
    min_val = min(value_final, na.rm = TRUE),
    max_val = max(value_final, na.rm = TRUE)
  ) %>% print()

# Group sum check — interpolated years only (observed should already be clean)
check_group_sums <- function(df, group_inds, group_name, tol = 0.01) {
  df %>%
    filter(
      indicator    %in% group_inds,
      !is.na(value_final),
      is.na(value_original)           # interpolated years only
    ) %>%
    group_by(isoalpha3, area, quintile, ethnicity, sex, year) %>%
    filter(n_distinct(indicator) == length(intersect(group_inds, unique(df$indicator)))) %>%
    summarise(group_sum = sum(value_final, na.rm = TRUE), .groups = "drop") %>%
    mutate(group = group_name, dev = abs(group_sum - 1), flag = dev > tol)
}

group_check <- bind_rows(
  check_group_sums(data_interpolated, group1_inds, "group1_water_sources"),
  check_group_sums(data_interpolated, group2_inds, "group2_sanitation_types"),
  check_group_sums(data_interpolated, group3_inds, "group3_water_improved"),
  check_group_sums(data_interpolated, group4_inds, "group4_san_improved"),
  check_group_sums(data_interpolated, group5_inds, "group5_water_drinking"),
  check_group_sums(data_interpolated, group6_inds, "group6_water_on_premises")
)

cat("\nGroup sum check — interpolated years (flagged rows per group, tol = 0.01):\n")
group_check %>%
  group_by(group) %>%
  summarise(n_checked = n(), n_flagged = sum(flag), max_dev = max(dev), .groups = "drop") %>%
  print()

# Nosan subgroup check — interpolated years
cat("\nNosan subgroup check — interpolated years (nosanvecino + nosandesc + nosanairelibre = sinsan_ch):\n")
data_interpolated %>%
  filter(
    indicator    %in% c(nosan_inds, "sinsan_ch"),
    is.na(value_original),
    !is.na(value_final)
  ) %>%
  pivot_wider(
    id_cols     = c(isoalpha3, area, quintile, ethnicity, sex, year),
    names_from  = indicator,
    values_from = value_final
  ) %>%
  mutate(
    nosan_sum = rowSums(across(any_of(nosan_inds)), na.rm = TRUE),
    dev       = round(abs(nosan_sum - sinsan_ch), 4)
  ) %>%
  filter(dev > 0.001) %>%
  select(isoalpha3, area, quintile, ethnicity, sex, year, sinsan_ch, nosan_sum, dev) %>%
  { if (nrow(.) == 0) cat("No flags — nosan sub-indicators sum to sinsan_ch.\n") else print(., n = 50) }

# ------------------------------------------------------------
# N) SAVE
# ------------------------------------------------------------
write.csv(data_interpolated,
          "results/datasets/interpolated_linear_20260309.csv",
          row.names = FALSE)

cat("\nDone.\n")
cat("Total rows: ", format(nrow(data_interpolated), big.mark = ","), "\n")
