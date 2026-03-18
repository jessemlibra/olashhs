# ============================================================
#  OLAS \u2014 FINAL DATASET CLEANING
#
#  Adds:
#   1. Indicator group labels (EN + ES)
#   2. Full country / subregion / region names (EN + ES)
#   3. Clean dimension labels (EN + ES)
#   4. Quality score
#      - Country observed:     based on se_original (CV proxy)
#      - Country interpolated: based on years from nearest observed
#      - Regional:             based on pct_population_covered + n_countries
# ============================================================

rm(list = ls())
library(dplyr)
library(tidyr)

setwd("C:/Users/jesse/Inter-American Development Bank Group/RG-T3538 OLAS - Datos OLAS/enaho_inescl")

data_final <- read.csv("results/datasets/olas_final_with_regional_20260309.csv")

# ============================================================
# 1. INDICATOR GROUPS
# ============================================================

group1_inds <- c("aguafred_ch","aguafpublico_ch","aguafembotellada_ch",
                 "aguafpozoprot_ch","aguaflluvia_ch","aguafcamion_ch",
                 "aguafotramej_ch","aguafsuperficial_ch",
                 "aguafotranm_ch","aguafdesconocido_ch")

group2_inds <- c("sanred_ch","sanseptic_ch","sanotramejorado_ch",
                 "sanotranm_ch","sanambiente_ch","sandesconocido_ch",
                 "sinsan_ch")

group3_inds <- c("aguafdesconocido_ch","aguafnomejorada_ch","aguafmejorada_ch")

group4_inds <- c("sandesconocido_ch","sanmejorado_ch","sannomejorado_ch","sinsan_ch")

group5_inds <- c("aguafdesconcon_ch","aguafnmcon_ch",
                 "aguafmejoradacon_ch","aguafconnulo_ch")

group6_inds <- c("aguafconnulo_ch","aguafredcon_ch","aguafpublicocon_ch",
                 "aguafembotcon_ch","aguafpozoprotcon_ch","aguaflluviacon_ch",
                 "aguafcamioncon_ch","aguafotramejcon_ch","aguafsupercon_ch",
                 "aguafotranmcon_ch","aguafdesconcon_ch")

nosan_inds  <- c("nosanvecino_ch","nosandesc_ch","nosanairelibre_ch")

group_lookup <- bind_rows(
  tibble(indicator = group1_inds, group_detallada_en = "Water sources",
         group_detallada_es = "Fuentes de agua"),
  tibble(indicator = group2_inds, group_detallada_en = "Sanitation installations",
         group_detallada_es = "Tipos de saneamiento"),
  tibble(indicator = group3_inds, group_alto_en = "Water access category",
         group_alto_es = "Estado de acceso al agua"),
  tibble(indicator = group4_inds, group_alto_en = "Sanitation access category",
         group_alto_es = "Estado de acceso al saneamiento"),
  tibble(indicator = group5_inds, group_alto_en = "Drinking water classification",
         group_alto_es = "Clasificaci\u00f3n del agua para beber"),
  tibble(indicator = group6_inds, group_detallada_en = "Drinking water sources",
         group_detallada_es = "Fuentes de agua para beber"),
  tibble(indicator = nosan_inds,  group_detallada_en = "Sanitation alternatives",
         group_detallada_es = "Desglose sin saneamiento")
) |>
  group_by(indicator) |>
  summarise(
    group_detallada_en = na.omit(group_detallada_en)[1],
    group_detallada_es = na.omit(group_detallada_es)[1],
    group_alto_en      = na.omit(group_alto_en)[1],
    group_alto_es      = na.omit(group_alto_es)[1],
    .groups = "drop"
  )

data_final <- data_final %>%
  left_join(group_lookup, by = "indicator") 

# ============================================================
# 2. GEOGRAPHIC NAMES (EN + ES)
# ============================================================

country_names <- tribble(
  ~agg_region, ~country_name_en,               ~country_name_es,
  "ARG",        "Argentina",                    "Argentina",
  "BHS",        "Bahamas",                      "Bahamas",
  "BLZ",        "Belize",                       "Belice",
  "BOL",        "Bolivia",                      "Bolivia",
  "BRA",        "Brazil",                       "Brasil",
  "BRB",        "Barbados",                     "Barbados",
  "CHL",        "Chile",                        "Chile",
  "COL",        "Colombia",                     "Colombia",
  "CRI",        "Costa Rica",                   "Costa Rica",
  "DOM",        "Dominican Republic",           "Rep\u00fablica Dominicana",
  "ECU",        "Ecuador",                      "Ecuador",
  "GTM",        "Guatemala",                    "Guatemala",
  "GUY",        "Guyana",                       "Guyana",
  "HND",        "Honduras",                     "Honduras",
  "HTI",        "Haiti",                        "Ha\u00edti",
  "JAM",        "Jamaica",                      "Jamaica",
  "MEX",        "Mexico",                       "M\u00e9xico",
  "NIC",        "Nicaragua",                    "Nicaragua",
  "PAN",        "Panama",                       "Panam\u00e1",
  "PER",        "Peru",                         "Per\u00fa",
  "PRY",        "Paraguay",                     "Paraguay",
  "SLV",        "El Salvador",                  "El Salvador",
  "SUR",        "Suriname",                     "Surinam",
  "TTO",        "Trinidad and Tobago",          "Trinidad y Tobago",
  "URY",        "Uruguay",                      "Uruguay",
  "VEN",        "Venezuela",                    "Venezuela"
)

subregion_names <- tribble(
  ~agg_region,                    ~country_name_en,                  ~country_name_es,
  "Andean",                       "Andean Region",                   "Regi\u00f3n Andina",
  "Southern Cone",                "Southern Cone",                   "Cono Sur",
  "Central America and Mexico",   "Central America and Mexico",      "Centroam\u00e9rica y M\u00e9xico",
  "Caribbean",                    "Caribbean",                       "Caribe",
  "LAC",                          "Latin America and the Caribbean", "Am\u00e9rica Latina y el Caribe"
)

geo_names <- bind_rows(country_names, subregion_names)

data_final <- data_final %>%
  left_join(geo_names, by = "agg_region")

# Subregion lookup for country rows
subregion_lookup <- tribble(
  ~agg_region, ~subregion_en,                   ~subregion_es,
  "BOL", "Andean Region",                        "Regi\u00f3n Andina",
  "COL", "Andean Region",                        "Regi\u00f3n Andina",
  "ECU", "Andean Region",                        "Regi\u00f3n Andina",
  "PER", "Andean Region",                        "Regi\u00f3n Andina",
  "VEN", "Andean Region",                        "Regi\u00f3n Andina",
  "ARG", "Southern Cone",                        "Cono Sur",
  "BRA", "Southern Cone",                        "Cono Sur",
  "CHL", "Southern Cone",                        "Cono Sur",
  "PRY", "Southern Cone",                        "Cono Sur",
  "URY", "Southern Cone",                        "Cono Sur",
  "CRI", "Central America and Mexico",           "Centroam\u00e9rica y M\u00e9xico",
  "GTM", "Central America and Mexico",           "Centroam\u00e9rica y M\u00e9xico",
  "HND", "Central America and Mexico",           "Centroam\u00e9rica y M\u00e9xico",
  "MEX", "Central America and Mexico",           "Centroam\u00e9rica y M\u00e9xico",
  "NIC", "Central America and Mexico",           "Centroam\u00e9rica y M\u00e9xico",
  "PAN", "Central America and Mexico",           "Centroam\u00e9rica y M\u00e9xico",
  "SLV", "Central America and Mexico",           "Centroam\u00e9rica y M\u00e9xico",
  "BHS", "Caribbean",                            "Caribe",
  "BLZ", "Caribbean",                            "Caribe",
  "BRB", "Caribbean",                            "Caribe",
  "DOM", "Caribbean",                            "Caribe",
  "GUY", "Caribbean",                            "Caribe",
  "HTI", "Caribbean",                            "Caribe",
  "JAM", "Caribbean",                            "Caribe",
  "SUR", "Caribbean",                            "Caribe",
  "TTO", "Caribbean",                            "Caribe"
)

data_final <- data_final %>%
  left_join(subregion_lookup, by = "agg_region") %>%
  mutate(
    # For regional rows, subregion = their own name or LAC
    subregion_en = case_when(
      agg_region == "LAC"  ~ "Latin America and the Caribbean",
      agg_region %in% c("Andean","Southern Cone",
                        "Central America and Mexico","Caribbean")
      ~ country_name_en,
      TRUE ~ subregion_en
    ),
    subregion_es = case_when(
      agg_region == "LAC"  ~ "Am\u00e9rica Latina y el Caribe",
      agg_region %in% c("Andean","Southern Cone",
                        "Central America and Mexico","Caribbean")
      ~ country_name_es,
      TRUE ~ subregion_es
    ),
    region_en = "Latin America and the Caribbean",
    region_es = "Am\u00e9rica Latina y el Caribe"
  )

# ============================================================
# 3. CLEAN DIMENSION LABELS (EN + ES)
# ============================================================

data_final <- data_final %>%
  mutate(
    # Area
    area_en = case_when(
      area == "urban" ~ "Urban",
      area == "rural" ~ "Rural",
      area == "Total" ~ "Total",
      TRUE            ~ area
    ),
    area_es = case_when(
      area == "urban" ~ "Urbano",
      area == "rural" ~ "Rural",
      area == "Total" ~ "Total",
      TRUE            ~ area
    ),

    # Quintile
    quintile_en = case_when(
      quintile == "quintile_1" ~ "Quintile 1",
      quintile == "quintile_2" ~ "Quintile 2",
      quintile == "quintile_3" ~ "Quintile 3",
      quintile == "quintile_4" ~ "Quintile 4",
      quintile == "quintile_5" ~ "Quintile 5",
      quintile == "Total"      ~ "Total",
      TRUE                     ~ quintile
    ),
    quintile_es = case_when(
      quintile == "quintile_1" ~ "Quintil 1",
      quintile == "quintile_2" ~ "Quintil 2",
      quintile == "quintile_3" ~ "Quintil 3",
      quintile == "quintile_4" ~ "Quintil 4",
      quintile == "quintile_5" ~ "Quintil 5",
      quintile == "Total"      ~ "Total",
      TRUE                     ~ quintile
    ),

    # Sex
    sex_en = case_when(
      sex == "man"   ~ "Male",
      sex == "woman" ~ "Female",
      sex == "Total" ~ "Total",
      TRUE           ~ sex
    ),
    sex_es = case_when(
      sex == "man"   ~ "Hombre",
      sex == "woman" ~ "Mujer",
      sex == "Total" ~ "Total",
      TRUE           ~ sex
    ),

    # Ethnicity
    ethnicity_en = case_when(
      ethnicity == "Indi"  ~ "Indigenous",
      ethnicity == "Afro"  ~ "Afro-descendant",
      ethnicity == "Other" ~ "Other",
      ethnicity == "Total" ~ "Total",
      TRUE                 ~ ethnicity
    ),
    ethnicity_es = case_when(
      ethnicity == "Indi"  ~ "Ind\u00edgena",
      ethnicity == "Afro"  ~ "Afrodescendiente",
      ethnicity == "Other" ~ "Otro",
      ethnicity == "Total" ~ "Total",
      TRUE                 ~ ethnicity
    )
  )

# ============================================================
# 4. QUALITY SCORE
#
#  Country observed:     score based on CV (se / value_final)
#    CV <= 0.05 \u2192 5 (excellent)
#    CV <= 0.10 \u2192 4 (good)
#    CV <= 0.20 \u2192 3 (acceptable)
#    CV <= 0.30 \u2192 2 (low precision)
#    CV >  0.30 \u2192 1 (unreliable)
#    No SE available \u2192 NA
#
#  Country interpolated: score based on gap (years from nearest observed)
#    gap == 1 \u2192 4
#    gap == 2 \u2192 3
#    gap == 3 \u2192 2
#    gap >= 4 \u2192 1
#
#  Regional: score based on pct_population_covered + n_countries
#    Both are scored 1-5 and averaged:
#    coverage:    >=90% \u2192 5, >=75% \u2192 4, >=50% \u2192 3, >=25% \u2192 2, <25% \u2192 1
#    n_countries: >=10  \u2192 5, >=7   \u2192 4, >=4   \u2192 3, >=2   \u2192 2,  <2  \u2192 1
# ============================================================

# --- 4a. Interpolation gap: years to nearest observed per indicator x combo ---
# Compute for country rows only
country_observed <- data_final %>%
  filter(
    !agg_region %in% c("LAC","Andean","Southern Cone",
                       "Central America and Mexico","Caribbean"),
    status_value == "observed",
    !is.na(value_final)
  ) %>%
  select(agg_region, area, quintile, ethnicity, sex, indicator, year) %>%
  rename(obs_year = year)

interp_gap <- data_final %>%
  filter(
    !agg_region %in% c("LAC","Andean","Southern Cone",
                       "Central America and Mexico","Caribbean"),
    status_value == "interpolated"
  ) %>%
  select(agg_region, area, quintile, ethnicity, sex, indicator, year) %>%
  left_join(country_observed,
            by = c("agg_region","area","quintile","ethnicity","sex","indicator"),
            relationship = "many-to-many") %>%
  mutate(dist = abs(year - obs_year)) %>%
  group_by(agg_region, area, quintile, ethnicity, sex, indicator, year) %>%
  summarise(interp_gap = min(dist, na.rm = TRUE), .groups = "drop")

# --- 4b. Compute quality score ---
data_final <- data_final %>%
  left_join(interp_gap,
            by = c("agg_region","area","quintile","ethnicity","sex","indicator","year")) %>%
  mutate(
    cv = ifelse(
      !is.na(se_original) & !is.na(value_final) & value_final > 0,
      se_original / value_final,
      NA_real_
    ),

    quality_score = case_when(

      # --- Regional rows ---
      #  Score based solely on pct_population_covered \u2014 this captures
      #  both breadth (n_countries) and size of contributing populations.
      agg_region %in% c("LAC","Andean","Southern Cone",
                        "Central America and Mexico","Caribbean") ~
        case_when(
          pct_population_covered >= 90 ~ 5,
          pct_population_covered >= 75 ~ 4,
          pct_population_covered >= 50 ~ 3,
          pct_population_covered >= 25 ~ 2,
          TRUE                         ~ 1
        ),

      # --- Country observed ---
      status_value == "observed" & !is.na(cv) ~ case_when(
        cv <= 0.05 ~ 5,
        cv <= 0.10 ~ 4,
        cv <= 0.20 ~ 3,
        cv <= 0.30 ~ 2,
        TRUE       ~ 1
      ),

      # --- Country observed, no SE ---
      status_value == "observed" & is.na(cv) ~ NA_real_,

      # --- Country interpolated ---
      status_value == "interpolated" & !is.na(interp_gap) ~ case_when(
        interp_gap <= 1 ~ 4,
        interp_gap <= 2 ~ 3,
        interp_gap <= 3 ~ 2,
        TRUE            ~ 1
      ),

      TRUE ~ NA_real_
    )
  ) %>%
  select(-cv, -interp_gap)

# ============================================================
# 5. SAVE
# ============================================================
write.csv(data_final,
          "results/datasets/olas_final_clean_20260309.csv",
          row.names = FALSE, na = "",fileEncoding = "UTF-8")

cat("\nDone. Rows:", format(nrow(data_final), big.mark = ","), "\n")
cat("Columns:", ncol(data_final), "\n")
cat("\nQuality score distribution:\n")
print(table(data_final$quality_score, useNA = "ifany"))
