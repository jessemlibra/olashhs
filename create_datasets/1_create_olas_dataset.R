rm(list=ls())
print("Processing OLAS SCL data") 
options(scipen=999)
library(tidyr)
library(plyr)
library(dplyr)
library(ggplot2)

DF<-read.csv("inputs/inescl_05032026.csv")
#DF<- read.csv("inputs/update2025/indicadores_encuestas_hogares_accumulatedv4.csv")

indicators<-c("aguatrat_ch",
              "aguafconnulo_ch",
              "aguafredcon_ch",
              "aguafpublicocon_ch",
              "aguafembotcon_ch",
              "aguafpozoprotcon_ch",
              "aguaflluviacon_ch",
              "aguafcamioncon_ch",
              "aguafotramejcon_ch",
              "aguafsupercon_ch",
              "aguafotranmcon_ch",
              "aguafdesconcon_ch",
              "aguafnmcon_ch",
              "aguafmejoradacon_ch",
              "jmpconaguasegura_ch",
              "jmpaguasegura_ch",
              "aguared_ch",
              "aguafred_ch",
              "aguafpublico_ch",
              "aguafembotellada_ch",
              "aguafpozoprot_ch",
              "aguaflluvia_ch",
              "aguafcamion_ch",
              "aguafotramej_ch",
              "aguafsuperficial_ch",
              "aguafotranm_ch",
              "aguafdesconocido_ch",
              "aguafnomejorada_ch",
              "aguafmejorada_ch",
              "aguadispnulo_ch",
              "aguadispcontinuo_ch",
              "aguadisp_ch",
              "aguamide_ch",
              "sinsan_ch",
              "nosanvecino_ch",
              "nosanairelibre_ch",
              "nosandesc_ch",
              "sanred_ch",
              "sanseptic_ch",
              "sanotramejorado_ch",
              "sanotranm_ch",
              "sanambiente_ch",
              "sandesconocido_ch",
              "sanmejorado_ch",
              "sannomejorado_ch",
              "sanexclusivo_ch",
              "sanexclusivonulo_ch",
              "ingreso_mens_prom_ppp",
              "urbano_ci",
              "rural_ci",
              "pob_total")


missing_inds <- setdiff(indicators, unique(DF$indicator))
present_inds <- intersect(indicators, unique(DF$indicator))


# Filter:
DF<-DF%>%
  dplyr::filter(indicator %in% indicators & year %in% 2003:2025)


#### Manage quality #### 

rare_indicators <- c("aguafdesconocido_ch","aguafpublico_ch",
                     "nosanairelibre_ch", "nosandesc_ch", "nosanvecino_ch",       
                     "sandesconocido_ch", "sannomejorado_ch", "sanotramejorado_ch",
                     "sinsan_ch","sanambiente_ch" , "aguafcamion_ch", "aguafcamioncon_ch" ,    "aguafdesconcon_ch",
                     "aguafnmcon_ch","aguafnomejorada_ch", "aguafpozoprot_ch" , "aguafpozoprotcon_ch",   "aguafpublicocon_ch",
                     "aguafsupercon_ch","aguafsuperficial_ch"  ,"aguafembotcon_ch" , "aguafembotellada_ch","aguaflluvia_ch" ,
                     "aguaflluviacon_ch","aguafotramej_ch", "aguafotramejcon_ch", "aguafotranm_ch","aguafotranmcon_ch","sanotranm_ch"
)

# ---- 2. CV cutoff for non-rare indicators ---------------------------------
cv_cutoff_normal <- 0.30  


# ---- 3. Apply combined logic ----------------------------------------------

df_out <- DF %>%
  mutate(
    # ---- QUALITY FLAG ------------------------------------------------------
    cv_flag = case_when(
      indicator %in% rare_indicators ~ "RARE_INDICATOR",
      cv <= 0.30 ~ "GOOD",
      cv > 0.30 & cv <= cv_cutoff_normal ~ "LOW_PRECISION",
      cv > cv_cutoff_normal ~ "VERY_UNRELIABLE",
      TRUE ~ NA_character_
    ),
    keep_row = case_when(
      indicator %in% rare_indicators ~ TRUE,
      cv <= cv_cutoff_normal ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  filter(keep_row) %>%
  select(-keep_row)


##### NA Values

nas<-sum(is.na(DF$value))
  if(nas==0){print("No NA values")}

# Check for weird quintile values
weird_quintiles<-filter(DF, !(quintile %in% c("quintile_1","quintile_2","quintile_3","quintile_4","quintile_5","Total")))
if(length(weird_quintiles$iddate)==0){print("Ok quintiles")
  }else{
    print("Bad quintile values")}

#### Disaggregations 

df_recent<- filter(DF, year %in% c(2020:2025))

library(dplyr)
library(purrr)
library(tibble)

# Variables used in disaggregations

dims <- c("area", "quintile", "sex", "education_level",
          "age", "ethnicity", "disability", "migration")


# Helper: build a pattern (NA = wildcard)

make_pattern <- function(free_vars) {
  vals <- setNames(rep("Total", length(dims)), dims)
  vals[free_vars] <- NA  # NA = wildcard (any value allowed)
  as_tibble_row(vals)
}

# REQUIRED PATTERNS (as you specified)
required_patterns <- list(
  # LEVEL 0
  make_pattern(character(0)),
  
  # LEVEL 1 (single-variable disaggregation)
  make_pattern("area"),
  make_pattern("quintile"),
  make_pattern("ethnicity"),
  make_pattern("sex"),
  make_pattern("age"),
  make_pattern("disability"),
  make_pattern("migration"),
  
  # LEVEL 2 (area + one other)
  make_pattern(c("area", "quintile")),
  make_pattern(c("area", "sex")),
  make_pattern(c("area", "ethnicity")),
  make_pattern(c("area", "age")),
  make_pattern(c("area", "disability")),
  make_pattern(c("area", "migration")),
  
  # LEVEL 3 (quintile + one other)
  make_pattern(c("quintile", "sex")),
  make_pattern(c("quintile", "ethnicity")),
  make_pattern(c("quintile", "age")),
  make_pattern(c("quintile", "disability")),
  make_pattern(c("quintile", "migration")),
  
  # LEVEL 4 (area + quintile + one other)
  make_pattern(c("area", "quintile", "sex")),
  make_pattern(c("area", "quintile", "ethnicity")),
  make_pattern(c("area", "quintile", "age")),
  make_pattern(c("area", "quintile", "disability")),
  make_pattern(c("area", "quintile", "migration"))
)

pattern_names <- paste0("Pattern_", seq_along(required_patterns))

# Pattern testing function (ROW-WISE comparison)

pattern_exists <- function(df, pattern, dims) {
  if (nrow(df) == 0) return(FALSE)
  
  df2 <- df %>%
    mutate(across(all_of(dims), ~ trimws(as.character(.))))
  
  is_total <- function(x) tolower(x) == "total"
  
  ok <- rep(TRUE, nrow(df2))
  
  for (v in dims) {
    pat_val <- pattern[[v]][[1]]
    pat_val <- trimws(as.character(pat_val))
    
    if (is.na(pat_val)) {
      # Must be disaggregated: non-missing, not Total
      ok <- ok & !is.na(df2[[v]]) & !is_total(df2[[v]])
    } else {
      ok <- ok & (tolower(df2[[v]]) == tolower(pat_val))
    }
  }
  
  any(ok)
}

# Evaluate all patterns (THIS LINE IS NOW FIXED)

results <- map_lgl(required_patterns,
                   ~ pattern_exists(df_recent, .x, dims))

names(results) <- pattern_names
# ---- Inspect missing pattern "details" ----

# Turn required patterns into a single tibble
patterns_tbl <- bind_rows(required_patterns) %>%
  mutate(
    pattern_name = pattern_names,
    exists = results
  )

# 1) Full details of missing patterns (what each dim is required to be)
missing_patterns_tbl <- patterns_tbl %>%
  filter(!exists) %>%
  select(pattern_name, all_of(dims))

print(missing_patterns_tbl, n = Inf)

# 2) Friendly summary: which dimensions are supposed to be disaggregated in each missing pattern
missing_patterns_summary <- patterns_tbl %>%
  filter(!exists) %>%
  dplyr::rowwise() %>%
  dplyr::mutate(
    disaggregate = paste(dims[is.na(dplyr::c_across(all_of(dims)))], collapse = ", "),
    fixed_totals = paste(dims[!is.na(dplyr::c_across(all_of(dims)))], collapse = ", ")
  ) %>%
  ungroup() %>%
  select(pattern_name, disaggregate, fixed_totals)

print(missing_patterns_summary, n = Inf)

# Print summary

cat("==== Disaggregation Coverage Check ====\n")
print(results)

if (all(results)) {
  message("\nALL required disaggregations exist ✔")
} else {
  message("\nMissing disaggregations ❌:")
  print(pattern_names[!results])
}



## Data prep for MyData Upload


#### Add fields for data visualizations ####
        # Country Names
        iso <- tribble(~country, ~iso3, ~pais,
                       "Mexico"	,"MEX", "México",
                       "Guatemala"	,"GTM","Guatemala", 
                       "El Salvador"	,"SLV","El Salvador",
                       "Honduras"	,"HND","Honduras"	,
                       "Nicaragua"	,"NIC","Nicaragua",
                       "Costa Rica"	,"CRI","Costa Rica",
                       "Panama"	,"PAN","Panamá",
                       "Colombia"	,"COL","Colombia",
                       "Ecuador"	,"ECU","Ecuador",
                       "Bolivia"	,"BOL","Bolivia",
                       "Peru"	,"PER","Perú",
                       "Paraguay"	,"PRY","Paraguay",
                       "Chile"	,"CHL","Chile",
                       "Uruguay"	,"URY","Uruguay",
                       "Brazil"	,"BRA","Brasil",	
                       "Venezuela"	,"VEN","Venezuela",
                       "Argentina"	,"ARG","Argentina",
                       "Dominican Republic"	,"DOM","República Dominicana",
                       "Haiti"	,"HTI", "Haití",
                       "Jamaica"	,"JAM", "Jamaica",
                       "Guyana"	,"GUY", "Guyana",
                       "Trinidad and Tobago"	,"TTO", "Trinidad y Tobago",
                       "Belize"	,"BLZ", "Belice",
                       "Suriname"	,"SUR", "Surinam",
                       "Bahamas"	,"BHS", "Bahamas",
                       "Barbados"	,"BRB", "Barbados") 
        
        data <- DF %>% 
          left_join(iso, by= c("isoalpha3" ="iso3"))
## Translate Dimensions
          data$area_es <- ifelse(data$area == "urban", "Urbano", 
                                 ifelse(data$area == "rural", "Rural",data$area))
          data$quintil_es <- ifelse(data$quintile == "quintile_1", "Quintil 1", 
                                    ifelse(data$quintile == "quintile_2", "Quintil 2",
                                           ifelse(data$quintile == "quintile_3", "Quintil 3",
                                                  ifelse(data$quintile == "quintile_4", "Quintil 4",
                                                         ifelse(data$quintile == "quintile_5", "Quintil 5",data$quintile)))))
          
          data$sex_es <- ifelse(data$sex =="man", "hombres",
                                ifelse(data$sex == "woman", "mujeres", 
                                       ifelse(data$sex == "Total", data$sex, NA)))
          
          data$etnicidad_es <-data$ethnicity 
          data$ethnicity<-ifelse(data$etnicidad_es == "Otro", "Other",data$etnicidad_es)
          
          data$migracion_es <- ifelse(data$migration == "migrant", "Migrante",
                                      ifelse(data$migration == "non_migrant", "Non-migrante", data$migration))
          data$discapacidad_es<- ifelse(data$disability == "person_with_disability", "Persona con discapacidad",
                                        ifelse(data$disability == "person_with_no_disability", "Persona sin discapacidad", data$disability))
          

# Argentina population data since their survey is not national. 
          # Updated data from the 2022 census indicates:
          arg_pop <-46044703
          arg_urpop <- .93*arg_pop
          arg_rurpop <-.07*arg_pop
          arg_urratio <- .93
          arg_rurratio<-.07

          data$value<-ifelse(data$year %in% c(2022:2025) & data$indicator == "pob_total" & data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", 1, data$value)
          data$level <-ifelse(data$year %in% c(2022:2025) & data$indicator == "pob_total" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", arg_pop , data$level)
          data$source <-ifelse(data$year %in% c(2022:2025) & data$indicator == "pob_total" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", "ARG-Census2022", data$source)
          
          data$value<-ifelse(data$year %in% c(2022:2025) & data$indicator == "urbano_ci" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", arg_urratio , data$value)
          data$level <-ifelse(data$year %in% c(2022:2025) & data$indicator == "urbano_ci" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", arg_urpop , data$level)
          data$source <-ifelse(data$year %in% c(2022:2025) & data$indicator == "urbano_ci" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", "ARG-Census2022", data$source)
          
          data$value<-ifelse(data$year %in% c(2022:2025) & data$indicator == "rural_ci" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", arg_rurratio , data$value)
          data$level <-ifelse(data$year %in% c(2022:2025) & data$indicator == "rural_ci" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", arg_rurpop , data$level)
          data$source <-ifelse(data$year %in% c(2022:2025) & data$indicator == "rural_ci" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", "ARG-Census2022", data$source)
          
          
        indicators<-unique(data$indicator)
        test<-filter(data, value>1)
        
# Change to percents

# Drop unnecessary columns
      cols_to_drop <- c(
        "X","dt","language","management", "funding", "scldata3_highlight_profile",
        "scldata3_highlight_census","indicadoresAbleToBeMoreThanOne",
        "totals_dummy","dummy_GDI","education_level", "month","admin1_ipums"
      )
      data<- data%>%filter(source != "GTM-ENCOVI")    
      cols_to_drop %in% names(data)
      df <- data %>%
        dplyr::select(-dplyr::any_of(cols_to_drop))
  
   
          
  breakdowns_included<-select(df, idgeo,indicator, isoalpha3,year, area, quintile, ethnicity, migration, disability, age, sex)
  duplicates<-sum(duplicated(breakdowns_included))
    if(duplicates==0){
      print("No duplicates")
      write.csv(df, "results/datasets/indicators_inescl_R_260225.csv", row.names = F, na="")
    }else{  
      print("Duplicates!!!")
      t<-breakdowns_included[duplicated(breakdowns_included),]
    }
  
  
  
### END ###  

  
chart <- df%>% filter(year %in% c(2003:2025))%>%
    select( year, isoalpha3, source, indicator)%>%
    group_by(year, isoalpha3,source)%>%
    dplyr::summarise(n=n())%>%
    arrange(isoalpha3)%>%
    pivot_wider(names_from = year, values_from = n)
  
  write.csv(chart, "hhs_source_coverage.csv")
  