# 2025 Update
rm(list=ls())
library(dplyr)
library(tidyr)
options(scipen = 999)
#### Set up ####
df<- read.csv("inputs/260225DataUpdate.csv")
DF<- read.csv("results/datasets/indicators_inescl_R_240808.csv")
unique(df$year)

library(dplyr)
library(plotly)



### Filter just the years and variables we are interested in 

df<- filter(df, year>2002,  #sex == "Total", disability == "Total", age == "Total", migration == "Total", 
            indicator %in% c("jefe_ci","aguatrat_ch",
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
                             "pob_total"
                             
            ))

#### Manage bad data ####
# ---- 1. Define rare indicators ---------------------------------------------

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
  
  df_out <- df %>%
    mutate(
      # ---- QUALITY FLAG ------------------------------------------------------
      cv_flag = case_when(
        indicator %in% rare_indicators ~ "RARE_INDICATOR",
        cv <= 0.10 ~ "GOOD",
        cv > 0.10 & cv <= cv_cutoff_normal ~ "LOW_PRECISION",
        cv > cv_cutoff_normal ~ "VERY_UNRELIABLE",
        TRUE ~ NA_character_
      ))#,
    #   keep_row = case_when(
    #     indicator %in% rare_indicators ~ TRUE,
    #     cv <= cv_cutoff_normal ~ TRUE,
    #     TRUE ~ FALSE
    #   )
    # ) %>%
    # filter(keep_row) %>%
    # select(-keep_row)

dimension_vars <- c(
  "area", "quintile", "sex", "education_level",
  "age", "ethnicity", "disability", "migration"
#  "management", "funding", "language"
)

    df_long <- df_out %>%
      pivot_longer(
        cols = all_of(dimension_vars),
        names_to = "dimension",
        values_to = "category"
      ) %>%
      filter(category != "Total")  # keep only "active" disaggregations
    
    summ_id <- df_long %>%
      count(indicator, cv_flag) %>%
      group_by(indicator) %>%
      mutate(share = n / sum(n)) %>%
      ungroup()
    
    summ_dim <- df_long %>%
      count(dimension, cv_flag) %>%
      group_by(dimension) %>%
      mutate(share = n / sum(n)) %>%
      ungroup()
    
    summ_id_dim <- df_long %>%
      count(indicator, dimension, cv_flag) %>%
      group_by(indicator, dimension) %>%
      mutate(share = n / sum(n)) %>%
      ungroup()
    
    library(scales)
    ggplot(summ_id, aes(x = indicator, y = share, fill = factor(cv_flag))) +
      geom_col() +
      scale_y_continuous(labels = percent_format(accuracy = 1)) +
      labs(x = NULL, y = "Share of rows", fill = "cv_flag",
           title = "Distribution of cv_flag by indicator") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplot(summ_dim, aes(x = dimension, y = share, fill = factor(cv_flag))) +
      geom_col() +
      scale_y_continuous(labels = percent_format(accuracy = 1)) +
      labs(x = NULL, y = "Share of rows", fill = "cv_flag",
           title = "Distribution of cv_flag by disaggregation dimension") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    heat_cat <- df_long %>%
      count(indicator, dimension, cv_flag) %>%
      group_by(indicator, dimension) %>%
      mutate(share = n / sum(n)) %>%
      ungroup()
    
    ggplot(filter(heat_cat,cv_flag!="RARE_INDICATOR"),
           aes(x = dimension, y = indicator, fill = share)) +
      geom_tile(color = "white") +
      scale_fill_gradient(
        low = "white",
        high = "red",
        labels = percent_format(accuracy = 1),
        limits = c(0, 1)
      ) +
      facet_wrap(~ cv_flag) +
      labs(
        x = NULL,
        y = NULL,
        fill = "Share",
        title = "Distribution of cv_flag by indicator × dimension"
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank()
      )
    
    heat_cat <- df_long %>%
      count(indicator, isoalpha3, cv_flag) %>%
      group_by(indicator, isoalpha3) %>%
      mutate(share = n / sum(n)) %>%
      ungroup()
    ggplot(filter(heat_cat,cv_flag!="RARE_INDICATOR"),
           aes(x = isoalpha3, y = indicator, fill = share)) +
      geom_tile(color = "white") +
      scale_fill_gradient(
        low = "orange",
        high = "purple",
        labels = percent_format(accuracy = 1),
        limits = c(0, 1)
      ) +
      facet_wrap(~ cv_flag) +
      labs(
        x = NULL,
        y = NULL,
        fill = "Share",
        title = "Distribution of cv_flag by indicator × dimension"
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank()
      )
    

#### CHECK FOR GENERATION ERRORS ####
#### NA Values ####

    nas<-sum(is.na(df$value))
    if(nas==0){print("No NA values")}

#### Duplicates ####
    breakdowns_included<-select(df, idgeo,indicator, source,isoalpha3,year, area, quintile, ethnicity, migration, disability, age, education_level, sex)
    duplicates<-sum(duplicated(breakdowns_included))
    if(duplicates==0){
      print("No duplicates")
    }else{
      print("Duplicates!!!")
    }
    t<-breakdowns_included[duplicated(breakdowns_included),]
    test<-filter(df, isoalpha3== "GTM", year == 2014, indicator == "aguared_ch",area=="Total",quintile=="Total",sex=="Total",education_level=="Total", age=="Total", ethnicity=="Total", disability=="Total", migration=="Total")
    #write.csv(test, "duplicate_breadowns_24112025.csv")
    test<-filter(df, indicator == "pob_total",area=="Total",quintile=="Total",sex=="Total",education_level=="Total", age=="Total", ethnicity=="Total", disability=="Total", migration=="Total")
    #write.csv(test, "duplicate_breadowns_24112025.csv")

#### Check for weird quintile values ####
    weird_quintiles<-filter(df, !(quintile %in% c("quintile_1","quintile_2","quintile_3","quintile_4","quintile_5","Total")))
    if(length(weird_quintiles$iddate)==0){print("Ok quintiles")
    }else{
      print("Bad quintile values")}


#### FUNCTION FOR DISAGREGATIONS ####
    
    
    df_recent<- filter(df, year %in% c(2020:2025))
    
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


 country_year<-table(df$isoalpha3, df$year)
 
 t<-filter(df, year %in% 2023 & area=="Total" & migration=="Total"& disability =="Total" & quintile =="Total"& ethnicity=="Total"& sex !="Total" & age == "Total"& quality_check ==1)


#### Compare previous years with new years ####

        # plot_indicator_changes(
        #     data,
        #     indicator_name,
        #     breakdown_vars = c("isoalpha3", "area"),
        #     countries = c("ARG","DOM","COL","ECU","URY","PER"),
        #     k = 2)

source("validate_updates/validation_functions.R") 

df_clean <- df%>%
  filter(is.na(cv) | cv <= .3)




plot_indicator_changes(
  data = df_clean,
  indicator_name = "aguared_ch",
  k = .6
)
test<-filter(df_recent, indicator == "aguared_ch", year %in% 2020:2025 ,area=="Total",quintile=="Total",sex=="Total",education_level=="Total", age=="Total", ethnicity=="Total", disability=="Total", migration=="Total")


plot_indicator_changes(
  data = df_clean,
  indicator_name = "aguared_ch",
  breakdown_vars = c("isoalpha3", "area"),
  k = 2
)
test<-filter(df,isoalpha3 == "TTO", indicator == "aguared_ch", year == 2015)


anoms <- calculate_anomalies(
  df,
  "aguared_ch",
  breakdown_vars = c("isoalpha3", "area"),
  k=1.96
)

plot_anomalies(anoms = anoms, breakdown_vars = c("isoalpha3", "area"))


#### Validation 5: Sums of variables that should sum to 100 ####
group1_inds <- c("aguafred_ch",
                 "aguafpublico_ch",
                 "aguafembotellada_ch",
                 "aguafpozoprot_ch",
                 "aguaflluvia_ch",
                 "aguafcamion_ch",
                 "aguafotramej_ch",
                 "aguafsuperficial_ch",
                 "aguafotranm_ch",
                 "aguafdesconocido_ch")

group2_inds <- c("sanred_ch",
                 "sanseptic_ch",
                 "sanotramejorado_ch",
                 "sanotranm_ch",
                 "sanambiente_ch",
                 "sandesconocido_ch",
                 "sinsan_ch")

group2.5_inds <- c("sanred_ch",
                 "sanseptic_ch",
                 "sanotramejorado_ch",
                 "sanotranm_ch",
                 "sanambiente_ch",
                 "sandesconocido_ch",
                 "nosanvecino_ch",
                 "nosandesc_ch",
                 "nosanairelibre_ch")


group3_inds <- c("aguafdesconocido_ch",
                 "aguafnomejorada_ch",
                 "aguafmejorada_ch")

group4_inds <- c("sandesconocido_ch",
                 "sanmejorado_ch",
                 "sannomejorado_ch", 
                 "sinsan_ch")


group5_inds<-c("aguafdesconcon_ch",
               "aguafnmcon_ch",
               "aguafmejoradacon_ch",
               "aguafconnulo_ch")

g1<-df%>%
  dplyr::filter(indicator %in% group1_inds, area=="Total" &migration=="Total"&disability =="Total" & quintile =="Total"& ethnicity=="Total" & sex=="Total"& age=="Total")%>%
  dplyr::group_by(isoalpha3, year)%>%
  dplyr::summarize(sum_indicators= sum(value, na.rm=T))
View(pivot_wider(g1, values_from = sum_indicators, names_from = year))

g2<-df%>%
  dplyr::filter(indicator %in% group2_inds, area=="Total" &migration=="Total"&disability =="Total" & quintile =="Total"& ethnicity=="Total" & sex=="Total"& age=="Total")%>%
  group_by(isoalpha3, year)%>%
  dplyr::summarize(sum_indicators= sum(value, na.rm=T))
View(pivot_wider(g2, values_from = sum_indicators, names_from = year))

g2.54<-df%>%
  dplyr::filter(indicator %in% group2.5_inds, area=="Total" &migration=="Total"&disability =="Total" & quintile =="Total"& ethnicity=="Total" & sex=="Total"& age=="Total")%>%
  group_by(isoalpha3, year)%>%
  dplyr::summarize(sum_indicators= sum(value, na.rm=T))
View(pivot_wider(g2.54, values_from = sum_indicators, names_from = year))




g3<-df%>%
  dplyr::filter(indicator %in% group3_inds, area=="Total" &migration=="Total"&disability =="Total" & quintile =="Total"& ethnicity=="Total" & sex=="Total"& age=="Total")%>%
  group_by(isoalpha3, year)%>%
  dplyr::summarize(sum_indicators= sum(value, na.rm=T))
View(pivot_wider(g3, values_from = sum_indicators, names_from = year))


g4<-df%>%
  dplyr::filter(indicator %in% group4_inds, area=="Total" &migration=="Total"&disability =="Total" & quintile =="Total"& ethnicity=="Total" & sex=="Total"& age=="Total")%>%
  group_by(isoalpha3, year)%>%
  dplyr::summarize(sum_indicators= sum(value, na.rm=T))
View(pivot_wider(g4, values_from = sum_indicators, names_from = year))

g5<-df%>%
  dplyr::filter(indicator %in% group5_inds, area=="Total" &migration=="Total"&disability =="Total" & quintile =="Total"& ethnicity=="Total" & sex=="Total"& age=="Total")%>%
  group_by(isoalpha3, year)%>%
  dplyr::summarize(sum_indicators= sum(value, na.rm=T))
View(pivot_wider(g5, values_from = sum_indicators, names_from = year))
#### Graphics #####


ggplot(dplyr::filter(df, indicator == "aguafred_ch" & area=="Total" & migration=="Total"& disability =="Total" & quintile =="Total"& ethnicity=="Total"& sex =="Total" & age == "Total"& quality_check ==1), aes(x = year, y =value))+
  geom_line()+
  geom_line(data =filter(df, indicator == "aguafred_ch" & area=="Total" & migration=="Total"& disability =="Total" & quintile =="quintile_1"& ethnicity=="Total"& sex =="Total" & age == "Total"& quality_check ==1), aes(x = year, y =value))+
  geom_line(data =filter(df, indicator == "aguafred_ch" & area=="Total" & migration=="Total"& disability =="Total" & quintile =="quintile_5"& ethnicity=="Total"& sex =="Total" & age == "Total"& quality_check ==1), aes(x = year, y =value))+
  geom_line(data =filter(df, indicator == "aguafred_ch" & area=="rural" & migration=="Total"& disability =="Total" & quintile =="Total"& ethnicity=="Total"& sex =="Total" & age == "Total"& quality_check ==1), aes(x = year, y =value))+
  geom_line(data =filter(df, indicator == "aguafred_ch" & area=="urban" & migration=="Total"& disability =="Total" & quintile =="Total"& ethnicity=="Total"& sex =="Total" & age == "Total"& quality_check ==1), aes(x = year, y =value))+
  ylim(0,1)+
  facet_wrap(~isoalpha3)

ggplot(filter(data, indicator == "aguared_ch" & area=="Total" & migration=="Total"& disability =="Total" & quintile =="Total"& ethnicity=="Total"& sex =="Total" & age == "Total"), aes(x = year, y =value))+
  geom_line()+
  geom_line(data =filter(df, indicator == "aguared_ch" & area=="Total" & migration=="Total"& disability =="Total" & quintile =="quintile_1"& ethnicity=="Total"& sex =="Total" & age == "Total"& quality_check ==1), aes(x = year, y =value))+
  geom_line(data =filter(df, indicator == "aguared_ch" & area=="Total" & migration=="Total"& disability =="Total" & quintile =="quintile_5"& ethnicity=="Total"& sex =="Total" & age == "Total"& quality_check ==1), aes(x = year, y =value))+
  geom_line(data =filter(df, indicator == "aguared_ch" & area=="rural" & migration=="Total"& disability =="Total" & quintile =="Total"& ethnicity=="Total"& sex =="Total" & age == "Total"& quality_check ==1), aes(x = year, y =value))+
  geom_line(data =filter(df, indicator == "aguared_ch" & area=="urban" & migration=="Total"& disability =="Total" & quintile =="Total"& ethnicity=="Total"& sex =="Total" & age == "Total"& quality_check ==1), aes(x = year, y =value))+
  ylim(0,1)+
  facet_wrap(~isoalpha3)


ggplot(filter(df, indicator == "aguared_ch" & area=="Total" & migration=="Total"& disability =="Total" & quintile =="Total"& ethnicity=="Total"& sex =="Total" & age == "Total"), aes(x = year, y =value))+
  geom_line()+
  facet_wrap(~isoalpha3)+
  ylim(0,1)+
  xlim(2003,2024)



##### sinsan tests ###

source("validate_updates/combine_csvs_function.R")

df <- combine_csv_folder(
  folder_path = "inputs/update2025/260211",
  write_output = FALSE
)

# set indicator names --------------------------------------------
indicator_x <- "nosanvecino_ch"
indicator_y <- "nosandesc_ch"
indicator_z <- "nosanairelibre_ch"
indicator_c <- "sinsan_ch"

# compute ratio (x + y + z) / c ----------------------------------

ratio_table <- df %>%
  filter(year>2002 & indicator %in% c(indicator_x, indicator_y, indicator_z, indicator_c) &  area=="Total" &migration=="Total"&disability =="Total" & quintile =="Total"& ethnicity=="Total" & sex=="Total"& age=="Total") %>%
  select(isoalpha3, year, indicator, value) %>%
  mutate(value = as.numeric(value)) %>%
  pivot_wider(
    names_from = indicator,
    values_from = value
  ) %>%
  mutate(
    sum_xyz = rowSums(
      dplyr::across(c(nosanvecino_ch, nosandesc_ch, nosanairelibre_ch)),
      na.rm = TRUE
    ),
    ratio_xyz_to_c = sum_xyz / !!sym(indicator_c)
  ) %>%
  select(isoalpha3, year, ratio_xyz_to_c) %>%
  arrange(isoalpha3, year)%>%
  pivot_wider(names_from = year, values_from = ratio_xyz_to_c)

