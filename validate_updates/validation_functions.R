### This function allows us to view indicator changes from the most recent year 
### being validated

# Inputs: 
  # data: dataset
  # indicator: indicator name
  # breakdown_vars: needs isoalpha3, can also include area, quintile, ethnicity, sex, age, disability, migration
  # k is number of SEs (set to 1.96 for 95% CI)

    plot_indicator_changes <- function(
    data,
    indicator_name,
    breakdown_vars = c("isoalpha3", "area"),
    countries = c("ARG", "BHS", "BLZ", "BOL", "BRA", "BRB", "CHL", "COL",
                  "CRI", "DOM", "ECU", "GTM", "GUY", "HND", "HTI", "JAM",
                  "MEX", "NIC", "PAN", "PER", "PRY", "SLV", "SUR","TTO", "URY", "VEN"),
    k = 1.96
    ) {
      library(dplyr)
      library(tidyr)
      library(ggplot2)
      library(rlang)
      
      #----------------------------------------------------------
      # 0. Default demographic filters
      #----------------------------------------------------------
      default_filters <- list(
        area              = "Total",
        sex              = "Total",
        ethnicity        = "Total",
        quintile         = "Total",
        education_level  = "Total",
        disability       = "Total",
        migration        = "Total",
        age              = "Total"
      )
      
      # Remove filters for variables that appear in breakdown_vars
      filters_to_apply <- default_filters[setdiff(names(default_filters), breakdown_vars)]
      
      #----------------------------------------------------------
      # 1. CLEAN & FILTER DATA
      #----------------------------------------------------------
      df_clean <- data %>%
        mutate(
          year      = as.numeric(year),
          value_pct = value * 100,
          se_pct    = se * 100
        ) %>%
        filter(
          indicator == indicator_name,
          isoalpha3 %in% countries,
          quality_check == 1
        )
      
      # Apply remaining filters dynamically
      if (length(filters_to_apply) > 0) {
        df_clean <- df_clean %>%
          filter(
            !!!lapply(names(filters_to_apply), function(v) {
              expr(!!sym(v) == !!filters_to_apply[[v]])
            })
          )
      }
      
      #----------------------------------------------------------
      # 2. ENSURE BREAKDOWN VARS EXIST AND REMOVE CONSTANT ONES
      #----------------------------------------------------------
      breakdown_vars <- breakdown_vars[breakdown_vars %in% names(df_clean)]
      
      # keep only variables that actually vary
      breakdown_vars <- breakdown_vars[
        vapply(df_clean[breakdown_vars], function(x) length(unique(x)) > 1, logical(1))
      ]
      
      if (length(breakdown_vars) == 0) {
        stop("No varying breakdown variables remain after filtering.")
      }
      
      #----------------------------------------------------------
      # 3. GET EXACTLY TWO YEARS PER GROUP
      #----------------------------------------------------------
      summary_df <- df_clean %>%
        group_by(across(all_of(breakdown_vars))) %>%
        distinct(across(c(all_of(breakdown_vars), year)), .keep_all = TRUE) %>%
        arrange(year) %>%
        filter(n_distinct(year) >= 2) %>%
        slice_tail(n = 2) %>%
        dplyr::mutate(which = c("prev","latest")) %>%
        ungroup()%>%
        pivot_wider(
          names_from = which,
          values_from = c(year, value_pct, se_pct),
          names_glue = "{which}_{.value}"
        ) %>%
        dplyr::mutate(
          prev_lower_bound = prev_value_pct   - k * prev_se_pct,
          prev_upper_bound = prev_value_pct   + k * prev_se_pct,
          new_lower_bound  = latest_value_pct - k * latest_se_pct,
          new_upper_bound  = latest_value_pct + k * latest_se_pct,
          label = do.call(paste, c(across(all_of(breakdown_vars)), list(sep = " | ")))
        )
      
      #----------------------------------------------------------
      # 4. PREP RANGES FOR PLOTTING
      #----------------------------------------------------------
      plot_ranges <- summary_df %>%
        select(label,
               prev_lower_bound, prev_upper_bound,
               new_lower_bound, new_upper_bound,
               prev_value_pct, latest_value_pct) %>%
        pivot_longer(
          cols = starts_with(c("prev", "new")),
          names_to = c("which", ".value"),
          names_pattern = "(prev|new)_(.*)"
        ) %>%
        dplyr::mutate(which = ifelse(which == "prev", "Previous Year", "New Year"))
      
      #----------------------------------------------------------
      # 5. FINAL PLOT
      #----------------------------------------------------------
      ggplot() +
        geom_segment(
          data = plot_ranges,
          aes(
            x = lower_bound, xend = upper_bound,
            y = label,        yend = label,
            color = which
          ),
          size = 3,
          alpha = 0.3
        ) +
        geom_point(
          data = summary_df,
          aes(x = prev_value_pct, y = label, color = "Previous Year"),
          size = 3
        ) +
        geom_point(
          data = summary_df,
          aes(x = latest_value_pct, y = label, color = "New Year"),
          size = 3
        ) +
        scale_y_discrete() +
        scale_color_manual(values = c(
          "Previous Year" = "#1f78b4",
          "New Year"      = "#e31a1c"
        )) +
        labs(
          title = paste0(indicator_name, " — Previous vs Latest Year with SE Ranges"),
          subtitle = "Blue = previous year | Red = latest year",
          x = "Value (%)",
          y = "",
          color = ""
        ) +
        theme_minimal(base_size = 12) +
        theme(
          panel.grid.major.y = element_blank(),
          legend.position = "bottom"
        )
    }
    
    
### This function finds registries where the current se ranges do not overlap 
### with the previous year se ranges.    

    
    calculate_anomalies <- function(data,
                                    indicator_name,
                                    breakdown_vars = c("isoalpha3", "area"),
                                    countries = c("ARG", "BHS", "BLZ", "BOL", "BRA", "BRB", "CHL", "COL",
                                                  "CRI", "DOM", "ECU", "GTM", "GUY", "HND", "HTI", "JAM",
                                                  "MEX", "NIC", "PAN", "PER", "PRY", "SLV", "SUR","TTO", "URY", "VEN"),
                                    k = 1) {
      
      library(dplyr)
      library(rlang)
      library(tibble)
      
      #----------------------------------------------------------
      # 0. Default demographic filters (same as plot_indicator_changes)
      #----------------------------------------------------------
      default_filters <- list(
        area             = "Total",
        sex              = "Total",
        ethnicity        = "Total",
        quintile         = "Total",
        education_level  = "Total",
        disability       = "Total",
        migration        = "Total",
        age              = "Total"
      )
      
      # Remove filters for vars included in breakdown_vars  
      filters_to_apply <- default_filters[setdiff(names(default_filters), breakdown_vars)]
      
      #----------------------------------------------------------
      # 1. CLEAN & FILTER DATA (before demographics)
      #----------------------------------------------------------
      df_clean <- data %>%
        mutate(
          year      = as.numeric(year),
          value_pct = value * 100,
          se_pct    = se * 100
        ) %>%
        filter(
          indicator == indicator_name,
          isoalpha3 %in% countries,
          quality_check == 1
        )
      
      #----------------------------------------------------------
      # Apply demographic filters dynamically
      #----------------------------------------------------------
      if (length(filters_to_apply) > 0) {
        df_clean <- df_clean %>%
          filter(
            !!!lapply(names(filters_to_apply), function(v) {
              expr(!!sym(v) == !!filters_to_apply[[v]])
            })
          )
      }
      
      #----------------------------------------------------------
      # 2. GROUP VARS (same logic as plot function)
      #----------------------------------------------------------
      group_vars <- c(
        "isoalpha3",
        "indicator",
        breakdown_vars,
        "quintile",
        "ethnicity",
        "sex",
        "education_level",
        "disability",
        "migration",
        "age",
        "source",
        "admin1_ipums"
      ) %>% unique()
      
      #----------------------------------------------------------
      # 3. INTERNAL anomaly detection
      #----------------------------------------------------------
      detect_changes <- function(df, k) {
        
        if (nrow(df) < 2) return(tibble())
        
        df <- df %>% arrange(year)
        
        latest   <- df %>% slice(n())
        previous <- df %>% slice(n() - 1)
        
        required <- c(
          previous$value_pct, previous$se_pct,
          latest$value_pct, latest$se_pct
        )
        if (any(is.na(required))) return(tibble())
        
        # bounds
        pl <- previous$value_pct - k*previous$se_pct
        pu <- previous$value_pct + k*previous$se_pct
        nl <- latest$value_pct - k*latest$se_pct
        nu <- latest$value_pct + k*latest$se_pct
        
        if (any(is.na(c(pl, pu, nl, nu)))) return(tibble())
        
        is_outside <- isTRUE(pu < nl) || isTRUE(nu < pl)
        
        if (!is_outside) return(tibble())
        
        tibble(
          isoalpha3         = latest$isoalpha3,
          indicator         = latest$indicator,
          area              = latest$area,
          quintile          = latest$quintile,
          ethnicity         = latest$ethnicity,
          sex               = latest$sex,
          education_level   = latest$education_level,
          disability        = latest$disability,
          migration         = latest$migration,
          age               = latest$age,
          source            = latest$source,
          admin1_ipums      = latest$admin1_ipums,
          k_se_used         = k,
          prev_year         = previous$year,
          prev_value_pct    = previous$value_pct,
          prev_se_pct       = previous$se_pct,
          prev_lower_bound  = pl,
          prev_upper_bound  = pu,
          new_lower_bound   = nl,
          new_upper_bound   = nu,
          latest_year       = latest$year,
          latest_value_pct  = latest$value_pct
        )
      }
      
      #----------------------------------------------------------
      # 4. APPLY anomaly detection grouped by breakdown levels
      #----------------------------------------------------------
      anomalies <- df_clean %>%
        group_by(across(all_of(group_vars))) %>%
        group_modify(~ detect_changes(.x, k)) %>%
        ungroup()
      
      return(anomalies)
    }
    
    
### Plotting anomalies    
    
    
    plot_anomalies <- function(anoms, breakdown_vars =
                                 c("isoalpha3", "indicator", "area", "quintile")) {
      
      library(dplyr)
      library(tidyr)
      library(ggplot2)
      library(rlang)
      
      #----------------------------------------------------------
      # 1. Build label dynamically based on breakdown_vars
      #----------------------------------------------------------
      # Use paste() over selected breakdown columns
      anom_labeled <- anoms %>%
        mutate(
          label = do.call(
            paste,
            c(across(all_of(breakdown_vars)), sep = " | ")
          )
        )
      
      #----------------------------------------------------------
      # 2. Build long-format dataset for SE ranges
      #----------------------------------------------------------
      anom_long <- anom_labeled %>%
        select(
          label,
          prev_lower_bound, prev_upper_bound,
          new_lower_bound,  new_upper_bound,
          prev_value_pct, latest_value_pct
        ) %>%
        pivot_longer(
          cols = c(prev_lower_bound, prev_upper_bound,
                   new_lower_bound, new_upper_bound),
          names_to   = c("which", ".value"),
          names_pattern = "(prev|new)_(.*)"
        ) %>%
        mutate(which = ifelse(which == "prev", "Previous Year", "New Year"))
      
      # Label order
      anom_long$label <- factor(anom_long$label, levels = unique(anom_long$label))
      
      #----------------------------------------------------------
      # 3. PLOT
      #----------------------------------------------------------
      ggplot(anom_long, aes(y = label)) +
        
        # SE ranges
        geom_segment(
          aes(x = lower_bound, xend = upper_bound,
              yend = label, color = which),
          size = 3, alpha = 0.3
        ) +
        
        # Previous year point
        geom_point(
          data = anom_labeled,
          aes(x = prev_value_pct, y = label, color = "Previous Year"),
          size = 2
        ) +
        
        # New year point
        geom_point(
          data = anom_labeled,
          aes(x = latest_value_pct, y = label, color = "New Year"),
          size = 2
        ) +
        
        scale_color_manual(values = c(
          "Previous Year" = "#1f78b4",
          "New Year"      = "#e31a1c"
        )) +
        
        labs(
          title    = "Anomaly Range Comparison (Previous vs New Year)",
          subtitle = "Blue = Previous year range; Red = New year range",
          x = "Value (%)",
          y = "",
          color = ""
        ) +
        
        theme_minimal(base_size = 11) +
        theme(
          panel.grid.major.y = element_blank(),
          legend.position = "bottom"
        )
    }
    