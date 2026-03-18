install.packages("devtools")
devtools::install_github("EL-BID/idbsocialdataR@main") 
library(plyr)
library(dplyr)
# Optional dependency for some functions
devtools::install_github("BID-DATA/idbsocialdataR", ref = "feature_mydata_api")
library(idbsocialdataR)

#### Import data ####

dictionary <- idbsocialdataR:::query_dictionary() %>% select(collection, indicator, label_es)
countries <- idbsocialdataR:::get_countries()
country_list<- countries$isoalpha3
sources <- idbsocialdataR:::get_sources()
themes <- idbsocialdataR:::get_themes()

indicators <- c("aguatrat_ch",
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

combinations<-c("ethnicity","area,quintile","area,age","area,disability","area,sex","area,migration","area,ethnicity","quintile,age","quintile,sex","quintile,migration","quintile,disability","quintile,ethnicity","age,sex", "quintile, area, ethnicity") #"quintile,disability",


for(i in 1:length(indicators)){
  for(j in 1:length(combinations)){
    print(paste0(i/length(indicators)*100, "% | Indicator: ", indicators[i]," | combinations ", combinations[j] ," | Combo %: ", j/length(combinations)*100))
    d  <-idbsocialdataR:::query_indicator(indicator= indicators[i],
                                   countries="All",
                                   categories=combinations[j],
                                   latest=FALSE)
    if(i == 1){
      df<- d}
    if(i>1){
      df<-rbind.fill(d, df)}
  }
}

#### Adjust dataset to necessary specifications for dashboards ####
data<-df %>% replace(is.na(.), "Total")

data<-select(data,year,iddate, idgeo,source,isoalpha3,indicator,area,quintile,sex,age,
       ethnicity,disability,migration,value,se,cv,sample,country_name_en,country_name_es) 

data<-rename(data, "country" = "country_name_en",
       "pais"= "country_name_es")

#### Translated fields ####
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




#### Download Argentina population data since their survey is not national. This is from 2010. ####
      url <- "https://www.indec.gob.ar/ftp/cuadros/poblacion/n020210.xls"
      
      # Specify the file name and location where you want to save the file on your computer
      file_name <- "n020210.xls"
      file_path <- "inputs/"
      # Call the download.file() function, passing in the URL and file name/location as arguments
      download.file(url, paste(file_path, file_name, sep = ""), mode = "wb")  
      
      
      library(readxl)
      arg<-read_excel("inputs/n020210.xls",sheet = "n020210", skip = 3)
      arg_pop<-arg%>%filter(...1 == "Total del país")%>%
        select(Total, Urbana, Rural)%>%
        mutate(Rural =as.numeric(Rural))
      
      
      arg_pop$Total_value <- 1
      arg_pop$Urbana_value <- arg_pop$Urbana/arg_pop$Total
      arg_pop$Rural_value <- arg_pop$Rural/arg_pop$Total
      
      data$value<-ifelse(data$indicator == "pob_total" & data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", arg_pop$Total_value, data$value)
      data$level <-ifelse(data$indicator == "pob_total" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", arg_pop$Total, data$level)
      data$source <-ifelse(data$indicator == "pob_total" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", "ARG-Census", data$source)
      
      data$value<-ifelse(data$indicator == "urbano_ci" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", arg_pop$Urbana_value, data$value)
      data$level <-ifelse(data$indicator == "urbano_ci" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", arg_pop$Urbana, data$level)
      data$value<-ifelse(data$indicator == "urbano_ci" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", arg_pop$Urbana_value, data$value)
      data$source <-ifelse(data$indicator == "urbano_ci" &data$isoalpha3== "ARG" & data$area == "Total" & data$quintile =="Total"&data$ethnicity =="Total"&data$disability =="Total"&data$migration =="Total"&data$age =="Total"&data$sex =="Total", "ARG-Census", data$source)
      
      
      # Must add in rural rows as they are not included in the Argentinian data set
      arg_rural <- read.csv("arg_rural.csv")
      data<-rbind.fill(data,arg_rural )
      
      library(stringr)
      options(scipen=999)
      
      data$value<- data$value*100
      
      #Check disaggregation 
      disag<-select(data,area,quintile,sex, age, ethnicity, disability, migration)
      View(unique(disag))  # Missing level, quality check is missing,  missing ethnicity breakdowns?
      
      

    ####level is missing, quality check is missing, ethnicity only has urban/rural breakdown # education level is left out ####



# Validate


View( filter(data, indicator %in% c("aguafdesconocido_ch", "aguafmejorada_ch", "aguafnomejorada_ch"), sex_es =="Total",area=="urban", quintil_es %in% c("Quintil 1", "Quintil 5"),age=="Total", etnicidad_es=="Total", discapacidad_es=="Total", migracion_es=="Total", quality_check==1))