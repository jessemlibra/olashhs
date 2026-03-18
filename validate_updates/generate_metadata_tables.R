sum<-df%>%
  group_by(year, isoalpha3)%>%
  dplyr::summarise(mean=mean(value, na.rm = T))

with_data<-filter(sum, mean != 1 & !is.nan(mean) & mean !=0)
year_country_with_data<-select(with_data, year, isoalpha3)

years_with_data<-pivot_wider(year_country_with_data, names_from = year, values_from = 1)

write.csv(years_with_data, "results/data_info/years_with_data.csv")

no_years<-year_country_with_data%>%
  group_by(isoalpha3)%>%
  dplyr::summarise(n())

sources<-unique(select(df,isoalpha3,source,year))

wd_s<-merge(year_country_with_data, sources)
wd_s$t <- 1
survey_by_year<-pivot_wider(wd_s, names_from=year, values_from=t)

write.csv(survey_by_year, "results/data_info/survey_by_year.csv")