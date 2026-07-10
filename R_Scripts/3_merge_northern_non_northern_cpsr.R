#### Background script
# This calls the scripts that
# import the ontario voting results, the ontario riding boundaries
# gets the non-northern demographics from statistics canada and estimates the demographics
# on the northern districts
source("R_Scripts/2_get_non_northern_demographics_cpsr.R")

#on_demographics is the combined northern + non-northern demographics table, keyed on ED_ID
#(built at the end of 2_get_non_northern_demographics_cpsr.R)
names(on_demographics)

#ED_ID only lines up with Elections Ontario's ElectoralDistrictNumber for the 2013 redistribution
#(the 2018 and 2022 elections) - earlier elections used different Ontario-specific boundaries that
#don't align with the federal ridings, and the same ElectoralDistrictNumber can refer to a
#different riding under an earlier redistribution. So the join below is restricted to
#fedcreate==2013 rows; earlier rows are left without demographics rather than risk a false match.
#Note: this replaces the old merge key, `fed_code`, which was built from a name-matched join in
#1_data_import.R and is missing/wrong for several ridings (e.g. Algoma--Manitoulin, Kenora--Rainy
#River were NA; Renfrew--Nipissing--Pembroke resolved to the wrong federal code).
on %>%
  filter(fedcreate==2013) %>%
  left_join(on_demographics, by=c("ElectoralDistrictNumber"="ED_ID")) -> on_2013

on %>%
  filter(is.na(fedcreate)|fedcreate!=2013) -> on_pre2013

bind_rows(on_2013, on_pre2013) -> on

on %>%
  filter(str_detect(ElectoralDistrictName, "Ajax|Sudbury")) %>%
  filter(Date>2003) %>% view()

#This line divides each demographic variable by population to get a percent
on %>%
  mutate(across(c(Francophones, Certificate), ~(.x/Population), .names="{.col}_pct")) ->on

#Which ridings are the most francophone
on %>% ungroup() %>%
  distinct(ElectoralDistrictName, fedcreate, Date, Francophones_pct) %>%
  filter(str_detect(ElectoralDistrictName, "Glengarry")) %>%
  slice_max(Francophones_pct, n=30)
