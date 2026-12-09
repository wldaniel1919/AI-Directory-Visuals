

library(educationdata)

CCD_Directory <- get_education_data(level = "schools",
    source = "ccd",
    topic = "directory",
    filters = list(year = 2024, fips= c("8","25")))



#source MEPS 
#School Poverty Measure
#
#This endpoint contains school-level poverty information,
# including original and modified MEPS, standard errors, and annual weighted percentiles for most public schools, 
# and was created as an alternative to the traditional free and reduced-price meal or direct certification measures, 
# which have become inconsistent since the introduction of the universal free school meal program Community Eligibility Provision.


Poverty_measure <- get_education_data(level = "schools",
    source = "meps",
    filters = list(year = c(2022), fips = c("8","25")))


#This endpoint contains geographic variables corresponding to 2000 Census geographies for each school in the CCD directory. 
# Geographies are merged on by latitude and longitude when available; when unavailable, latitudes and longitudes were obtained from address information using Urban's geocoder. 
# The geocoder uses StreetMap Premium from Esri to perform accurate offline geocoding. 
# Geocode accuracy variables indicate the degree of precision of this geocoding. 
# Additional information on the match accuracy can be found here. 
# Geographies for older years of data or low-accuracy geocode matches should be used with caution. 
# In addition, we link schools' geographic locations to the geographic boundaries of school districts.


Geographic_variables <- get_education_data(level = "schools",
    source = "nhgis",
    topic = "census-2000",
    filters = list(year = 2023, fips = c("8","25")))



library(arrow)
write_parquet(CCD_Directory, "CCD_Directory.parquet")
write_parquet(Poverty_measure, "Poverty_measure.parquet")
write_parquet(Geographic_variables, "Geographic_variables.parquet")
