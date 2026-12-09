install.packages(c("sf", "tigris", "ggplot2", "mapgl", "viridis", "patchwork"))
# optional: install.packages("rayshader")
options(tigris_use_cache = TRUE)



library(arrow)
GEO_data<- read_parquet("Geographic_variables.parquet")



#prompt: 
#I have a data frame crdc_dir with school-level CRDC directory data for Colorado (fips 8) and Massachusetts (fips 25), including latitude, longitude, ncessch, leaid, and school_name. Using sf, tigris, ggplot2, and mapgl:
#Convert to an sf object (CRS 4326) and drop rows with missing coords.
#Pull school district boundaries for both states with tigris::school_districts() (unified + elementary + secondary, cb = TRUE).
#Make a static ggplot map per state: districts as a light base layer, schools as points, with a clean minimal theme. Combine side by side with patchwork and save as a 300-dpi PNG.
#Make a district-level choropleth of school counts (spatial join schools → districts), using a viridis scale.
#Make an interactive mapgl::maplibre() map with clustered school points and popups showing school name and ID; save it with htmlwidgets::saveWidget().
#Write it as one R script in /scripts, run it, and fix any errors. Don't restructure my existing code.