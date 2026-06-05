#install packages 
library(tidyverse)
library(sf)
library(ggplot2)
library(dplyr)
library(factoextra)

options(scipen = 1000)

imd2025 = read_csv('imd2025_group.csv')  
mapdata = st_read('Local_Authority_Districts_December_2024_Boundaries_UK_BFC_4880322208219286849')

str(mapdata) 
map_and_data = inner_join(mapdata,imd2025)
str(map_and_data)

ggplot(map_and_data) +
  geom_sf(aes(fill =Overall )) +
  coord_sf()


imd_domains = imd2025 %>% 
  select(Income, Employment, Education, Health, Crime, Barriers, Living)

pca_results = prcomp(imd_domains, scale.=TRUE)

library(ggfortify)
autoplot(pca_results, 
         label = TRUE,
         shape = FALSE,
         loadings = TRUE,
         loadings.label = TRUE)


#PC2 & PC3:

#Bi plot - PC2, PC3
library(ggfortify)
library(dplyr)
autoplot(pca_results, 
         x = 2, y = 3,
         label = TRUE,
         shape = FALSE,
         loadings = TRUE,
         loadings.label = TRUE)

pca_scores = as.data.frame(pca_results$x)
pca_results$rotation[, 1]
pca_scores$LAD24NM = imd2025$LAD24NM
pca_scores$Overall = imd2025$Overall
map_pca = mapdata %>%
  left_join(pca_scores, by = "LAD24NM")
ggplot(map_pca) +
  geom_sf(aes(fill = PC1)) +
  labs(title = "PC1 Choropleth map")
  coord_sf() 

ggplot(map_pca) +
  geom_sf(aes(fill = PC2)) +
  labs(title = "PC2 Choropleth map")
  coord_sf() 







