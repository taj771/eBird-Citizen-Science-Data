################################################################################
# Script:      15_trips_cluster.R
# Title:       K-means Clustering — Trip Frequency (eBird vs. RecData)
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Applies k-means clustering to trip count distributions from
#              the combined RecData and eBird dataset to compare user segments.
#              Optimal cluster count determined via silhouette method.
# Inputs:      data/processed/full_rec_ebird.csv
# Outputs:     Console plots (no file saved)
################################################################################

library(tidyverse)
library(factoextra)
library(NbClust)
library(ggExtra)

df <- read_csv("./data/processed/full_rec_ebird.csv")

#------------------------------------------------------------------------------#
# Cluster RecData trip counts
#------------------------------------------------------------------------------#
trip_cluster <- df %>% select(1, 3)

fviz_nbclust(trip_cluster, kmeans, method = "silhouette") +
  labs(subtitle = "Silhouette method — RecData")

cls <- kmeans(x = trip_cluster$count, centers = 2)
trip_cluster <- trip_cluster %>%
  mutate(cluster = as.character(cls$cluster))

p <- ggplot(trip_cluster, aes(x = ID_rec, y = count, colour = cluster)) +
  geom_point()

plot(ggMarginal(p, type = "boxplot", margins = "y"))

#------------------------------------------------------------------------------#
# Cluster eBird trip counts
#------------------------------------------------------------------------------#
trip_cluster_eb <- df %>%
  select(count_1 = 6) %>%
  drop_na()

fviz_nbclust(trip_cluster_eb, kmeans, method = "silhouette") +
  labs(subtitle = "Silhouette method — eBird")

cls_eb <- kmeans(x = trip_cluster_eb, centers = 2)
trip_cluster_eb <- trip_cluster_eb %>%
  mutate(cluster = as.character(cls_eb$cluster)) %>%
  left_join(df, by = "count_1")

ggplot(trip_cluster_eb, aes(x = ID_ebird, y = count_1, colour = cluster)) +
  geom_point()
