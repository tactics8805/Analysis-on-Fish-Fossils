# Load necessary libraries
install.packages("ggplot2")
install.packages("dplyr")

# Load data
getwd()
setwd("~/FileLocation") # Replace this text with the actual location of your file
df <- read.csv("fossil_data.csv")

# Basic data analysis
summary(df)
hist(df$min, xlab = "min fossil age (Ma)") # Creates a simple histogram with the x-axis as min fossil age and the y-axis as frequency
cor(df$min, df$max, use = "complete.obs") # Checking for correlation coefficient between min and max vals, while ignoring missing data.
plot(df$min, df$max, xlab = "min fossil age (Ma)", ylab = "max fossil age (Ma)") # Plotting the min age vs max age data
table(df$locality) # We want to look at the locality column to see where these fossils were found. This function counts how many times a unique value appears in a column.
barplot(table(df$locality)) # Bar chart (distribution) of fish localities
boxplot(df$min ~df$locality, data = df, xlab = "locality", ylab = "min age (Ma)") # Boxplot distribution of fish fossils.

# Regression analysis

    # To identify a relationship between min fossil age and locality, I need to numerically quantify locality.
    # I am going to quantify locality in terms of displacement (in km) from the Chengjiang biota.
    # Why Chenjiang biota? The first fish were said to have originated there during the Cambrian explosion.
    # I need geographical packages to do this, however.
install.packages("geosphere") # Install and load the geosphere package if you haven't
library(geosphere)

    # 1. Define the Origin (China)
origin <- c(102.92, 24.67) # Longitude first in this function!

    # 2. Add coordinates to your data (Example for Germany)
df$lat <- ifelse(df$locality == "Germany", 49.94,
            ifelse(df$locality == "Gault Clay Formation, UK", 51.10,
              ifelse(df$locality == "Nardo, Italy", 40.17, 
                ifelse(df$locality == "Tremembé, Brazil", -22.95, NA))))

df$long <- ifelse(df$locality == "Germany", 8.75,
             ifelse(df$locality == "Gault Clay Formation, UK", 1.15,
               ifelse(df$locality == "Nardo, Italy", 18.03, 
                 ifelse(df$locality == "Tremembé, Brazil", -45.54, NA))))

    # 3. Calculate the distance in Kilometers
df$dist_km <- distHaversine(cbind(df$long, df$lat), origin) / 1000
min_age_predictor <- lm(min ~ dist_km, data = df)
summary(min_age_predictor) # Unfortunately, there are 136 missing values which is causing a problem. We will troubleshoot this!

