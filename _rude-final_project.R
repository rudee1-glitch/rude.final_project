# rude-final_project.R
# STA 145 Final Project, Activity 3.1: Upload Data into R

# Step 3: Load the tidyverse
library(readr)
library(tidyr)
library(dplyr)

# Step 4: set working directory and load date

raw_data <- read_delim("data.csv")
data <- raw_data |>
  select(rt_score, imdb_rating) |>
  drop_na()

# Step 5: run the three checks
# Show the number of row and columns
dim(data)
names(data)
summary(data)

#descriptive statistics
min(data$rt_score, na.rm=TRUE)
max(data$rt_score, na.rm=TRUE)
mean(data$rt_score, na.rm=TRUE)
sd(data$rt_score, na.rm=TRUE)

min(data$imdb_rating, na.rm=TRUE)
max(data$imdb_rating, na.rm=TRUE)
mean(data$imdb_rating, na.rm=TRUE)
sd(data$imdb_rating, na.rm=TRUE)

# linear regession 
linear_relationship <- lm(imdb_rating ~ rt_score, data=data)
summary(linear_relationship)

# add x line and y line for mean
plot(data$rt_score, data$imdb_rating)
meany <- mean(data$rt_score, na.rm=TRUE)
meanx <- mean(data$imdb_rating, na.rm=TRUE)


abline(v=meany,col= "black", lty=2)
abline(h=meanx, col= "black", lty=2)
abline(linear_relationship, col = "red")
