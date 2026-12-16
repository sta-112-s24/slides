library(googlesheets4)
library(tidyverse)

data <- read_sheet("https://docs.google.com/spreadsheets/d/1mMzolswFsAkdLsmXPPs3GuPiuSmp0mg4_SNJi3RLZcY/edit#gid=0",
                   sheet = 11,
                   skip = 1,
                   col_names = c("observation", "distance", "scored")) |>
  mutate(scored = ifelse(scored == "Yes", 1, 0))

## fit linear model
model <- lm(scored ~ distance, data = data)

## plot data
ggplot(data, aes(distance, scored)) + 
  geom_point() + 
  geom_line(aes(x = distance, y = fitted(model)))

## plot probability on y axis

read_football_data <- function(sheet) {
  data <- read_sheet("https://docs.google.com/spreadsheets/d/1mMzolswFsAkdLsmXPPs3GuPiuSmp0mg4_SNJi3RLZcY/edit#gid=0",
                     sheet = sheet,
                     skip = 1,
                     col_names = c("observation", "distance", "scored")) |>
    mutate(scored = ifelse(scored == "Yes", 1, 0),
           sheet = sheet)
}

data_full <- map_df(1:11, read_football_data)

model <- lm(scored ~ distance, data_full)
data_full |>
  group_by(distance) |>
  count(distance, scored) |>
  mutate(p = n / sum(n)) |>
  filter(scored == 1) |>
  ggplot(aes(distance, p)) + 
  geom_point() + 
  geom_line(data = data_full, aes(x = distance, y = fitted(model))) + 
  ylim(0, 1)

## extend
new_data <- data.frame(distance = 0:40)
data_full |>
  group_by(distance) |>
  count(distance, scored) |>
  mutate(p = n / sum(n)) |>
  filter(scored == 1) |>
  ggplot(aes(distance, p)) + 
  geom_point() + 
  geom_line(data = new_data, aes(x = distance, 
                                 y = predict(model, 
                                             newdata = new_data))) + 
  ylim(-1, 2) + 
  xlim(0, 40) +
  geom_hline(yintercept = c(0, 1), lty = 2) 

## logistic

model_logistic <- glm(scored ~ distance, data = data_full, family = binomial)

data_full |>
  group_by(distance) |>
  count(distance, scored) |>
  mutate(p = n / sum(n)) |>
  filter(scored == 1) |>
  ggplot(aes(distance, p)) + 
  geom_point() + 
  geom_line(data = new_data, aes(x = distance, 
                                 y = predict(model_logistic, 
                                             newdata = new_data,
                                             type = "response"))) + 
  ylim(-1, 2) + 
  xlim(0, 40) +
  geom_hline(yintercept = c(0, 1), lty = 2) 

model_logistic
