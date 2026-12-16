library(tidyverse)
library(googlesheets4)

data <- read_sheet("https://docs.google.com/spreadsheets/d/1zy94P5IHJhlvmOhZzm9i3NwQVJ7cqo2vCd1LHIIBC_8/edit?resourcekey#gid=232550390")

names(data) <- c("timestamp", "mean_c", "lb_c", "ub_c", "mean_s", "lb_s", "ub_s")
data <- data |>
  mutate(id = 1:n())
ggplot(data, aes(x = mean_c, xmin = lb_c, xmax = ub_c, y = id,
                 color = (lb_c < mean(mean_c) & ub_c > mean(mean_c)))) + 
  geom_pointrange() + 
  geom_vline(xintercept = mean(data$mean_c)) + 
  theme(legend.position = "none") + 
  labs(x = "Average Frequency Score for Circle Beads")

data |>
  filter(!(lb_c < mean(mean_c) & ub_c > mean(mean_c)))


ggplot(data, aes(x = mean_s, xmin = lb_s, xmax = ub_s, y = id,
                 color = (lb_s < mean(mean_s) & ub_s > mean(mean_s)))) + 
  geom_pointrange() + 
  geom_vline(xintercept = mean(data$mean_s)) + 
  theme(legend.position = "none") + 
  labs(x = "Average Frequency Score for Square Beads")

ggplot(data, aes(x = (mean_c - lb_c) * sqrt(20) / 2.09)) + 
  geom_histogram(bins = 10)

data |>
  mutate(sd_c = (mean_c - lb_c) * sqrt(20) / 2.09,
        sd_s = (mean_s - lb_s) * sqrt(20) / 2.09) |>
  summarise(mean(sd_c), mean(sd_s),
            mean(mean_c), mean(mean_s))

