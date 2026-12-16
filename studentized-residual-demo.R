

library(tidyverse)
data <- tibble(
  x = c(1, 4, 6, 2, 3),
  y = c(2, 8, 11, 9, 6),
  label = c(1, 2, 3, 4, 5)
)

ggplot(data, aes(x = x, y = y)) + 
  geom_point() + 
  geom_label(aes(label = label)) + 
  geom_smooth(method = "lm")

lm(y ~ x, data) |> sigma()

lm(y ~ x, data |> filter(label != 4)) |> sigma()


ggplot(data, aes(x = x, y = y)) + 
  geom_point() + 
  geom_label(aes(label = label)) + 
  geom_smooth(data = data |> filter(label != 4), method = "lm")
