library(tidyverse)
library(googlesheets4)
library(geomtextpath)

data <- read_sheet("https://docs.google.com/spreadsheets/d/1U8bTvVYP4e855EmXLc49RHw_3kyGc47S-F_MwzBR6-8/edit?resourcekey#gid=206488045")

data |>
  summarize(min(`Certainty Score`),
            max(`Certainty Score`),
            mean(`Certainty Score`))

data <- data |>
  mutate(outcome = ifelse(Outcome == "Guessed Right", 1, 0))

ggplot(data, aes(x = `Certainty Score`, y = outcome)) + 
  geom_point(alpha = 0.25, color = "orange") + 
  geom_textsmooth(method = "glm", 
              method.args = list(family = binomial),
              label = "Probability Outcome = 1") + 
  theme_minimal()
