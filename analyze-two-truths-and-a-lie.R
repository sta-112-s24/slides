library(googlesheets4)
library(tidyverse)
library(geomtextpath)
data <- read_sheet("https://docs.google.com/spreadsheets/d/1U8bTvVYP4e855EmXLc49RHw_3kyGc47S-F_MwzBR6-8/edit?usp=sharing")

ggplot(data, aes(x = `Certainty Score`, y = Outcome)) + 
  geom_point(alpha = 0.5, color = "orange") + 
  geom_textsmooth(method = "glm", 
                  method.args = list(family = "binomial"),
                  label = "Probability Outcome = 1") + 
  theme_minimal()

glm(Outcome ~ `Certainty Score`, 
    data = data, 
    family = binomial)


