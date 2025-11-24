library(caret)
library(tidyr)
library(dplyr)

# 10 fache Kreuzvalidierung
# Darum keine initiale Teilung in Trainings-
# und Testdaten

# a) Datensatz vorbereiten
list.spalten = c("bill_length_mm",
                 "bill_depth_mm", 
                 "flipper_length_mm", 
                 "body_mass_g")
df.penguins <- penguins %>% select(list.spalten)
df.penguins <- df.penguins[complete.cases(df.penguins),]
