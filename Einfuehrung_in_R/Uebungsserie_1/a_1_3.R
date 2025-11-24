# Datum: 5.11.2022
# Author: Christoph Achermann
# Einführung in R
# Übungsserie 1 / Aufgabe 3

library(dplyr)
library(tidyr)
library(openxlsx)

# Aufgabe 3 a)
# Daten lesen und in Faktoren umwandeln
df.hand <- read.table("./../hand.csv",
                      header = T,
                      sep=";") %>% 
  mutate (hand=as.factor(hand),
          geschlecht=as.factor(geschlecht))
# Kreuztabelle erstellen
print(table(df.hand))

plot(table(df.hand))

