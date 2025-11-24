# Aufgabenserie 1
# Aufgabe 2
# 
# Aufgabe 2: Klassifikationswahrscheinlichkeiten
# Sei Y eine Zufallsvariable mit P(Y = 1) = 1/5, P(Y = 2) = 3/5 und P(Y = 3) = 1/5.
# F ̈ur einen Klassifikator̂ Y seien folgende Wahrscheinlichkeiten gegeben:
#   P(̂Y (X) = c ∣
#      ∣ Y = b) c = 1 c = 2 c = 3
# b = 1 0.9 0.0 0.1
# b = 2 0.0 0.6 0.4
# b = 3 0.2 0.2 0.6
# Berechnen Sie
# (a) P(̂Y != Y ) ,
# (b) P(̂Y = c), f ̈ur c = 1, 2, 3 
library(tidyr)
library(dplyr)
# Datensatz nach Vorgabe erstellen
df.observation <- data.frame(b= c(rep(x=c(1),3),
                                  rep(x=c(2),3),
                                  rep(x=c(3),3)))
df.observation$c = c(rep(c(1,2,3),3 ) )
df.observation$p = c(c(0.9, 0.0, 0.1),
                     c(0.0, 0.6, 0.4),
                     c(0.2, 0.2, 0.6))
df.observation$weight = c(rep(.2,3),rep(.6,3), rep(.2,3))
df.observation <- df.observation %>% 
  mutate (weighted.p = weight * p)
# a) P(Yd != Y)
print(sum((df.observation %>% 
      filter (b!=c))$weighted.p, na.rm = T))
# b) P(Yd = c) für 1,2,3
df.observation %>% 
  filter (b == c) %>% 
  group_by(b) %>% 
  summarise (Anteil_korrekt_klasse = sum(p))
