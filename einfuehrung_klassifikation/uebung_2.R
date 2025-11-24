# Einführung in die Klassifikation
# Uebung 2
# 

# Aufgabe 2:
# Logistische Regression mit Interaktion
# a)
# laden der Daten
library(dplyr)
library(tidyr)
df.throat <- read.table("throat.csv", sep = ";", header = T) %>% 
  mutate (sore = y) %>% 
  select (-y)
str(df.throat)

# daten visualisieren
library(ggplot2)
ggplot (df.throat, aes(duration, sore, colour = device)) +
  geom_point()
# Antwort: Operationen, die länger als 55 min. dauerten, führten immer zu 
# Entzündungen
# Kurze Operationen waren mehrheitlich Larynxmasken (device = 0)
# Trachealtubus-Anwendunen führten mehrheitlich zu längeren 
# Operationen und Entzündungen

# Deskriptiver Zusammenhang zwischen sore und duration ist
# mittel bis stark, mit 0.508
cor(df.throat)

prop.table(df.throat)
# anova-Analyse zegit signifikante Werte für duration
# Analysis of Variance Table
# 
# Response: df.throat$sore
# Df Sum Sq Mean Sq F value   Pr(>F)   
# df.throat$duration  1 2.1116 2.11159  11.499 0.001822 **
#   Residuals          33 6.0598 0.18363                    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
anova(lm(df.throat$sore ~ df.throat$duration))
# knapp nicht signifikante Werte für device
# Analysis of Variance Table
# 
# Response: df.throat$sore
# Df Sum Sq Mean Sq F value  Pr(>F)  
# df.throat$device  1 0.8250 0.82502   3.706 0.06287 .
# Residuals        33 7.3464 0.22262                  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
anova(lm(df.throat$sore ~ df.throat$device))
interaction.plot()


