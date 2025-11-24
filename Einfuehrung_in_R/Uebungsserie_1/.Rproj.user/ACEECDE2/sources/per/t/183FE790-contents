# Datum: 5.11.2022
# Author: Christoph Achermann
# Einführung in R
# Übungsserie 1 / Aufgabe 2

library(dplyr)
library(tidyr)

# laden des Datepaktets mtcars
df.mtcars <-  datasets::mtcars

# 2 a)
# Berechne für die Variable disp
# mean, sd, median, Quartile
# min, max, IQR
# Berechnung aller geforderten Werte, ausser IQR, mit nur einem Befehl
disp.summary <- summary(df.mtcars$disp)
# Berechne Quartile und Median
disp.quantil <- quantile(df.mtcars$disp, probs=seq(0,1,0.25))
# Berechnung IQR
disp.IQR <- IQR(df.mtcars)

# 2 c)
# disp als Faktor speichern
df.mtcars$cyl <- as.factor(df.mtcars$cyl)
# Häufigkeitstabelle cyl-Zahl
table(df.mtcars$cyl)

# Kennzahlen nach Zylinderzahl rechnen
# 2 d)
# Quantile 0, 25 ,50 ,75 ,100 berechnen
tapply(df.mtcars$disp,df.mtcars$cyl, summary)
# Interquartile Ranges berechnen
tapply(df.mtcars$disp,df.mtcars$cyl, IQR)
