# Datum: 5.11.2022
# Author: Christoph Achermann
# Einführung in R
# Übungsserie 1 / Aufgabe 4

library(dplyr)
library(tidyr)
library(openxlsx)
library(ggplot2)
library(GGally)
library(plotly)

# Aufgabe 4 a)
# Daten lesen 
df.iris <- iris %>% 
  mutate (Species = as.factor(Species))

# Aufgabe 4 b)
# Scatterplot-Matrix mit unterschiedlichen Symbolen nach Species
ggpairs(df.iris,
        mapping = ggplot2::aes(shape = Species))

# Aufgabe 4 c)
# 3-Dimensionale Wolke mit 3 Achsen
# Sepal-Length
# Petal-Length
# Petal-Width
d3.plot <- plot_ly (df.iris,
                    x=~Sepal.Length,
                    y=~Petal.Length,
                    z=~Petal.Width,
                    marker = list(color = ~Species))
d3.plot
