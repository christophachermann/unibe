# Aufgabe 3: Pinguindaten kennenlernen
# In dieser Aufgabe lernen Sie den Pinguindatensatz penguins aus dem Skript besser
# kennen und erstellen einige Visualisierungen. Lesen Sie bitte zuerst nochmals Kapitel 1.1,
# installieren Sie das Paket mit den Daten und  ̈uberfliegen Sie die im Skript erw ̈ahnte
# Webseite. Wir betrachten die vier numerischen X-Variablen
# • X1 = bill length mm,
# • X2 = bill depth mm,
# • X3 = flipper length mm und
# • X4 = body mass g,
# mit denen wir in Aufgabe 4 die Pinguine klassifizieren.
# Wir verwenden zur L ̈osung dieser und folgender Aufgaben teilweise das R-Paket caret,
# welches Sie installieren sollten. Sie finden zur Visualisierung einige Hinweise unter https:
#   //topepo.github.io/caret/visualizations.html. Sie d ̈urfen auch gerne bspw. mit
# ggplot2 sch ̈onere Visualisierungen machen. Hier geht es nur darum, einen  ̈Uberblick zu
# erhalten, nicht um die Produktion von Abbildungen in Publikationsqualit ̈at.
# (a) Lassen Sie sich f ̈ur jede Variable des Datensatzes ein summary geben.
# (b) Bestimmen Sie die absoluten und relativen H ̈aufigkeiten der Pinguin-Spezies.
# (c) Erstellen Sie f ̈ur jede X-Variable einen Boxplot pro Spezies.
# (d) Erstellen Sie f ̈ur jede X-Variable eine Kerndichtesch ̈atzung pro Spezies.
# (Bemerkung: Kerndichtesch ̈atzung ist eine Methode, wie man anhand von Daten
#   unter gewissen Annahmen die Dichtefunktion einer Zufallsvariable sch ̈atzen kann.
#   Es ist interessant, die gesch ̈atzten Dichtefunktionen der Spezies zu vergleichen und
#   man sieht etwas mehr Details als im Boxplot.)
# (e) Erstellen Sie alle paarweisen Scatterplots der vier X-Variablen, kennzeichnen Sie
# die Spezies. F ̈ugen Sie wenn m ̈oglich die (auf der bivariaten Normal- oder t-
#                                                Verteilung basierenden) Konfidenzellipsen zu den Scatterplots hinzu.
# (Bemerkung: Installieren Sie hierf ̈ur ellipse. Die Konfidenzellipsen zeigen Ihnen
#   grob gesagt, wie die Form einer bivariaten Normalverteilung aussieht, welche sich
#   m ̈oglichst gut den Daten anpasst.)
# (f) Anhand der Scatterplots: ist eher LDA oder QDA angezeigt?

library(dplyr)
library(tidyr)
library(caret)
library(ggplot2)

print.species.boxplot <- function (indata, variable){
  ggplot(indata %>% select (variable)) %>% 
    geom_boxplot(aes(x=variable, group= species))
}

list.spalten = c("bill_length_mm","bill_depth_mm", "flipper_length_mm", "body_mass_g")
# a) lassen Sie sich für jede Variable ein Summary geben
summary(penguins %>% select (list.spalten))
boxplot(penguins %>% select (list.spalten))

# b) Häufigkeiten der Spezies
table(penguins$species)
prop.table(table(penguins$species))

# boxplot pro species
i = 1
ggplot(penguins )+
  geom_boxplot(aes(x=species))

x <- seq(1,10,0.01)
y <- rnorm(1000, 5, 1.5)
y
plot (density(y))
cut(y, breaks = x)

# Penguins Feature Boxplot
df.penguins = penguins %>% na.omit()
x = df.penguins[, list.spalten]
y = df.penguins$species
scales = list(x=list(relation="free"), 
              y=list(relation="free"))
featurePlot(x = x, y = y, plot = "box", scales= scales)

# Density plot 
featurePlot(x = x, y = y, plot = "density", scales= scales)

# c) paarweise scatterplots
featurePlot(x=x[complete.cases(x),],y=y[complete.cases(x)],plot="ellipse",auto.key=list(columns=3))

