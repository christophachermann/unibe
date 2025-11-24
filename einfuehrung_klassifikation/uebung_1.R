# Uebungsserie 1 / Einführung in Klassifikation

# ---------------------------------------------------------
# Aufgabe 1:
# a) Eigenes Beispiel: 
# Unfallerkennung
# b) Welche Features werden benötigt?
# - Diagnose (Textanalyse)
# - Prozeduren / Abrechnungspositionen
# - Unfallanzeigen
# c) Welcher Klassifikator wird verwendet? Was ist die Fehlerrate?
# Random Forrest?
# d) Wird der Klassifikator als Proxy, als Forecasst oder sonst wie verwendet?
# Er wird als Proxy für die manuelle Prüfung verwendet
# e) Kann man den Fehlklassifikationen Kosten zuweisen, sind diese immer gleich hoch?
# Ein false negatvie ist deutlich teurer als ein false-Positiv (Faktor 100)
# f) Falls L > 2; gibt es Klassen, die besonders häufig verwechselt werden?
# Es gibt nur 2 Klassen

# ---------------------------------------------------------
# Aufgabe 2:
library(dplyr)
library(tidyr)
df.wahrscheinlichkeiten = data.frame(b=c(1,2,3), 
                                     p.b = c(1/5, 3/5, 1/5), 
                                     p.c.1 = c(.9,0,.2), 
                                     p.c.2 = c(0,0.6,.2),
                                     p.c.3 = c(.1,0.4,.6),
                                     p.correct = c(.9,.6,.6))
df.wahrscheinlichkeiten
# a) P(Y.hat != Y)
total.p.correct <-  sum(df.wahrscheinlichkeiten$p.b * df.wahrscheinlichkeiten$p.correct, na.rm = T)
total.p.correct
# b) P(Y.hat = c, für c=c(1,2,3))
p.cs <- df.wahrscheinlichkeiten %>% select (p.b, p.c.1, p.c.2, p.c.3) %>% 
  mutate (p.y.hat.c1 = p.b * p.c.1,
          p.y.hat.c2 = p.b * p.c.2,
          p.y.hat.c3 = p.b * p.c.3) %>% 
  summarise_all(sum) %>% 
  select (p.y.hat.c1, p.y.hat.c2, p.y.hat.c3)
p.cs
sum(p.cs)

# ---------------------------------------------------------
 # Aufgabe 3:

library(caret)
library(palmerpenguins)
library(ggplot2)
library(gridExtra)
library(ggpubr)
library(wesanderson)

x1 <- penguins$bill_length_mm
x2 <- penguins$bill_depth_mm
x3 <- penguins$flipper_length_mm
x4 <- penguins$body_mass_g

# a) Summary für die Variabeln ausgeben
summary (penguins)
summary(x1)
summary(x2)
summary(x3)
summary(x4)

# b) bestimme absolute und relative Häufikeit der Spezies
# df.haeufigkeiten.abs <- table(penguins %>% select (species))
df.haeufigkeiten.both <- penguins %>% 
  group_by (species) %>% 
  summarize (n=n(),
             weight = n / nrow(penguins))
df.haeufigkeiten.both
sum(df.haeufigkeiten.both$n)
# c) Erstelle Boxplot für jedes X pro Species
var.alpha <- 0.5
var.colpalette <- wes_palette("Zissou1", n=3)
par(mfrow=c(2,2))
list.plot <- names(penguins)[3:6]

bp1 <- ggplot (na.omit(penguins)) +
      geom_boxplot(aes(x=species , y =  na.omit(bill_length_mm), fill = species )) +
      scale_fill_manual(values = var.colpalette) 
bp2 <- ggplot (na.omit(penguins))  + 
      geom_boxplot(aes(x=species , y =  bill_depth_mm, fill = species )) +
  scale_fill_manual(values = var.colpalette) 
bp3 <- ggplot (na.omit(penguins)) +
      geom_boxplot(aes(x=species , y =  flipper_length_mm, fill = species )) +
  scale_fill_manual(values = var.colpalette) 
bp4 <- ggplot (na.omit(penguins)) +
      geom_boxplot(aes(x=species , y =  body_mass_g, fill = species )) +
  scale_fill_manual(values = var.colpalette) 

ggarrange(bp1,bp2,bp3,bp4, ncol=2,nrow=2)

# d) Kerndichteschätzung pro Feature und Spezies ertellen
dn1 <- ggplot (na.omit(penguins)) +
  scale_fill_manual(values = var.colpalette) +
  geom_density(aes(x=na.omit(bill_length_mm), fill=species, 
                   alpha = 0.5)) 
dn2 <- ggplot (na.omit(penguins)) +
  scale_fill_manual(values = var.colpalette) +
  geom_density(aes(x=na.omit(bill_depth_mm), fill=species, 
                   alpha = 0.5)) 
dn3 <- ggplot (na.omit(penguins)) +
  scale_fill_manual(values = var.colpalette) +
  geom_density(aes(x=na.omit(flipper_length_mm), fill=species, 
                   alpha = 0.5)) 
dn4 <- ggplot (na.omit(penguins)) +
  scale_fill_manual(values = var.colpalette) +
  geom_density(aes(x=na.omit(body_mass_g), fill=species, 
                   alpha = 0.5)) 
ggarrange(dn1,dn2,dn3,dn4, ncol=2,nrow=2)


# e) Erstelle Scatterplot für alle paarweisen kombinationen der Features
sp12 <- ggplot(na.omit(penguins)) +
  scale_fill_manual(values = var.colpalette) +
  geom_point(aes(x= bill_length_mm, y= bill_depth_mm, fill=species, 
                 alpha = 0.5,shape = species) ) +
  stat_ellipse(aes(x= bill_length_mm, y= bill_depth_mm))
sp13 <- ggplot(na.omit(penguins)) +
  scale_fill_manual(values = var.colpalette) +
  geom_point(aes(x= bill_length_mm, y= flipper_length_mm, fill=species, 
                 alpha = 0.5,shape = species) ) +
  stat_ellipse(aes(x= bill_length_mm, y= flipper_length_mm))
sp14 <- ggplot(na.omit(penguins)) +
  scale_fill_manual(values = var.colpalette) +
  geom_point(aes(x= bill_length_mm, y= body_mass_g, fill=species, 
                 alpha = 0.5,shape = species) ) +
  stat_ellipse(aes(x= bill_length_mm, y= body_mass_g))
sp23 <- ggplot(na.omit(penguins)) +
  scale_fill_manual(values = var.colpalette) +
  geom_point(aes(x= bill_depth_mm, y= flipper_length_mm, fill=species, 
                 alpha = 0.5,shape = species) ) +
  stat_ellipse(aes(x= bill_depth_mm, y= flipper_length_mm))

sp24 <- ggplot(na.omit(penguins)) +
  scale_fill_manual(values = var.colpalette) +
  geom_point(aes(x= bill_depth_mm, y= body_mass_g, fill=species, 
                 alpha = 0.5,shape = species) ) +
  stat_ellipse(aes(x= bill_depth_mm, y= body_mass_g))
sp34 <- ggplot(na.omit(penguins)) +
  scale_fill_manual(values = var.colpalette) +
  geom_point(aes(x= flipper_length_mm, y= body_mass_g, fill=species, 
                 alpha = 0.5,shape = species) ) +
  stat_ellipse(aes(x= flipper_length_mm, y= body_mass_g))
ggarrange(sp12,sp13,sp14,sp23, sp24, sp34, ncol=2,nrow=3)

# f) Aufgrund des Scatterplots ist ein LDA oder ein QDA angezeigt?
# Antwort: Die Varianzen scheinen in den verschiednen Spezies einigermassen gleich
# zu sein. Unter dieser Voraussetzung bringt der QDA im Vergleich zum LDA 
# lediglich zusätliche Komplexität und wenig nutzen -> LDA

# ---------------------------------------------------------
# Aufgabe 4
# a) Datensatz um Zeilen mit NA und überflüssige Columns bereinigen
df.penguins <- penguins %>% 
  select(species,
         bill_length_mm,
         bill_depth_mm,
         flipper_length_mm,
         body_mass_g) %>% 
  na.omit() %>% 
  mutate (species = factor(species))
# b) Wir verwenden die tain-funktion des Pakets caret umd ein Modell zu trainieren
# Dafür geben wir folgende Argumente an:
# eine formel und einen datensatz
# wir wählen eine Methode: verfügbare Methoden online zum Caret-Modell
# wir geben eine Metric an, hier wählen wir "Accuracy"
# Die Funktion trainControl kontrolliert das Training. Um zehn-fache Kreuzvalidierung
# anzufoirdern, geben wir die Argumente "method" und "number" an

# Wir trainieren 4 Klassifikatoren (LDA, QDA, RDA und k-NN) die beiden letzten 
# Methoden haben Hyperparameter, die Wahl überlassen wir der Funktion selbst (default)

# control erzeugen
predictors <- c("bill_length_mm", "bill_depth_mm", "flipper_length_mm", "body_mass_g")
response <- "species"
metric <- "Accuracy"

# Erstelle den Trainingskontroll-Objekt für 10-fache Kreuzvalidierung
train_control <- trainControl(method = "cv", number = 10)

# Trainiere das LDA-Modell mit der caret-Bibliothek
set.seed(123)
fit_lda <- train(species ~ . ,
                 data = df.penguins,
                 method = "lda",
                 metric=metric,
                 trControl = train_control)

# trainiere qda
fit_qda <- train(species ~ .,
                 data = df.penguins,
                 method = "qda",
                 metric=metric,
                 trControl = train_control)

# trainiere rda
fit_rda <- train(species ~ .,
                 data = df.penguins,
                 method = "rda",
                 metric=metric,
                 trControl = train_control)
# trainiere k nearest neighbors für die diskriminanzanalyse
fit_knn <- train(species ~ .,
                 data = df.penguins,
                 method = "knn",
                 metric=metric,
                 trControl = train_control)
modelle <- c(fit_lda, fit_qda, fit_rda, fit_knn)
lapply(modelle, FUN = print)
print(fit_lda)
print(fit_qda)
print(fit_rda)
print(fit_knn)

# d)
# Mit results <- resamples(list(LDA=fit_lda, QDA=fit_qda ...))
# können die Ergebnisse der Kreuzvalidierung angegeben werden
# Welchen Klassifikator wählen Sie basierend auf den Ergebnissen?

results <- resamples(list(LDA = fit_lda, QDA = fit_qda, RDA = fit_rda, KNN = fit_knn))
summary (results)
dotplot(results)

# Antwort RDA weist die besten Ergebnisse auf. Allerdings ist das LDA einfacher und nicht bedeutend schlechter 
# ich würde hier darum das LDA-Modell wählen
summary(fit_lda)
summary(fit_rda)
train_control_loocv <- trainControl(method = "LOOCV")

# e)
# Vergleichen Sie die Ergebnisse der Kreuzvalidierung mit der LOOCV-Schätzung (Leave one out cross-validation)
# der Accuracy für den ausgewählten Klassifikator
fit_lda_loo <- train(species ~ . ,
                 data = df.penguins,
                 method = "lda",
                 metric=metric,
                 trControl = train_control_loocv)

# trainiere qda
fit_qda_loo <- train(species ~ .,
                 data = df.penguins,
                 method = "qda",
                 metric=metric,
                 trControl = train_control_loocv)

# trainiere rda
fit_rda_loo <- train(species ~ .,
                 data = df.penguins,
                 method = "rda",
                 metric=metric,
                 trControl = train_control_loocv)
# trainiere k nearest neighbors für die diskriminanzanalyse
fit_knn_loo <- train(species ~ .,
                 data = df.penguins,
                 method = "knn",
                 metric=metric,
                 trControl = train_control_loocv)
fit_lda_loo
# f)
# Wir machen nun hervorsagen für den ausgewählten Klassifikator (LDA und cv, k = 10)
# 1. Teilen des Datensets in Trainings- und Test- Daten
# 2. Trainieren des Modells auf den Trainingsdaten
# 3. Voraussagen für die Testdaten machen - predict-funktion
# 4. Übereinstimmung der Prediction mit den beobachteten Werten der Testdaten ermitteln - confusionMatrix-Funktion
# 
# f.1
seed(123)
list.train = sample (1:nrow(df.penguins), size = floor(nrow(df.penguins) * 0.8) , replace = F )
df.penguins.train = df.penguins [list.train,]
df.penguins.test = df.penguins [-list.train,]
# f.2 Klassifikator trainieren
fit.lda_train <- train(species ~ .,
                     data = df.penguins.train,
                     method = "lda",
                     metric = metric,
                     trControl = train_control)
# f.3 Prediction erstellen
predictions = predict(fit.lda_train, newdata = df.penguins.test)
# f.4 Übereinstimmung überprüfen
confusionMatrix(data = predictions, reference = as.factor(df.penguins.test$species))

# Aufgabe 5
# Hyperparameter Tuning
# 2 Varianten 1. Grid-Search / 2. Random Search

# a)
# Verwenden Sie einen Grid-Search um mittels Kreuzvalidierung den Parameter k
# des NN-Klassifikators aus Aufgabe 4 optimal zu wählen
# Was ist der beste Wert für k?
kNNGrid <- expand.grid(k = seq(1,20,1))

fit_knn_hyper <- train(species ~ .,
                       data = df.penguins,
                       method = "knn",
                       metric = metric,
                       trControl = train_control,
                       tuneGrid = kNNGrid)
# Antwort: der beste Wert, mit höchstem Kappa-WErt ist k = 1
ggplot (fit_knn_hyper) + theme(legend.position = "top")
