# Lernkontrolle Vertiefung Klassifikation und machinelles Lernen
# CAS Advanced Data Science
# Christoph Achermann
# 
library(dplyr)
library(tidyr)
loadData <- function (dir.indata = ""){# Lade CSV-File aus dem Projekt-Verzeichnis
  filename = "adult.csv"
  if (dir.indata != ""){ 
    filename = paste0(dir.indata, "/", filename)
    # print(filename)
    }
  outdata <- read.csv(filename,
                     header = TRUE,
                     sep = ';',
                     stringsAsFactors = TRUE)
  return(as.data.frame(outdata))
  
}

# -------------------------------------------------
# Aufgabe 1


# Seed setzen
lk.seed <- set.seed(1234)
# lade Daten aus File
df.adult <- loadData()
# -------------------------------------------------
# ich reserviere aus dem Dataset 30% für den Testsatz
# die reservierten Daten werden zufällig gezogen
# ich verzichte auf Stratifizierung
# -------------------------------------------------
n.test = floor (nrow(df.adult) * 0.3)
id.adult.test = sample(1:nrow(df.adult), n.test, replace = F)
df.adult.test <-  df.adult[id.adult.test,]
# die übrigen Datensätze weise ich dem Trainingsdatensatz zu
df.adult.train <- df.adult[-id.adult.test,]

# -------------------------------------------------
# Aufgabe 2
# 
# ich trainiere ein modell mit den Trainings-Daten
# Univariate logistiche Regression:
# ohne Interaktionskoeffizienten
library(ROCR)
# -------------------------------------------------
# a) logistisches Modell trainieren
# 
# Ich verwende den Punkt mit dem kleinsten euklidischen Abstand zum idealen 
# Punkt mit rtf = 1 und fpr = 0, als Threshold
# 
glm.adult <- glm(income ~ ., family = binomial, data = df.adult.train)
  # 
  # erstelle aus dem Modell P-Werte für income
  glm.adult.prob <- predict(glm.adult, df.adult.train, type = 'response')
  # verknüpfe die Predictions von income mit den tatsächlichen Werten aus dem
  # Trainingsdatensatz
  glm.adult.pred <- prediction(predictions = glm.adult.prob, labels = df.adult.train$income)
  # ermittle die roc-kurve 
  glm.adult.roc <- performance(glm.adult.pred, measure = 'tpr', x.measure = 'fpr')
  # berechne den euklidischen abstand zum idealen roc (tpr=1, fpr = 0)
  glm.adult.distances <- sqrt((1 - glm.adult.roc@y.values[[1]])^2 + glm.adult.roc@x.values[[1]]^2)
  # bestimme den punkt mit dem kleinsten abstand
  threshold = glm.adult.roc@alpha.values[[1]][which.min(glm.adult.distances)]
# Threshold anwenden und Voraussagen erstellen
glm.adult.pred.y <- ifelse(glm.adult.prob >= threshold, levels(df.adult.test$income)[2],levels(df.adult.test$income)[1])
# Accuracy ausgeben
prop.table(table(df.adult.train$income, glm.adult.pred.y))[1,1]+prop.table(table(df.adult.train$income, glm.adult.pred.y))[2,2]
# -------------------------------------------------
# b)
# Modell regularisieren, mittels Kreuzvalidierung
# 
library(glmnet)
train.X <- data.matrix(df.adult.train %>% select(-income))
train.y <- df.adult.train$income
# Hier könnte man mit verschiedenen Alpha-Werten spielen. Ich habe nur mit Alpha = 1 und Alpha = 0
# getestet. Anschliessend habe ich den code so bereinigt, dass nur noch das von mir gewählte Modell
# # verwendet. Alpha = 0 
# Call:  cv.glmnet(x = train.X, y = train.y, type.measure = "class", family = "binomial",      alpha = 0) 
# 
# Measure: Misclassification Error 
# 
# Lambda Index Measure       SE Nonzero
# min 0.01945    96  0.2031 0.002482      11
# 1se 0.07153    82  0.2054 0.002285      11
# > print(glm.reg1)
# 
# Call:  cv.glmnet(x = train.X, y = train.y, type.measure = "class", family = "binomial",      alpha = 1) 
# 
# Measure: Misclassification Error 
# 
# Lambda Index Measure       SE Nonzero
# min 0.001062    53  0.2031 0.003261      11
# 1se 0.020852    21  0.2059 0.003210       7
# Der Measure liegt bei allen Modellen sehr nah zusammen. Ich habe mich für 
# alpha = 1 und 1se entschieden, da nur 7 SE Nonzero-Spalten im Modell enthalten sind
# ich erhoffe mir dadurch eine bessere Erklärbarkeit und weniger Optimistische Predictions
# für neue Daten
# 
cv.model <- cv.glmnet(train.X, train.y,
                     family = 'binomial',
                     type.measure = 'class',
                     alpha = 1)
cv.prob.train <- predict (cv.model, 
                    newx = data.matrix(train.X),
                    s = "lamda.1se")
View(as.data.frame(print(cv.model)))
