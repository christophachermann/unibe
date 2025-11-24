# Übungsserie 1
# Christoph Achermann
# 

# Aufgabe 1 / ROC-Kurven
# a) Datensatz anschauen
library(ISLR)
library(dplyr)
library(tidyr)
library(ROCR)
?Caravan
summary (Caravan)
str(Caravan)
head(Caravan)
# Anzahl Käufe
summary(Caravan$Purchase)

# b)
# Testdatensatz aus ersten 1000 Beobachtungen
var.leading.n <- 1000
# caravan.training <- Caravan[1:var.leading.n,]
# caravan.test <- Caravan[var.leading.n+1:nrow(Caravan),]
# summary.test.purchase <- summary(caravan.test$Purchase)
# summary.test.purchase[1] / nrow(summary.test)
table.test <- table(Caravan[1:var.leading.n,]$Purchase)
table.test
table.test.prop <- prop.table(table.test)
table.test.prop 
# summary.training.purchase <- summary(caravan.training$Purchase)
# summary.training.purchase[1] / summary.training.purchase[2]
table.training <- table(Caravan[var.leading.n + 1:nrow(Caravan),]$Purchase) 
table.training
table.training.prop <- prop.table (table.training)
table.training.prop
# t-Test, ob die Daten unterschiedlich sind
t.test (x=ifelse (Caravan[1:var.leading.n, ]$Purchase == "Yes", TRUE, FALSE), 
        y= ifelse (Caravan[var.leading.n:nrow(Caravan), ]$Purchase == "Yes", TRUE, FALSE ))


# c)
# Rechnen Sie mit dem Trainingsdatensatz eine logistische Regression, wobei die
# Wahrscheinlichkeit von Purchase = “Yes” anhand von allen anderen Variablen
# vorhergesagt werden soll. Benutzen Sie das Modell, um die Beobachtungen im
# Testdatensatz zu klassifizieren. Dabei wahlen Sie den Schwellenwert 0.5. Erstellen
# Sie eine Tabelle, in welcher ersichtlich ist, wie oft Beobachtungen einer bestimmten
# Klasse richtig bzw. falsch klassifiziert wurden
# summary(caravan.training$Purchase)
# df.purchase.codierung <- data.frame(Purchase = c("NO","YES"), purchase.code = c(0,1))
# caravan.training <- caravan.training %>% 
#   left_join (df.purchase.codierung) %>% 
#   select (-Purchase)

index.testset = 1:var.leading.n
glm.fit <- glm(Purchase~., data = Caravan, 
               family = binomial, subset = index.testset)
summary(glm.fit)


glm.predictions <- predict(glm.fit, newdata = Caravan[-index.testset,], type="response")
glm.predictions
threshold = 0.5
binary_predictions <- ifelse(glm.predictions >= threshold, 1, 0)
caravan.test.predicted <- Caravan[index.testset,] %>% cbind(binary_predictions) %>% 
  mutate (correct.predicted = ifelse (abs(ifelse(Purchase == "Yes", 1, 0) - binary_predictions)==0,1,0)  )
t.test (x=binary_predictions, 
        y= ifelse (Caravan[var.leading.n:nrow(Caravan), ]$Purchase == "Yes", 1, 0 ))
# Resultat unterscheidet sich klar von testdaten
# ROC-Kurve zeichnen
pred.roc <- prediction (glm.predictions, ifelse(Caravan[index.testset,]$Purchase == "Yes", 1, 0))
perf.roc <- performance(pred.roc, measure = "tpr", x.measure = "fpr")
plot (perf.roc)
# d) für welchen Wert ist Sensitivität und Spezifität ca. gleich gross?
# grafisch liegt der wert ca. bei 25%
plot(performance(pred.roc, "sens", "spec"))
# auc-wert / area under curve
auc = performance (pred.roc, )
threshold = .07515
binary_predictions <- if_else(glm.predictions >= threshold, 1,0)
caravan.test.predicted <- Caravan[index.testset,] %>%  cbind(binary_predictions)
summary.table <- table(caravan.test.predicted %>% select (Purchase, binary_predictions))
prop.table(table(caravan.test.predicted %>% select (Purchase, binary_predictions)))

sensitivity <- summary.table[2,2] / (summary.table[2,1] + summary.table[2,2])
specifity <- summary.table[1,1] / (summary.table[1,1] + summary.table[1,2])
sensitivity
specifity
true_positiv <- summary.table[]

n=100
p=0.2

k <- 0:n
bin <- factorial(n)/(factorial(k) * factorial (n-k)) * p^k * (1-p)^(n-k)
bin
plot(k, bin)
