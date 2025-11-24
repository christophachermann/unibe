# Christoph Achermann
# 30.6.2023

# Basispakete für Datenmodellierung
library(dplyr)
library(tidyr)
# Paket für die Bestimmung der Performance
# Für Aufgabe 2
library(ROCR)
# Paket für logistische Regression das
# Regularisierung mittels 
# penalisierter maximum likelihood-Methode
library(glmnet)
# lade das Paket xgboost Aufgabe 3
library(xgboost)
# lade das Paket randomForest, Aufgabe 4
library(randomForest)
# Verwende keras für neuronales Netz
library(keras)


# Funktionen

lade.daten <- function (filename = ""){
  # lade Daten aus lokalem Verzeichnis
  # Für adult.csv
  var.path <- getwd()
  filename <- if_else(filename == "", "adult.csv", filename)
  var.filename <- paste0(var.path, "/" ,filename)
  
  print (paste0("Existiert das File:",var.filename,"? -> ",file.exists(var.filename)))
  if(file.exists(var.filename)){
    outdata <- as.data.frame(read.csv('adult.csv',
                                      header = TRUE,
                                      sep = ';',
                                      stringsAsFactors = TRUE))
    print(paste0("Anzahl geladene Dimensionen: ",paste(dim(outdata), collapse = "," ) ) )
    return (outdata)
  } else{print ("File nicht vorhanden. Skript angehalten.")
    stop()}
}

# Variabeln für alle Aufgaben setzen
# Daten laden
adult <- lade.daten()
set.seed(1234)
# -----------------------------------------------------------------------------------
# Aufgabe 1
# -----------------------------------------------------------------------------------
# Daten in in 3 Teile teilen
# ich erstelle auch einen datensatz für das Hypertuning
datasetlabels <- c("train", "test", "tune")
datasetprob <- c(.8,.1,.1)
n <- nrow(adult)
adult$dataset = datasetlabels[sample(1:3, n, replace = T, prob = datasetprob)]

# Daten vorbereiten
# für Aufgabe 1:
# Variablennamen für Y setzen
varnames.y = c("income")
# Variablennamen für alle X-Werte bestimmen (alle ohne Y und Hilfsvariable dataset)
varnames.x = names(adult)[1:(length(names(adult))-2)]
# Formel ohne Interaktion
formula.base = paste(varnames.y, "~" ,paste(varnames.x, collapse = " + "))
# 3 Datasets für die folgenden Übungen vorbereiten
adult.train = adult %>% filter (dataset == "train") %>% select (-dataset)
adult.test = adult %>% filter (dataset == "test") %>% select (-dataset)
adult.tune = adult %>% filter (dataset == "tune") %>% select (-dataset)

# X- und Y- Datensätze als Matrix vorbereiten
X <- data.matrix(adult.train[varnames.x])
Y <- if_else(adult.train[varnames.y] == ">50K",1,0) 
X.tune <- data.matrix(adult.train[varnames.x])
Y.tune <- if_else(adult.train[varnames.y] == ">50K",1,0) 
X.test <- data.matrix(adult.test[varnames.x])
Y.test <- if_else(adult.test[varnames.y] == ">50K",1,0)


# Konvertiere die Daten in das benötigte Format für XGBoost
xgbmatrix.train <- xgb.DMatrix(data = X, label = Y)
xgbmatrix.test <- xgb.DMatrix(data = data.matrix(adult.test[varnames.x]), 
                              label = if_else(adult.test[varnames.y] ==">50K",1,0))  
xgbmatrix.tune <- xgb.DMatrix(data = data.matrix(adult.tune[varnames.x]), 
                              label = if_else(adult.tune[varnames.y] ==">50K",1,0)) 
# -----------------------------------------------------------------------------------
# Aufgabe 2 a) logistisches Modell erstellen
# -----------------------------------------------------------------------------------
# ohne Regularisierung -> mit glm
glm.fit <- glm(formula.base, family = "binomial", data = adult.train)
# predictions mit dem Modell erstellen / auf den Trainingsdaten
glm.pred.train = predict(glm.fit, adult.train, type = "response")
# Prediction-Objekt für ROC erstellen um in der Folge die Perfomance-Tabelle zu erstellen
glm.roc.pred.train <- ROCR::prediction(predictions = glm.pred.train, labels = adult.train$income)
# Performance-Tabelle erstellen 
# in der Aufgabestellung wird nach der Accuracy gefragt. Darum definiere ich den Measure = "acc"
glm.roc.per.train <- ROCR::performance(glm.roc.pred.train, measure = 'acc')
# ich bestimme den idealen Cutoff, nach Accuracy-optimiert
# Weise den Threshold einer Variable zu
glm.threshold.acc <- first(glm.roc.per.train@x.values[[1]][ which(max(glm.roc.per.train@y.values[[1]]) == glm.roc.per.train@y.values[[1]])])
print("----------glm, logistische Regression ohne Regularisierung-------")
print(paste0("Nach Accuracy optimierter Cutoff für glmn liegt bei ", round(glm.threshold.acc,3) ) )
# Y wird nun mit dem threshold geschätzt und mit den Testdaten
# Predictions und Thresholds in Klassifikation Umwandeln
glm.pred.test = predict(glm.fit, adult.test, type = "response")
adult.test$prediction.glm = if_else(glm.pred.test > glm.threshold.acc, ">50K", "<=50K")
# Kontingez-Tabelle erstellen, mit relativen Anteilen von Y und Y-Schätzer erstellen
# für Testdaten resultiert folgende Accuracy
glm.accuracy.test = prop.table(table(adult.test %>% select (income, prediction.glm)))
print (paste0("Die Accuracy (Anzahl korrekt klassifiziert / Anzahl Vorhersagen) der logistischen Regression mit dem Testdatensatz beträgt ", round(glm.accuracy.test[1,1] + glm.accuracy.test[2,2],3) ))
# -----------------------------------------------------------------------------------
# Aufgabe 2 b)
# -----------------------------------------------------------------------------------
# Erstelle Modell mit cross-validation und 10-fold
# alpha = 1 ->  es wird nur der l1 Regalusierungsterm verwendet
# das entspricht einem reinen Lasso-Term
# in der Folge gäbe es die Möglichkeiten ein Lamda-Vector zu verwenden um
# einen manuellen Bereich für die Lamda-Werte mitzugeben (Regularisierungsparameter)
# Je grösser der Lambda-Parameter, desto stärker werden zusätzliche Terme im Modell penalisiert
# Weiter könnten mehere Modelle mit unterschiedlichen alpha-Werten ausprobiert werden.
# Dieser bestimmt, wie stark L1 und L2 Regualisierung angewendet wird. (Lasso vs. Ridge)
glmnet.fit <- cv.glmnet(X, Y, family = "binomial", 
                        alpha = 0, type.measure = 'class')
# print (glmnet.fit)

# if_else(Y == ">50K",1,0)
# print(glmnet.fit)
glmnet.predict.train <- predict(glmnet.fit,
                                 newx = X,
                                 s = "lambda.min",
                                type= "response")
glmnet.roc.pred.train <- ROCR::prediction(predictions = glmnet.predict.train, labels = Y)
# Performance-Tabelle erstellen 
# in der Aufgabestellung wird nach der Accuracy gefragt. Darum definiere ich den Measure = "acc"
glmnet.roc.per.train <- ROCR::performance(glmnet.roc.pred.train, measure = 'acc')
# ich bestimme den idealen Cutoff, nach Accuracy-optimiert
# Weise den Threshold einer Variable zu
glmnet.threshold.acc <- first(glmnet.roc.per.train@x.values[[1]][ which(max(glmnet.roc.per.train@y.values[[1]]) == glmnet.roc.per.train@y.values[[1]])])
print("----------glmnet, logistische Regression mit Cross-Validation-------")
print(paste0("Nach Accuracy optimierter Cutoff für cv liegt bei ", round(glmnet.threshold.acc,3) ) )
# Y wird nun mit dem threshold geschätzt und mit den Testdaten
# Predictions und Thresholds in Klassifikation Umwandeln
glmnet.pred.test = predict(glmnet.fit, newx = data.matrix(adult.test[varnames.x]),
                           s = "lambda.min",
                           type = "response")
adult.test$prediction.glmnet = if_else(glmnet.pred.test > glmnet.threshold.acc, ">50K", "<=50K")
# Kontingez-Tabelle erstellen, mit relativen Anteilen von Y und Y-Schätzer erstellen
# für Testdaten resultiert folgende Accuracy
glmnet.accuracy.test = prop.table(table(adult.test %>% select (income, prediction.glmnet)))
print (paste0("Die Accuracy (Anzahl korrekt klassifiziert / Anzahl Vorhersagen) der logistischen Regression, mit dem Testdatensatz beträgt ", round(glmnet.accuracy.test[1,1] + glmnet.accuracy.test[2,2],3) ))
# -----------------------------------------------------------------------------------
# Antwort Frage 2b)
# -----------------------------------------------------------------------------------
# Die Accuracy des Cross-Validation Modells ist schlechter als das herkömmliche GLM-Modell
# Um ein Overfitting zu verhindern wird bei der Regualisierung mit einer Penalisisuîerung der
# Prädiktoren gearbeitet. Unwichtige Prädiktoren werden weniger stark berücksichtigt oder gänzlich
# ignoriert, je nach Lambda-Wert. Dadurch geht Genauigkeit verloren.
# Bei homogenen Daten, bei denen die Testdaten die gleiche Struktur
# aufweisen liegt, in der Regularisierung kein Vorteil, da es kein Overfitting gibt.
# Der Nachteil der Regularisierung überwiegt die Vorteile.
# -----------------------------------------------------------------------------------
# Aufgabe 3 a)
# -----------------------------------------------------------------------------------
print("----------Random Forest Modell-------")
# Anpassung des Random Forest Modells
# ntree ist hyperparameter
# ich werde einen Teil der daten für das Hyperparameter-Tuning
accuracy = data.frame (ntree = 0, acc = 0)
randomforest.models = list()
print("Trainiere auf Trainingsdatensatz und ermittle Acc auf Tuning-Datensatz")
ntree.grid = c(20, 30, 50, 100, 150, 200, 300, 400, 500, 600, 700)
print(paste0("Modelle mit folgenden ntrees trainiert: ", paste0(ntree.grid, collapse = "," ) ))
# Habe den folgenden Code mit obigen Werten ausgeführt und die Resultate unten
# erhalten, auf den Tuning-Daten
# In der Folge werde ich gleich den Wert, den ich wähle einsetzen, damit der Code
# schneller durchläuft
# ntree       acc
# 1      0 0.0000000
# 2     20 0.8500493
# 3     30 0.8516935
# 4     50 0.8520224
# 5    100 0.8536666
# 6    150 0.8520224
# 7    200 0.8536666
# 8    300 0.8553108
# 9    400 0.8533377
# 10   500 0.8543242
# 11   600 0.8549819
# 12   700 0.8549819
ntree.grid = c(30)
print(paste0("Verwende den Wert ntree: ", paste0(ntree.grid, collapse = "," ) ))
for (ntree in ntree.grid){
  # training mit Testdaten
  randomforest.model <- randomForest(income ~ . , data = adult.train, ntree = ntree)
  # Vorhersage mit Validierungsdatensatz
  randomforest.predictions.tune <- predict(randomforest.model, newdata = adult.tune)
  # Auswertung der Vorhersagen auf dem Validierungsdatensatz
  kons.table <- prop.table(table(randomforest.predictions.tune, adult.tune$income))
  # Accuracy-Werte in dataframe speichern
  accuracy = accuracy %>% union_all(data.frame(ntree = ntree, acc = kons.table[1,1] + kons.table[2,2]))
}
# -----------------------------------------------------------------------------------
# Aufgabe 3 a) Resultat auf Testdaten ermitteln, mit ntree = 30
# -----------------------------------------------------------------------------------
randomforest.model <- randomForest(income ~ . , data = adult.train, ntree = 30)
# Vorhersage mit Validierungsdatensatz
randomforest.predictions.test <- predict(randomforest.model, newdata = adult.test)
# Auswertung der Vorhersagen auf dem Validierungsdatensatz
kons.table <- prop.table(table(randomforest.predictions.test, adult.test$income))
print(paste0("Random Forest erreicht eine Accuracy auf den Testdaten von: ", round(kons.table[1,1] + kons.table[2,2],3) ))

# -----------------------------------------------------------------------------------
# Aufgabe 3 b) Modell mit XGBoost
# -----------------------------------------------------------------------------------
print("----------XGBoost Modell-------")
# Definiere die Parameter für das XGBoost-Modell
# damit soll exemplarisch die Hyperparameter-Optimierung aufgezeigt werden
# Optimiere in mehreren Durchläufen die Parameter
# Erste Runde
# var.depth = c(3,6,9)
# var.eta = c(1,0.9,0.5, 0.1, 0.01, 0.001)
# var.nrounds = c(50,100,150)
print("----------Hyperparameter werden in Grid optimiert-------")
# Folgende Modelle sind vielversprechen (tiefe depth, tiefe eta und hohe accuracy)
# Etnscheide für das Modell 1
# depth eta nrounds threshold       acc
# 1     3 0.1     100 0.4810483 0.8500493
# 2     3 0.1     150 0.4810483 0.8526800
var.depth = c(3)
var.eta = c(0.1)
var.nrounds = c(150)
xgb.grid <- expand.grid(var.depth, var.eta, var.nrounds)
print(paste0("Folgende Werte wurden getestet: depth = ", paste0(var.depth, 
  collapse = ",", ", eta: ", paste0(var.eta, collapse = ","), ", nrounds: " ), 
  paste0(var.nrounds, collapse = ","), "!" ))
accuracy = data.frame(depth = 0, eta = 0, nrounds = 0, threshold = 0, acc = 0)
models <- list()
for(i in 1:nrow(xgb.grid)){
  # 
  params <- list(
    objective = "binary:logistic",  # Binäre Klassifikation
    max_depth = xgb.grid$Var1[i],  # Maximale Tiefe der Bäume
    eta = xgb.grid$Var2[i] # Lernrate
  )
  # Trainiere das XGBoost-Modell
  xgb.model <- xgb.train(params = params, nrounds = xgb.grid$Var3[i] , data = xgbmatrix.train)
  xgb.predict.train <- predict(xgb.model, newdata = xgbmatrix.train)
  xgb.roc.pred.train <- ROCR::prediction(predictions = xgb.predict.train, labels = adult.train$income )
  xgb.roc.per.train <- ROCR::performance(xgb.roc.pred.train, measure = 'acc')
  xgb.threshold.acc <- first(xgb.roc.per.train@x.values[[1]][ which(max(xgb.roc.per.train@y.values[[1]]) == xgb.roc.per.train@y.values[[1]])])
  
  # Mache Vorhersagen mit dem trainierten Modell
  xgb.predict.tune <- predict(xgb.model, newdata = xgbmatrix.tune)
  xgb.roc.pred.tune <- ROCR::prediction(predictions = xgb.predict.tune, labels = adult.tune$income )
  # Performance-Tabelle erstellen 
  # in der Aufgabestellung wird nach der Accuracy gefragt. Darum definiere ich den Measure = "acc"
  xgb.roc.per.tune <- ROCR::performance(xgb.roc.pred.tune, measure = 'acc')
  # ich bestimme den idealen Cutoff, nach Accuracy-optimiert
  # Weise den Threshold einer Variable zu
  accuracy <- accuracy %>% union_all(data.frame(depth = xgb.grid$Var1[i], eta = xgb.grid$Var2[i], 
                                                nrounds = xgb.grid$Var3[i], threshold = xgb.threshold.acc,
                                                acc = max(xgb.roc.per.tune@y.values[[1]])))
  models[[paste0("depth",xgb.grid$Var1[i],"eta",xgb.grid$Var2[i],"nrounds",xgb.grid$Var3[i])]] <- xgb.model
}
# Verwende ersten Threshold
xgb.threshold.acc <- first(accuracy %>% filter (depth == var.depth[1] & eta == var.eta[1] & nrounds == var.nrounds[1]))$threshold
# verwende erstes Modell
xgb.predict.test <- predict(models[[1]], newdata = xgbmatrix.test)
xgb.roc.pred.test <- ROCR::prediction(predictions = xgb.predict.test, labels = adult.test$income )
xgb.roc.per.test <- ROCR::performance(xgb.roc.pred.test, measure = 'acc')

print(paste0("Nach Accuracy optimierter Cutoff für xgboost liegt bei ", round(xgb.threshold.acc,3) ) )
# Kontingez-Tabelle erstellen, mit relativen Anteilen von Y und Y-Schätzer erstellen
# für Testdaten resultiert folgende Accuracy
adult.test$prediction.xgb = if_else(xgb.predict.test > xgb.threshold.acc, ">50K", "<=50K")
xgb.accuracy.test = prop.table(table(adult.test %>% select (income, prediction.xgb)))
print (paste0("Die Accuracy (Anzahl korrekt klassifiziert / Anzahl Vorhersagen) des XGB-Modells, mit dem Testdatensatz beträgt ", round(glm.accuracy.test[1,1] + glm.accuracy.test[2,2],3) ))
# Aufgabe 4
print("--------------------Neuronales Netz-------------------")

# Ich verwende eine Modell mit einem Output-Neuron (1:falls Y =1, 0:falls Y=0)
# Der Input Layer erhält 11 Neuronen, für jeden Prädiktor einen
# Als optimizer verwende ich "adam", er soll Robust für Hyperparameter-Veränderungen sein
# Ausserde, scheint er populär und gut getestet zu sein
# Erstelle das neuronale Netzwerk
# Da ich nur begrenzte Ressourcen habe, wähle ich ein einfaches Modell
# Ich variiere Neuronen im hidden layer
# 
# var.units = c(11, 18, 25, 32, 64)
# var.epochen = c(10, 15, 20)
# > keras.grid
# Var1 Var2      loss  accuracy
# 1    11   10 0.5078264 0.7765638
# 2    18   10 0.6519605 0.7932444
# 3    25   10 0.7177383 0.7944954
# 4    32   10 0.5197251 0.8041701
# 5    64   10 1.1291194 0.7812344
# 6    11   15 0.4781674 0.7943703
# 7    18   15 0.5085082 0.8026272
# 8    25   15 0.6440791 0.7894912
# 9    32   15 0.4412469 0.8008757
# 10   64   15 0.5130056 0.8113011
# 11   11   20 0.6139243 0.7873228
# 12   18   20 0.5382537 0.7967890
# 13   25   20 0.5908346 0.8052961
# 14   32   20 0.5810384 0.7934529
# 15   64   20 0.5588394 0.7953295
# 
# Ich wähle das Modell 32 / 15
var.units = c( 32)
var.epochen = c(15)
keras.grid <- expand.grid(var.units, var.epochen)
keras.grid$loss = 0
keras.grid$accuracy = 0
for (i in 1:nrow(keras.grid) ){ 
  model <- keras_model_sequential()
  model %>%
    layer_dense(units = keras.grid$Var1[i], activation = "relu", input_shape = c(11)) %>%
    layer_dense(units = 1, activation = "sigmoid")

# Kompiliere das Modell
  model %>% compile(
    loss = "binary_crossentropy",
    optimizer = "adam",
    metrics = c("accuracy"))

# Trainiere das Modell
  model %>% fit(
    X, Y,
    epochs = keras.grid$Var2[i],
    batch_size = 32)

# Evaluierung des Modells auf den Testdaten
  evaluation <- model %>% evaluate(
    X.tune, Y.tune,
    batch_size = 32)
  keras.grid$loss[i] <- evaluation[1]
  keras.grid$accuracy[i] <- evaluation[2]
}
# Ermittle Accuracy auf Testdaten
keras.evaluation <- model %>% evaluate(
  X.test, Y.test,
  batch_size = 32)
print (paste0("Die Accuracy (Anzahl korrekt klassifiziert / Anzahl Vorhersagen) des Keras-Modelles, mit dem Testdatensatz beträgt ", round(keras.evaluation[2] ,3) ))

# > sessionInfo()
# R version 4.2.3 (2023-03-15 ucrt)
# Platform: x86_64-w64-mingw32/x64 (64-bit)
# Running under: Windows 10 x64 (build 19045)
# 
# Matrix products: default
# 
# locale:
#   [1] LC_COLLATE=German_Switzerland.1252  LC_CTYPE=German_Switzerland.1252   
# [3] LC_MONETARY=German_Switzerland.1252 LC_NUMERIC=C                       
# [5] LC_TIME=German_Switzerland.1252    
# 
# attached base packages:
#   [1] stats     graphics  grDevices utils     datasets  methods   base     
# 
# other attached packages:
#   [1] keras_2.11.1         randomForest_4.7-1.1 xgboost_1.7.5.1      glmnet_4.1-7        
# [5] Matrix_1.5-3         tidyr_1.3.0          dplyr_1.1.2          ROCR_1.0-11         
# 
# loaded via a namespace (and not attached):
#   [1] Rcpp_1.0.10       pillar_1.9.0      compiler_4.2.3    iterators_1.0.14  base64enc_0.1-3  
# [6] tools_4.2.3       zeallot_0.1.0     digest_0.6.31     tibble_3.2.1      lifecycle_1.0.3  
# [11] jsonlite_1.8.4    evaluate_0.21     lattice_0.20-45   pkgconfig_2.0.3   png_0.1-8        
# [16] rlang_1.1.1       foreach_1.5.2     cli_3.6.1         rstudioapi_0.14   yaml_2.3.7       
# [21] xfun_0.39         fastmap_1.1.1     withr_2.5.0       knitr_1.43        generics_0.1.3   
# [26] vctrs_0.6.2       rappdirs_0.3.3    tidyselect_1.2.0  rprojroot_2.0.3   grid_4.2.3       
# [31] glue_1.6.2        reticulate_1.29   data.table_1.14.8 here_1.0.1        R6_2.5.1         
# [36] fansi_1.0.4       survival_3.5-3    rmarkdown_2.21    purrr_1.0.1       magrittr_2.0.3   
# [41] whisker_0.4.1     splines_4.2.3     codetools_0.2-19  tfruns_1.5.1      htmltools_0.5.5  
# [46] shape_1.4.6       tensorflow_2.11.0 utf8_1.2.3        tinytex_0.45     
