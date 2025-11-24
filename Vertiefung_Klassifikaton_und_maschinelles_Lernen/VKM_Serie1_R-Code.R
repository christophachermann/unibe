# --------------------------------------------------------------
#  CAS in Statistical Data Science 2022-2023
#  Modul: Vertiefung Klassifikation und maschinelles Lernen
#
#  Serie 1 - ROC-Kurven; Regularisierungs-Methoden;
#            Baumbasierte Methoden; Keras-Installation
# --------------------------------------------------------------



#############
# Aufgabe 1 #
#############

####
# a)

# install.packages('ISLR') # Falls noch nicht installiert
library(ISLR)
?Caravan
head(Caravan)
str(Caravan)

ct <- table(Caravan$Purchase)
cbind(N = ct, Prozent = round(100* prop.table(ct), 2))


####
# b)

# Trainings- und Testdaten
test.index <- 1:1000
train.X <- Caravan[-test.index, !names(Caravan) %in% c('Purchase')]
test.X <- Caravan[test.index, !names(Caravan) %in% c('Purchase')]
train.Y <- Caravan[-test.index, 'Purchase']
test.Y <- Caravan[test.index, 'Purchase']
# Verteilung von Y in Trainings- und Testdaten
c(train = mean(train.Y == 'Yes'), test = mean(test.Y == 'Yes'))


####
# c)

# Logistische Regression
glm.fit <- glm(Purchase~., data = Caravan, family = binomial,
                subset = -test.index)

glm.fit
summary(glm.fit)

# Vorhersage für Testdaten
glm.prob <- predict(glm.fit, Caravan[test.index, ], type='response')
glm.pred <- ifelse(glm.prob > .5, 'Yes', 'No')
table(true = test.Y, prediction = glm.pred)


####
# d)

# Vorhersage für Trainingsdaten (Reklassifizierung)
glm.train.prob <- predict(glm.fit, Caravan[-test.index,],
                        type='response')

# install.packages('ROCR')
library(ROCR)
pred <- prediction(predictions = glm.train.prob, labels = train.Y)
perf <- performance(pred, measure = 'tpr', x.measure = 'fpr')
plot(perf, colorize=TRUE)
segments(x0=0, y0=0, x1=1, y1=1, lty='dotted')

auc <- performance(pred, measure = 'auc')
(auc <- auc@y.values[[1]])

# Sensitivität, Spezifität und Cutoff extrahieren
# str(perf)
alpha = unlist(perf@alpha.values) # Cutoff
tpr = unlist(perf@y.values) # Sensitivität
fpr = unlist(perf@x.values) # 1 - Spezifität
roc <- data.frame(cutoff = alpha,
Sens = tpr,
Spez = 1 - fpr)
head(roc)

# Kleinster Cutoff, für den Sens > Spez
intersect <- which(roc$Sens > roc$Spez)[1]
roc[intersect, ]

# Vorhersage für Testdaten mit dem Schwellenwert 0.060222
glm.pred <- ifelse(glm.prob > roc$cutoff[intersect],
                'Yes', 'No')
table(true = test.Y, prediction = glm.pred)


####
# e)

glm.pred <- ifelse(glm.prob > 0.3, 'Yes', 'No')
table(true = test.Y, prediction = glm.pred)



#############
# Aufgabe 2 #
#############

####
# a)

# install.packages(c("glmnet", "pvclass"))
library(glmnet)
library(pvclass)
data(buerk)

# Definiere Matrix X und Vektor y
x.names <- names(buerk)[1:21]
X <- data.matrix(buerk[x.names])
y <- buerk$mortal

# 10-fold CV fit Lasso ( <==> alpha = 1, default value)
set.seed(42)
cvfit <- cv.glmnet(X, y,
    family = 'binomial',
    type.measure = 'class')
print(cvfit)


####
# b)

set.seed(42)
foldid <- sample(1:10, size = length(y), replace = TRUE)

cv1.0 <- cv.glmnet(X, y, foldid = foldid, alpha = 1,
            family = 'binomial', type.measure = 'class')
cv.75 <- cv.glmnet(X, y, foldid = foldid, alpha = 0.75,
            family = 'binomial', type.measure = 'class')
cv.50<- cv.glmnet(X, y, foldid = foldid, alpha = 0.5,
            family = 'binomial', type.measure = 'class')
cv.25 <- cv.glmnet(X, y, foldid = foldid, alpha = 0.25,
            family = 'binomial', type.measure = 'class')
cv0.0<- cv.glmnet(X, y, foldid = foldid, alpha = 0,
            family = 'binomial', type.measure = 'class')

plot(cv0.0)

print(cv0.0)


####
# c)

prints <- function (x, ...) {
    optlams = c(x$lambda.min, x$lambda.1se)
    which = match(optlams, x$lambda)
    mat = with(x, cbind(optlams, cvm[which], cvsd[which],
        nzero[which]))
    dimnames(mat) = list(c('min', '1se'),
                        c('Lambda', 'Measure', 'SE', 'Nonzero'))
    mat = data.frame(mat, check.names = FALSE)
    return(mat)
}

results <- data.frame(rbind(prints(cv1.0), prints(cv.75),
                    prints(cv.50), prints(cv.25),
                    prints(cv0.0)))
results$alpha <- rep(c(1,0.75,0.5,0.25,0), each = 2)
results$model <- rep(c('min', '1se'), times = 5)
results <- results[order(results$model, results$Measure), ]
print(results, row.names = FALSE)



#############
# Aufgabe 4 #
#############

####
# a)

# install.packages('ISLR')
library(ISLR)
?Carseats


####
# b)

High <- ifelse(Carseats$Sales <= 8, 'No', 'Yes')
High <- as.factor(High)
CS <- data.frame(Carseats, High)


####
# c)

set.seed(42)

train <- sample(nrow(CS), 280)
CS.train <- CS[train, ]
CS.val <- CS[-train, ]


####
# d)

# install.packages('tree')
library(tree)
tree1 <- tree(High ~ . - Sales, data = CS.train)
# summary(tree1)


plot(tree1)
text(tree1, cex = 0.9)


####
# e)

tree2 <- tree(High ~ . - Sales, data = CS.train,
                minsize = 1, mindev = 0)
# summary(tree2)


####
# f)

set.seed(11) # für die Reproduzierbarkeit
cv <- cv.tree(tree2, FUN = prune.misclass)
# cv


####
# g)

tree3 <- prune.misclass(tree2, best = 17)
# summary(tree3)


####
# h)

summary(tree1)
summary(tree2)
summary(tree3)

pred.val.tree1 <- predict(tree1, CS.val, type = 'class')
 tab.pred.val.tree1 <- table(CS.val$High, pred.val.tree1,
                            dnn = c('true', 'prediction'))
prop.table(tab.pred.val.tree1, 1)

pred.val.tree2 <- predict(tree2, CS.val, type = 'class')
tab.pred.val.tree2 <- table(CS.val$High, pred.val.tree2,
                            dnn = c('true', 'prediction'))
prop.table(tab.pred.val.tree2, 1)

pred.val.tree3 <- predict(tree3, CS.val, type = 'class')
tab.pred.val.tree3 <- table(CS.val$High, pred.val.tree3,
                            dnn = c('true', 'prediction'))
prop.table(tab.pred.val.tree3, 1)

mean(CS.val$High != pred.val.tree1) # 0.25
mean(CS.val$High != pred.val.tree2) # 0.25833
mean(CS.val$High != pred.val.tree3) # 0.20833


####
# i)

# install.packages('randomForest')
library(randomForest)

# Bagging
set.seed(1) # Reproduzierbarkeit
bag <- randomForest(High ~ . -Sales, data = CS.train, mtry = 10)
bag

# Random Forest
set.seed(2) # Reproduzierbarkeit
rF <- randomForest(High ~ . -Sales, data = CS.train)
rF

pred.val.bag <- predict(bag, CS.val, type = 'class')
tab.pred.val.bag <- table(CS.val$High, pred.val.bag,
                            dnn = c('true', 'prediction'))
prop.table(tab.pred.val.bag, 1)

pred.val.rF <- predict(rF, CS.val, type = 'class')
tab.pred.val.rF <- table(CS.val$High, pred.val.rF,
                            dnn = c('true', 'prediction'))
prop.table(tab.pred.val.rF, 1)

mean(CS.val$High != pred.val.tree1) # 0.25
mean(CS.val$High != pred.val.tree2) # 0.258
mean(CS.val$High != pred.val.tree3) # 0.208
mean(CS.val$High != pred.val.bag) # 0.183
mean(CS.val$High != pred.val.rF) # 0.192




