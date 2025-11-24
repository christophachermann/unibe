###############################################################################
## CAS SDS 2022-2023, IMSV, Universitaet Bern
## Modul "Einfuehrung in die Klassifikation"
## Loesung Serie 1
###############################################################################

## Aufgabe 3 ##################################################################
library(caret)
library(palmerpenguins)


## (a)
summary(penguins)


## (b)
pct <- 100 * proportions(table(penguins$species))
cbind(N=table(penguins$species), Prozent=round(pct, 2))


## (c)
x.var <- c("bill_length_mm",
           "bill_depth_mm",
           "flipper_length_mm",
           "body_mass_g")
x <- penguins[, x.var]
y <- penguins$species

scales <- list(x=list(relation="free"), y=list(relation="free"))
featurePlot(x=x, y=y, plot="box", scales=scales)


## (d)
featurePlot(x=x, 
            y=y, 
            plot="density", 
            scales=scales, 
            auto.key=list(columns=3))

library(ggplot2)
ggplot(penguins[!is.na(penguins$body_mass_g), ], 
       aes(y=body_mass_g, x=species, col=sex)) +
  geom_boxplot() +
  theme(legend.position = "top") 


## (e)
featurePlot(x=x[complete.cases(x), ],
            y=y[complete.cases(x)],
            plot="ellipse",
            auto.key=list(columns=3))


## Aufgabe 4 ##################################################################
## (a)
x.var <- c("bill_length_mm",
           "bill_depth_mm",
           "flipper_length_mm",
           "body_mass_g")
y.var <- 'species'
penguins_nona <- penguins[, c(x.var, y.var)]
penguins_nona <- penguins_nona[complete.cases(penguins_nona), ]
dim(penguins) - dim(penguins_nona)


## (b)
metric <- "Accuracy"
control <- trainControl(method="cv", number=10)

set.seed(42)
fit.lda <- train(species~., 
                 data=penguins_nona, 
                 method="lda", 
                 metric=metric, 
                 trControl=control)
# QDA
set.seed(42)
fit.qda <- train(species~., 
                 data=penguins_nona, 
                 method="qda", 
                 metric=metric, 
                 trControl=control)
# RDA
set.seed(42)
fit.rda <- train(species~., 
                 data=penguins_nona, 
                 method="rda", 
                 metric=metric, 
                 trControl=control)
# kNN
set.seed(42)
fit.knn <- train(species~., 
                 data=penguins_nona, 
                 method="knn", 
                 metric=metric, 
                 trControl=control)


## (c)
print(fit.lda)
print(fit.qda)
print(fit.rda)
print(fit.knn)


## (d)
results <- resamples(list(LDA=fit.lda, 
                          QDA=fit.qda, 
                          RDA=fit.rda, 
                          KNN=fit.knn))
summary(results)

# Visualisierung
dotplot(results)


## (e)
set.seed(42)
fit.lda.loo <- train(species~., 
                     data=penguins_nona, 
                     method="lda", 
                     metric=metric, 
                     trControl=trainControl(method="LOOCV"))
fit.lda.loo


## (f)
set.seed(42)
train_index <- createDataPartition(penguins_nona$species, 
                                   p=0.80, 
                                   list=FALSE)
train <- penguins_nona[train_index,]
test <- penguins_nona[-train_index,]
c(n.train=nrow(train), n.test=nrow(test))

fit.lda.train <- train(species~., 
                       data=train, 
                       method="lda", 
                       metric=metric, 
                       trControl=control)

predictions.lda <- predict(fit.lda.train, newdata=test)

confusionMatrix(data=predictions.lda, 
                reference=test$species)


## Aufgabe 5 ##################################################################
## (a)
set.seed(42)
kNNGrid <- expand.grid(k = seq(1, 20, 1))
fit.knn <- train(species~., 
                 data=penguins_nona, 
                 method="knn", 
                 metric=metric, 
                 trControl=control,
                 tuneGrid=kNNGrid)
fit.knn
ggplot(fit.knn) + theme(legend.position = "top")


## (b)
set.seed(42)
rdaGrid <- expand.grid(lambda = seq(0, 1, 0.1), 
                       gamma = seq(0, 1, 0.1))
fit.rda.grid <- train(species~.,
                      data=penguins_nona, 
                      method="rda", 
                      metric=metric, 
                      trControl=control,
                      tuneGrid=rdaGrid)
fit.rda.grid 
ggplot(fit.rda.grid)  + theme(legend.position = "top")


## (c)
set.seed(42)
control <- trainControl(method = "cv",
                        search = "random")
fit.rda.rand <- train(species~., 
                      data=penguins_nona, 
                      method="rda", 
                      metric=metric, 
                      tuneLength = 121,
                      trControl=control)
#fit.rda.rand 
ggplot(fit.rda.rand) + theme(legend.position = "top")
###############################################################################