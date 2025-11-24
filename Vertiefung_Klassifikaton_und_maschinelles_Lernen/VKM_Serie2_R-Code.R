# --------------------------------------------------------------
#  CAS in Statistical Data Science 2022-2023
#  IMSV, Universitaet Bern
#  Modul: Vertiefung Klassifikation und maschinelles Lernen
#
#  Serie 2 - Einführung in neuronale Netze; CNN
# --------------------------------------------------------------



#############
# Aufgabe 2 #
#############

####
# a)

library(tidyverse)		
library(keras)
tensorflow::set_random_seed(42)  # Reproduzierbarkeit

mnist <- dataset_mnist()
train_images <- mnist$train$x
train_labels <- mnist$train$y
test_images <- mnist$test$x
test_labels <- mnist$test$y


####
# b)

class(train_images)
str(train_images)
class(train_labels)
str(train_labels)


####
# c)

par(mar = c(0,0,0,0))
first_seven <- min(which(train_labels == 7))
plot(as.raster(train_images[first_seven, , ], max=255))
par(mar = c(5.1, 4.1, 4.1, 2.1))


####
# d)

train_images <- array_reshape(train_images, c(60000, 28 * 28))
train_images <- train_images / 255
test_images <- array_reshape(test_images, c(10000, 28 * 28))
test_images <- test_images / 255


####
# e)

train_labels <- to_categorical(train_labels)
test_labels <- to_categorical(test_labels)
train_labels[1, ]


####
# f)

network <- keras_model_sequential() %>%
  layer_dense(units = 512, 
              activation = "relu", 
              input_shape = c(28*28)) %>%
  layer_dense(units = 10, 
              activation = "softmax")


####
# g)

network %>% compile(
  optimizer = "rmsprop",
  loss = "categorical_crossentropy",
  metrics = "accuracy")


####
# h)

network


####
# i)

network20 <- clone_model(network)
network20 %>% compile(
  optimizer = "rmsprop",
  loss = "categorical_crossentropy",
  metrics = "accuracy")
history <- network %>% fit(train_images, 
                           train_labels,
                           epochs = 5,
                           batch_size = 128)
history


history20 <- network20 %>% fit(train_images, 
                               train_labels,
                               epochs = 20,
                               batch_size = 128)
history20


####
# j)

metrics <- network %>% evaluate(test_images, test_labels)
metrics
metrics20 <- network20 %>% evaluate(test_images, test_labels)
metrics20


####
# k)

library(caret)
pred <- network %>% predict(test_images) %>% k_argmax() %>% as.array()
cm <- caret::confusionMatrix(data = factor(pred), 
                             reference = factor(mnist$test$y))
round(100 * prop.table(cm$table, margin = 2), 2)


C49 <- which((mnist$test$y == 4) & (pred == 9))
length(C49)  

par(mfrow=c(4,4))
par(mar = c(0,0,0,0), oma = c(1,1,1,1))
for (i in c(1:14)){
  plot(as.raster(mnist$test$x[C49[i], , ], max=255))
}
par(mfrow=c(1,1)) 



#############
# Aufgabe 2 #
#############


library(tidyverse)		
library(keras)
tensorflow::set_random_seed(42)


####
# a)

mnist <- dataset_mnist()
train_images <- mnist$train$x
train_labels <- mnist$train$y
test_images <- mnist$test$x
test_labels <- mnist$test$y
train_images <- array_reshape(train_images, c(60000, 28, 28, 1))
train_images <- train_images / 255
test_images <- array_reshape(test_images, c(10000, 28, 28, 1))
test_images <- test_images / 255
train_labels <- to_categorical(train_labels)
test_labels <- to_categorical(test_labels)


####
# b)

model <- keras_model_sequential() %>%
  layer_conv_2d(filters = 32,
                kernel_size = c(3,3),
                activation = "relu",
                input_shape = c(28, 28, 1)) %>%
  layer_max_pooling_2d(pool_size = c(2,2)) %>%
  layer_conv_2d(filters = 64,
                kernel_size = c(3,3),
                activation = "relu") %>%
  layer_max_pooling_2d(pool_size = c(2,2)) %>%
  layer_conv_2d(filters = 64,
                kernel_size = c(3,3),
                activation = "relu") %>%
  layer_flatten() %>%
  layer_dense(units = 64, activation = "relu") %>%
  layer_dense(units = 10, activation = "softmax")


####
# c)

model %>% compile(optimizer = "adam",
                  loss = "categorical_crossentropy",
                  metrics = c("accuracy"))


####
# d)

history <- model %>% fit(train_images,
                         train_labels,
                         epochs = 15,
                         batch_size = 64)


####
# e)

results <- model %>% evaluate(test_images, test_labels)
results


####
# f)

lenet <- keras_model_sequential() %>%
  layer_conv_2d(filters = 6,
                kernel_size = c(5,5),
                activation = "sigmoid",
                input_shape = c(28, 28, 1),
                padding = "same") %>%
  layer_average_pooling_2d(pool_size = c(2,2),
                           strides = c(2,2)) %>%
  layer_conv_2d(filters = 16,
                kernel_size = c(5,5),
                activation = "sigmoid",
                padding = "same") %>%
  layer_average_pooling_2d(pool_size = c(2,2),
                           strides = c(2,2)) %>%
  layer_flatten() %>%
  layer_dense(units = 120, activation = "relu") %>%
  layer_dense(units = 84, activation = "relu") %>%
  layer_dense(units = 10, activation = "softmax")

lenet %>% compile(optimizer = "adam",
                  loss = "categorical_crossentropy",
                  metrics = c("accuracy"))

lenet_h <- lenet %>% fit(train_images,
                         train_labels,
                         epochs = 15,
                         batch_size = 64)

results_l <- lenet %>% evaluate(test_images, test_labels)
results_l




