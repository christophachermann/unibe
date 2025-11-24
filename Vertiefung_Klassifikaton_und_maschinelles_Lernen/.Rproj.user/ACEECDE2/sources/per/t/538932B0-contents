# Beispiel-Datensatz
x <- c(1, 2, 3, 4, 5)    # Variable X
y <- c(2, 4, 6, 8, 10)   # Variable Y
z <- c(3, 6, 9, 12, 15)  # Variable Z

# Erzeuge eine Datenmatrix
data <- cbind(x, y, z)
data
# Berechne die Kovarianzmatrix
cov_matrix <- cov(data)

# Ausgabe der Kovarianzmatrix
print(cov_matrix)

# Invertiere die Kovarianzmatrix
inv_cov_matrix <- solve(cov_matrix)

# Ausgabe der inversen Kovarianzmatrix
print(inv_cov_matrix)


# Manuelle covariance rechnen zwischen x und y
sum((data[,1] - mean(data[,1]))*(data[,2] - mean(data[,2]))) / sqrt(sum(((data[,1] - mean(data[,1]))^2))) * sqrt(sum(((data[,2] - mean(data[,2]))^2)))


library(keras)
library(tidyverse)
tensorflow::set_random_seed(42)



# sequenz für X erstellen
x=seq(-10, 10, by=0.01)
x.sigmoid <- 1/(1+exp(-x))
plot (x, x.sigmoid)
p <- seq(0,1,0.001)
# p <- x.sigmoid
p.logit <- log(p/(1-p))
plot(p, p/(1-p))
plot (p, p.logit)
plot(x, p.logit)
plot(x.sigmoid, p.logit)
# Funktion definieren
f <- function(x, y) {
  result <- x^2 + y^3
  return(result)
}

# Partielle Ableitung nach x berechnen
partial_derivative <- function(x, y) {
  df_dx <- 2*x
  return(df_dx)
}

# Testwerte
x <- 2
y <- 3

# Partielle Ableitung berechnen
result <- partial_derivative(x, y)

# Ausgabe
print(result)

