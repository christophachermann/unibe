# ----------------------------------------------------------
#  CAS-SDS 2020-2021
#  Modul: Lineare Modelle 
#  Serie 6 - Dummykodierung, Kontraste, Matrix-Schreibweise
#
#  Kathrin Weyermann (NDS 2012-2013)
# ----------------------------------------------------------


#############
# Aufgabe 1 #
#############

library(Hmisc)
set.seed(12)	# Damit Sie unser Ergebnis reproduzieren können
group <- factor(rep(LETTERS[1:4], each = 20))
efficacy <- rnorm(80, sd = 10,
		mean = rep(c(10, 10, 15, 30), each = 20))

# Univariat
summary(group)
summary(efficacy)

# Bivariat
summary(efficacy~group)
tapply(efficacy, group, sd)
boxplot(efficacy~group)

####
# a) Treatmentkontraste. A ist Plazebo
contrasts(group) <- "contr.treatment"
fit.treatment <- lm(efficacy~group)
summary(fit.treatment)

####
# b) Summenkontraste. Personen mit verschiedenem Schweregrad
contrasts(group) <- "contr.sum"
fit.sum <- lm(efficacy~group)
summary(fit.sum)

####
# c) Helmertkontraste. Vier verschiedene Dosierungen
contrasts(group) <- "contr.helmert"
fit.helmert <- lm(efficacy~group)
summary(fit.helmert)

####
# d) Polynomiale orthogonale Kontraste. Vier verschiedene Dosierungen
contrasts(group) <- "contr.poly"
fit.poly <- lm(efficacy~group)
summary(fit.poly)



#############
# Aufgabe 2 # Achtung : H wird zu gross, kann nicht ausgegeben werden
#############
daten <- read.table('./Versicherung_Rechungsanzahl.txt', header = TRUE)
daten$weiblich  <- factor(daten$weiblich)
daten[1:5,]
str(daten)

####
# a) Design-Matrix
X <- model.matrix(rechnungsanzahl~., data = daten)
dim(X)

####
# b) Kleinste-Quadrate-Schätzer (Modellparameter)
betaHut <- solve(t(X)%*%X)%*%t(X)%*%daten$rechnungsanzahl
betaHut

####
# c) Hutmatrix 
H <- X%*%solve(t(X)%*%X)%*%t(X)

####
# d) Drei gefittete Werte 
YHut <- X%*%betaHut
YHut[1:3]
# direkt: 
(X%*%betaHut)[1:3]
