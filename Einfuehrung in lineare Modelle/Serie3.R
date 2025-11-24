# ----------------------------------------------
#  Lineare Modelle 
#  Serie 3 - Einweg-ANOVA & Lineare Regression
#
# ----------------------------------------------

#############
# Aufgabe 1 #
#############

#Datenset "Autokauf" mit Variablen 'preis', 'alter' (Faktor)
daten <- read.table('./Auto.txt', header = TRUE)
str(daten)

####
# a)
library(Hmisc)
summary(preis~alter, data=daten)
boxplot(preis~alter, data=daten)

####
# b)
summary(fit <- lm(preis ~ alter, data = daten))

####
# g)
confint(fit)


#############
# Aufgabe 2 #
#############

daten <- read.table('./Caffeine.txt', header = TRUE)
str(daten)
daten$koffein <- daten$dose
daten$koffein[daten$dose > 0] <- 1


####
# a)
summary(fingertaps ~ koffein, data = daten)
lapply(split(daten$fingertaps, daten$koffein), var)
t.test(fingertaps ~ koffein, data = daten, var.equal = TRUE)

# t-Test ist analog F-Test bei Effekt 'dose' 
# F-Test f?r Intercept testet ob dieser von null verschieden ist
summary(fit <- lm(fingertaps ~ koffein, data = daten))

#VARIANTE: t-Test ohne Vorzeichenfehler f?r KI, da Gruppen vertauscht
# daten <- read.table('./Caffeine.txt', header = TRUE)
daten$koffein[daten$dose == 0] <- 1
daten$koffein[daten$dose > 1] <- 0
t.test(fingertaps ~ koffein, data = daten, var.equal = TRUE)



#VARIANTE: t-Test einseitig
t.test(fingertaps ~ koffein, data = daten, var.equal = TRUE,  alternative = "greater")

####
# c)
summary(fit <- lm(fingertaps ~ koffein, data = daten))


####
# e)
confint(fit)
