# ----------------------------------------------
#  CAS-DAS 2020-2021
#  Modul: Lineare Modelle 
#  Serie 8 - Aussagen über die Population
#
#  Kathrin Weyermann (NDS 2012-2013)
# ----------------------------------------------


#############
# Aufgabe 2 #
#############
abstimmung <- read.table('./Abstimmung.txt', header = TRUE)
head(abstimmung)
summary(abstimmung)

####
# a) 
# Exakt
x <- round(mean(abstimmung$pro) * length(abstimmung$pro));x  #Gerundete Anzahl 'Erfolge' in Bernoulli-Experiment
binom.test(x,600)

# Approx via lin.Modell ohne Kovariablen
confint(lm(abstimmung$pro ~ 1))

####
# b) 
summary(fit <- lm(pro ~sprache + lage + einkommen, data = abstimmung))
confint(fit)


####
# d) 
drop1(fit, test = 'F')

####
# e) 
new.data <- data.frame(lage = 'A: stadt', sprache = 'deutsch', einkommen = 6)
predict(fit, new.data, interval = 'c') # KI für Mittelwert aller solchen Objekte
predict(fit, new.data, interval = 'p') # PI für spezielles Idividuum

#############
# Aufgabe 3 #
#############
install.packages('AER')
library(AER)
data(HousePrices)

####
# a) 
summary(fit <- lm(log(price) ~ . -lotsize + log(lotsize), data = HousePrices))
confint(fit)

####
# b) 
house1 <- HousePrices[1,2:12]              # Alle Merkmale des 1. Hauses ohne tatsächlichen price (42000 CAD)
exp(predict(fit, house1, interval = 'c'))  # KI für Mittelwert
exp(predict(fit, house1, interval = 'p'))  # Prognoseintervall für Vorhersage

####
# c) 
summary(fit.q <- lm(price ~ . + I(lotsize^2), data =  HousePrices))
summary(fit.ohne <- lm(price ~ . -lotsize , data =  HousePrices))
anova(fit.q, fit.ohne)

####
# d)
#Effekttabelle 
summary(fit.i <- lm(price ~ . + lotsize:prefer, data = HousePrices) )

#Typ-II-ANOVA
drop1(fit.i, test = 'F')

#Typ-I-ANOVA
anova(fit.i)


####
# f)
#Partieller F-Test
summary(fit.ohne <- lm(price ~ . -prefer , data =  HousePrices))
anova(fit.i, fit.ohne)
