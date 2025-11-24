# ----------------------------------------------
#  CAS-SDS 2020-2021
#  Modul: Lineare Modelle 
#  Serie 7 - Modifikation der Modellgleichung
#
#  Kathrin Weyermann (NDS 2012-2013)
# ----------------------------------------------

#############
# Aufgabe 1 #
#############
install.packages('AER')
library(AER)
data(HousePrices)

####
# a) 
summary(HousePrices)
str(HousePrices)

####
# b) 
summary(fit <- lm(price ~ ., data = HousePrices))

####
# c)
HousePrices[1,]      		   
house1 <- HousePrices[1,2:12]         # Alle Merkmale des 1. Hauses ohne tatsächlichen price (42000 CAD)
predict(fit, house1)                  # Vorhersage ergibt 66037.98 CAD


#############
# Aufgabe 2 #
#############
####
# a) 
summary(fit.logL <- lm(price ~ . -lotsize + log(lotsize), data = HousePrices))

####
# b) 
summary(fit.logP <- lm(log(price) ~ . , data = HousePrices))
fit.logP$coefficients[2]                      # Modellparameter von 'lotsize'
price1hut <- predict(fit.logP, house1)        # Vorhersage für log(price) ergibt 11.06 CAD
exp(price1hut)                                # Vorhersage für price ergibt 63359.5 CAD

####
# c)
summary(fit.log <- lm(log(price) ~ . -lotsize + log(lotsize), data = HousePrices))
fit.log$coefficients[12]

#############
# Aufgabe 3 #
#############
####
# c)
summary(fit)                                  # Modell aus A1
summary(fit.q <- lm(price ~ . + I(lotsize^2), data =  HousePrices))
fit$coefficients - fit.q$coefficients[1:12]   # Differenz der Koeffizienten, falls in beiden Modellen vorhanden

####
# e)
house3 <- house1
house4 <- house1
house5 <- house1
house3['lotsize'] <- 3000
house4['lotsize'] <- 4000
house5['lotsize'] <- 5000
predict(fit.q, house4) - predict(fit.q, house3) # 4675.302 CAD
predict(fit.q, house5) - predict(fit.q, house4) # 4337.644 CAD d.h. Effekt nimmt ab


#############
# Aufgabe 4 #
#############
####
# c) 
summary(fit.i <- lm(price ~ . + lotsize:prefer, data = HousePrices) )
