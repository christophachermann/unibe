######################################
# Operationstechniken/Komplikationen #
######################################


# Daten

komplikationen <- read.delim('komplikationen.txt')


# Balkendiagramm fuer die beiden Verteilungen

barplot(with(komplikationen, table(technik, komplikat)), beside=TRUE, legend=TRUE,
  xlab='Anzahl Komplikationen', ylab='Häufigkeit')


# Poisson-Modell mit Log-Link
fit <- glm(komplikat ~ technik, family=poisson, data=komplikationen)
summary(fit)


# geschaetzte Komplikationsraten
cbind(komplikationen, fitted(fit))
# bzw. exp(predict(fit))

# Vergleich mit Identitaets-Link ==> gleiche fitted values
fit.id <- glm(komplikat ~ technik, family=poisson(link='identity'), 
  data=komplikationen)
cbind(komplikationen, fitted.log=fitted(fit), fitted.id=fitted(fit.id))

# in beiden Faellen erhaelt man in diesem einfachen Modell 
# die empirischen Mittelwerte:
with(komplikationen, tapply(komplikat, technik, mean))


# approximative 95%-Vertrauensintervalle fuer die Erwartungswerte pro Technik
# log-Link ==> symmetrisch auf der log-Skala, asymmetrisch um die Mittelwerte
pred.fit <- predict(fit, data.frame(technik=c('alt', 'neu')), se.fit=TRUE)
exp(pred.fit$fit)
cbind(unten = exp(pred.fit$fit - qnorm(0.975) * pred.fit$se.fit),
  oben = exp(pred.fit$fit + qnorm(0.975) * pred.fit$se.fit))
# Identitaets-Link ==> symmetrisch um die Mittelwerte
pred.fit.id <- predict(fit.id, data.frame(technik=c('alt', 'neu')), se.fit=TRUE)
pred.fit.id$fit
cbind(unten = pred.fit.id$fit - qnorm(0.975) * pred.fit.id$se.fit,
  oben = pred.fit.id$fit + qnorm(0.975) * pred.fit.id$se.fit)


# Verhaeltnis der Komplikationsraten
exp(coef(fit)['technikneu'])

# approximatives 95%-VI fuer das Verhaeltnis (Wald-VI, transformiert)
exp(coef(fit)['technikneu'] 
  + c(-1, 1) * qnorm(0.975) * sqrt(vcov(fit)['technikneu', 'technikneu']))

# Profile-Likelihood-VI (andere Approximation)
exp(confint(fit)['technikneu',])


# Umgang mit Overdispersion: Quasi-Poisson-Modell
# (hier wenig sinnvoll - nur zu Demonstrationszwecken...)

fit.qp <- glm(komplikat ~ technik, family=quasipoisson, data=komplikationen)
summary(fit.qp)
# verwendeter Schaetzer fuer phi: Pearson-Statistik / df
sum(residuals(fit, type='pearson')^2)/fit$df.residual
# (ergibt hier sogar Underdispersion...)

# alternativer Schaetzer fuer phi: Deviance / df
summary(fit.qp, dispersion=deviance(fit.qp)/fit.qp$df.residual)
# auch direkt mit dem Poisson-Fit moeglich:
summary(fit, dispersion=deviance(fit)/fit$df.residual)



####################################################
# Approximation des Logit-Links durch den Log-Link #
####################################################


pi <- seq(0, 1, 0.002)
plot(pi, log(pi/(1-pi)), type='l', lwd=2, ylab='')
lines(pi, log(pi), col='red', lwd=2, lty='dashed')
legend('topleft', col=c('black', 'red'), lwd=2, lty=c('solid', 'dashed'),
  c('logit(pi)', 'log(pi)'))



###############################
# Autohaftpflichtversicherung #
###############################


# Daten

autoversicherung <- read.delim('autoversicherung.txt')


# pi-Hut: Schadensrate pro Police

with(autoversicherung, nschaeden/npolicen)


# Poisson-Approximation

fit1 <- glm(nschaeden ~ offset(log(npolicen)) + groesse * altersgr, 
  family=poisson, data=autoversicherung)
summary(fit1)


# Zum Vergleich das Binomialmodell

fit2 <- glm(nschaeden/npolicen ~ groesse * altersgr, 
  family=binomial, weights=npolicen, data=autoversicherung)
summary(fit2)


# Vergleich der Koeffizientenschaetzer
round(rbind(fit1=coef(fit1), fit2=coef(fit2)), 3)




################################################
# Subjektiver und objektiver Behandlungserfolg #
################################################


# Daten

behandlungserfolg <- read.delim('behandlungserfolg.txt')


library(vcd)
mosaicplot(xtabs(pat ~ arm + subjErf + objErf + ueberleben, data=behandlungserfolg), 
  xlab='arm / objErf', ylab='subjErf / ueberleben', main='', color=TRUE)


# Vierfachinteraktion nicht signifikant:
summary(glm(pat ~ (arm + subjErf + objErf + ueberleben)^4, 
  family=poisson, data=behandlungserfolg))

# Dreifachinteraktionen nicht signifikant:
summary(glm(pat ~ (arm + subjErf + objErf + ueberleben)^3, 
  family=poisson, data=behandlungserfolg))


# Log-lineares Modell mit Zweifachinteraktionen

fit <- glm(pat ~ (arm + subjErf + objErf + ueberleben)^2, 
  family=poisson, data=behandlungserfolg)
summary(fit)


# Likelihood-Ratio-Tests

drop1(fit, test='LRT')  # nur Tests fuer die Zweifachinteraktionen


# Wald- oder Likelihood-Ratio-Tests

library(car)
Anova(fit, type=3, test='Wald')
Anova(fit, type=3, test='LR')


# F-Tests beim Quasi-Poisson-Modell 
# (wieder nur zu Demonstrationszwecken - kein Hinweis auf Overdispersion)
fit.qp <- glm(pat ~ (arm + subjErf + objErf + ueberleben)^2, 
  family=quasipoisson, data=behandlungserfolg)
drop1(fit.qp, test='F')
# F-Approximation hier deutlich anders als Chi-Quadrat-Approximation:
drop1(fit.qp, test='LRT')

