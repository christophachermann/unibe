###############################################################
# Konvergenz der Negativbinomial- gegen die Poissonverteilung #
###############################################################

y <- 0:20
mycol <- hcl.colors(5, rev=TRUE)
plot(y, dpois(y, 5), type='n', ylab='')
lines(y, dnbinom(y, mu=5, size=1), type='b', lwd=2, col=mycol[1])
lines(y, dnbinom(y, mu=5, size=10), type='b', lwd=2, col=mycol[2])
lines(y, dnbinom(y, mu=5, size=100), type='b', lwd=2, col=mycol[3])
lines(y, dnbinom(y, mu=5, size=1000), type='b', lwd=2, col=mycol[4])
lines(y, dpois(y, 5), type='b', lwd=2, pch=16, col=mycol[5])
abline(v=5, lty='dotted')
legend('topright', col=mycol, lty='solid', lwd=2, pch=c(1, 1, 1, 1, 16),
  c(paste("Neg'bin.(mu=5, k=", c(1, 10, 100, 1000), ')', sep=''), 'Poisson(lambda=5)')) 



###############
# Stoffrollen #
###############


# Daten

stoffrollen <- read.delim('stoffrollen.txt')


with(stoffrollen, plot(laenge, fehler))


# Poisson-Modell

fit.p <- glm(fehler ~ laenge, family=poisson, data=stoffrollen)
summary(fit.p)


# Quasi-Poisson-Modell

fit.qp <- glm(fehler ~ laenge, family=quasi(link='log', variance='mu'), 
  # oder kurz: family=quasipoisson
  data=stoffrollen)
summary(fit.qp)


# Negativbinomialmodell

library(MASS)
fit.nb <- glm.nb(fehler ~ laenge, data=stoffrollen)
summary(fit.nb)


# Plot der Fits

with(stoffrollen, plot(laenge, fehler))

xseq <- seq(90, 985, length=1000)
lines(xseq, predict(fit.p, data.frame(laenge=xseq), type='response'), lty=8)
lines(xseq, predict(fit.nb, data.frame(laenge=xseq), type='response'), lty=1)

legend('topleft', c('(Quasi-)Poisson', 'Negativbinomial'), lty=c(8,1))



###########################
# Gerinnungszeit von Blut #
###########################


# Daten

gerinnungszeit <- read.delim('gerinnungszeit.txt')
gerinnungszeit$wirkstofff <- as.factor(gerinnungszeit$wirkstoff)


with(gerinnungszeit, plot(konz, zeit, pch=ifelse(wirkstoff==1, 6, 17)))
legend('topright', c('Wirkstoff 1', 'Wirkstoff 2'), pch=c(6, 17))


# Gamma-Modell

fit1 <- glm(zeit ~ wirkstofff * log(konz), family=Gamma, data=gerinnungszeit)
summary(fit1)


# Parameter pro Wirkstoff

glm(zeit ~ -1 + wirkstofff / log(konz), family=Gamma, data=gerinnungszeit)


# Plot der angepassten Kurven pro Wirkstoff

with(gerinnungszeit,
  plot(log(konz), zeit, xlab='Log-Konzentration', ylab='Gerinnungszeit',
  pch=ifelse(wirkstoff==1, 6, 17))
)
xseq <- seq(1.5, 4.8, length=1000)
lines(xseq, 
  predict(fit1, data.frame(wirkstofff=factor(rep(1, 1000)), konz=exp(xseq)), type='response'), 
  lty=1)
lines(xseq, 
  predict(fit1, data.frame(wirkstofff=factor(rep(2, 1000)), konz=exp(xseq)), type='response'), 
  lty=8)
legend('topright', c('Wirkstoff 1', 'Wirkstoff 2'), lty=c(1,8), pch=c(6, 17))


# Gamma-QQ-Plot

mu.hat <- predict(fit1, type='response')
ystd <- sort(gerinnungszeit$zeit/mu.hat)
phi.hat <- fit1$deviance/fit1$df.residual
nu.hat <- 1/phi.hat
n <- length(ystd)
qstd <- qgamma((1:n)/(n+1), shape=nu.hat, scale=1/nu.hat)
plot(qstd, ystd, xlab='Gamma-Quantile mit mu=1 und nu=DOF/DEV', ylab='Skalierte Gerinnungszeiten')


# Plot der angepassten Kurven pro Wirkstoff (verkleinert - veranschaulicht, 
# wieso die Interpretation der Parameterschaetzer hier schwierig ist)

with(gerinnungszeit,
  plot(log(konz), zeit, xlab='Log-Konzentration', ylab='Gerinnungszeit',
  pch=ifelse(wirkstoff==1, 6, 17), xlim=c(-1, 4.7), ylim=c(-400, 400))
)
xseq <- seq(-1.5, 5.2, length=3000)
lines(xseq, 
  predict(fit1, data.frame(wirkstofff=factor(rep(1, 1000)), konz=exp(xseq)), type='response'), 
  lty=1)
lines(xseq, 
  predict(fit1, data.frame(wirkstofff=factor(rep(2, 1000)), konz=exp(xseq)), type='response'), 
  lty=8)
legend('topright', c('Wirkstoff 1', 'Wirkstoff 2'), lty=c(1,8), pch=c(6, 17))
abline(v=0, lty='dotted', col='red')
abline(v=-coef(fit1)['wirkstofff2']/coef(fit1)['wirkstofff2:log(konz)'], lty='dotted', col='blue')

