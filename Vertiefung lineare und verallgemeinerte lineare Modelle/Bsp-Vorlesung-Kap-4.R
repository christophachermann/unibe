###########
# Popcorn #
###########


# Daten einlesen (aus Dean/Voss, 1999, p. 205ff)

popcorn <- data.frame(
  Marke = factor(rep(1:3, each=12)),
  Leistung = factor(rep(c(500, 625), 3, each=6)),
  Zeit = factor(rep(c(4, 4.5, 5), 6, each=2)),
  Anteil = c(
    73.8, 65.5, 70.3, 91.0, 72.7, 81.9,
    70.8, 75.3, 78.7, 88.7, 74.1, 72.1,
    73.7, 65.8, 93.4, 76.3, 45.3, 47.6,
    79.3, 86.5, 92.2, 84.7, 66.3, 45.7,
    62.5, 65.0, 50.1, 81.5, 51.4, 67.7,
    82.1, 74.5, 71.5, 80.0, 64.0, 77.0
  )
)


# Varianzanalyse mit allen Interaktionen

summary(aov(Anteil ~ Marke * Leistung * Zeit, data=popcorn))


# interaction plot fuer Marke x Zeit

with(popcorn, interaction.plot(Zeit, Marke, Anteil))



##########
# Zement #
##########


# Daten einlesen (aus Roth, 2011, Varianzanalyse II, p. 18 / Daniel, 1976, p. 54)

zement <- data.frame(
  Ruehrdauer = factor(rep(c('kurz', 'lang'), 4)),
  Temperatur = factor(rep(c('tief', 'hoch'), 2, each=2), levels=c('tief', 'hoch')),
  Druck = factor(rep(c('tief', 'hoch'), each=4), levels=c('tief', 'hoch')),
  Erstarrungsdauer = c(297, 300, 106, 131, 177, 178, 76, 109)
)


# Varianzanalyse ohne Dreifach-Interaktion

summary(aov(Erstarrungsdauer ~ (Ruehrdauer + Temperatur + Druck)^2, data=zement))


# Effektschaetzer fuer das volle Modell mit Summenkontrasten: 
# um einen Faktor 2 kleiner als im Skript und teilweise andere Vorzeichen

lm(Erstarrungsdauer ~ Ruehrdauer * Temperatur * Druck, data=zement, 
  contrasts=list(Ruehrdauer='contr.sum', Temperatur='contr.sum', Druck='contr.sum'))


# Moeglichkeit zur Berechnung der Effekte wie im Skript
# ueber "modifizierte Summenkontraste"

contr.sum.mod <- function(n, contrasts=TRUE, sparse=FALSE) {-contr.sum(n, contrasts, sparse)}

zement.effects <- 2*coefficients(aov(Erstarrungsdauer ~ Ruehrdauer * Temperatur * Druck, data=zement,
  contrasts=list(Ruehrdauer='contr.sum.mod', Temperatur='contr.sum.mod', Druck='contr.sum.mod')))[-1]


# t-Tests mit den gleichen "modifizierten Summenkontrasten"
# ==> Schaetzer und Std. Error um einen Faktor 2 kleiner als im Skript, 
# aber gleiche t-Statistik und gleiche p-Werte

summary(lm(Erstarrungsdauer ~ (Ruehrdauer + Temperatur + Druck)^2, data=zement, 
  contrasts=list(Ruehrdauer='contr.sum.mod', Temperatur='contr.sum.mod', Druck='contr.sum.mod')))


# Pareto chart / normal plot / half-normal plot

old.par <- par(mar=c(5.1, 14.1, 4.1, 2.1))  # links mehr Rand lassen
barplot(sort(abs(zement.effects)), horiz=TRUE, las=1)
par(old.par)  # Randeinstellung zuruecksetzen

qq.zement.effects <- qnorm(((1:length(zement.effects))-3/8) / (length(zement.effects)+1/4))
plot(sort(zement.effects), qq.zement.effects, xlim=c(-150, 150))
abline(h=0, v=0, lty='dotted')
text(sort(zement.effects), qq.zement.effects, names(zement.effects)[order(zement.effects)], pos=4)

qqh.zement.effects <- qnorm(1/2 + 1/2*((1:length(zement.effects))-3/8) / (length(zement.effects)+1/4))
plot(sort(abs(zement.effects)), qqh.zement.effects, xlim=c(0, 170))
text(sort(abs(zement.effects)), qqh.zement.effects, names(zement.effects)[order(abs(zement.effects))], pos=4)

# Alternative fuer den normal/half normal plot:
library(FrF2)
DanielPlot(aov(Erstarrungsdauer ~ Ruehrdauer * Temperatur * Druck, data=zement), code=TRUE, autolab=FALSE)
DanielPlot(aov(Erstarrungsdauer ~ Ruehrdauer * Temperatur * Druck, data=zement), half=TRUE, code=TRUE, autolab=FALSE)



