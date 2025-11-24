## Erzeugen von Daten

# Daten bereitstellen
familien <- c(763300, 460900, 437500, 131400, 27700, 7100)
names(familien) <- c('0', '1', '2', '3', '4', '5+')
familien.df <- data.frame(kinder=names(familien), anzahl=familien)



## rep

rep(4, 3)
rep(4:6, 3)
rep(4:6, 1:3)
rep(4:6, each=2)
rep(4:6, 3, each=2)



## seq

1:10
seq(1, 10, 1)
seq(1, 10, 0.1)



## Zufallszahlen, Verteilungen

rnorm(10)
rnorm(10, 20, 3)
rnorm(10, 1:10, 1)

sample(10, 5)
sample(11:15, 5)
sample(11:13, 10, replace=TRUE)
sample(c('a', 'B', 'C'), 20, replace=TRUE, prob=c(0.8, 0.1, 0.1))

# ohne set.seed: Immer wieder andere Ziehungen
sample(10, 5)
sample(10, 5)
# mit set.seed: reproduzierbare Ziehungen
set.seed(123)
sample(10, 5)
set.seed(123)
sample(10, 5)

dnorm(0) - 1/sqrt(2*pi)  # stetige Verteilung: Dichte
dnorm(seq(-1, 1, 0.1))
dbinom(0:3, 3, 0.5)      # diskrete Verteilung: Wahrscheinlichkeiten
pnorm(1.96)              # Verteilungsfunktion
qnorm(0.975)             # Quantil
qnorm(0.975, 10, 2)



## Simulation von 30 Beobachtungen von 10 Personen

sim1 <- data.frame(
  beobnr = 1:30, 
  persnr = rep(1:10, each=3),
  messnr = rep(1:3, 10),
  x = rep(rnorm(10, 0, 2), each=3) + rnorm(30)
)


## Simulation von 30 Beobachtungen von 10 Personen, mit Schleife -
## NICHT empfohlen...

sim1 <- data.frame()  # leerer data frame
for (beobnr in 1:30) {
  persnr <- floor((beobnr-1)/3) + 1
  messnr <- (beobnr-1) %% 3 + 1
  if (messnr == 1) { 
    pers.mittel <- rnorm(1, 0, 2)
  }
  x <- pers.mittel + rnorm(1)
  sim1 <- rbind(sim1, data.frame(beobnr=beobnr, persnr=persnr, 
                                 messnr=messnr, x=x))
}

# zwei verschachtelte Schleifen - 
# etwas uebersichtlicher, aber auch nicht empfohlen
sim1 <- data.frame()  # leerer data frame
for (persnr in 1:10) {
  pers.mittel <- rnorm(1, 0, 2)
  for (messnr in 1:3) {
    beobnr <- 3*(persnr-1) + messnr
    x <- pers.mittel + rnorm(1)
    sim1 <- rbind(sim1, data.frame(beobnr=beobnr, persnr=persnr, 
                                   messnr=messnr, x=x))
  }
}


## sort, order, rank

x <- c(13, 11, 14, 15, 12)
x
sort(x)
sort(x, decreasing=TRUE)

order(x)
x[order(x)]

sim1[order(sim1$x),]
sim1[order(sim1$messnr, sim1$persnr),]

rank(c(7, 13, 12, 19, 20))
rank(c(7, 12, 12, 20, 20))


## unique

x <- c(3, 1, 4, 3, 1, 2, 5, 5)
x
unique(x)

familien.df[c(1:6, 6),]
unique(familien.df[c(1:6, 6),])


## Umformen multivariat ("wide", Messwiederholungen nebeneinander)/
##          univariat ("long", Messwiederholungen untereinander)

# Zusammenfassen wiederholter Beobachtungen einer Person in eine Zeile
sim1.mv <- sim1[sim1$messnr==1, c('beobnr', 'persnr')]
sim1.mv$x1 <- sim1$x[sim1$messnr==1]
sim1.mv$x2 <- sim1$x[sim1$messnr==2]
sim1.mv$x3 <- sim1$x[sim1$messnr==3]

# Aufteilen wiederholter Beobachtungen einer Person auf separate Zeilen
sim1.uv <- sim1.mv[, c('beobnr', 'persnr')]
sim1.uv <- rbind(sim1.uv, sim1.uv, sim1.uv)
sim1.uv$messnr <- rep(1:3, each=10)
sim1.uv$x <- c(sim1.mv$x1, sim1.mv$x2, sim1.mv$x3)
sim1.uv <- sim1.uv[order(sim1.uv$persnr), ]

# Kontrolle
sim1.uv - sim1  # bis auf beobnr identisch

# dito, mit reshape()
reshape(sim1, direction='wide', v.names='x', idvar='persnr', timevar='messnr')
reshape(sim1, direction='wide', idvar='persnr', timevar='messnr', drop='beobnr')

reshape(sim1.mv, direction='long', v.names='x', varying=list(c('x1', 'x2', 'x3')), 
  idvar='persnr')

# dito, inkl. beobnr:
sim1.mv <- reshape(sim1, direction='wide', idvar='persnr', timevar='messnr')

sim1.uv <- reshape(sim1.mv, direction='long', 
  varying=list(c('beobnr.1', 'beobnr.2', 'beobnr.3'), c('x.1', 'x.2', 'x.3')), 
  v.names=c('beobnr', 'x'), timevar='messnr', idvar='persnr')
sim1.uv <- sim1.uv[order(sim1.uv$persnr), ]



## Namen von Elementen

# Vektor
names(familien)
names(1:10)  # NULL, da keine Namen vorhanden sind

# Matrix
X <- rbind(c(1, 2, 3), c(4, 5, 6))
X
dimnames(X)  # standardmaessig keine dimnames vorhanden
dimnames(X) <- list(c('Zeile 1', 'Zeile 2'), 
                    c('Spalte 1', 'Spalte 2', 'Spalte 3'))
X
# auch die Komponenten der "dimnames" koennen Namen haben:
dimnames(X) <- list(Zeilen = c('Zeile 1', 'Zeile 2'), 
                    Spalten = c('Spalte 1', 'Spalte 2', 'Spalte 3'))
X
names(dimnames(X))

outer(familien, familien[3:6], '+')  # Matrix mit automatisch erzeugten dimnames

# Data Frame
names(familien.df)
dimnames(familien.df)
dimnames(sim1)



## Struktur von Objekten

# Resultat eines t-Tests
obj <- t.test(1:10, 5:17)
obj
class(obj)
names(obj)
obj$statistic
unclass(obj)
str(obj)




#### Kennzahlen ####



# Daten bereitstellen
familien <- c(763300, 460900, 437500, 131400, 27700, 7100)
names(familien) <- c('0', '1', '2', '3', '4', '5+')
familien.df <- data.frame(kinder=names(familien), anzahl=familien)
final100m <- data.frame(laufzeit=c(10.22, 10.21, 10.13, 10.08, 
  10.08, 10.08, 10.11, 10.07))
florida <- read.delim('c:/vock/cas_sds/Software_Vis/florida.csv', sep=';')
set.seed(1)
sim1 <- data.frame(
  beobnr = 1:30, 
  persnr = rep(1:10, each=3),
  messnr = rep(1:3, 10),
  x = rep(rnorm(10, 0, 2), each=3) + rnorm(30)
)
sim1.mv <- sim1[sim1$messnr==1, c('beobnr', 'persnr')]
sim1.mv$x1 <- sim1$x[sim1$messnr==1]
sim1.mv$x2 <- sim1$x[sim1$messnr==2]
sim1.mv$x3 <- sim1$x[sim1$messnr==3]
salary <- read.delim('c:/vock/cas_sds/Software_Vis/salary.csv', sep=';')



summary(salary$SALARY)
summary(salary)
summary(factor(salary$POSITION))  # Faktor ==> Haeufigkeiten
summary(with(salary, 
  data.frame(SALARY, SEX=factor(SEX), POSITION=factor(POSITION), YEARSEXP)
))

mean(salary$SALARY)
mean(salary$SALARY, trim=0.1)

salary.na <- salary$SALARY
salary.na[1] <- NA
salary.na
mean(salary.na)  # NA
mean(salary.na, na.rm=TRUE)

quantile(salary$SALARY)
quantile(salary$SALARY, 0.05)

quantile(final100m$laufzeit, 0.75)
quantile(final100m$laufzeit, 0.75, type=6)

median(salary$SALARY)

IQR(final100m$laufzeit)
IQR(final100m$laufzeit, type=6)

cor(salary$POSITION, salary$SALARY)
# oder:
with(salary, cor(POSITION, SALARY))

cor(salary[, -2])  # ohne Variable SEX
cor(salary[, -2], method='spearman')

cor(salary$POSITION, salary.na)  # NA
cor(salary$POSITION, salary.na, use='complete.obs')


# Auswertung getrennt nach Gruppen

lapply(split(salary$SALARY, salary$SEX), mean)        # Liste
sapply(split(salary$SALARY, salary$SEX), mean)        # Vektor
tapply(salary$SALARY, salary$SEX, mean)               # Vektor
aggregate(salary$SALARY, list(salary$SEX), mean)      # Data Frame
by(salary$SALARY, salary$SEX, mean)                   # "by-Objekt"

lapply(split(salary$SALARY, salary$SEX), quantile)    # Liste mit zwei Vektoren
sapply(split(salary$SALARY, salary$SEX), quantile)    # Matrix
tapply(salary$SALARY, salary$SEX, quantile)           # Liste mit zwei Vektoren
aggregate(salary$SALARY, list(salary$SEX), quantile)  # Data Frame
by(salary$SALARY, salary$SEX, quantile)               # "by-Objekt"

# mehrere Variablen gleichzeitig betrachtet
lapply(split(salary, salary$SEX), summary)
by(salary, salary$SEX, summary)
aggregate(salary, list(salary$SEX), summary)

# zwei Gruppenvariablen -> Kombinationen betrachtet
tapply(salary$SALARY, list(salary$SEX, salary$POSITION), mean)
aggregate(salary$SALARY, list(salary$SEX, salary$POSITION), mean)


# Kategorielle Daten
table(salary$SEX)
table(salary$POSITION)
table(salary$SEX, salary$POSITION)

xtabs(~ salary$SEX)  # "~": Formel-Objekt (hier nur rechte Seite verwendet)
xtabs(~ kinder, data=familien.df)  # Gewichtung mit Anzahl fehlt
xtabs(anzahl ~ kinder, data=familien.df)

with(mtcars, table(cyl, am, gear))
with(mtcars, ftable(cyl, am, gear))


# "ueberbreite" Tabelle fuer den Export auf eine Zeile bringen
quantile(salary$SALARY, seq(0, 1, 0.05))
options(width=200)  # einstellen, dass bis zu 200 Zeichen auf einer Zeile dargestellt werden
quantile(salary$SALARY, seq(0, 1, 0.05))
round(quantile(salary$SALARY, seq(0, 1, 0.05)), 1)  # Werte ev. vor dem Exportieren runden
options(width=80)   # Zeilenbreite auf einen ueblichen Wert zurueckstellen


# Data Frame in Zwischenablage kopieren (Tab-getrennt, ohne Zeilennummern)
write.table(sim1, 'clipboard', sep='\t', row.names=FALSE)
