# --------------------------------------------------------------
#  CAS in Statistical Data Science 2022-2023
#  Modul: Nichtparametrische Methoden
#
#  Serie 3 - Kategorielle Daten, Korrelation und
#            Abhaengigkeiten
# --------------------------------------------------------------



#############
# Aufgabe 1 #
#############

####
# a)

x <- array(dim=c(3,4), c(15,26,33,21,31,17,45,34,49,13,5,20))

chisq.test(x)

chisq.test(x)$expected


####
# b)

## Variante 1
# Berechnung der b.h’s
b.hs <- apply(x,2,sum)

# Berechnung von r*h
r.star.h <- unique(rank(rep(1:4,times = b.hs)))

R.js <- x %*% r.star.h    # Berechnung der Rj’s
n.js <- apply(x,1,sum)    # Berechnung der nj’s
N <- sum(n.js)

zaehler <- 12/(N*(N+1))*sum(R.js^2/n.js) - 3*(N+1)
nenner <- 1 - 1/(N^3-N)*sum(b.hs^3-b.hs)

K.star <- zaehler/nenner
K.star

# K* ist chi-quadrat verteilt mit 2 Freiheitsgraden
p.value <- 1-pchisq(K.star,df=2)
p.value


## Variante 2
# Jeder Defekt wird einzeln gemaess seinem Defektgrad in der
# dazugehoerigen Schicht aufgelistet.
abcd <- c("A", "B", "C", "D")
def.schicht1 <- rep(abcd, time=x[1,])
def.schicht2 <- rep(abcd, time=x[2,])
def.schicht3 <- rep(abcd, time=x[3,])

# Um die Funktion kruskal.test brauchen zu koennen, wird ein
# langer Datenvektor gemacht (defekte) mit dem dazugehoerigen
# Gruppenvektor (gruppen).
defekte <- c(def.schicht1, def.schicht2, def.schicht3)
gruppen <- c(rep("Schicht 1", length(def.schicht1)),
    rep("Schicht 2", length(def.schicht2)),
    rep("Schicht 3", length(def.schicht3)))

kruskal.test(defekte ~ as.factor(gruppen))



#############
# Aufgabe 2 #
#############

####
# a)
sachkundiger <- c(10,11,9,4,5,6,2,7,1,12,8,3)
messung <- c(0.22,0.16,0.17,0.14,0.12,0.19,0.1,0.13,0.05,
    0.2,0.15,0.09)

cor.test(sachkundiger, messung, method = "spearman",
    alternative = "greater")

cor.test(sachkundiger, messung, method = "kendall",
    alternative = "greater")
    
    
####
# b)
n <- length(sachkundiger)
alpha <- 0.05
tau.Hut <- cor.test(sachkundiger, messung, method = "kendall",
    alternative = "greater")$estimate

faktor <- sqrt(2*(2*n+5)/(9*n*(n-1)))
un.Grenze <- max(-1, tau.Hut-qnorm(1-alpha/2)*faktor)
ob.Grenze <- min(1, tau.Hut+qnorm(1-alpha/2)*faktor)



#############
# Aufgabe 3 #
#############

# Anzahl konkordanter Paare, wo der Betreuer viel gemacht
# hat und erstgenannt wird
betreuer.viel <- array(dim=c(4,2), c(rep(1,4),rep(1,4)))

# Anzahl diskordanter Paare, wo der Betreuer viel gemacht
# hat, jedoch der Doktorand erstgenannter ist
doktorand.viel <- array(dim=c(17,2), c(rep(0,17),rep(1,17)))

# Anzahl konkordante Paare, wo der Doktorand viel gemacht
# hat und erstgenannt wird
doktorand.wenig <- array(dim=c(29,2), c(rep(0,29),rep(0,29)))

# alle Paare zu einem Datensatz zusammenfuegen
diss.daten <- rbind(betreuer.viel, doktorand.viel, doktorand.wenig)

# Pearson-Korrelationskoeffizient
cor.test(diss.daten[,1], diss.daten[,2])

# Spearman-Rangkorrelationskoeffizient
cor.test(diss.daten[,1], diss.daten[,2], method = "spearman")

# Kendalls Tau
cor.test(diss.daten[,1], diss.daten[,2], method = "kendall")



