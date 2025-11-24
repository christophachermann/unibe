# --------------------------------------------------------------
#  CAS in Statistical Data Science 2022-2023
#  Modul: Nichtparametrische Methoden
#
#  Serie 1 - Einfache nichtparametrische Tests
# --------------------------------------------------------------



#############
# Aufgabe 1 #
#############

install.packages("coin")

library(coin)
?wilcox_test
?wilcoxsign_test
?binom.test



#############
# Aufgabe 2 #
#############

####
# a)
Plastik <- read.delim(".../Plastik.csv",sep = ";")

# Befehl, um 2 Plots nebeneinander aufzurufen
par(mfrow = c(1,2))
qqnorm(Plastik$Festigkeit[Plastik$Gruppe == "A"],
    main="Gruppe A -- Normal Q-Q Plot")
qqline(Plastik$Festigkeit[Plastik$Gruppe == "A"])
qqnorm(Plastik$Festigkeit[Plastik$Gruppe == "B"],
    main="Gruppe B -- Normal Q-Q Plot")
qqline(Plastik$Festigkeit[Plastik$Gruppe == "B"])


## Strichdiagramm - wie in Serie 6 - Schliessende Statistik

# Haeufigkeiten zaehlen

zaehlen <- function(x){
  x.su <- sort(unique(x))
  l <- length(x.su)
  anzahl <- rep(NA,l)    
  
  for (i in 1:l) anzahl[i] <- sum(x.su[i] == x)
  
  data.frame(Werte = x.su, Anzahl = anzahl)
}

GruppeA <- zaehlen(round(Plastik$Festigkeit[Plastik$Gruppe=="A"]))
GruppeB <- zaehlen(round(Plastik$Festigkeit[Plastik$Gruppe=="B"]))

layout(matrix(c(1,2)), heights = c(0.5,0.5))
par(oma=c(0,0,4,0) ,mar=c(6,4,1,1))


plot(GruppeA$Werte, GruppeA$Anzahl, type="h", lwd=2,
    axes=FALSE, xlim=c(55,82), ylim=c(-0.2,3), xlab="", ylab="")
points(GruppeA$Werte, GruppeA$Anzahl, pch=16, cex=2)
axis(1, at=seq(55,82,5), pos=0, cex.axis=2, cex.lab=2)
mtext("Gruppe A", outer=FALSE, side=1, line=2, cex=2)
axis(2, at = 0:3, pos = 55, cex.axis = 2, cex.lab = 2)
mtext("Anzahl", outer=FALSE, side=2, line=2, cex=2)

plot(GruppeB$Werte, GruppeB$Anzahl, type="h", lwd=2,
    axes=FALSE, xlim=c(55,82), ylim=c(-0.2,3), xlab="", ylab="")
points(GruppeB$Werte, GruppeB$Anzahl, pch=16, cex=2)
axis(1, at=seq(55,82,5), pos=0, cex.axis=2, cex.lab=2)
mtext("Gruppe B", outer=FALSE, side=1, line=2, cex=2)
axis(2, at = 0:4, pos = 55, cex.axis = 2, cex.lab = 2)
mtext("Anzahl", outer=FALSE, side=2, line=2, cex=2)

mtext("Strichdiagramme der Festigkeiten",
    outer=TRUE, side=3, line=1, cex=2.5, font=2)


####
# b)
# Für wilcox_test müssen wir Gruppe in einen Faktor umwandeln
Plastik$Gruppe <- factor(Plastik$Gruppe) 

# Exakter Wilcoxon-Rangsummen-Test
wilcox_test(Festigkeit ~ Gruppe, data = Plastik, distribution="exact")

# Standard WIlcoxon-Rangsummen-Test im Basispaket
wilcox.test(Festigkeit ~ Gruppe, data = Plastik)

# t-Test
t.test(Festigkeit ~ Gruppe, data = Plastik)



#############
# Aufgabe 3 #
#############

####
# a)
Lungen <- read.delim(".../Lungen.csv",sep = ";")
boxplot(Lungen$nachher - Lungen$vorher)


####
# b)
qqnorm(Lungen$nachher - Lungen$vorher)
qqline(Lungen$nachher - Lungen$vorher)

wilcoxsign_test(nachher~vorher, data=Lungen, distribution="exact",
        alternative="greater")

# Werte fuer den Vorzeichen-Test
# Anzahl Paare mit Differenz 0:
equal <- sum(1*(Lungen$nachher - Lungen$vorher == 0))
# Anzahl Paare mit Verbesserung:
greater <- sum(1*(Lungen$nachher - Lungen$vorher > 0))
# Gesamtanzahl Paare:
all <- length(Lungen$nachher - Lungen$vorher)

# Vorzeichen-Test, wobei 17 "Erfolge" (= Verbesserungen) aus 20
# nicht nullwertigen Veraenderungen beobachtet wurden.
binom.test(x = greater, n = all-equal, p = 0.5,
        alternative = "greater")

# Direkte Berechnung mit sign_test aus dem Paket coin
sign_test(nachher~vorher, data=Lungen, distribution="exact",
        alternative="greater")
    
    
    
