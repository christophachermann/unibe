# --------------------------------------------------------------
#  CAS in Statistical Data Science 2022-2023
#  Modul: Nichtparametrische Methoden
#
#  Serie 2 - Konfidenzintervall fuer den Median,
#            Kruskal-Wallis-Test, Friedman-Test
# --------------------------------------------------------------



#############
# Aufgabe 1 #
#############

####
# a)

## Variante 1
Lungen <- read.delim(".../Lungen.csv", sep = ";")
Lungen.delta <- Lungen$nachher - Lungen$vorher

# Berechnung der Walsh-Mittel in Matrix-Form. Die Walsh-Mittel
# werden so jedoch doppelt berechnet!
walsh.matrix <- outer(Lungen.delta,Lungen.delta,
                      function(x,y) (x+y)/2)

# Wir benoetigen nur das obere Dreieck der Matrix. Dies ge-
# schieht mit der Funktion upper.tri. Die zusaetzliche Option
# 'diag=TRUE' zaehlt auch die Diagonale dazu.

walsh.mittel <- sort(walsh.matrix[upper.tri(walsh.matrix,diag=TRUE)])
    
hodges.lehmann <- median(walsh.mittel)
hodges.lehmann

bounds <- c(walsh.mittel[53],walsh.mittel[158])
bounds


## Variante 2
# install.packages("ICSNP")
library(ICSNP)
hl.loc(Lungen$nachher - Lungen$vorher)

# Leider ist das Konfidenzintervall für wilcoxsign_test 
# im Paket coin nicht implementiert. Deswegen arbeiten wir 
# mit wilcox.test aus dem Basispaket.
wilcox.test(Lungen$nachher, Lungen$vorher, paired=T, conf.int=T)


####
# b)
t.test(Lungen.delta)



#############
# Aufgabe 2 #
#############

####
# a)
Pneu <- read.delim(".../Pneu.csv", sep = ";")

## Strichdiagramm
layout(matrix(1:5), heights = rep(0.3, 5))
par(oma=c(0,4,5,0), mar=c(4,4,2,1), mgp=c(3, 3, 0))

for(i in 1:5) {
    plot(Pneu$Abnuetzung[Pneu$Typ==i], rep(1, 8), type="h", lwd=2,
        axes=FALSE, xlim=c(15,40), ylim=c(-0.1,1.1), xlab="", ylab="")
    points(Pneu$Abnuetzung[Pneu$Typ==i], rep(1, 8), pch=16, cex=3)
    points(mean(Pneu$Abnuetzung[Pneu$Typ==i]), 0, pch=16, cex=4)
    axis(1, labels=FALSE, pos=0, lwd=2, lwd.ticks=2, tck=-0.1,
        cex.axis=2, cex.lab=2)
    mtext(paste("Typ", i), outer=FALSE, side=2, line=2, cex=2)
    if(i==5) { axis(1, pos=0, lwd=0, cex.axis=3.5, cex.lab=2) }
}

mtext("Strichdiagramm der Abnützung",
    outer=TRUE, side=3, line=1, cex=2.5, font=2)

# Kruskal-Wallis-Test
kruskal.test(x = Pneu$Abnuetzung, g = Pneu$Typ)


####
# b)
Pneu$Raenge <- rank(Pneu$Abnuetzung)
Mittlere.Raenge <- tapply(Pneu$Raenge,Pneu$Typ,mean)
Mittlere.Raenge


####
# c)
pairwise.wilcox.test(x = Pneu$Abnuetzung, g = Pneu$Typ,
    p.adjust.method = "bonferroni")

# Dunn-Methode
dist(as.vector(Mittlere.Raenge), method='euclidean')



#############
# Aufgabe 3 #
#############

####
# a) 
Aktie <- read.delim(".../Aktie.csv", sep = ";")
friedman.test(y = Aktie$Ertrag, groups = Aktie$Aktie, blocks = Aktie$Periode)


####
# b)
Aktie2 <- read.delim(".../Aktie2.csv", sep = ";")
Aktie2 <- Aktie2[,-1]

# Die Funktion split spaltet das Datenblatt 'Aktie2' in 10 Perioden.
# Die Funktion sapply berechnet danach die Raenge der 10 Bloecke und
# gibt diese in einer Matrix wieder.
Rankmatrix <- sapply(split(Aktie2,1:10),rank)

# Rangsummen der verschiedenen Aktienpakete
Ranksum.vector <- as.vector(apply(Rankmatrix,1,sum))

dist(Ranksum.vector, method='euclidean')


####
# c)
plot(1:10, Aktie2[,1], type = 'l',col = 1, lwd = 2,
    xlab = "Periode", ylab = "Ertrag", ylim = c(0.9,1.6),
    main = "Verlauf der Aktienpakete", cex.lab = 1.25)
for(i in 2:4) {
    lines(1:10, Aktie2[,i], type = 'l',col = i, lwd = 2,
        xlab = "", ylab = "", ylim = c(0.9,1.6), cex.lab = 1.25)
}

legend("topleft", legend = c("Aktienpaket A","Aktienpaket B",
    "Aktienpaket C","Aktienpaket D"), col = 1:4, lwd = 2, cex = 1.25,
    box.col = "white", inset = 0.025)



