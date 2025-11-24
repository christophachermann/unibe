# ----------------------------------------------
#  CAS SDS 2022-2023
#  Modul: Lineare Modelle 
#  Serie 4 - Lineare Regression
#
#  Original: Kathrin Weyermann (NDS 2012-2013)
# ----------------------------------------------

#############
# Aufgabe 1 #
#############

daten <- read.table('./Teilnehmer.csv', header = TRUE, sep = ';')
names(daten)

####
# a) Scatter & lin.Reg
pdf('Boxplot_S3_1a.pdf')
plot(daten$Gewicht ~ daten$Groesse, xlim=c(150,190), ylim=c(40,110), 
	xlab = 'Gr?sse', ylab = 'Gewicht', main = 'Teilnehmer NDS 2010')
grid()

b <- cov(daten$Gewicht, daten$Groesse) / var(daten$Groesse)
a <- mean(daten$Gewicht) - b*mean(daten$Groesse)
abline(a, b, lwd = 4, col = 'green')

# VARIANTE
abline(fit <- lm(Gewicht ~ Groesse, data = daten), lwd = 2)
dev.off()


####
# d)
fit

####
# c) Linearer Pr?diktor
mu170 <- a + b*170
mu180 <- a + b*180

####
# d) Kein extremer Ausreisser in X = Groesse -->  kein Leverage
boxplot(daten$Groesse, range = 1.5)

####
# e)
rsq <- summary(fit)$r.squared 	#use names(summary(fit)) to geht name
r_pearson <- sign(b) * sqrt(rsq)
r_pearson

#############
# Aufgabe 2 #
#############

####
# b)
summary(fit)
confint(fit)

####
# d)
cor.test(daten$Gewicht, daten$Groesse)

#############
# Aufgabe 3 #
#############

####
# a)
pdf('Plot_S3_3a.pdf')
Cholesterol <- c(173, 177, 241, 225, 223, 190, 257, 337, 196, 262, 261, 356, 159, 191, 197)
Age <- c(44, 33, 78, 51, 43, 44, 58, 63, 47, 58, 70, 67, 31, 21, 56)
cor(Age,Cholesterol)
plot(Age, Cholesterol, main = '3(a) Daten mit Korr = 0.7')
dev.off()

####
# b)
pdf('Plot_S3_3b.pdf')
Cholesterol[c(1,2, 8, 12, 13)] <- c(183, 187, 277, 256, 169)
summary(fit <- lm(Cholesterol~Age))
plot(Age, Cholesterol, col = 'blue', main = '3(b) Daten mit R^2 = 0.6')
dev.off()

####
# c)
pdf('Plot_S3_3c.pdf')
Laenge <- c(8, 9, 9, 9, 9.5, 10, 10, 10, 11, 11, 11, 13, 13, 13, 14)
Breite <- c(7, 8, 7, 7, 8, 7, 8, 8, 10, 9, 9, 10, 11, 12, 11)
fit <- lm(Breite~Laenge)
plot(Laenge, Breite, main = '3c) Quallendaten mit intercept = 0',
	xlim = c(0, 15), ylim = c(0, 12))
abline(fit)
grid()
dev.off()

####
# d)
pdf('Plot_S3_3d.pdf')
Groesse <- c(187, 178, 177, 162, 185, 181, 170, 186, 177, 158, 173,
179, 188, 165, 176)
IQ <- c(89, 94, 107, 100, 126, 86, 98, 115, 114, 102, 88, 92, 91,
108, 86)
fit <- lm(IQ~Groesse)
plot(Groesse, IQ, main = '3d) Daten mit slope = 0')
abline(fit)
dev.off() 

