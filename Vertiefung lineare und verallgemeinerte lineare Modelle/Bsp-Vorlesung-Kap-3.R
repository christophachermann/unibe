######################
# Warenpraesentation #
######################


# Daten einlesen (aus Neter et al., 1990, Applied Linear Statistical Models, p. 695)

baeckerei <- data.frame(
  Hoehe = factor(rep(c('unten', 'Mitte', 'oben'), each=4), levels=c('unten', 'Mitte', 'oben')),
  Breite = factor(rep(c('normal', 'breit'), 6), levels=c('normal', 'breit')),
  Verkaeufe = c(
    47, 46,
    43, 40,
    62, 67,
    68, 71,
    41, 42,
    39, 46
  )
)


# Einweg-Varianzanalyse mit den 6 Kombinationen

baeckerei$Kombination <- factor(with(baeckerei, paste(Hoehe, Breite, sep='/')))
summary(aov(Verkaeufe ~ Kombination, data=baeckerei))


# Koeffizientenschaetzer zur Effekt-Parametrisierung

lm(Verkaeufe ~ Hoehe * Breite, data=baeckerei, 
  contrasts=list(Hoehe='contr.sum', Breite='contr.sum'))


# interaction plots
with(baeckerei, interaction.plot(Hoehe, Breite, Verkaeufe))
with(baeckerei, interaction.plot(Breite, Hoehe, Verkaeufe))


# Zweiweg-Varianzanalyse mit Interaktion

summary(aov(Verkaeufe ~ Hoehe * Breite, data=baeckerei))


# Zweiweg-Varianzanalyse ohne Interaktion

summary(aov(Verkaeufe ~ Hoehe + Breite, data=baeckerei))



#############
# Rechtecke #
#############


rechtecke <- data.frame(
  Laenge = factor(rep(c(2, 4), 2, each=2)),
  Breite = factor(rep(c(2, 4), 4)),
  MehrheitlichDrin = c(
    25, 51, 49, 101,
    26, 50, 50, 101
  ),
  GanzDrin = c(
    15, 33, 33, 76,
    16, 35, 34, 76
  )
)


# interaction plot und Varianzanalyse, ohne Transformation

with(rechtecke, interaction.plot(Laenge, Breite, MehrheitlichDrin))

summary(aov(MehrheitlichDrin ~ Laenge * Breite, data=rechtecke))


# interaction plot und Varianzanalyse, mit log-Transformation

with(rechtecke, interaction.plot(Laenge, Breite, log(MehrheitlichDrin)))

summary(aov(log(MehrheitlichDrin) ~ Laenge * Breite, data=rechtecke))



#########
# Hirse #
#########


# Daten einlesen (aus Roth, 2011, Varianzanalyse I, p. 26 / Milliken & Johnson, 1989, example 1.1)

hirse <- data.frame(
  Temperatur = factor(rep(c(50, 60, 70, 80, 90), each=4)),
  Feuchtigkeit = factor(rep(c(20, 40, 60, 80), 5)),
  Hoehe = c(
    12.3, 19.6, 25.7, 30.4,
    13.7, 16.9, 27.0, 31.5,
    17.8, 20.0, 26.3, 35.9,
    12.1, 17.4, 36.9, 43.4,
     6.9, 18.8, 35.0, 53.0
  )
)


# Zweiweg-Varianzanalyse ohne Interaktion

summary(aov(Hoehe ~ Temperatur + Feuchtigkeit, data=hirse))

# Beim Modell mit Interaktion sind keine Tests moeglich!
summary(aov(Hoehe ~ Temperatur * Feuchtigkeit, data=hirse))


# Koeffizientenschaetzer

lm(Hoehe ~ Temperatur + Feuchtigkeit, data=hirse,
  contrasts=list(Temperatur='contr.sum', Feuchtigkeit='contr.sum'))


# Residuen in Tabellenform

hirse.aov.1 <- aov(Hoehe ~ Temperatur + Feuchtigkeit, data=hirse)
matrix(residuals(hirse.aov.1), nrow=5, byrow=TRUE)


# Tukey one degree of freedom test

# in Anlehnung an http://www.math.unb.ca/~rolf/Courses/07w/3373/notes-tukey1df.pdf
tukey.one.degree.of.freedom.test <- function(a, b, y) {
  additive.model <- lm(y ~ a + b, contrasts=list(a='contr.sum', b='contr.sum'))
  coeff <- coefficients(additive.model)
  alpha <- coeff[substring(names(coeff), 1, 1)=='a']
  alpha <- c(alpha, -sum(alpha))
  beta <- coeff[substring(names(coeff), 1, 1)=='b']
  beta <- c(beta, -sum(beta))
  z <- alpha[as.numeric(a)] * beta[as.numeric(b)]
  summary(aov(y ~ a + b + z, contrasts=list(a='contr.sum', b='contr.sum')))
}

with(hirse, tukey.one.degree.of.freedom.test(Temperatur, Feuchtigkeit, Hoehe))
summary(aov(Hoehe ~ Temperatur + Feuchtigkeit, data=hirse))  # zum Vergleich: additives Modell



###################
# Strassenbelaege #
###################


# Daten einlesen (aus Roth, 2011, Varianzanalyse I, p. 29 / Myers and Milton, 1991, 274-275)

strassenbelaege <- data.frame(
  Gebiet = factor(rep(1:3, each=4)),
  Belag = factor(rep(1:4, 3)),
  Abnuetzung = c(
    42.7, 39.3, 48.5, 32.8,
    50.0, 38.0, 49.7, 40.2,
    51.9, 46.3, 53.5, 51.1
  )
)


# Einweg-Varianzanalyse (ohne Blockbildung)

summary(aov(Abnuetzung ~ Belag, data=strassenbelaege))


# Zweiweg-Varianzanalyse ohne Interaktion; Blockfaktor und Behandlungsfaktor

summary(aov(Abnuetzung ~ Gebiet + Belag, data=strassenbelaege))



##############
# Lernerfolg #
##############


# Daten einlesen (aus Neter et al., 1990, Applied Linear Statistical Models, p. 971)

lernerfolg <- data.frame(
  Schule = factor(rep(c('Atlanta', 'Chicago', 'San Francisco'), each=4)),
  Ausbildner = factor(rep(c(1,2), 3, each=2)),
  Lernscore = c(
    25, 29, 14, 11,
    11,  6, 22, 18,
    17, 20,  5,  2
  )
)


# geschachteltes Modell

summary(aov(Lernscore ~ Schule + Ausbildner %in% Schule, data=lernerfolg))

# oder:
summary(aov(Lernscore ~ Schule/Ausbildner, data=lernerfolg))


# Tests fuer die Ausbildner-Effekte innerhalb der einzelnen Schulen

summary(aov(Lernscore ~ Schule 
  + ifelse(Schule=='Atlanta', Ausbildner, 1) 
  + ifelse(Schule=='Chicago', Ausbildner, 1)
  + ifelse(Schule=='San Francisco', Ausbildner, 1), data=lernerfolg))


