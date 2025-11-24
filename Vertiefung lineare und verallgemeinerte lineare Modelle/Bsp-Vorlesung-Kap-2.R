####################
# Bodenbearbeitung #
####################


# Daten einlesen (aus Roth, 2011, Varianzanalyse I, p. 2)

bodenbearbeitung <- data.frame(
  Methode = factor(rep(1:6, 4)),
  Ertrag = c(
    62.1, 64.3, 66.4, 64.5, 61.8, 64.7,
    65.7, 62.5, 68.7, 58.4, 65.6, 70.2,
    65.7, 65.8, 67.2, 62.1, 66.1, 63.1,
    64.7, 64.8, 66.9, 61.3, 59.0, 68.1
  )
)


# Varianzanalyse

summary(aov(Ertrag ~ Methode, data=bodenbearbeitung))

# oder:
anova(lm(Ertrag ~ Methode, data=bodenbearbeitung))

## SS_Total
(nrow(bodenbearbeitung)-1) * var(bodenbearbeitung$Ertrag)


# Effekt-Schaetzer, verschiedene Codierungen

lm(Ertrag ~ Methode, data=bodenbearbeitung) # Dummy, falls nicht anders eingestellt
lm(Ertrag ~ Methode, data=bodenbearbeitung, contrasts=list(Methode='contr.sum'))
# oder: 
# options(contrasts=c('contr.sum', 'contr.poly')) 
# ==> fuer alle weiteren Analysen aller Daten/Einflussgroessen umstellen
# contrasts(bodenbearbeitung$Methode) <- 'contr.sum'
# ==> fuer alle weiteren Analysen mit dieser Einflussgroesse umstellen


# Residuen-Plots

bodenbearbeitung.aov <- aov(Ertrag ~ Methode, data=bodenbearbeitung)
plot(fitted(bodenbearbeitung.aov), residuals(bodenbearbeitung.aov))
abline(h=0, lty='dotted')
qqnorm(residuals(bodenbearbeitung.aov))



