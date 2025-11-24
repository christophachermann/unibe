######################
# Rueckenoperationen #
######################


# Daten

rueckenop <- read.delim('rueckenop.txt')


# Boxplots der Praediktoren nach Outcome-Kategorien

with(rueckenop, 
  boxplot(fu.jahre ~ outcome, ylim=c(0,6), xlab='Outcome', ylab='Follow-Up-Jahre', col=NULL, whisklty='solid', medlwd=2)
)
with(rueckenop, 
  boxplot(op.alter ~ outcome, xlab='Outcome', ylab='Alter bei Operation', col=NULL, whisklty='solid', medlwd=2)
)
with(rueckenop, 
  boxplot(allgzustand ~ outcome, xlab='Outcome', ylab='Allgemeinzustands-Score', col=NULL, whisklty='solid', medlwd=2)
)

# Haeufigkeiten der verschiedenen Outcomes
table(rueckenop$outcome)

# Follow-Up gegen die dichotomisierten Outcome-Werte im ordinalen Modell
par(mfrow=c(1, 2))
with(rueckenop, 
  boxplot(fu.jahre ~ (outcome>1), ylim=c(0,6), xlab='Outcome > 1', ylab='Follow-Up-Jahre', col=NULL, whisklty='solid', medlwd=2)
)
with(rueckenop, 
  boxplot(fu.jahre ~ (outcome>2), ylim=c(0,6), xlab='Outcome > 2', ylab='Follow-Up-Jahre', col=NULL, whisklty='solid', medlwd=2)
)
par(mfrow=c(1, 1))


# Ordinales Logit-Modell

library(VGAM)

op.fit.ord <- vglm(factor(outcome, ordered=TRUE) ~ fu.jahre + op.alter + allgzustand, family='propodds', data=rueckenop)
summary(op.fit.ord)
drop1(op.fit.ord, test='LRT') # Likelihood-Ratio-Tests
exp(confint(op.fit.ord)[-(1:2),]) # Wald-VI fuer Odds Ratios



# Nominales Logit-Modell

op.fit.nom <- vglm(factor(outcome) ~ 
                     fu.jahre + op.alter + allgzustand, 
  family=multinomial(refLevel=2), data=rueckenop)
summary(op.fit.nom)
drop1(op.fit.nom, test='LRT') # Likelihood-Ratio-Tests

# Wald-Test fuer beide Parameter zu op.age:
chisq.Wald <- coef(op.fit.nom)[5:6] %*% solve(vcov(op.fit.nom)[5:6, 5:6]) %*% coef(op.fit.nom)[5:6]
df <- 2
c('Wald Chisq'=chisq.Wald, df=df, 'p value'=1-pchisq(chisq.Wald, df))

exp(confint(op.fit.nom)[-(1:2),]) # Wald-VI fuer Odds Ratios



