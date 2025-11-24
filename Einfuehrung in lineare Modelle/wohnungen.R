library(tidyverse)
library(Hmisc)
options(digits = 7, scipen = 2)

# Import
wohnungen <- read.csv("Skript/wohnungen.csv")
wohnungen$lage <- factor(wohnungen$lage)
attach(wohnungen) # Nur für die Vorlesung, sonst no go!

#_______________
# KAT NUM
#_______________
summary(miete ~ renoviert, data = wohnungen)
par(mar = c(3, 3, 1, 1))
boxplot(miete ~ renoviert, data = wohnungen, main = "", 
        cex.lab = 1.5, cex.main = 1.5, cex.axis = 1.5)
#savePlot("boxplot-renoviert", type = "pdf")
t.test(miete ~ renoviert, data = wohnungen)
t.test(miete ~ renoviert, data = wohnungen, var.equal = TRUE)
wilcox.test(miete ~ renoviert, data = wohnungen)
summary(fit <- lm(miete ~ renoviert, data = wohnungen))
confint(fit)
oneway.test(miete ~ renoviert, data = wohnungen)

#___________
summary(miete~lage, data = wohnungen)

par(mar = c(2.5, 3, 1.5, 1))
boxplot(miete ~ lage, data = wohnungen, main = "", 
        cex.lab = 1.5, cex.main = 1.5, cex.axis = 1.5)
#savePlot("boxplot-lage", type = "pdf")

out <- data.frame(
  Miete = wohnungen$miete, 
  Lage = wohnungen$lage,
  Gefittet = fitted(fit), 
  Residuen = resid(fit)
)
head(out)

var(wohnungen$miete) # Ergibt 114214.7
var(fitted(fit))     # Ergibt  14592.3
var(resid(fit))      # Ergibt  99622.4


fit <- lm(miete ~ lage, data = wohnungen)
summary(fit)
confint(fit)
confintr::ci_rsquared(fit)
confintr::ci_rsquared(fit, probs = c(0.05, 1))
oneway.test(miete~lage, data = wohnungen)
kruskal.test(miete~lage, data = wohnungen)

RSS <- sum(resid(fit)^2)
TSS <- sum((wohnungen$miete - mean(wohnungen$miete))^2)
Teststatistik <- ((TSS - RSS) / (3 - 1)) / (RSS / (105 - 3))
p.value <- 1 - pf(Teststatistik, 2, 102) # 0.00094

pairwise.t.test(miete, lage, p.adj = "none")
pairwise.t.test(miete, lage, p.adj = "bonf")
pairwise.t.test(miete, lage, p.adj = "holm")
TukeyHSD(aov(miete ~ lage, data = wohnungen))

lm(miete~lage+0, data = wohnungen)

library(multcomp)
summary(glht(fit, linfct=mcp(lage="Dunnett")))


#_______________
# NUM NUM
#_______________

par(mar = c(4.5, 4.5, 1, 1))
plot(miete ~ flaeche, data = wohnungen, cex.lab = 1.8, cex.axis = 1.8, 
     xlim = c(0, 150), ylim = c(-100,3500))
#savePlot("scatter-flaeche", type = "pdf")

fit <- lm(miete ~ flaeche, data = wohnungen)
fit

mean(wohnungen[c("miete", "flaeche")])
var(wohnungen[c("miete", "flaeche")])

require(quantreg)
rq(miete ~ flaeche, data = wohnungen)

summary(wohnungen$flaeche)

summary(fit)
confint(fit)


head(cbind(wohnungen[c("miete", "flaeche")], fitted(fit), resid(fit)))

abline(fit)
grid(col = grey(0.5), lty = 5)
#savePlot("scatter-flaeche2", type = "pdf")


# Residuen

# Resids
par(mar = c(4.5, 4.5, 1, 1))
plot(miete ~ flaeche, data = wohnungen, cex.lab = 1.2, cex.axis = 1.2, 
     col = grey(0.5), xlim = c(0, 150), ylim = c(-100,3500))
fit <- lm(miete ~ flaeche, data = wohnungen)
abline(fit)

first <- wohnungen[1, c("flaeche", "miete")]
points(first, pch=21, bg = "BLACK", cex = 1.5)
points(first[1],fitted(fit)[1], pch = "x", cex=1.5)

lines(rep(first[1], 2), y = c(fitted(fit)[1], first[2]))
text(first[1]*1.03, mean(as.numeric(c(fitted(fit)[1], first[2]))), 
     "Residum", adj = 0, cex = 1.2)
text(first[1]*1, as.numeric(first[2])*0.9, "(50, 1060)", adj = 0, cex = 1.2)
text(first[1]*0.95, as.numeric(fitted(fit)[1])*1, "(50, 1260.9)", 
     adj = 1, cex = 1.2)
#savePlot("scatter-resid", type = "pdf")


var(resid(fit))
var(fitted(fit))
var(wohnungen$miete)

summary(fit)
confint(fit)
confintr::ci_rsquared(fit)
confintr::ci_rsquared(fit, probs = c(0.05, 1))
cor(wohnungen$flaeche, wohnungen$miete)
cor.test(~ miete + flaeche, data = wohnungen)

RSS <- sum(resid(fit)^2)          # 6488197
TSS <- var(miete) * (104)         # 11878333
Teststat <- (TSS - RSS)/(RSS/103) # 85.5683

#_____________
# MULTIVARIAT
#_____________


fit <- lm(miete ~ renoviert + flaeche, data  = wohnungen)
summary(fit)

summary(lm(miete ~ flaeche, data  = wohnungen))
summary(lm(miete ~ renoviert, data  = wohnungen))



fit <- lm(miete ~ ., data  = wohnungen)
fit
head(model.matrix(fit))
summary(fit)
confint(fit)
drop1(fit, test = "F")

fit.teil <- lm(miete~ flaeche + mietdauer + renoviert + garten, 
               data = wohnungen)
anova(fit, fit.teil)

plot(fit)
confintr::ci_rsquared(fit, probs = c(0.05, 1))
cor(fitted(fit), wohnungen$miete)^2

# Vorhersage
new.obs <- data.frame(flaeche = 60, lage = '0', mietdauer = 2, 
                      renoviert = 1, garten = 0)
predict(fit, new.obs, interval = 'c')
predict(fit, new.obs, interval = 'p')



# ANCOVA ohne Interaktion
fit <- lm(miete ~ flaeche + renoviert, data = wohnungen)

plot(miete ~ flaeche, pch = '+', xlim = c(0, 150), 
	ylim = c(-100,3500), cex.lab = 1.5, cex.axis = 1.5, 
	data = wohnungen, subset = renoviert == 0)
points(miete ~ flaeche, data = wohnungen, subset = renoviert == 1)
x <- c(0, 150)
y.0 <- predict(fit, data.frame(flaeche = x, renoviert = 0))
y.1 <- predict(fit, data.frame(flaeche = x, renoviert = 1))
lines(x, y.0)
lines(x, y.1, lwd = 3, col = 'DARKGRAY')
legend('topleft', legend = c('Nicht renoviert (+)', 'Renoviert (o)'), bty = 'n', 
	lwd = c(1, 3), col = c('BLACK', 'DARKGRAY'), cex = 1.5)
#savePlot("ancova", type = "pdf")

# ANCOVA mit Interaktion
fit.0 <- lm(miete ~ flaeche, data = wohnungen, subset = renoviert == 0)
fit.1 <- lm(miete ~ flaeche, data = wohnungen, subset = renoviert == 1)

plot(miete ~ flaeche, data = wohnungen, xlim = c(0, 150), pch = '+',
	ylim = c(-100,3500), cex.lab = 1.5, cex.axis = 1.5, subset = renoviert == 0)
points(miete ~ flaeche, data = wohnungen, subset = renoviert == 1)
abline(fit.0)
abline(fit.1, lwd = 3, col = 'DARKGRAY')
legend('topleft', legend = c('Nicht renoviert (+)', 'Renoviert (o)'), bty = 'n', 
	lwd = c(1, 3), col = c('BLACK', 'DARKGRAY'), cex = 1.5)
#savePlot("ancova-interaktion", type = "pdf")


##### Dummycodierung
fit <- lm(miete ~ lage, data = wohnungen)
fit
lage0 <- as.numeric(wohnungen$lage == '0')
lage1 <- as.numeric(wohnungen$lage == '1')
lage2 <- as.numeric(wohnungen$lage == '2')
head(data.frame(wohnungen['lage'], lage0, lage1, lage2))

fit <- lm(wohnungen$miete ~ lage1 + lage2)
summary(fit)

#_________________
# Matrixschreibweise
#_________________

X <- model.matrix(miete ~ ., data = wohnungen)
beta <- solve(t(X) %*% X)%*%t(X) %*% miete
H <- X%*%solve(t(X) %*% X)%*%t(X)
(H %*% miete)[1:3]


#_________________
# MODIFIKATION
#_________________




# Nichtlinearit?ten
fit.linear <- lm(miete~flaeche, data = wohnungen)
fit.quadratisch <- lm(miete~flaeche + I(flaeche^2), data = wohnungen)
fit.kubisch <- lm(miete~flaeche + I(flaeche^2) + I(flaeche^3), data = wohnungen)

x <- seq(0, 200, by = 0.1)
par(mar = c(4.5, 4.5, 0.5, 0.5))

plot(miete ~ flaeche, data = wohnungen, xlim = c(0, 200), 
     cex.axis = 1.3, cex.lab = 1.3, ylim = c(0, 3000))
abline(fit.linear, lwd = 3)
lines(x, predict(fit.quadratisch, list(flaeche = x)), lwd = 3, lty = 2)
lines(x, predict(fit.kubisch, list(flaeche = x)), lwd = 3, lty = 3)
legend("topleft", legend = c("Linear", "Quadratisch", "Kubisch"), 
       lwd = 3, lty = 1:3, bty = "n", cex = 1.3)
#savePlot("nichtlinear", type = "pdf")


predict(fit.quadratisch, list(flaeche=c(40, 60, 80, 100)))
anova(fit.kubisch, fit.linear)
anova(fit.kubisch)

head(model.matrix(fit.kubisch))

daten <- with(wohnungen, data.frame(flaeche, flaeche^2, flaeche^3))
head(daten)
round(cor(daten),2)


library(splines)
fit.spline <- lm(miete ~ ns(flaeche, knots = c(60, 80, 100)), 
                 data = wohnungen)
y <- predict(fit.spline, data.frame(flaeche = x))
plot(miete ~ flaeche, data = wohnungen, xlim = c(0, 200), 
     cex.axis = 1.3, cex.lab = 1.3, ylim = c(0, 3000))
abline(fit.linear, lwd = 3)
legend("topleft", legend = c("Linear", "Spline"), 
       lwd = 3, lty = 1:2, bty = "n", cex = 1.3)
lines(x, y, lwd = 3, lty = 2)
# savePlot("nichtlinear2", type = "pdf")

# Overfitting

fit.n <- lm(miete~poly(flaeche, degree = 23), data = wohnungen)
y <- predict(fit.n, data.frame(flaeche = x))
plot(miete ~ flaeche, data = wohnungen, cex.axis = 1.3, cex.lab = 1.3)
abline(fit.linear, lwd = 3)
legend("topleft", legend = c("Linear", "Spline"), lwd = 3, 
       lty = 1:2, bty = "n", cex = 1.3)
lines(x, y, lwd = 3, lty = 2)
# savePlot("nichtlinear2", type = "pdf")

# Interaktion
fit <- lm(miete~flaeche*renoviert, data = wohnungen)
fit
summary(fit)
drop1(fit, test = 'F')

fit.teil <- lm(miete ~ flaeche, data = wohnungen)
anova(fit, fit.teil)
anova(lm(miete~renoviert*flaeche, data = wohnungen))

# Zweiweg-ANOVA ohne Interaktion
fit <- lm(miete ~ lage + renoviert, data = wohnungen)
fit
summary(fit)

# Zweiweg-ANOVA mit Interaktion
aggregate(wohnungen['miete'], wohnungen[c('renoviert', 'lage')], mean)

fit2 <- lm(miete ~ lage * renoviert, data = wohnungen)
fit2
summary(fit2)

kombination <- interaction(wohnungen$lage, wohnungen$renoviert, sep = "/")
head(cbind(wohnungen[c('lage', 'renoviert')], kombination))
kombination <- lage:factor(renoviert)


# Eingabe: Einweg-ANOVA
fit3 <- lm(miete ~ kombination, data = wohnungen)
fit3
summary(fit3)

# NUMNUM
fit <- lm(miete ~ flaeche * mietdauer, data = wohnungen)
fit

produkt <- wohnungen$flaeche * wohnungen$mietdauer
fit <- lm(miete ~ flaeche + mietdauer + produkt, data = wohnungen)
fit

# Log
summary(lm(miete~flaeche, data = wohnungen))
summary(lm(log(miete)~flaeche, data = wohnungen))
summary(lm(miete~log(flaeche), data = wohnungen))
summary(lm(log(miete)~log(flaeche), data = wohnungen))
fit <- lm(log(miete)~ log(flaeche) + lage + mietdauer + renoviert + garten,
          data = wohnungen)
fit

summary(fit)
drop1(fit, test = "F")
confint(fit)
new.obs <- data.frame(flaeche = 60, lage = '0', mietdauer = 2, 
                      renoviert = 1, garten = 0)
predict(fit, new.obs, interval = 'c')
predict(fit, new.obs, interval = 'p')
plot(resid(fit)~fitted(fit), cex.axis = 1.5, cex.lab = 1.5)
abline(h = 0)
#savePlot("diag-struktur-log", type = "pdf")

hist(resid(fit), cex.axis = 1.5, cex.lab = 1.5, main = '', 
     breaks = "FD", ylab = "")
#savePlot("diag-norm-log", type = "pdf")

X <- model.matrix(fit)
x <- X[1,]
x[] <- c(1,  60, 0, 0, 2, 1, 0)
h <- x %*% solve(t(X) %*% X) %*% x
predict(fit, New, interval = "p")
1465.386 + qt(0.975, 98) * 202.3 * sqrt(h + 1)

#____________
# Schliessend
#____________

# Standard errors von Hand
sigma2 <- sum(resid(fit)^2)/(105 - 7)
X <- model.matrix(fit)
VC <- sigma2 * solve(t(X) %*% X)
sqrt(diag(VC))

# SEoP und SEoF
new.obs <- data.frame(flaeche = 60, lage = '0', mietdauer = 2, 
                      renoviert = 1, garten = 0)
predict(fit, new.obs)

# Eingabe, Forts.: Leverage von Hand
X <- model.matrix(fit)
x.neu <- c(1,  60, 0, 0, 2, 1, 0)             # Regressorvektor
h <- x.neu  %*% solve(t(X) %*% X) %*% x.neu   # Leverage 0.11157

# Eingabe, Forts.: 95%-Konfidenzintervall
sigma <- sqrt(sum(resid(fit)^2)/(105 - 7))    # 202.3201
SEoE <- sigma*sqrt(h)                         
1465.386 + c(-1, 1) * qt(0.975, 98) * SEoE

# Eingabe, Forts.: 95%-Pr?diktionsintervall
SEoF <- sigma*sqrt(1 + h)                     
1465.386 + c(-1, 1) * qt(0.975, 98) * SEoF

#____________
# DIAGNOSTIK
#____________

panel.smooth2 <- function (x, y, col = par("col"), bg = NA, pch = par("pch"), 
    cex = 1, col.smooth = "black", span = 2/3, iter = 3, ...) 
{
    points(x, y, pch = pch, col = col, bg = bg, cex = cex)
    ok <- is.finite(x) & is.finite(y)
    if (any(ok)) 
        lines(stats::lowess(x[ok], y[ok], f = span, iter = iter), 
            col = col.smooth, ...)
}
draw.graph2 <- function(fit, which = 1, ...)
{
	plot(fit, which = which, id.n = 0, panel = panel.smooth2, ...)
}

# Mit und ohne Log
fit <- lm(miete ~ ., data = wohnungen)
draw.graph2(fit)
#savePlot("diag-struktur2", type = "pdf")

draw.graph2(fit, which = 3)
#savePlot("diag-var", type = "pdf")

summary(fit)

# Heteroskedastizit?t
library(lmtest)
bptest(fit)
Anova(fit, white.adjust = FALSE)




hist(resid(fit), cex.axis = 1.5, cex.lab = 1.5, 
     main = '', breaks = "FD", ylab = "")
#savePlot("diag-norm1", type = "pdf")


library(car)
residualPlots(fit, col.quad = 1)
savePlot("diag-struktur1", type = "pdf")

par(mar = c(1.4, 1.6, 0.4, 0.4), 
	mgp = c(0.3, 0.3, 0.3), xaxt = "n", yaxt = "n", cex = 1.8)
draw.graph2(fit, which = 2, lwd = 1)


#savePlot("diag-norm2", type = "pdf")

# Unkorreliertheit
fit <- lm(miete ~ ., data = wohnungen)
summary(fit)

wohnungen4 <- wohnungen[rep(1:nrow(wohnungen), each = 4), ]
head(wohnungen4)
fit4 <- lm(miete ~ ., data = wohnungen4)
summary(fit4)

durbinWatsonTest(fit)

# Normalverteilung
plot(fit, which = 2)
hist(resid(fit))
shapiro.test(resid(fit))


# Leverage etc.
par(mar = c(5, 4, 2, 0.4))
fit <- lm(miete ~ ., data = wohnungen)
plot(fit, which = 5)
#savePlot("diag-lev1", type = "pdf")
boxplot(resid(fit))
#savePlot("diag-res1", type = "pdf")

summary(hatvalues(fit))
which.max(hatvalues(fit)) # 79

boxplot(residuals(fit))
cooks <- cooks.distance(fit)
tail(sort(cooks), 3)
fit2 <- lm(miete ~ ., data = wohnungen[-c(34, 57, 67), ])
summary(fit2)

library(robustbase)
fit3 <- lmrob(miete ~ ., data = wohnungen)
summary(fit3)



fit.log <- lm(log(miete) ~ . + log(flaeche) - flaeche, data = wohnungen)
par(mfrow = c(2, 2))
plot(fit.log)
#savePlot("diag-full", type = "pdf")



# Variablenselektion
fit <- lm(miete ~ 1, data = wohnungen)
fit.fwd <- step(fit, direction = "forward", 
                scope = ~ flaeche + lage + mietdauer + renoviert + garten)
summary(fit.fwd)

fit2 <- lm(miete ~ ., data = wohnungen)
fit.bwd <- step(fit2, direction = "backward")
summary(fit.bwd)
