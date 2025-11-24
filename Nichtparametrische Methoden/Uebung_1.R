# CAS Statistical Data Science
# Christoph Achermann
# 18.3.2023
# Übungsserie 1

# Aufgabe 1
library(coin)
library(dplyr)
library(tidyr)
library(ggplot2)
library(openxlsx)


df.plastik <- data.frame(  read.csv2(file = "Plastik.csv", sep = ";") ) %>% 
  mutate (Gruppe = as.factor(Gruppe),
          Festigkeit = as.numeric(Festigkeit))
names(df.plastik)
summary(df.plastik)

a = 4.5
b = .1
c = -900
x1=(-b + sqrt((-b)^2 - 4*a*c)) / 2*a
x2=(-b - sqrt((-b)^2 - 4*a*c)) / 2*a




?wilcox.test ()
?wilcoxsign_test()
?binom.test()
# Die Ausgangslage erfordert einen unverbundenen Zweistichproben-Test, da zwei verschiedene Typen von Säcken miteinander verglichen werden.
# H0: Theta1 = Theta2 H1: Theta1 != Theta2
# Mögliche Tests:


# 2 Plots nebeneinander
par(mfrow = c(4,2))
qqnorm(as.numeric( (df.plastik %>% filter (Gruppe == "A"))$Festigkeit))
qqline(as.numeric( (df.plastik %>% filter (Gruppe == "A"))$Festigkeit))
qqnorm(as.numeric( (df.plastik %>% filter (Gruppe == "B"))$Festigkeit))
qqline(as.numeric( (df.plastik %>% filter (Gruppe == "B"))$Festigkeit))
# dens.a <- density(as.numeric( (df.plastik %>% filter (Gruppe == "A"))$Festigkeit))
# dens.b <- density(as.numeric( (df.plastik %>% filter (Gruppe == "B"))$Festigkeit))

# plot(dens.a)
# plot(dens.b)
# plot(point)
ggplot(df.plastik, aes(x= Festigkeit, y = Gruppe)) +
  geom_point()

# Anova kann nicht verwendet werden, da keine Normalverteilung trotzdem kurz geschaut, was 
# raus kommt
fit.plastik <- lm(Festigkeit~Gruppe, df.plastik)
anova(fit.plastik)
wilcoxsign_test(formula = Festigkeit ~ Gruppe, data= df.plastik, conf.level= 0.95)
wilcox_test(Festigkeit ~ Gruppe, data=df.plastik, subset=Gruppe, conf.level= 0.95)

# Die beiden Stichproben erfüllen folgende Bedingungen nicht:
# Normalverteilung ist nicht gegeben und die Stichproben sind klein
# Die beiden Stichproben sind nicht gepaart.
# Damit bietet sich der Mann-Whitney U-Test oder der Wilcoxon Rangsummen-Test an


# df.wahlen <- read.xlsx("RR2023_LU_1WG_Gesamt.xlsx")
# df.wahlen <- read.xlsx("KR2023_LS_Gesamt.xls")
# wb.wahlen <- openxlsx::readWorkbook("KR2023_LS_Gesamt.xls")
# View(df.wahlen)
# wb.wahlen$

# Aufgabe 2
df.lungen <- data.frame(  read.csv2(file = "Lungen.csv", sep = ";") ) 

df.lungen2 <- data.frame(zeitpunkt = "vorher", wert = df.lungen$vorher) %>% 
  union_all(data.frame(zeitpunkt = "nachher", wert = df.lungen$nachher)) %>% 
  mutate (zeitpunkt = as.factor(zeitpunkt),
          wert = as.numeric(wert),
          bin = cut(wert, 20))
df.lungen3 <- df.lungen2 %>% 
  group_by(zeitpunkt, bin) %>% 
  summarise(n = n())
qqnorm (df.lungen$vorher)
qqline (df.lungen$vorher)
qqnorm(df.lungen$nachher)
qqline(df.lungen$nachher)
# insbesondere vor der Opertation liegt keine Normalverteilung vor
plot (x = df.lungen2$wert, y= df.lungen2$zeitpunkt)
par(mfrow=c(1,2))
# die Verteilung ist nicht symmetrisch
plot (x = df.lungen2$wert, y= df.lungen2$zeitpunkt)
abline (v = median((df.lungen2 %>% filter (zeitpunkt == "vorher"))$wert))
abline (v = median((df.lungen2 %>% filter (zeitpunkt == "nachher"))$wert))
# ggplot (df.lungen2, aes(x=wert, group=zeitpunkt)) +
#   geom_density()
# ggplot (df.lungen2,aes(x=wert, y=zeitpunkt)) +
#   geom_point()
# 
ggplot(df.lungen3) + 
  geom_point(aes(x=bin, y=n)) +
  facet_wrap( ~ zeitpunkt) 
# die Differenz der Gruppen sollte symmetrisch verteilt, sein, falls H0 gültig ist
# Symmetrie muss für die Anwendung des WVR in diesem Fall nicht gegeben sein
boxplot(x=df.lungen2$wert, y=df.lungen2$zeitpunkt)

wilcox_test(as.numeric(df.lungen2$wert), subset=df.lungen2$zeitpunkt)
