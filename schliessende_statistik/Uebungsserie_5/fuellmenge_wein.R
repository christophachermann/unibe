# Schliessende Statistik
# Uebungsserie 5 / Aufgabe 2

library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)

df.weinfuell.menge <- data.frame(fuellsample = c(750.9,750.5, 735.9,749.1, 749,749.8,751.3,750.4,750.9,749.1,
                        750.6, 749.1,746.5,754.7,744.7,751.5, 758.1,748.7,751.5,747.2,
                        748, 743.2,749.2,751.2,750.4,748.7,749.2,750.4,
                        747.4,749.3,750.6,750.5,752.6,747.8,754.9,748.2)
                        ) %>% 
  mutate (X2 = fuellsample^2)

summary(df.weinfuell.menge)

fuellmenge.n = nrow(df.weinfuell.menge)
fuellmenge.x.mean.2 = mean(df.weinfuell.menge$fuellsample, na.rm = T) ^ 2
fuellmenge.x.mean = mean(df.weinfuell.menge$fuellsample, na.rm = T)
fuellmenge.xi.2 = mean(df.weinfuell.menge$X2, na.rm = T)
fuellmenge.var = var(df.weinfuell.menge$fuellsample, na.rm = T)
fuellmenge.var2 = fuellmenge.xi.2 - fuellmenge.x.mean.2
fuellmenge.sd = sd(df.weinfuell.menge$fuellsample, na.rm = T)
fuellmenge.sd2 = sqrt(fuellmenge.var)


print(paste(fuellmenge.n,
fuellmenge.x.mean,
fuellmenge.var,
fuellmenge.var2,
fuellmenge.sd,
fuellmenge.sd2))

# qqplot
qqplot(x=df.weinfuell.menge$fuellsample, y=rnorm(1000000,750, 3.5464))
qqplot <- ggplot(data=df.weinfuell.menge, aes(sample=fuellsample)) +
  stat_qq()
ggplotly(qqplot)

t.test(x=df.weinfuell.menge$fuellsample, mu=750, sd=fuellmenge.sd, alternative = "less")
wilcox.test(x=df.weinfuell.menge$fuellsample, mu=750, alternative = "less")

pt(-1.697, 35, lower.tail = T)

ggplot(df.weinfuell.menge, aes(x = 1:nrow(df.weinfuell.menge)  ,y= as.numeric(fuellsample) )) +
  geom_point()

ggplot(df.weinfuell.menge) +
  geom_density(aes(x=as.numeric(fuellsample) ))


