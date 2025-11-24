library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)

n=354
mu = 18
mean.x=17.45
sd.x=0.82

# Voraussetzung
# Über die Verteilung ist nichts bekannt
# 

# Testverfahren
# Da nicht bekannt ist ob eine Normalverteilung vorliegt, kann kein T-Test verwendet werden.
# Es ist auch nicht bekannt, ob die Verteilung symmetrisch ist.
# Es kann weder ein Vorzeichen-Test, noch ein Wilcox-Ranked-Vorzeichen-Test verwendet werden, da die 
# einzelnen Messwerte nicht vorhanden sind.
# Die Stichprobe ist relativ gross (> 200), daher muss eine Normalverteilung nicht zwingend vorliegen um eine Z-Verteilung
# verwenden zu können
# Die Varianz ist nicht bekannt, die Stichprobenvarianz ist aber aufgrund der grossen Stichprobe als Schätzer verwendet werden
# Da nur überprüft werden soll, ob die Menge zurückgeht, kann ein einseitiger Test angewendet werden

# Hyothesen.
# H0 : Z(mean.X) >  (-1) * |Z(alpha.0.95)| 
# H1 : Z(mean.x) <  (-1) * |Z(alpha.0.95)| 

# Z(alpha.0.95) = - 1.645
# Z(mean.x) =  sqrt(n) * (mean.x - mu) / sd

z.mean.x = sqrt(n) * (mean.x - mu) / sd.x

# Interpretation: Die H0 wird verworfen, der z-Wert Z(mean.x) liegt deutlich im kritischen Bereich K < -1.645
p.mean.x = pnorm(z.mean.x, mean = 18, lower.tail = T)
print(p.mean.x)

