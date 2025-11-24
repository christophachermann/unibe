library(dplyr)
library(tidyr)

# Übungsserie 4
# Aufgabe 1
anzahl.datensaetze = 40
a.anzahl.wiederholungen = 4
df.aufgabe1 <- data.frame(id = 1:anzahl.datensaetze)
df.aufgabe1$a <- ceiling(df.aufgabe1$id / a.anzahl.wiederholungen)
df.aufgabe1$b <- df.aufgabe1$id * .2 + 1
df.aufgabe1$c <- if_else((df.aufgabe1$a %% 2) == 0, "gerade", "ungerade")
df.aufgabe1$d <- if_else((df.aufgabe1$b - floor(df.aufgabe1$b) > 0.1), "ist nicht ganzzahlig", "ist ganzzahlig")
df.aufgabe1

# Aufgabe 2
# a
df.Experiment <- data.frame(Temp = c(0,60,120,180,240,300,360),
                            Druck = c(0.0002,0.03,0.75,8.8,57,247,806)) %>% 
# b
  mutate (Temp.K = Temp + 273.15,
          Druck.k.Pa = Druck * .133322)
# c
df.Experiment[df.Experiment$Druck==8.8,]$Druck = 9
# d
selektierte.zeilen = c(2,4,6)
df.Experiment2 <- df.Experiment[selektierte.zeilen,]

# Aufgabe 3
df.StatWiSo20088 <- read.table(file = "StatWiSo2008.txt",
                               header = TRUE,
                               sep= "\t") %>% 
# b add BMI
  mutate(bmi = KGewicht / ((KGroesse/100)^2))
# Geschlecht der ältesten Person im Daten
print (paste("Geschlecht der ältesten Person im Datensatz ist:",
             (df.StatWiSo20088[df.StatWiSo20088$GebJahrgang==min(df.StatWiSo20088$GebJahrgang, na.rm = T),]$Geschlecht) ))
# e Geburtstag aus Groesse berechnen

