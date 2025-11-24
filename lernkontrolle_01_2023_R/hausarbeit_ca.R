############################################################################
# CAS SDS 2022-2023
# Modul: Statistik-Software und Visualisierung von Daten
# Leistungskontrolle, abzugeben bis am 03.02.2023
#
# Name: Christoph Achermann
############################################################################


# Die Datei eye_wrinkles.txt enthaelt Daten zu einer Studie an Pferden.
# Es ging um die Frage, ob unterschiedliche Situationen, die kurzfristige 
# positive oder negative Emotionen ausloesen sollen, den Augenausdruck 
# (bzw. die Faltenbildung oberhalb des Auges) beeinflussen.
# Besten Dank an Hanno Wuerbel und Sara Hintze fuer die Erlaubnis, ihre 
# Daten im Rahmen des Statistik-Unterrichts zu verwenden. Bitte die Daten 
# nicht anderweitig weiterverwenden oder weitergeben.

# par(mfrow=c(3,2))
rm(list=ls())
# par(mfrow=c(1,1))

##########################################################
#### Aufgabe 1: Import, Datenaufbereitung (10 Punkte) ####
##########################################################


#### 1 (a) (1 Punkt) ####
# Importieren Sie die Datei als Data Frame "wrinkles" ins R. Die einzelnen 
# Variablen in der Datei sind mit Tabulator-Zeichen voneinander getrennt.

wrinkles <- read.csv("eye_wrinkles.txt", header = T, sep="\t", skipNul = T)

#### 1 (b) (1 Punkt) ####
# Verschaffen Sie sich einen Ueberblick ueber die vorhandenen Variablen. 
# Welche Variablen mit eigentlich numerischen Werten wurden nicht als solche 
# importiert? Weshalb wurden diese Variablen nicht wie gewuenscht importiert?
# Bei welchen weiteren Variablen sind beim Uebernehmen der Daten vermutlich 
# Probleme aufgetreten?

summary(wrinkles)
print(wrinkles)
# CA: Die Attribute number, und angle wurden als character-Spalten interpretiert,
# CA: da die NA-Werte im Datensatz mit dem String "n.a." repräsentiert sind
# CA: Am Ende einiger Zeilen sind offensichtlich Tabs eingefügt worden, die als 
# CA: leere Spalten interpretiert wurden.


#### 1 (c) (1 Punkt) ####
# Wandeln Sie die eigentlich numerischen Variablen aus (b) in ein passendes 
# Format um.

wrinkles$number=as.numeric(wrinkles$number)
wrinkles$angle=as.numeric(wrinkles$angle)

#### 1 (d) (1 Punkt) ####
# Entfernen Sie alle Variablen, die keinerlei Information enthalten, aus dem 
# Data Frame wrinkles.

# CA: entferne alle Spalten mit ausschliesslich NA-Werten
wrinkles <- wrinkles[, !sapply(wrinkles, function(x)all(is.na(x))), drop=F]


#### 1 (e) (1 Punkt) ####
# Die Daten sollten eigentlich 542 Beobachtungen umfassen. Wieviele Zeilen 
# hat der Data Frame wrinkles? Wieso sind es mehr als 542?
library(tidyr)
print(paste("wrinkles hat:", nrow(wrinkles), " Zeilen"))
print(paste("Es befinden sich ", nrow(wrinkles[wrinkles$horse == "",]), "Leerzeilen im File, die keinem Pferd zugewiesen werden können." ))
# CA: Am Ende des Datenfiles befinden sich leere Zeilen, die keinem Pferd zugewiesen werden können.

#### 1 (f) (1 Punkt) ####
# Entfernen Sie die ueberzaehligen Zeilen gemaess (e) aus dem Data Frame.

# Entferne alle Zeilen ohne horse-Wert, da in diesen 
wrinkles <- wrinkles[(wrinkles$horse != "" | is.na(wrinkles$horse)),]

# Falls Sie einen Teil der obenstehenden Aufgaben nicht loesen konnten, 
# koennen Sie die soweit aufbereiteten Daten auch direkt aus der Datei 
# wrinkles_h1.txt importieren: 
# wrinkles <- read.delim('wrinkles_h1.txt')


#### 1 (g) (0.5 Punkte) ####
# Welche Werte kommen in der Variable shape.of.eye.lid vor?

print(unique(wrinkles$shape.of.eye.lid))


#### 1 (h) (1.5 Punkte) ####
# Wandeln Sie die Variable shape.of.eye.lid in einen geordneten Faktor um, der 
# die Levels "round", "weakly" und "strongly" hat (in dieser Reihenfolge). 
# Ersetzen Sie dabei Angaben, die sich auch mit etwas gutem Willen nicht 
# diesen Stufen zuordnen lassen, durch NA-Werte.

wrinkles$shape.of.eye.lid[wrinkles$shape.of.eye.lid == "weakly "] = "weakly"
wrinkles$shape.of.eye.lid[wrinkles$shape.of.eye.lid == "n.a."] = NA_character_
print(unique(wrinkles$shape.of.eye.lid))
wrinkles$shape.of.eye.lid <- factor( wrinkles$shape.of.eye.lid, levels=c("round","weakly","strongly"),labels=c("round","weakly","strongly"))
summary(wrinkles$shape.of.eye.lid)

#### 1 (i) (1 Punkt) ####
# Erzeugen Sie im Data Frame wrinkles eine neue Variable treatment2, welche 
# die Werte von treatment in "positive" und "negative" (ohne die Zahl) 
# zusammenfasst.

unique(wrinkles$treatment)
# CA: alle negativen Werte in neue Variable schreiben
wrinkles$treatment2 = ifelse(grepl("^negative",wrinkles$treatment), "negative",wrinkles$treatment)
# CA: alle positiven Werte in neue Variable schreiben
wrinkles$treatment2 = ifelse(grepl("^positive",wrinkles$treatment), "positive",wrinkles$treatment2)
# CA: schreibe Variable in 2 Schritten, da in einem neuen Dataset allenfalls Fehlerhafte Zeilen zum Complement der ifelse-Abfrage gehören könnten, oder ein zusätzlicher
# CA: regulärer WErt eingeführt werden könnte.
# CA: dies würden dann fehlerhaft dem alternativen WErt zugeordnet
unique(wrinkles$treatment2)

#### 1 (j) (1 Punkt) ####
# Setzen Sie den Wert dieser Variable treatment2 fuer alle Beobachtungen, bei 
# denen die Variable phase den wert "control" hat, auf "control". (Zu jeder 
# "positiven" oder "negativen" Situation gab es eine eigene "Kontrollmessung" 
# unter normalen Bedingungen.)

wrinkles$treatment2[wrinkles$phase == "control"] = "control"


# Falls Sie einen Teil der obenstehenden Aufgaben nicht loesen konnten, 
# koennen Sie die soweit aufbereiteten Daten auch direkt aus der Datei 
# wrinkles_h2.txt importieren. (Die Reihenfolge der Stufen von 
# shape.of.eye.lid ist dann nicht wie gewuenscht, was aber fuer die 
# Fortsetzung nicht relevant ist.) 
# wrinkles <- read.delim('wrinkles_h2.txt', colClasses=c(shape.of.eye.lid='factor'))


####################################################################
#### Aufgabe 2: Analysen mit dem Data Frame wrinkles (7 Punkte) ####
####################################################################


#### 2 (a) (1 Punkt) ####
# Erzeugen Sie eine Kreuztabelle: Welches Pferd (Variable horse) kommt mit  
# welcher Seite (Variable side) wie oft im Data Frame wrinkles vor?

table(wrinkles$horse, wrinkles$side)


#### 2 (b) (1.5 Punkte) ####
# Bestimmen Sie im Data Frame wrinkles zum gemessenen Winkel (Variable angle) 
# das 20%- und das 80%-Quantil ueber alle Beobachtungen. Ignorieren Sie dabei 
# fehlende Werte.

list.quantile <- c(.2,.8)
quantile(wrinkles$angle, probs = list.quantile, na.rm = T)


#### 2 (c) (1.5 Punkte) ####
# Erzeugen Sie zur Variable angle ein Histogramm, wobei als Klassengrenzen 
# die Werte -2.5, 2.5, 7.5, ..., 47.5 verwendet werden sollen. 
# (Was faellt auf?)

list.hist.breaks <- seq(-2.5,47.5,5)
hist(wrinkles$angle, breaks = list.hist.breaks)


#### 2 (d) (2 Punkte*) ####
# Wiederholen Sie Teil (b), aber berechnen Sie die Quantile separat pro Wert
# der Variable shape.of.eye.lid.
# Hinweis: Bei der Verwendung der Funktion tapply kann man der gewuenschten 
# "Auswertungsfunktion" aehnlich wie bei apply oder lapply weitere Parameter 
# uebergeben - bei Bedarf finden sich weitere Informationen dazu in der Hilfe 
# zu tapply.

# CA: Mit Percentilen für den Shape NA, mit dplyr
# CA: normalerweise arbeite ich mit dplyr und pipes
# CA: ich habe in diesen Aufgaben mehrheitlich darauf verzichtet
# CA: bei wenigen Aufgaben fand ich aber die Lösung mit Pipes elegant und habe sie 
# CA: angewendet.
if (!is.element("dplyr", installed.packages()[,1])){
  install.packages(p, dep = TRUE)}
require("dplyr", character.only = TRUE)

wrinkles %>% 
  group_by(shape.of.eye.lid) %>% 
  summarize (
    quant20 = quantile(angle, probs = list.quantile[1], na.rm=T),
    quant80 = quantile(angle, probs = list.quantile[2], na.rm=T))
# CA: Mit Base-Funktion und ohne den Shape NA
tapply(wrinkles$angle, 
       wrinkles$shape.of.eye.lid, 
       quantile, 
       p=list.quantile,
       na.rm=T)

#### 2 (e) (1 Punkt) ####
# Erzeugen Sie einen Boxplot, welcher die Werte der Variable angle nach den 
# Werten der Variable shape.of.eye.lid gruppiert darstellt.


boxplot(wrinkles$angle ~ wrinkles$shape.of.eye.lid)


##################################################################
#### Aufgabe 3: Aggregieren der Daten pro Pferd (11.5 Punkte) ####
##################################################################

# Nun soll ein neuer Data Frame erzeugt werden, der gewisse gleichbleibende 
# Angaben zu jedem einzelnen Pferd enthaelt, wobei in diesem Data Frame pro 
# Pferd nur noch eine Zeile vorkommen soll.


#### 3 (a) (1 Punkt) ####
# Erzeugen Sie dazu zunaechst einen Vektor mit allen Zeilennummern zum Data 
# Frame wrinkles (also mit den ganzen Zahlen von 1 bis zur Anzahl Zeilen).

list.wrinkles.zeilen <- 1:nrow(wrinkles)


#### 3 (b) (1 Punkt) ####
# Waehlen Sie aus diesem Vektor die Zeilennummern aus, bei denen die 
# dazugehoerigen Zeilen in wrinkles zum Pferd mit dem Namen "Demetrius" 
# (in der Variable horse) gehoeren.

list.wrinkles.zeilen[wrinkles$horse=="Demetrius"]


#### 3 (c) (0.5 Punkte) ####
# Bestimmen Sie die kleinste solche Zeilennummer.

min(list.wrinkles.zeilen[wrinkles$horse=="Demetrius"])


#### 3 (d) (1 Punkt) ####
# Definieren Sie eine Funktion horse.first.row.number, der man als Parameter 
# einen Pferdenamen uebergibt. Die Funktion soll die Nummer der Zeile im 
# Data Frame wrinkles zurueckgeben, in der die erste Beobachtung zu diesem 
# Pferd steht.

horse.first.row.number <- function(Pferdename, Pferdedaten){
  if(nrow(wrinkles[wrinkles$horse == Pferdename,])){
  outdata <- min((1:nrow(Pferdedaten) )[Pferdedaten$horse == Pferdename])}
  else {outdata = paste0("Variable horse, mit dem Wert '", Pferdename, "' ist im Datensatz nicht vertreten.")}
  return(outdata)
}


#### 3 (e) (0.5 Punkte) ####
# Testen Sie Ihre Funktion: Was ist die erste Zeilennummer, in der eine 
# Beobachtung zum Pferd "Valentino" vorkommt?

# CA: Testfunktion mit einem flschen Index testen
int.testindex <- -1
print("mit falschem Wert testen.")
print(ifelse(min(grep("Valentino", wrinkles$horse)) == int.testindex, "Der Rückgabewert der Fuktion ist richtig", "Der Rückgabewert der Fuktion ist falsch"))
# CA: Testfunktion ausführen
int.testindex <- horse.first.row.number("Valentino",wrinkles)
print(ifelse(min(grep("Valentino", wrinkles$horse)) == int.testindex, "Der Rückgabewert der Fuktion ist richtig", "Der Rückgabewert der Fuktion ist falsch"))

#### 3 (f) (1.5 Punkte*) ####
# Wenden Sie Ihre Funktion auf jeden vorkommenden Pferdenamen an und fassen 
# Sie die resultierenden Zeilennummern zu einem Vektor zusammen.

list.pferdenamen <- unique(wrinkles$horse)
print(list.pferdenamen)
list.first.appearance <- unlist(lapply(list.pferdenamen, FUN = horse.first.row.number, Pferdedaten=wrinkles))
print(list.first.appearance)

#### 3 (g) (1 Punkt) ####
# Erstellen Sie nun unter Verwendung der Zeilennummern aus (f) den neuen Data 
# Frame "horses", der pro Pferd nur eine einzige Zeile enthaelt, mit folgenden 
# Variablen aus dem Data Frame wrinkles: horse, gender, breed, dob
# (Falls Sie Teil (f) nicht loesen konnten, nehmen Sie fuer den Moment an, die 
# gewuenschten Zeilennummern waeren in einem Vektor the.rows gespeichert.)

horses <- wrinkles[list.first.appearance, c("horse","gender","breed","dob")]


# Falls Sie einen Teil der obenstehenden Aufgaben nicht loesen konnten, 
# koennen Sie den Data Frame horses auch direkt mit folgendem Code aus dem 
# Data Frame wrinkles erzeugen:
# horses <- unique(wrinkles[, c('horse', 'gender', 'breed', 'dob')])


#### 3 (h) (1 Punkt) ####

# Erzeugen Sie im Data Frame horses eine neue numerische Variable decade, in 
# welcher die Geburtsjahre (Variable dob) 1990-1999 zu 199, 2000-2009 zu 200 
# und 2010-2019 zu 201 zusammengefasst sind.

horses$decade = floor(horses$dob/10)


#### 3 (i) (1 Punkt) ####
# Sortieren Sie den ganzen Data Frame horses nach den Namen der Pferde 
# (Variable horse, aufsteigend). 
# (Hinweis: Die urspruengliche Sortierung wird dadurch nur leicht veraendert.)

horses <- horses[order(horses$horse, decreasing = F),]


#### 3 (j) (1 Punkt) ####
# Waehlen Sie aus dem Data Frame wrinkles alle Zeilen aus, bei denen 
# treatment2 den Wert "positive" hat und der Wert von angle nicht fehlt.
# (Sie brauchen das Ergebnis nicht abzuspeichern.)

wrinkles[wrinkles$treatment2 == "positive" & !(is.na(wrinkles$angle)),]


#### 3 (k) (0.5 Punkte) ####
# Berechnen Sie pro Pferd den Median der Variable "angle" ueber alle 
# Beobachtungen, bei denen treatment2 den Wert "positive" hat und der 
# Wert von angle nicht fehlt. Speichern Sie diese Mediane in einem 
# Vektor mit dem Namen angle.pos.

current.data.set <- wrinkles[wrinkles$treatment2 == "positive" & !(is.na(wrinkles$angle)),]
angle.pos <-  tapply(current.data.set$angle, current.data.set$horse, median)


#### 3 (l) (0.5 Punkte) ####
# Wiederholen Sie Teilaufgabe (k) fuer die Werte "negative" bzw. "control" 
# von treatment2; speichern Sie die Mediane in den Vektoren angle.neg bzw. 
# angle.cont ab.

current.data.set <- wrinkles[wrinkles$treatment2 == "negative" & !(is.na(wrinkles$angle)),]
angle.neg <-  tapply(current.data.set$angle, current.data.set$horse, median)
current.data.set <- wrinkles[wrinkles$treatment2 == "control" & !(is.na(wrinkles$angle)),]
angle.cont <-  tapply(current.data.set$angle, current.data.set$horse, median)


#### 3 (m) (1 Punkt) ####
# Fuegen Sie die Mediane der Winkel aus (k) und (l) als neue Variablen 
# angle.pos, angle.neg und angle.cont zum Data Frame horses hinzu. Stellen 
# Sie dabei sicher, dass die Eintraege den richtigen Pferden zugeordnet werden.

horses$angle.pos <- angle.pos[horses$horse]
horses$angle.neg <- angle.neg[horses$horse]
horses$angle.cont <- angle.cont[horses$horse]


# Falls Sie einen Teil der obenstehenden Aufgaben nicht loesen konnten, 
# koennen Sie den Data Frame horses auch direkt aus der Datei 
# horses_h1.txt importieren: 
# horses <- read.delim('horses_h1.txt')


####################################################################
#### Aufgabe 4: Analysen mit dem Data Frame horses (9.5 Punkte) ####
####################################################################


#### 4 (a) (1 Punkt) ####
# Bestimmen Sie im Data Frame horses den Mittelwert und die Standardabweichung 
# des Geburtsjahrs der Pferde (Variable dob).

median(horses$dob, na.rm = T)
sd (horses$dob, na.rm = T)

#### 4 (b) (1 Punkt) ####
# Erzeugen Sie ein Stabdiagramm mit den Haeufigkeiten der Hengste und der 
# Stuten (gemaess der Variable gender) im Data Frame horses.

plot(table(horses$gender))


#### 4 (c) (1 Punkt) ####
# Erzeugen Sie einen Scatterplot, in welchem die Variable angle.cont auf der 
# x-Achse und die Variable angle.pos auf der y-Achse dargestellt werden.
# (Wieso sind nur 13 statt 16 Punkte sichtbar?)

 
plot(horses$angle.cont, horses$angle.pos)
print(horses[,c("angle.cont","angle.pos")])
# CA: fasse Datensätze zusammen, um identische Datenpunkte zu identifizieren
current.data.set <- horses %>% 
  ungroup () %>% 
  group_by(angle.cont, angle.pos) %>% 
  summarize (anzahl.datenpunkte = n()) %>% 
  filter (anzahl.datenpunkte > 1)
print("Die folgenden Datenpunkte werden nur einmal dargestellt, sie kommen im Datensatz aber mehrmals vor. Sie werden 'übereinander' geplottet.")
print(horses %>% ungroup() %>% group_by(angle.cont, angle.pos) %>% 
  summarize (anzahl.datenpunkte = n()) %>% 
  filter (anzahl.datenpunkte>1))
rm(current.data.set)

#### 4 (d) (1 Punkt) ####
# Modifizieren Sie den Scatterplot aus (c) so, dass die Punkte fuer alle 
# Pferde der Rasse "FM" (Variable breed) mit einem roten "F", fuer alle anderen 
# Rassen mit einem blauen "O" (fuer "other") dargestellt werden. 

colors = c("red", "blue")
shapes = c("F","o")

current.data.set <- horses
current.data.set$meta.breed <- factor(ifelse(current.data.set$breed == "FM", "FM", "other"))
breed.plot <- plot(current.data.set$angle.cont, 
     current.data.set$angle.pos, 
     col=colors[current.data.set$meta.breed],
     pch=shapes[current.data.set$meta.breed])


#### 4 (e) (1 Punkt) ####
# Fuegen Sie eine passende Legende hinzu. Platzieren Sie diese so, dass keine 
# Punkte verdeckt werden.

# CA: Wenn nur eine Grafik angezeigt wird, dann wird kein Element durch die Legende 
# CA: überdeckt. par(mfrow=c(3,2)) führt dazu dass einige Werte überdeckt werden
# CA: Ich gehe davon aus, dass die Aufgabe im Setting par(mfrow=c(1,1)) bewertet wird
legend("topleft",
       legend = c("FM","other"),
       col = colors,
       pch = shapes)


#### 4 (f) (0.5 Punkte) ####
# Fuegen Sie eine Hilfslinie hinzu, die angibt, wo im Plot die Winkel gleich 
# gross waeren (also die Gerade mit y = x).

abline(0, 1)


#### 4 (g) (2 Punkte*) ####
# Stellen Sie die Geburtsjahre (Variable dob) der Pferde nach Rasse (breed) 
# gruppiert mit einem Strip Plot dar. Dabei soll die Jahres-Achse mit 
# "Year of Birth" und die Achse mit den Rassen mit "Breed" beschriftet werden.
# Verwenden Sie dazu bei Bedarf die Hilfe zur Funktion stripchart.

stripchart(dob ~ breed, data = current.data.set,
           xlab = "Year of Birth",
           ylab = "Breed")


#### 4 (h) (2 Punkte*) ####
# Erzeugen Sie einen Mosaik-Plot, in dem fuer den Data Frame horses die 
# Haeufigkeiten jeder Kombination der Variablen decade und gender dargestellt 
# sind. Als Titel sollen Sie "Horses: Decade of Birth vs. Gender" verwenden.
# Installieren Sie dazu noetigenfalls das Package vcd und laden Sie es;
# verwenden Sie bei Bedarf die Hilfe zur Funktion mosaicplot aus diesem 
# Package.

# CA: Wenn notwendig wird das Package installiert
if (!is.element("vcd", installed.packages()[,1])){
  install.packages(p, dep = TRUE)}
  require("vcd", character.only = TRUE)

# mosaicplot(table(horses$gender, horses$decade), main = "Horses: Decade of Birth vs. Gender")



##############################################################
#### Aufgabe 5: Simulation vereinfachter Daten (7 Punkte) ####
##############################################################


# Stellen Sie sich vor, Sie haetten die realen Daten noch nicht. Erzeugen Sie 
# einen leicht vereinfachten, simulierten Data Frame horses.sim, den Sie zu 
# Testzwecken verwenden koennten. Dieser Data Frame soll 16 Zeilen umfassen 
# und folgende Variablen enthalten:
# - horse mit den Werten "Horse_a", "Horse_b", ..., "Horse_p"  (1 Punkt)
#   (Hinweis: Das R-Objekt letters vereinfacht die Loesung.)
# - gender: "Mare" (mit Wahrscheinlichkeit 0.2) oder "Stallion" (mit 
#   Wahrscheinlichkeit 0.8) (1 Punkt)
# - breed: "FM" (mit Wahrscheinlichkeit 0.7), "French Trotter" (mit 
#   Wahrscheinlichkeit 0.1) oder "other" (mit Wahrscheinlichkeit 0.2) 
#   (1.5 Punkte)
# - dob: uniformverteilt auf [1995, 2020], gerundet auf ganze Zahlen (1 Punkt)
# - angle.pos: Genau 0 (mit Wahrscheinlichkeit 0.2) oder sonst normalverteilt 
#   mit Erwartungswert 35 und Standardabweichung 12) (2.5 Punkte*)

# CA: Variable Horses generieren
horses.sim = data.frame(horse = paste0("Horse_",letters[1:16]))
horses.sim$gender = sample(c(rep("Mare",2)  , rep("Stallion",8)), size=16, replace = T)
horses.sim$breed = sample(c(rep("FM",7), rep("French Trotter",1), rep("other",2)), size=16, replace = T)
horses.sim$dob = sample(1995:2020, size = 16, replace = T)
# generie Wert 0 mit P=0.2
sim.angle.pos = sample (c(rep(0,2),rep(1,8)), size = 16, replace = T)
# für Werte != 0; normalverteilte Werte erzeugen
sim.angle.pos[(sim.angle.pos != 0)] = rnorm(length(sim.angle.pos[(sim.angle.pos != 0)]),35,12)
horses.sim$angle.pos = sim.angle.pos


