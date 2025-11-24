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



##########################################################
#### Aufgabe 1: Import, Datenaufbereitung (10 Punkte) ####
##########################################################


#### 1 (a) (1 Punkt) ####
# Importieren Sie die Datei als Data Frame "wrinkles" ins R. Die einzelnen 
# Variablen in der Datei sind mit Tabulator-Zeichen voneinander getrennt.

wrinkles <- read.table("eye_wrinkles.txt")


#### 1 (b) (1 Punkt) ####
# Verschaffen Sie sich einen Ueberblick ueber die vorhandenen Variablen. 
# Welche Variablen mit eigentlich numerischen Werten wurden nicht als solche 
# importiert? Weshalb wurden diese Variablen nicht wie gewuenscht importiert?
# Bei welchen weiteren Variablen sind beim Uebernehmen der Daten vermutlich 
# Probleme aufgetreten?

...

# ...


#### 1 (c) (1 Punkt) ####
# Wandeln Sie die eigentlich numerischen Variablen aus (b) in ein passendes 
# Format um.

...


#### 1 (d) (1 Punkt) ####
# Entfernen Sie alle Variablen, die keinerlei Information enthalten, aus dem 
# Data Frame wrinkles.

...


#### 1 (e) (1 Punkt) ####
# Die Daten sollten eigentlich 542 Beobachtungen umfassen. Wieviele Zeilen 
# hat der Data Frame wrinkles? Wieso sind es mehr als 542?

...

# ...


#### 1 (f) (1 Punkt) ####
# Entfernen Sie die ueberzaehligen Zeilen gemaess (e) aus dem Data Frame.

...


# Falls Sie einen Teil der obenstehenden Aufgaben nicht loesen konnten, 
# koennen Sie die soweit aufbereiteten Daten auch direkt aus der Datei 
# wrinkles_h1.txt importieren: 
# wrinkles <- read.delim('wrinkles_h1.txt')


#### 1 (g) (0.5 Punkte) ####
# Welche Werte kommen in der Variable shape.of.eye.lid vor?

...


#### 1 (h) (1.5 Punkte) ####
# Wandeln Sie die Variable shape.of.eye.lid in einen geordneten Faktor um, der 
# die Levels "round", "weakly" und "strongly" hat (in dieser Reihenfolge). 
# Ersetzen Sie dabei Angaben, die sich auch mit etwas gutem Willen nicht 
# diesen Stufen zuordnen lassen, durch NA-Werte.

...


#### 1 (i) (1 Punkt) ####
# Erzeugen Sie im Data Frame wrinkles eine neue Variable treatment2, welche 
# die Werte von treatment in "positive" und "negative" (ohne die Zahl) 
# zusammenfasst.

...


#### 1 (j) (1 Punkt) ####
# Setzen Sie den Wert dieser Variable treatment2 fuer alle Beobachtungen, bei 
# denen die Variable phase den wert "control" hat, auf "control". (Zu jeder 
# "positiven" oder "negativen" Situation gab es eine eigene "Kontrollmessung" 
# unter normalen Bedingungen.)

...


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

...


#### 2 (b) (1.5 Punkte) ####
# Bestimmen Sie im Data Frame wrinkles zum gemessenen Winkel (Variable angle) 
# das 20%- und das 80%-Quantil ueber alle Beobachtungen. Ignorieren Sie dabei 
# fehlende Werte.

...


#### 2 (c) (1.5 Punkte) ####
# Erzeugen Sie zur Variable angle ein Histogramm, wobei als Klassengrenzen 
# die Werte -2.5, 2.5, 7.5, ..., 47.5 verwendet werden sollen. 
# (Was faellt auf?)

...


#### 2 (d) (2 Punkte*) ####
# Wiederholen Sie Teil (b), aber berechnen Sie die Quantile separat pro Wert
# der Variable shape.of.eye.lid.
# Hinweis: Bei der Verwendung der Funktion tapply kann man der gewuenschten 
# "Auswertungsfunktion" aehnlich wie bei apply oder lapply weitere Parameter 
# uebergeben - bei Bedarf finden sich weitere Informationen dazu in der Hilfe 
# zu tapply.

...


#### 2 (e) (1 Punkt) ####
# Erzeugen Sie einen Boxplot, welcher die Werte der Variable angle nach den 
# Werten der Variable shape.of.eye.lid gruppiert darstellt.

...



##################################################################
#### Aufgabe 3: Aggregieren der Daten pro Pferd (11.5 Punkte) ####
##################################################################

# Nun soll ein neuer Data Frame erzeugt werden, der gewisse gleichbleibende 
# Angaben zu jedem einzelnen Pferd enthaelt, wobei in diesem Data Frame pro 
# Pferd nur noch eine Zeile vorkommen soll.


#### 3 (a) (1 Punkt) ####
# Erzeugen Sie dazu zunaechst einen Vektor mit allen Zeilennummern zum Data 
# Frame wrinkles (also mit den ganzen Zahlen von 1 bis zur Anzahl Zeilen).

...


#### 3 (b) (1 Punkt) ####
# Waehlen Sie aus diesem Vektor die Zeilennummern aus, bei denen die 
# dazugehoerigen Zeilen in wrinkles zum Pferd mit dem Namen "Demetrius" 
# (in der Variable horse) gehoeren.

...


#### 3 (c) (0.5 Punkte) ####
# Bestimmen Sie die kleinste solche Zeilennummer.

...


#### 3 (d) (1 Punkt) ####
# Definieren Sie eine Funktion horse.first.row.number, der man als Parameter 
# einen Pferdenamen uebergibt. Die Funktion soll die Nummer der Zeile im 
# Data Frame wrinkles zurueckgeben, in der die erste Beobachtung zu diesem 
# Pferd steht.

...


#### 3 (e) (0.5 Punkte) ####
# Testen Sie Ihre Funktion: Was ist die erste Zeilennummer, in der eine 
# Beobachtung zum Pferd "Valentino" vorkommt?

...


#### 3 (f) (1.5 Punkte*) ####
# Wenden Sie Ihre Funktion auf jeden vorkommenden Pferdenamen an und fassen 
# Sie die resultierenden Zeilennummern zu einem Vektor zusammen.

...


#### 3 (g) (1 Punkt) ####
# Erstellen Sie nun unter Verwendung der Zeilennummern aus (f) den neuen Data 
# Frame "horses", der pro Pferd nur eine einzige Zeile enthaelt, mit folgenden 
# Variablen aus dem Data Frame wrinkles: horse, gender, breed, dob
# (Falls Sie Teil (f) nicht loesen konnten, nehmen Sie fuer den Moment an, die 
# gewuenschten Zeilennummern waeren in einem Vektor the.rows gespeichert.)

...


# Falls Sie einen Teil der obenstehenden Aufgaben nicht loesen konnten, 
# koennen Sie den Data Frame horses auch direkt mit folgendem Code aus dem 
# Data Frame wrinkles erzeugen:
# horses <- unique(wrinkles[, c('horse', 'gender', 'breed', 'dob')])


#### 3 (h) (1 Punkt) ####

# Erzeugen Sie im Data Frame horses eine neue numerische Variable decade, in 
# welcher die Geburtsjahre (Variable dob) 1990-1999 zu 199, 2000-2009 zu 200 
# und 2010-2019 zu 201 zusammengefasst sind.

...


#### 3 (i) (1 Punkt) ####
# Sortieren Sie den ganzen Data Frame horses nach den Namen der Pferde 
# (Variable horse, aufsteigend). 
# (Hinweis: Die urspruengliche Sortierung wird dadurch nur leicht veraendert.)

...


#### 3 (j) (1 Punkt) ####
# Waehlen Sie aus dem Data Frame wrinkles alle Zeilen aus, bei denen 
# treatment2 den Wert "positive" hat und der Wert von angle nicht fehlt.
# (Sie brauchen das Ergebnis nicht abzuspeichern.)

...


#### 3 (k) (0.5 Punkte) ####
# Berechnen Sie pro Pferd den Median der Variable "angle" ueber alle 
# Beobachtungen, bei denen treatment2 den Wert "positive" hat und der 
# Wert von angle nicht fehlt. Speichern Sie diese Mediane in einem 
# Vektor mit dem Namen angle.pos.

...


#### 3 (l) (0.5 Punkte) ####
# Wiederholen Sie Teilaufgabe (k) fuer die Werte "negative" bzw. "control" 
# von treatment2; speichern Sie die Mediane in den Vektoren angle.neg bzw. 
# angle.cont ab.

...


#### 3 (m) (1 Punkt) ####
# Fuegen Sie die Mediane der Winkel aus (k) und (l) als neue Variablen 
# angle.pos, angle.neg und angle.cont zum Data Frame horses hinzu. Stellen 
# Sie dabei sicher, dass die Eintraege den richtigen Pferden zugeordnet werden.

...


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

...


#### 4 (b) (1 Punkt) ####
# Erzeugen Sie ein Stabdiagramm mit den Haeufigkeiten der Hengste und der 
# Stuten (gemaess der Variable gender) im Data Frame horses.

...


#### 4 (c) (1 Punkt) ####
# Erzeugen Sie einen Scatterplot, in welchem die Variable angle.cont auf der 
# x-Achse und die Variable angle.pos auf der y-Achse dargestellt werden.
# (Wieso sind nur 13 statt 16 Punkte sichtbar?)

...


#### 4 (d) (1 Punkt) ####
# Modifizieren Sie den Scatterplot aus (c) so, dass die Punkte fuer alle 
# Pferde der Rasse "FM" (Variable breed) mit einem roten "F", fuer alle anderen 
# Rassen mit einem blauen "O" (fuer "other") dargestellt werden. 

...


#### 4 (e) (1 Punkt) ####
# Fuegen Sie eine passende Legende hinzu. Platzieren Sie diese so, dass keine 
# Punkte verdeckt werden.

...


#### 4 (f) (0.5 Punkte) ####
# Fuegen Sie eine Hilfslinie hinzu, die angibt, wo im Plot die Winkel gleich 
# gross waeren (also die Gerade mit y = x).

...


#### 4 (g) (2 Punkte*) ####
# Stellen Sie die Geburtsjahre (Variable dob) der Pferde nach Rasse (breed) 
# gruppiert mit einem Strip Plot dar. Dabei soll die Jahres-Achse mit 
# "Year of Birth" und die Achse mit den Rassen mit "Breed" beschriftet werden.
# Verwenden Sie dazu bei Bedarf die Hilfe zur Funktion stripchart.

...


#### 4 (h) (2 Punkte*) ####
# Erzeugen Sie einen Mosaik-Plot, in dem fuer den Data Frame horses die 
# Haeufigkeiten jeder Kombination der Variablen decade und gender dargestellt 
# sind. Als Titel sollen Sie "Horses: Decade of Birth vs. Gender" verwenden.
# Installieren Sie dazu noetigenfalls das Package vcd und laden Sie es;
# verwenden Sie bei Bedarf die Hilfe zur Funktion mosaicplot aus diesem 
# Package.

...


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

...

