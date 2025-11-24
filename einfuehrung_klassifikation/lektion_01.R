# Unterricht 28.4.2023 / Lektion 1 / 2

# Classification with abstantion : schlechte Klassifikation wird nicht vorgenommen
# x: features Y: target
# feature-raum
# Featurspace kann sowohl kategorielle, als auch numerische Features beinhalten

# Klassifikator bestimmt im Normalfall nur eine Klasse zurück
# Wahrscheinlichkeiten werden nur in bestimmten Varianten bestimmt
# das ist beispielsweise bei der logistischen Regression der Fall

# Bilddaten: da werden neuronale Netze verwendet
# natural language processing

# Clustering: nicht supervised, keine Targets vorhanden oder auch keine Klassen bekannt
# Klassifikation: supervised learning
# Regression: supervised learning

# An Introduction to statistical learning : online verfügbar
# keggle.com
# Zuur A. Paper zur Vorbereitung und Interpretation von Daten


library(palmerpenguins)
library(tidytext)

t_text <- "Das ist ein Text, der analysiert werden will!"
unnest_tokens(t_text)


# Varianten für Klassifikation
# 1. Vorschlag: Reklassifikation
# Es wird mit allen Beobachtungen trainiert
# Im Anschluss werden wird dann die selben Daten klassifiziert und mit den Beobachtungen verglichen
# -> zu optimistischer Ansatz; neue Beobachtungen werden wahrscheinlich schlechter klassifiziert, da 
# von einem Overfitting ausgegangen werden muss

# Varianten 2 Validierung mit unabhängiger Stichprobe
# Testdaten oder Validierungsstichprobe
# 2.1 ohne Stratifizierung
# 2.2 mit Stratifizierung -> Anteile der Klassen werden in der Validierungsstichprobe anteilig repräsentiert
# -> zufällige Bestimmung der Stichproobe führt ebenfalls zu unerwünschter Varianz und Bias
# -> die Performance des Modells wird schlechter, weil weniger Daten zur Verfügung stehen

# 1. Trainingsdaten
# 2. Testdaten
# 3. Hyperparameter muss geschätzt werden (wie flexibel muss das Modell sein), 

# Variante 3 - Leave one out Kreuzvalidierung
# es werden n Modelle trainiert, mit jeweils einer fehlender Beobachtung (1:n)
# die resultierenden Modelle fittet aufgrund 

# Variante 4 - Leave one out, aber mit k Gruppen, k Modelle werden mit jeweils der Menge der Beobachtungen 
# ohne eine eine Menge (1:k)

# Leave one out verbesser -> Varianz wird kleiner, dafür wird ein Bias in kauf genommen

# Diskriminanzanalyse

# Lineare Diskriminanzanalyse: X entspricht einem Mittelwert pro Klasse + Epsylon


# LDA:
# Feature-Raum wird durch mehrere lineare Ungleichungen geschnitten und mit den resultierenden Diskriminanzgrenzen Klassifiziert
# 