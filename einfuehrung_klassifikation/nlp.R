library(gutenbergr)
library(dplyr)
hume <- gutenberg_download(gutenberg_id = 36120)

# Alle Werke anzeigen
# View(gutenberg_works())

hume
View(hume)
typeof(hume)
typeof(as.data.frame(hume))

hume %>% unnest_tokens(word, text)
