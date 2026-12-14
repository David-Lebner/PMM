library(tidyverse)

# Messdaten aus dem eigenen Projektordner einlesen
daten <- read_csv("data/betriebsdaten.csv")

# Fehlende Messwerte bleiben NA.
# Abweichungen bis einschließlich 0,15 mm liegen in der Toleranz.
# round() verhindert Rundungsfehler an der Toleranzgrenze.
daten <- daten %>%
  mutate(
    iok = if_else(
      is.na(masse_mm),
      NA_character_,
      if_else(
        round(abs(masse_mm - 10.00), 10) > 0.15,
        "ausserhalb",
        "in_Toleranz"
      )
    )
  )

# Häufigkeiten je Maschine und IOK-Kategorie
tab <- table(maschine = daten$maschine, iok = daten$iok)
