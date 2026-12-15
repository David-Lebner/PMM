library(tidyverse)

# Semikolon als Trennzeichen, Komma als Dezimalzeichen
teiglinge <- read_csv2("daten/teiglinge.csv", na = c("", "NA"))

# Die ersten Gewichte mit der CSV-Datei vergleichen
print(head(teiglinge))

# Sollgewicht: 80 g, Toleranz: +/- 1,5 g (Grenzen inklusive)
teiglinge <- teiglinge |>
  mutate(is_ok = if_else(
    is.na(gewicht_g), NA_character_,
    if_else(gewicht_g < 78.5 | gewicht_g > 81.5,
            "ausserhalb", "in_Toleranz")
  ))

# Kreuztabelle ohne fehlende Gewichte
tab <- table(teiglinge$linie, teiglinge$is_ok)
print(tab)

# Chi-Quadrat-Test auf Unabhängigkeit
test <- chisq.test(tab)
print(test)
