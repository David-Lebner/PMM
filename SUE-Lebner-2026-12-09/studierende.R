# Studierende in Österreich 2023 – Eurostat-Auswertung
library(tidyverse)

# 1. Daten direkt von GitHub einlesen
# ":" steht für einen fehlenden Wert.
studierende <- read_csv("https://raw.githubusercontent.com/georgernstgraf/GRG-PMM/main/4ahwit-x/2026-12-09__schul%C3%BCbung/angabe/daten/studierende.csv", na = ":")

# 2. Fehlende Werte und Nullwerte entfernen
sauber <- studierende |>
  filter(!is.na(anzahl), anzahl > 0)

# 3. Kreuztabelle erstellen
breit <- sauber |>
  pivot_wider(names_from = c(abschluss, geschlecht),
              values_from = anzahl)

cat("\n========== 1. Kreuztabelle ==========\n")
print(breit, width = Inf, n = Inf)

# 4. Chi-Quadrat-Test
test <- chisq.test(select(breit, -fach))

cat("\n========== 2. Chi-Quadrat-Test ==========\n")
print(test)

# 5. Frauenanteil je Abschluss in Prozent
anteile <- breit |>
  mutate(
    Bachelor = round(100 * Bachelor_weiblich /
      (Bachelor_weiblich + `Bachelor_männlich`), 1),
    Master = round(100 * Master_weiblich /
      (Master_weiblich + `Master_männlich`), 1),
    Doktorat = round(100 * Doktorat_weiblich /
      (Doktorat_weiblich + `Doktorat_männlich`), 1)
  ) |>
  select(fach, Bachelor, Master, Doktorat)

cat("\n========== 3. Frauenanteil in Prozent ==========\n")
print(anteile, width = Inf, n = Inf)

# 6. Pearson-Residuen ausgeben
cat("\n========== 4. Abweichungen (Residuen) ==========\n")
print(round(test$residuals, 1))

# 7. Tabellen in RStudio anzeigen
View(studierende)
View(breit)
View(anteile)
