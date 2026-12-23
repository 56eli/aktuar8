# aktuar8: Reserveklassen je Abwicklungsjahr in sicr

Könnte es sinnvoll sein, die Reserveklassen in [sicr](https://github.com/dskowasch/sicr) 1.1.1 je Abwicklungsjahr unterschiedlich zu wählen?
Was sind Vorteile und Nachteile? Gibt es ein Optimum? Theoretisch hergeleitet und nachgerechnet, aufbauend auf [aktuar7](https://github.com/56eli/aktuar7).

**Zum Lesen: [paper/klassen_je_jahr.pdf](paper/klassen_je_jahr.pdf)** (Antworten auf Seite 1)

**Kurz:** Möglich ja, der Nutzen ist aber klein. Gegenüber den besten *festen* Klassen sinkt der Fehler je Schaden bei der Größe der Beispieldaten um 1,3 bis 2,9 Prozentpunkte (von rund 23 %), wenn
Zahlungen proportional zur Reserve sind, sonst um höchstens rund 1. In den Beispieldaten ist kein Nutzen belegt. Ein Optimum gibt es für ein festes Kriterium, für den wahren Fehler ist es sehr flach.
Mehr bringt in den künstlichen Beständen die *Anzahl*: 11 bis 17 feste Klassen statt 5 oder 7. Wer weiter gehen will, gibt nur dem Tail eine eigene Einteilung.
Der Rückvergleich mit den Beispieldaten belegt für beides keinen Nutzen; 11 Klassen mit eigener Taileinteilung haben dort bei s = 13 einen größeren Fehler als 11 feste Klassen (+2,7 %, 1,9 Standardfehler), ohne die zehn einflussreichsten Schäden bleiben 0,9 %.

## Benutzen

sicr bleibt unverändert, überschrieben werden nur die Klassennummern. Das Beispiel gibt dem Tail eine eigene Einteilung; der Test in `tests/` führt genau diesen Code aus.

```r
library(sicr)
source("R/klassen_tail.R"); source("R/klassen_je_jahr.R")          # nur base R
s <- 13; T <- 50; jahre <- 2014:2023
ecd <- prepare_data(claims_data_xmpl, indices_xmpl, 400000, 1989, 2023, 3, c(1, 200001, 400001, 700001, 1400001), pool_of_annuities_xmpl)
rows <- pool_rows(ecd, jahre)

# G[[d]] = Untergrenzen der Klassen für die Reserve am Anfang des Jahres d = 2..s, G[[s]] gilt im ganzen Tail
G <- klassen_block(rows, K = 7, s, T, bloecke = c(s - 1, s), min_n = 20)   # eine Einteilung vor dem Tail, eine im Tail
# Alternativen: klassen_fest(grenzen, s), klassen_skaliert(rows, 7, s, T, theta = .5), klassen_quantil(rows, 7, s, T)

# exakter Best Estimate ohne Simulation, je Schaden, in Preisen des Indexjahres * level
level <- indices_xmpl$Transition_factor[indices_xmpl$Calendar_year == 2023]
be <- be_je_schaden(klassen_be(rows, G, T, growth = 1.03, leer = "nummer"), current_claims(ecd, 2023, 1989), level)

# dasselbe mit sicr simuliert
e <- klassen_in_sicr(ecd, G)                                       # nach prepare_data(), vor generate_pools() und generate_claims_list()
liste <- generate_claims_list(e, 1989, 2023)
pools <- generate_pools(e, attr(e, "reserve_classes"), jahre, s, T, -Inf, Inf, pool_of_annuities_xmpl)
sim <- sicr(large_claims_list = liste, first_orig_year = 1989, last_orig_year = 2023, pools = pools, indices = indices_xmpl,
   history = generate_history_per_claim(ecd, "Cl_payment_cal", 1989, 2023), progress = FALSE, summary = FALSE, n = 200, seed = 1)
summe_sicr <- sum(sim[, , "Claim_payments"][liste$Claim_id, ])      # Mittel der Simulationen, zu vergleichen mit sum(be)
```

Das Beispiel lässt die Sonderschäden der Vignette im Bestand und in den Pools; das Paper rechnet ohne sie. Diagramme von sicr, die die Klassengrenzen aus den Pools lesen, stimmen mit
überschriebenen Klassennummern nicht mehr. Spätschäden sind nicht geprüft.

## Nachrechnen

Aus dem Repo-Verzeichnis, Ergebnisse in `analyse/ergebnisse/`. `KERNE=2` setzt die Zahl der Prozesse. Laufzeiten auf einem ausgelasteten Server mit 2 Kernen.

**Neu rechnen:** `sim_alle.sh` und `ausreisser.R` überspringen Einstellungen, deren Datei in `analyse/ergebnisse/teile/` liegt, und diese Dateien sind im Repo. Nach einer Änderung am Code deshalb
zuerst `rm analyse/ergebnisse/teile/*.csv`, sonst bleiben die alten Zahlen stehen. Danach setzt ein abgebrochener Lauf wieder fort.

| Skript | Inhalt | Dauer |
|---|---|---|
| `tests/test_klassen_je_jahr.R` | Formeln, leere Pools, Abgleich mit sicr 1.1.1 (ohne sicr übersprungen, mit Meldung) | rund 1 min |
| `analyse/welten_pruefen.R` | wahrer Best Estimate gegen Simulation, Lage der Reserven je Welt | Minuten |
| `analyse/theorie.R` | Zahlen zu den Sätzen | Minuten |
| `analyse/optimum.R` | Lage und Flachheit des Optimums bei bekannter Wahrheit | rund 20 min |
| `analyse/beispiel.R` | Beispieldaten: Bootstrap, Grenzen, Rückvergleich, Stabilität (braucht sicr) | rund 30 min |
| `analyse/sim_alle.sh` | Hauptsimulation nach `analyse/plan.md`, 29 Einstellungen, setzt nach Abbruch fort | rund 2,5 h (2 Prozesse) |
| `analyse/sim_sens.R` | Mindestbesetzung, leere Pools | 17 min (1 Prozess) |
| `analyse/duenne_jahre.R` | Jahre mit wenigen offenen Zeilen, kleinstes Jahr aller Bestände | 6 min (2 Kerne) |
| `analyse/ausreisser.R` | nachträgliche Prüfung: tragen einzelne Bestände das Ergebnis? (nach `auswertung.R`) | 38 min (2 Kerne) |
| `analyse/auswertung.R`, `abbildungen.R` | Entscheidungsregel und Tabellen, Abbildungen (ggplot2), zuletzt | Sekunden |

## Quellen

[sicr](https://github.com/dskowasch/sicr) (Methode, Beispieldaten), [aktuar7](https://github.com/56eli/aktuar7) (feste Klassen, Grundlage von `R/klassen_tail.R`), übrige Literatur im Paper.
Text und Code stammen von Claude (KI); eine fachliche Prüfung durch einen Aktuar steht aus.
