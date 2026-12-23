# STATUS

**Phase:** P4 läuft (Hauptsimulation; Größe 20 fertig, Größe 10 läuft, dann 40, A7, A_lang, A 80). P0 bis P3 und P5 erledigt. Branch `cl1/klassen-je-jahr`.

## Erledigt
- P0: aktuar7-Test (Stand 090f2eb) läuft, sicr c0ad2ad, z = 1,68.
- P1: `R/klassen_je_jahr.R`; gleiche Grenzen = `sicr_be()` auf 1e-9; sicr 1.1.1 mit überschriebenen Klassen: z = 0,83 (Grenzen je Jahr skaliert), z = −0,29 (K_d = 2, 6, 3).
- P3: Welten A7, A, A_lang, B, C, D; Wahrheit gegen Simulation in 30 Fällen |z| < 4 (`welten_wahrheit.csv`); Tabelle aus Abschnitt 2 des Issues reproduziert (`welten_lage.csv`). Plan committet vor der Hauptsimulation.
- P2: `theorie_*.csv`. P5: `beispiel_*.csv`. Optimum bei bekannter Wahrheit: `optimum.csv`.
- Literatur nachgeschlagen (DAV 2025, Murphy/McLennan 2006, Fella u. a. 2019, Bally/Pagès 2003, Kemeny/Snell über eine Vorlesung).

## Nächster Schritt
Paper: Abschnitte Simulation, Vor- und Nachteile, Empfehlung und Seite 1 fehlen noch (Platzhalter `%%…%%`), README ebenso. Nach den Teilen `eval_*`: `sim_sens.R`, `auswertung.R`, `abbildungen.R`, dann Draft-PR und Gegenprüfung.

## Laufende Rechnungen
`sh analyse/sim_alle.sh`, Teile in `analyse/ergebnisse/teile/`.

## Entscheidungen
- Rechnung auf br1 statt im Cloud-Container (Entscheidung des Auftraggebers).
- Zusätzliche Variante `festmin` (feste Grenzen, dünne Klassen je Jahr zusammengelegt): trennt „weniger dünne Pools“ von „wandernde Grenzen“.
- `skaliert` hat einen Parameter θ (0 = fest, 1 = voll mit dem Median): damit lässt sich die Lage des Optimums auf einer Geraden zeigen.
- Vierfache Größe nur in Welt A (Issue Abschnitt 7 erlaubt Streichen).

## Verworfen
- Nichts.

## Vorläufige Antwort
Stand 23.12.2026, 00:35 UTC, Hauptsimulation für alle vier Welten bei Größe wie Beispieldaten, s = 13; andere Größen und s = 17 laufen noch.
- **F1:** Bestes K je Variante (`sim_haupt.csv`): Welt A 1,4 bis 2,9 Prozentpunkte weniger Fehler je Schaden als `festK` (22,7 %), Welt C rund 1 (13,9 %), Welt B höchstens 0,8 (13,6 %) und D höchstens 0,5 (13,4 %), also „gleich“ nach der Regel. Die Zahl der Klassen zählt mehr: 5 feste Klassen sind 4,5 bis 7,9 Punkte schlechter. Beispieldaten: keine Differenz im Best Estimate über 2 Bootstrap-Fehlern (`beispiel_be.csv`), Rückvergleich ohne klaren Nutzen.
  s = 17 bestätigt A (1,3 bis 2,8 Punkte); in B, C und D ist nichts „besser“ (C 0,1 schlechter bis 0,5).
  **Ausreißer** (`ausreisser.csv`, s = 13, nachträgliche Prüfung): Der Vorsprung in C hängt an einem Bestand von 200 (Seed 1091: `festK` 116 %, Varianten 23 bis 26 %); ohne die zwei extremsten Bestände höchstens 0,4. In A bleiben ohne die zehn extremsten 1,3 bis 1,7 Punkte. Teil des Nutzens ist also Schutz vor seltenen groben Fehlern fester Grenzen in dünnen Klassen.
  Sensitivitäten (`sim_sens.csv`): Mindestbesetzung 20 statt 5 verschlechtert fast alle Varianten außer `frei` und `tail`; leere Pools nach Mitte oder Nummer: höchstens 0,01 Punkte Unterschied.
- **F2:** Nachteil vor allem Stabilität: Bei `frei` wechseln 13,9 % der Schäden mit unveränderter Reserve die Klasse, wenn ein Jahr dazukommt, bei `festK` 2,8 % (`beispiel_stabilitaet.csv`).
- **F3:** (1) Ja, für ein gegebenes Kriterium je Jahr einzeln bestimmbar. (2) Sehr flach: bei 7 Klassen 0,6 bis 1,3 Prozentpunkte, am besten wandern die Grenzen nur halb bis drei Viertel so stark wie der Median; 11 statt 7 Klassen bringen 3 bis 6 Punkte (`optimum.csv`). (3) offen, bis alle Größen gerechnet sind.
