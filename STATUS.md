# STATUS

**Phase:** P6 (Paper) fast fertig, P7 (Gegenprüfung) folgt. P0 bis P5 erledigt, alle 29 Einstellungen gerechnet. Branch `cl1/klassen-je-jahr`, Draft-PR #2.

## Erledigt
- P0: aktuar7-Test (Stand 090f2eb) läuft, sicr c0ad2ad, z = 1,68.
- P1: `R/klassen_je_jahr.R`; gleiche Grenzen = `sicr_be()` auf 1e-9; sicr 1.1.1 mit überschriebenen Klassen: z = 0,83 (Grenzen je Jahr skaliert), z = −0,29 (K_d = 2, 6, 3).
- P3: Welten A7, A, A_lang, B, C, D; Wahrheit gegen Simulation in 30 Fällen |z| < 4 (`welten_wahrheit.csv`); Tabelle aus Abschnitt 2 des Issues reproduziert (`welten_lage.csv`). Plan committet vor der Hauptsimulation.
- P2: `theorie_*.csv`. P5: `beispiel_*.csv`. Optimum bei bekannter Wahrheit: `optimum.csv`.
- Literatur nachgeschlagen (DAV 2025, Murphy/McLennan 2006, Fella u. a. 2019, Bally/Pagès 2003, Kemeny/Snell über eine Vorlesung).

## Nächster Schritt
Ausreißerprüfung ins Paper (Platzhalter `%%AUSR1%%`, `%%AUSR%%`, `%%A4017%%`) und ihre Laufzeit in die README (`%%T_AUSR%%`), PDF aus der CI einchecken, dann Gegenprüfung.

## Laufende Rechnungen
`KERNE=2 Rscript analyse/ausreisser.R`: Teile `ausr_*`, `schl_*` in `analyse/ergebnisse/teile/`, 24 Einstellungen. Vorhandene werden übersprungen, ein Neustart kostet also nur die offene Einstellung.

## Entscheidungen
- Rechnung auf br1 statt im Cloud-Container (Entscheidung des Auftraggebers).
- Zusätzliche Variante `festmin` (feste Grenzen, dünne Klassen je Jahr zusammengelegt): trennt „weniger dünne Pools“ von „wandernde Grenzen“.
- `skaliert` hat einen Parameter θ (0 = fest, 1 = voll mit dem Median): damit lässt sich die Lage des Optimums auf einer Geraden zeigen.
- Vierfache Größe nur in Welt A (Issue Abschnitt 7 erlaubt Streichen).

## Verworfen
- Nichts.

## Vorläufige Antwort
Alle 29 Einstellungen, elf Einteilungen je Jahr gegen die besten festen Grenzen, bestes K je Variante (`sim_haupt.csv`). Bestand 20 = Größe der Beispieldaten.
- **F1:** Bestand 20: A 1,3 bis 2,9 Prozentpunkte weniger Fehler je Schaden (von rund 23 %), B 0,2 bis 1,0, D 0 bis 0,5. C bei s = 13 0,7 bis 1,1, bei s = 17 höchstens 0,5. Nirgends in A bis D „schlechter“. Zahl der Klassen zählt mehr: 5 feste Klassen sind 1,8 bis 12,7 Punkte schlechter. Beispieldaten: kein belegter Nutzen.
- **Ausreißer** (nachträgliche Prüfung, bisher nur Bestand 20, s = 13): Der Vorsprung in C hängt an einem Bestand von 200 (Seed 1091), in A nicht. Offen: B 40 bei s = 13 und A 40 bei s = 17.
- **F2:** Nachteil vor allem Stabilität: Bei freien Grenzen wechseln 13,9 % der Schäden mit unveränderter Reserve die Klasse, wenn ein Jahr dazukommt, bei festen 2,8 %.
- **F3:** Für ein Kriterium ja, je Jahr einzeln berechenbar. Für den wahren Fehler ja, aber flach (7 Klassen: 0 bis 1,3 Punkte; 11 statt 7 Klassen: 3 bis 6). Aus den Daten kaum bestimmbar: Von 10 bis 80 neuen Schäden im Jahr zahlt sich freies Optimieren nie klar aus.
