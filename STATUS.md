# STATUS

**Phase:** P4 läuft (Hauptsimulation). P0, P1, P3 erledigt. Branch `cl1/klassen-je-jahr`.

## Erledigt
- P0: aktuar7-Test (Stand 090f2eb) läuft, sicr c0ad2ad, z = 1,68.
- P1: `R/klassen_je_jahr.R`; gleiche Grenzen = `sicr_be()` auf 1e-9; sicr 1.1.1 mit überschriebenen Klassen: z = 0,83 (Grenzen je Jahr skaliert), z = −0,29 (K_d = 2, 6, 3).
- P3: Welten A7, A, A_lang, B, C, D; Wahrheit gegen Simulation in 30 Fällen |z| < 4 (`welten_wahrheit.csv`); Tabelle aus Abschnitt 2 des Issues reproduziert (`welten_lage.csv`). Plan committet vor der Hauptsimulation.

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
Noch keine.
