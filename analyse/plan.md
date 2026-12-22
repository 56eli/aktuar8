# Plan der Hauptsimulation

Festgelegt und committet, **bevor** die Hauptsimulation läuft. Vorher gerechnet wurde nur ein Probelauf: Welt A, Größe wie Beispieldaten, s = 13, Seeds 1 bis 12, alle Varianten. Er diente dem Prüfen des Codes und der Laufzeit; seine Zahlen kommen nicht ins Paper. Die Hypothesen unten sind in Kenntnis dieses Probelaufs formuliert.

## Fragen und Hypothesen

- **H1** (Welt A, C): Klassen je Jahr senken den Fehler je Schaden gegenüber `festK`, aber nur um wenige Prozentpunkte.
- **H2** (Welt B, D): Klassen je Jahr bringen nichts oder schaden.
- **H3:** Ein großer Teil eines Vorteils entsteht schon dadurch, dass zu dünne Klassen je Jahr zusammengelegt werden (`festmin`), nicht durch wandernde Grenzen.
- **H4:** Der Abstand zwischen `orakel` und den aus dem Bestand geschätzten Einteilungen ist kleiner als der Abstand zwischen 5 Klassen und dem besten K.
- **H5:** Die Summe ändert sich nicht messbar.

## Maß und Entscheidungsregel

- **Hauptmaß** `einzel`: Summe der absoluten Fehler je Schaden gegen den wahren Best Estimate, in % des wahren Best Estimate, Mittel über die Bestände. Daneben Abweichung und RMSE der Summe (`ges`) und der größten 10 % (`gross`).
- **„Besser“** heißt gegenüber `festK`: mindestens 1 Prozentpunkt **und** mindestens 2 Standardfehler, gepaart auf denselben Beständen. „Schlechter“ entsprechend. Alles andere ist „gleich“.
- Es sind über 300 Vergleiche. Einzelne Treffer nahe der Schwelle zählen nicht, wir deuten nur Muster über Größen und s hinweg.

## Einstellungen

- Welten A, B, C, D × Größe 10, 20, 40 neue Schäden je Jahr (halb, wie Beispieldaten, doppelt) × s = 13 und 17; T = 50, Inflation 3 %, λ = ½.
- Zusätzlich Größe 80 (vierfach) nur in Welt A mit s = 13; Sensitivitäten A7 (Welt aus aktuar7, zu starke Streuung im Tail) und A_lang (Zahlungen laufen nach Jahr 50 weiter) bei Größe 20.
- **Anzahl K:** je Welt, Größe, s und Variante auf den Seeds 1 bis 30 aus {3, 5, 7, 9, 11, 14, 17, 20, 25} gewählt, das K mit dem kleinsten mittleren `einzel`. **Auswertung** auf den Seeds 1001 bis 1200 (Größe 80: 1001 bis 1060).
- Zweiter Vergleich bei **gleicher Klassenzahl K = 7** und Kurven über die Zahl der genutzten Pools (Seeds 1 bis 30).
- Glättung: `glatt` mit Anteil ½ und Fenster ±2 Jahre, nicht abgestimmt. `skaliert` mit θ = ½, 1, 1½. Mindestbesetzung 5 Zeilen je Klasse und Jahr; 10 und 20 als Sensitivität.
- Zusätzliche Variante gegenüber dem Issue: `festmin`, siehe H3. Alle Varianten aus dem Issue bleiben drin.

## Änderungen nach dem Start

- 22.12.2026, 23:39 UTC (vor der ersten fertigen Einstellung): Hauptsimulation abgebrochen und neu gestartet, weil der Code schneller wurde (Grenzen für alle K in einem Lauf, `varianten.R`). Alle Ergebnisse von zwei Beständen sind vorher und nachher bitgleich. Kein Ergebnis war bis dahin angesehen.
