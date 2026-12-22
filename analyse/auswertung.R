# Fasst die Teile der Hauptsimulation zusammen und wendet die Entscheidungsregel aus analyse/plan.md an. Läuft auch mit einem Teil der Einstellungen.
# Schreibt sim_wahl.csv (Kurven über K, Seeds 1-30), sim_haupt.csv (Auswertung auf neuen Seeds, mit Urteil), sim_pools.csv (Vergleich bei gleicher
# Zahl genutzter Pools) und sim_urteile.csv (Zählung der Urteile).
E <- "analyse/ergebnisse/"; lies <- function(x) do.call(rbind, lapply(sort(Sys.glob(paste0(E, "teile/", x, "_*.csv"))), read.csv))
aus <- function(x, n) { i <- vapply(x, is.double, NA); x[i] <- lapply(x[i], signif, 6); write.csv(x, paste0(E, n, ".csv"), row.names = FALSE); invisible(x) }
k <- lies("wahl"); h <- lies("eval"); aus(k, "sim_wahl")
urteil <- function(d, se) ifelse(d <= -1 & d <= -2 * se, "besser", ifelse(d >= 1 & d >= 2 * se, "schlechter", "gleich"))
h$urteil <- ifelse(h$variante == "festK", "", urteil(h$diff, h$se)); aus(h, "sim_haupt")
# Fehler der festen Einteilung bei derselben Zahl genutzter Pools: Kurve von festK über die Pools, linear verbunden
key <- function(x) paste(x$welt, x$m, x$s); p <- do.call(rbind, lapply(split(k, key(k)), function(z) {
   f <- z[z$variante == "festK", ]; f <- f[order(f$pools), ]; z <- z[!z$variante %in% c("quote", "fest5", "fest7", "festK"), ]
   z$fest_gleiche_pools <- 100 * approx(f$pools, f$einzel, z$pools)$y; z$einzel <- 100 * z$einzel; z$diff <- z$einzel - z$fest_gleiche_pools; z }))
aus(p[c("welt", "m", "s", "variante", "K", "pools", "einzel", "fest_gleiche_pools", "diff")], "sim_pools")
u <- as.data.frame(table(h[h$urteil != "", c("art", "welt", "variante", "urteil")])); u <- reshape(u, idvar = c("art", "welt", "variante"), timevar = "urteil", direction = "wide")
names(u) <- sub("Freq.", "", names(u)); aus(u, "sim_urteile")
if (!interactive()) { options(width = 200); h$x <- sprintf("%.1f (%.1f)%s", h$diff, h$se, c(besser = "*", schlechter = "!", gleich = " ")[h$urteil])
   for (a in unique(h$art)) { cat("\n", a, ": Differenz einzel zu festK in Prozentpunkten (SE), * besser, ! schlechter; festK selbst: Fehler\n")
      z <- h[h$art == a, ]; f <- z$variante == "festK"; z$x[f] <- sprintf("%.1f", z$einzel[f]); z$wo <- paste(z$welt, z$m, z$s)
      print(noquote(t(tapply(z$x, z[c("wo", "variante")], c)))) } }
