# Abbildungen des Papers, nach den anderen Skripten starten (braucht ggplot2). Farben und Stil wie in aktuar7.
suppressMessages(library(ggplot2)); E <- "analyse/ergebnisse/"; dir.create("paper/abb", FALSE, TRUE); lies <- function(n) read.csv(paste0(E, n, ".csv"))
ink <- "#191919"; mut <- "#666666"; blau <- "#257de0"
th <- theme_minimal(base_size = 9) + theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "#e7e7e7", linewidth = .3),
   axis.text = element_text(colour = mut), axis.title = element_text(colour = mut), strip.text = element_text(colour = ink, face = "bold", hjust = 0),
   legend.position = "top", legend.justification = "left", legend.title = element_text(colour = mut), legend.margin = margin(0, 0, 0, 0), panel.spacing = unit(12, "pt"))
sp <- function(n, p, h) ggsave(paste0("paper/abb/", n, ".pdf"), p, width = 6.3, height = h, device = cairo_pdf)
welten <- c(A = "A: proportional", B = "B: absolute Höhe", C = "C: Rang im Jahr", D = "D: keine Verschiebung"); wf <- function(x) factor(x, names(welten), welten)

# 1 Lage der Reserven und drei Einteilungen, Beispieldaten
g <- lies("beispiel_grenzen"); g <- g[g$klasse > 1, ]; l <- lies("theorie_anzahl"); l$x <- c(2:12, 13)
g$v <- factor(g$variante, c("festK", "skaliert", "frei"), c("feste Grenzen", "mit dem Median skaliert", "je Jahr frei optimiert"))
sp("abb1", ggplot(g, aes(x = d, y = grenze / 1e3)) + geom_ribbon(data = l, aes(x = x, ymin = q05, ymax = q95), inherit.aes = FALSE, fill = "#e4f0fe") + geom_line(data = l, aes(x, median), inherit.aes = FALSE, colour = "#84b9f3", linetype = 2) +
   geom_segment(aes(x = d - .4, xend = d + .4, yend = grenze / 1e3), colour = blau, linewidth = .7) + facet_wrap(~v) + scale_y_log10(labels = function(x) format(x, big.mark = " ", scientific = FALSE, trim = TRUE)) +
   scale_x_continuous(breaks = c(2, 5, 8, 11, 13), labels = c(2, 5, 8, 11, "Tail")) + labs(x = "Entwicklungsjahr", y = "Reserve in Tsd. Euro") + th, 2.6)

# 2 Hauptergebnis: Differenz zu festK, jeweils bestes K
h <- lies("sim_haupt"); nam <- c(festmin = "nur dünne Klassen zusammengelegt", tail = "eigene Einteilung im Tail", quantil = "gleiche Anteile je Jahr", skaliert = "mit dem Median skaliert", frei = "je Jahr frei", orakel = "Orakel")
z <- h[h$art == "bestes K" & h$variante %in% names(nam) & h$welt %in% names(welten) & h$m <= 40, ]; z$v <- factor(z$variante, rev(names(nam)), rev(nam)); z$w <- wf(z$welt)
z$g <- factor(z$m, c(10, 20, 40), c("halb", "wie Beispieldaten", "doppelt")); z$s <- paste("s =", z$s)
sp("abb2", ggplot(z, aes(diff, v, colour = g, shape = g)) + annotate("rect", xmin = -1, xmax = 1, ymin = -Inf, ymax = Inf, fill = "#f2f2f2") + geom_vline(xintercept = 0, colour = "#c2c2c2", linewidth = .4) +
   geom_linerange(aes(xmin = diff - 2 * se, xmax = diff + 2 * se), position = position_dodge(.6), linewidth = .5) + geom_point(position = position_dodge(.6), size = 1.3) + facet_grid(s ~ w) +
   scale_colour_manual("Bestand", values = c("#84b9f3", "#257de0", "#0e3d7e")) + scale_shape_discrete("Bestand") + labs(x = "Fehler je Schaden gegenüber festen Grenzen, Prozentpunkte (links = besser)", y = NULL) + th, 4.4)

# 3 Wie flach ist das Optimum bei bekannter Wahrheit?
o <- lies("optimum"); k <- o[o$art == "skaliert" & o$K %in% c(7, 11), ]; k$w <- wf(k$welt); k$K <- factor(k$K)
sp("abb3", ggplot(k, aes(theta, einzel, colour = K)) + geom_line(linewidth = .7) + geom_point(size = 1.2) + facet_wrap(~w, nrow = 1) + scale_y_continuous(limits = c(0, NA)) + scale_x_continuous(breaks = c(0, 1, 2)) +
   scale_colour_manual("Klassen je Jahr", values = c("#257de0", "#f47230")) + labs(x = expression(paste("Wanderung der Grenzen ", theta, " (0 = fest, 1 = voll mit dem Median)")), y = "Fehler je Schaden in %") + th, 2.4)

# 4 Fehler über die Zahl der genutzten Pools
w <- lies("sim_wahl"); w <- w[w$m == 20 & w$s == 13 & w$welt %in% names(welten) & w$variante %in% c("festK", "quantil", "skaliert", "frei"), ]; w$w <- wf(w$welt)
w$v <- factor(w$variante, c("festK", "quantil", "skaliert", "frei"), c("feste Grenzen", "gleiche Anteile", "skaliert", "frei"))
sp("abb4", ggplot(w, aes(pools, 100 * einzel, colour = v)) + geom_line(linewidth = .6) + geom_point(size = 1) + facet_wrap(~w, nrow = 1) + scale_y_continuous(limits = c(0, NA)) +
   scale_colour_manual("Einteilung", values = c(ink, "#00b894", blau, "#f47230")) + labs(x = "genutzte Pools (Klassen mal Jahre)", y = "Fehler je Schaden in %") + th, 2.5)
