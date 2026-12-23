# Dünne Jahre: Welt A, Größe wie Beispieldaten, 7 Klassen, s = 13, Seeds 1001 bis 1100. Im Jahr 7 bleiben nur n offene Zeilen im Pool. Fehler je Schaden der
# Schäden, die dieses Jahr noch vor sich haben (Stand Jahr 1 bis 6), mit der Regel duenne_jahre() und ohne sie (dann nur bei n = 0). Schreibt duenne_jahre.csv.
# Dazu das am dünnsten besetzte Jahr aller simulierten Bestände (duenne_jahre_min.csv): Ab 40 Zeilen greift die Regel in keiner Rechnung des Papers.
source("analyse/varianten.R"); nam <- c("festK", "festmin", "tail", "quantil", "volumen", "frei", "glatt", "skaliert"); s <- 13; regel <- duenne_jahre
nur_leere <- function(g, n, min_n) { voll <- which(n > 0); for (y in which(n == 0)) g[[y]] <- g[[voll[which.min(abs(voll - y))]]]; g }
lauf <- function(seeds, f) { x <- mclapply(seeds, f, mc.cores = KERNE); stopifnot(!vapply(x, inherits, NA, "try-error")); do.call(rbind, x) }
aus <- function(x, n) { i <- vapply(x, is.double, NA); x[i] <- lapply(x[i], signif, 6); write.csv(x, paste0("analyse/ergebnisse/", n, ".csv"), row.names = FALSE); print(x, digits = 3, row.names = FALSE) }
W <- neue_welt("A")
x <- lauf(1001:1100, function(i) { set.seed(i); b <- neuer_bestand(W, 20); r <- b$rows[b$rows$d <= TT, ]; cl <- b$claims[b$claims$d <= 6, ]; auf <- which(r$d == 7 & r$R >= 1)
   do.call(rbind, lapply(c(0, 3, 9, 12, 20, 34, length(auf)), function(n) { l <- r[!seq_len(nrow(r)) %in% auf[sample.int(length(auf), length(auf) - n)], ]
      do.call(rbind, lapply(c("ohne", "mit"), function(re) { duenne_jahre <<- if (re == "mit") regel else nur_leere; V <- varianten(l, 7, s)[nam]
         data.frame(zeilen = if (n == length(auf)) "alle" else as.character(n), regel = re, variante = nam, klassen = vapply(V, function(G) length(G[[7]]), 0L),
            t(vapply(V, function(G) masse(be_je_schaden(klassen_be(l, G, TT, W$growth), cl), cl), numeric(3))), row.names = NULL) })) })) })
a <- aggregate(cbind(klassen, einzel = 100 * einzel, gross_bias = 100 * gross) ~ variante + regel + zeilen, x, mean)
aus(a[order(match(a$zeilen, unique(x$zeilen)), a$regel, match(a$variante, nam)), ], "duenne_jahre")
m <- do.call(rbind, lapply(c("A", "B", "C", "D", "A7", "A_lang"), function(w) { W <- neue_welt(w); do.call(rbind, lapply(if (w %in% c("A", "B", "C", "D")) c(10, 20) else 20, function(m) {
   z <- lauf(c(1:30, 1001:1200), function(i) { set.seed(i); r <- neuer_bestand(W, m)$rows; data.frame(s = c(13, 17), n = vapply(c(13, 17), function(s) min(lengths(reserven_je_jahr(r, s, TT))), 0L)) })
   data.frame(welt = w, m, aggregate(n ~ s, z, min)) })) }))
names(m)[4] <- "kleinstes_jahr"; aus(m, "duenne_jahre_min")
