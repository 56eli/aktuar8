# Nachträglich, nach Ansicht der Hauptergebnisse (Größe 20): Tragen einzelne Bestände den mittleren Vorsprung? Dieselben Bestände und
# dasselbe K wie in sim_haupt.csv (bestes K), s = 13, Fehler je Bestand. Schreibt ausreisser_je_bestand.csv und ausreisser.csv
source("analyse/varianten.R"); h <- read.csv("analyse/ergebnisse/sim_haupt.csv"); s <- 13; m <- 20
nam <- c("festK", "festmin", "tail", "block", "quantil", "skaliert", "frei")
y <- do.call(rbind, lapply(c("C", "A", "B", "D"), function(n) { W <- neue_welt(n); k <- h[h$welt == n & h$m == m & h$s == s & h$art == "bestes K" & h$variante %in% nam, ]; K1 <- setNames(k$K, k$variante)
   z <- mclapply(1001:1200, function(i) { set.seed(i); b <- neuer_bestand(W, m); r <- b$rows[b$rows$d <= TT, ]; cl <- b$claims
      do.call(rbind, lapply(unique(K1), function(K) { V <- varianten(r, K, s)[names(K1)[K1 == K]]
         do.call(rbind, lapply(names(V), function(v) data.frame(welt = n, seed = i, variante = v, K, t(100 * masse(be_je_schaden(klassen_be(r, V[[v]], TT, W$growth, leer = "mitte"), cl), cl))))) })) },
      mc.cores = KERNE, mc.preschedule = FALSE)
   stopifnot(!vapply(z, inherits, NA, "try-error")); do.call(rbind, z) }))
z <- do.call(rbind, lapply(split(y, list(y$variante, y$welt)), function(v) { f <- y[y$welt == v$welt[1] & y$variante == "festK", ]; d <- v$einzel - f$einzel[match(v$seed, f$seed)]; o <- order(-abs(d))
   data.frame(v[1, c("welt", "variante", "K")], einzel = mean(v$einzel), diff = mean(d), se = sd(d) / sqrt(length(d)), median = median(d), anteil_besser = mean(d < 0), ohne_2 = mean(d[-o[1:2]]), ohne_10 = mean(d[-o[1:10]]),
      kleinste = min(d), groesste = max(d), max_einzel = max(v$einzel)) }))
rund <- function(x) { i <- vapply(x, is.double, NA); x[i] <- lapply(x[i], signif, 5); x }
write.csv(rund(y), "analyse/ergebnisse/ausreisser_je_bestand.csv", row.names = FALSE); write.csv(rund(z), "analyse/ergebnisse/ausreisser.csv", row.names = FALSE); print(z, digits = 3, row.names = FALSE)
