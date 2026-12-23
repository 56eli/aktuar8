# Nachträglich, nach Ansicht der ersten Hauptergebnisse: Tragen einzelne Bestände den mittleren Vorsprung? Dieselben Bestände und dasselbe K
# wie in sim_haupt.csv (bestes K), alle Welten A bis D, Größen und s. Je Einstellung eine Datei in teile/ (vorhandene werden übersprungen), dann
# ausreisser.csv (Median, Anteil besser, Mittel ohne die 2 und 10 größten Differenzen) und ausreisser_schlimmste.csv (die 3 größten Fehler von festK)
source("analyse/varianten.R"); h <- read.csv("analyse/ergebnisse/sim_haupt.csv"); h <- h[h$welt %in% c("A", "B", "C", "D") & h$m <= 40 & h$art == "bestes K", ]
nam <- c("festK", "festmin", "tail", "block", "quantil", "skaliert", "frei"); E <- "analyse/ergebnisse/"
rund <- function(x) { i <- vapply(x, is.double, NA); x[i] <- lapply(x[i], signif, 5); x }
eins <- function(n, m, s) { zf <- sprintf("%steile/%s_%s_%g_%g.csv", E, c("ausr", "schl"), n, m, s); if (all(file.exists(zf))) { cat("übersprungen, vorhanden:", zf[1], "\n"); return(lapply(zf, read.csv)) }
   W <- neue_welt(n); k <- h[h$welt == n & h$m == m & h$s == s & h$variante %in% nam, ]; K1 <- setNames(k$K, k$variante)
   y <- mclapply(1001:1200, function(i) { set.seed(i); b <- neuer_bestand(W, m); r <- b$rows[b$rows$d <= TT, ]; cl <- b$claims
      do.call(rbind, lapply(unique(K1), function(K) { V <- varianten(r, K, s)[names(K1)[K1 == K]]
         do.call(rbind, lapply(names(V), function(v) data.frame(welt = n, m = m, s = s, seed = i, variante = v, K, einzel = 100 * masse(be_je_schaden(klassen_be(r, V[[v]], TT, W$growth, leer = "mitte"), cl), cl)[["einzel"]]))) })) },
      mc.cores = KERNE, mc.preschedule = FALSE)
   stopifnot(!vapply(y, inherits, NA, "try-error")); y <- do.call(rbind, y); f <- y[y$variante == "festK", ]
   z <- do.call(rbind, lapply(split(y, y$variante), function(v) { d <- v$einzel - f$einzel[match(v$seed, f$seed)]; o <- order(-abs(d))
      data.frame(v[1, c("welt", "m", "s", "variante", "K")], einzel = mean(v$einzel), diff = mean(d), se = sd(d) / sqrt(length(d)), median = median(d), anteil_besser = mean(d < 0),
         ohne_2 = mean(d[-o[1:2]]), ohne_10 = mean(d[-o[1:10]]), kleinste = min(d), groesste = max(d), max_einzel = max(v$einzel)) }))
   stopifnot(all(abs(z$diff - k$diff[match(z$variante, k$variante)]) < 1e-3))                      # dieselben Bestände wie die Hauptsimulation
   w <- y[y$seed %in% f$seed[order(-f$einzel)[1:3]], ]; schreib(rund(z), zf[1]); schreib(rund(w), zf[2]); list(rund(z), rund(w)) }
g <- unique(h[, c("welt", "m", "s")]); a <- lapply(seq_len(nrow(g)), function(i) eins(g$welt[i], g$m[i], g$s[i]))
z <- do.call(rbind, lapply(a, `[[`, 1)); write.csv(z, paste0(E, "ausreisser.csv"), row.names = FALSE); write.csv(do.call(rbind, lapply(a, `[[`, 2)), paste0(E, "ausreisser_schlimmste.csv"), row.names = FALSE)
print(z, digits = 3, row.names = FALSE)
