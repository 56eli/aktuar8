# Wie flach ist das Optimum, wenn man die Wahrheit kennt? Pools aus einem sehr großen Bestand (1500 neue Schäden je Jahr),
# also fast ohne Schätzfehler. Skala theta: 0 = feste Grenzen, 1 = voll mit dem Median des Jahres. s = 13. Schreibt optimum.csv
source("analyse/varianten.R")
x <- do.call(rbind, mclapply(c("A", "B", "C", "D"), function(n) { W <- neue_welt(n); set.seed(77); b <- neuer_bestand(W, 1500); r <- b$rows[b$rows$d <= TT, ]; cl <- b$claims; s <- 13
   rj <- reserven_je_jahr(r, s, TT); O <- lapply(rj, function(x) optimale_grenzen(x, 17, .5, 20, 300)); fest <- optimale_grenzen(r$R, 17, .5, 20, 300)
   zeile <- function(art, K, theta, G) { f <- klassen_be(r, G, TT, W$growth); g <- W; data.frame(welt = n, art, K, theta, pools = genutzte_pools(f), t(100 * masse(be_je_schaden(f, cl), cl))) }
   do.call(rbind, lapply(c(4, 7, 11, 17), function(K) rbind(
      do.call(rbind, lapply(c(0, .25, .5, .75, 1, 1.25, 1.5, 2), function(t) zeile("skaliert", K, t, klassen_skaliert(r, K, s, TT, 5, t)))),
      zeile("festK", K, NA, klassen_fest(nimm(fest, K), s)), zeile("orakel", K, NA, c(list(NULL), unname(lapply(O, nimm, K))))))) }, mc.cores = KERNE))
i <- vapply(x, is.double, NA); x[i] <- lapply(x[i], signif, 6); write.csv(x, "analyse/ergebnisse/optimum.csv", row.names = FALSE); print(x, digits = 3)
