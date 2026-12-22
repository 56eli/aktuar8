# Sensitivitäten bei 7 Klassen, Größe wie Beispieldaten, s = 13, Seeds 1001 bis 1200: Mindestbesetzung 5, 10, 20 und Umgang mit leeren Pools
# (Mitte der bisherigen Klasse oder Klassennummer wie in sicr). Differenzen gepaart gegen festK. Schreibt sim_sens.csv
source("analyse/varianten.R"); nam <- c("festK", "festmin", "tail", "quantil", "frei", "glatt", "skaliert", "Kd"); s <- 13
x <- do.call(rbind, lapply(c("A", "B", "C"), function(n) { W <- neue_welt(n)
   y <- mclapply(1001:1200, function(i) { set.seed(i); b <- neuer_bestand(W, 20); r <- b$rows[b$rows$d <= TT, ]; cl <- b$claims
      do.call(rbind, lapply(c(5, 10, 20), function(mn) { V <- varianten(r, 7, s, NULL, mn)[nam]
         do.call(rbind, lapply(if (mn == 5) c("mitte", "nummer") else "mitte", function(le) data.frame(seed = i, min_n = mn, leer = le, variante = nam,
            t(vapply(V, function(G) { f <- klassen_be(r, G, TT, W$growth, leer = le); c(pools = genutzte_pools(f), masse(be_je_schaden(f, cl), cl)) }, numeric(4))), row.names = NULL))) })) },
      mc.cores = KERNE, mc.preschedule = FALSE)
   stopifnot(!vapply(y, inherits, NA, "try-error")); y <- do.call(rbind, y); f <- y[y$variante == "festK" & y$min_n == 5 & y$leer == "mitte", ]
   do.call(rbind, lapply(split(y, list(y$min_n, y$leer, y$variante), drop = TRUE), function(z) { d <- 100 * (z$einzel - f$einzel[match(z$seed, f$seed)])
      data.frame(welt = n, z[1, c("min_n", "leer", "variante")], pools = mean(z$pools), einzel = 100 * mean(z$einzel), diff = mean(d), se = sd(d) / sqrt(nrow(z)), gross_bias = 100 * mean(z$gross)) })) }))
i <- vapply(x, is.double, NA); x[i] <- lapply(x[i], signif, 6); write.csv(x, "analyse/ergebnisse/sim_sens.csv", row.names = FALSE); print(x, digits = 3, row.names = FALSE)
