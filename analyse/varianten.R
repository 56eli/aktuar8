# Alle Einteilungen mit derselben Rechenfunktion. TT = Tailende in der Rechnung.
source("R/klassen_tail.R"); source("R/klassen_je_jahr.R"); source("analyse/welten.R"); library(parallel)
TT <- 50; KERNE <- as.integer(Sys.getenv("KERNE", "2"))
# optimale_grenzen() liefert in einem Lauf die Grenzen für alle Klassenzahlen: je Datensatz nur einmal rechnen
KMAX <- 25; .og <- optimale_grenzen; .merk <- new.env()
optimale_grenzen <- function(reserves, K, lambda = .5, min_n = 20, grid = if (length(reserves) < 1000) 100 else 300) {
   s <- paste(c(length(reserves), min_n, grid, sprintf("%.17g", c(lambda, sum(reserves), sum(sqrt(abs(reserves)))))), collapse = " ")
   if (is.null(.merk[[s]]) || .merk[[s]]$K < K) {
      if (length(.merk) > 500) rm(list = ls(.merk), envir = .merk)
      .merk[[s]] <- list(K = max(K, KMAX), alle = .og(reserves, max(K, KMAX), lambda, min_n, grid))
   }
   a <- .merk[[s]]$alle; a[seq_len(min(K, length(a)))]
}
rmse <- function(x) sqrt(mean(x^2))
# erst unter .tmp schreiben, dann umbenennen: ein abgebrochener Lauf hinterlässt keine halbe Datei, die später als fertig gilt
schreib <- function(x, ziel) { tmp <- paste0(ziel, ".tmp"); write.csv(x, tmp, row.names = FALSE); stopifnot(file.rename(tmp, ziel)) }
Ks <- c(3, 5, 7, 9, 11, 14, 17, 20, 25)
thetas <- c(.5, 1, 1.5)

# Grenzen aus einem sehr großen Bestand derselben Welt (je Jahr frei optimiert), für alle K
orakel_grenzen <- function(W, s, m = 1500) { set.seed(99); r <- neuer_bestand(W, m)$rows
   lapply(reserven_je_jahr(r, s, TT), function(x) optimale_grenzen(x, max(Ks), .5, 20, 300)) }

# Alle Varianten für eine Klassenzahl. O = orakel_grenzen(), min_n = Mindestbesetzung je Klasse und Jahr
varianten <- function(r, K, s, O = NULL, min_n = 5, voll = TRUE) {
   rc <- nimm(optimale_grenzen(r$R[r$d <= TT], K), K); rj <- reserven_je_jahr(r, s, TT); frei <- klassen_block(r, K, s, TT, 2:s, min_n)
   v <- list(festK = klassen_fest(rc, s), festmin = klassen_festmin(r, rc, s, TT, min_n), tail = klassen_block(r, K, s, TT, c(s - 1, s), max(min_n, 20)),
             block = klassen_block(r, K, s, TT, c(5, s - 1, s), max(min_n, 20)), quantil = klassen_quantil(r, K, s, TT, min_n),
             volumen = klassen_volumen(r, K, s, TT, min_n), frei = frei, glatt = klassen_glatt(r, K, s, TT, min_n, .5, 2, frei),
             Kd = klassen_skaliert(r, K, s, TT, min_n, 1, klassen_anzahl(r, K, s, TT)))
   for (t in thetas) v[[if (t == 1) "skaliert" else paste0("skal_", t)]] <- klassen_skaliert(r, K, s, TT, min_n, t)
   if (!is.null(O)) v$orakel <- c(list(NULL), duenne_jahre(unname(Map(function(a, x) zusammenlegen(nimm(a, K), x, min_n), O, rj)), lengths(rj), min_n))
   v
}

# Ein Bestand: alle Varianten, alle K; dazu fest5, fest7 (Grenzen aus Vignette und aktuar7) und quote (ohne Klassen)
ein_bestand <- function(W, m, s, seed, O, Kx = Ks, min_n = 5) {
   set.seed(seed); b <- neuer_bestand(W, m); r <- b$rows[b$rows$d <= TT, ]; cl <- b$claims
   zeile <- function(name, K, G, leer = "mitte") { f <- klassen_be(r, G, TT, W$growth, leer = leer)
      data.frame(variante = name, K, pools = genutzte_pools(f), t(masse(be_je_schaden(f, cl), cl))) }
   x <- do.call(rbind, lapply(Kx, function(K) { v <- varianten(r, K, s, O, min_n); do.call(rbind, lapply(names(v), function(n) zeile(n, K, v[[n]]))) }))
   a <- c(quote_be(r, s, TT, W$growth), numeric(JMAX))
   cbind(welt = W$name, m, s, seed, rbind(x, zeile("fest5", 5, klassen_fest(c(1, 200001, 400001, 700001, 1400001), s)),
      zeile("fest7", 7, klassen_fest(c(1, 20001, 80001, 200001, 370001, 700001, 1440001), s)),
      data.frame(variante = "quote", K = 0, pools = 0, t(masse(cl$R * a[cl$d], cl)))), row.names = NULL)
}
