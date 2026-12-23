# Beispieldaten: Best Estimate mit Bootstrap (Grenzen je Ziehung neu), Rückvergleich, Stabilität, Abhängigkeit der Zahlung von der Höhe.
# Aufruf: Rscript analyse/beispiel.R [bootstrap|grenzen|rueck|stabil|hoehe|sonder], ohne Angabe alles. Schreibt beispiel_*.csv
source("analyse/varianten.R"); source("analyse/daten.R"); E <- "analyse/ergebnisse/"
was <- commandArgs(TRUE); if (!length(was)) was <- c("bootstrap", "grenzen", "rueck", "stabil", "hoehe", "sonder")
aus <- function(x, n) { i <- vapply(x, is.double, NA); x[i] <- lapply(x[i], signif, 6); write.csv(x, paste0(E, n, ".csv"), row.names = FALSE); cat("\n", n, "\n"); print(x, digits = 3) }
nam <- c("festK", "festmin", "tail", "block", "quantil", "volumen", "frei", "glatt", "skaliert", "Kd")
alle_v <- function(r, K, s, min_n = 5) c(varianten(r[r$d <= TT, ], K, s, NULL, min_n)[nam], list(fest5 = klassen_fest(rc_vig, s), fest7 = klassen_fest(c(1, 20001, 80001, 200001, 370001, 700001, 1440001), s)))
offen <- claims$R > 0; top <- claims$R >= quantile(claims$R[offen], .9)

if ("bootstrap" %in% was) {
   B <- 200; ein <- function(r, K, s) { G <- alle_v(r, K, s); t(vapply(G, function(g) { v <- be_je_schaden(klassen_be(r, g, TT, growth), claims, level) / 1e6; c(sum(v), sum(v[top])) }, numeric(2))) }
   ids <- split(seq_len(nrow(rows)), rows$id)
   zieh <- function(b) { set.seed(b); k <- sample.int(length(ids), replace = TRUE); i <- ids[k]; r <- rows[unlist(i), ]; r$id <- rep(seq_along(k), lengths(i)); r }
   x <- do.call(rbind, lapply(c(13, 17), function(s) do.call(rbind, lapply(c(7, 11), function(K) {
      p <- ein(rows, K, s); bs <- mclapply(seq_len(B), function(b) ein(zieh(b), K, s), mc.cores = KERNE); a <- simplify2array(bs)
      data.frame(s, K, variante = rownames(p), be = p[, 1], se = apply(a[, 1, ], 1, sd), diff = p[, 1] - p["festK", 1], se_diff = apply(a[, 1, ] - rep(a["festK", 1, ], each = nrow(p)), 1, sd),
         gross = p[, 2], se_gross = apply(a[, 2, ], 1, sd), diff_gross = p[, 2] - p["festK", 2], se_diff_gross = apply(a[, 2, ] - rep(a["festK", 2, ], each = nrow(p)), 1, sd), row.names = NULL) }))))
   aus(x, "beispiel_be")
}

if ("grenzen" %in% was) {
   # Wie stark schwanken die Grenzen? Bootstrap über Schäden, 7 Klassen, s = 13: Standardabweichung von ln(Grenze k), Mittel über k = 2..7.
   # Nur Ziehungen mit allen 7 Klassen im Jahr zählen (anteil), sonst passen die Nummern nicht zusammen
   s <- 13; K <- 7; B <- 200; v <- c("festK", "tail", "skaliert", "glatt", "frei", "quantil"); ids <- split(seq_len(nrow(rows)), rows$id)
   a <- mclapply(seq_len(B), function(b) { set.seed(b); G <- alle_v(rows[unlist(ids[sample.int(length(ids), replace = TRUE)]), ], K, s)[v]
      vapply(G, function(g) vapply(g[-1], function(x) if (length(x) == K) log(x[-1]) else rep(NA_real_, K - 1), numeric(K - 1)), matrix(0, K - 1, s - 1)) }, mc.cores = KERNE)
   a <- simplify2array(a); sdg <- apply(apply(a, 1:3, sd, na.rm = TRUE), 2:3, mean); ant <- apply(!is.na(a[1, , , ]), 1:2, mean); colnames(ant) <- paste0("anteil_", v); colnames(sdg) <- v
   aus(data.frame(d = c(2:(s - 1), "Tail"), sdg, 100 * ant), "beispiel_grenzen_schwankung")
   G <- alle_v(rows, K, s); aus(do.call(rbind, lapply(c("festK", "skaliert", "frei"), function(n) do.call(rbind, lapply(2:s, function(y) data.frame(variante = n, d = y, klasse = seq_along(G[[n]][[y]]), grenze = G[[n]][[y]]))))), "beispiel_grenzen")
}

if ("rueck" %in% was) {
   # Anders als in den übrigen Teilen bleiben die Sonderschäden hier in Pools, Bestand und Zahlungen.
   # wurzel_sq = Wurzel der Summe der quadrierten Fehler über alle Schäden und Stichtage in Mio., kein Fehler je Schaden: nur zum Vergleich der Varianten
   h <- 5; hist <- pool_rows(ecd, 1989:last)
   # Zahlungen der nächsten h Jahre je Schaden, ohne Inflation (indexierte Beträge)
   vor <- function(r, G, cl) { s <- length(G); f <- klassen_be(r, G, TT); K <- nrow(f$V); v <- numeric(nrow(cl))
      for (d0 in unique(cl$d)) if (d0 < TT) { i <- cl$d == d0; Vh <- numeric(K)
         for (y in seq(min(TT, d0 + h), d0 + 1)) { c0 <- min(y, s); Vh <- f$mu[, c0] * tail_f(y, s, TT) + f$P[seq_len(K) + (c0 - 2L) * K, ] %*% Vh }
         v[i] <- Vh[klasse_im_jahr(cl$R[i], cl$d[i] + 1L, G) + 1L] }
      v }
   x <- do.call(rbind, mclapply(2003:2018, function(t) { e <- ecd[ecd$Large_since <= t, ]; r <- pool_rows(e, (t - 9):t); cl <- current_claims(e, t); z <- hist[hist$cal > t & hist$cal <= t + h, ]
      ist <- rowsum(z$Z, z$id)[, 1][cl$id]; ist[is.na(ist)] <- 0; gr <- cl$R >= quantile(cl$R[cl$R > 0], .9)
      do.call(rbind, lapply(c(13, 17), function(s) do.call(rbind, lapply(c(7, 11), function(K) { G <- alle_v(r, K, s)
         do.call(rbind, lapply(names(G), function(n) { v <- vor(r, G[[n]], cl); data.frame(t, s, K, variante = n, ist = sum(ist), soll = sum(v), ist_gross = sum(ist[gr]), soll_gross = sum(v[gr]), sq = sum((v - ist)^2)) })) })))) }, mc.cores = KERNE))
   f <- x[x$variante == "festK", ]; x$d_sq <- x$sq - f$sq[match(paste(x$t, x$s, x$K), paste(f$t, f$s, f$K))]
   a <- do.call(rbind, lapply(split(x, list(x$variante, x$K, x$s)), function(z) data.frame(z[1, c("s", "K", "variante")], summe = 100 * (sum(z$soll) / sum(z$ist) - 1), gross = 100 * (sum(z$soll_gross) / sum(z$ist_gross) - 1),
      wurzel_sq = sqrt(sum(z$sq)) / 1e6, besser_als_fest = sum(z$d_sq < 0), stichtage = nrow(z), row.names = NULL)))
   a$wurzel_sq_diff <- a$wurzel_sq - a$wurzel_sq[match(paste(a$s, a$K, "festK"), paste(a$s, a$K, a$variante))]; rownames(a) <- NULL; aus(a, "beispiel_rueckvergleich")
}

if ("stabil" %in% was) {
   # Derselbe Bestand (offen Ende t), bewertet mit den Pools bis t und bis t + 1. klasse = Anteil der offenen Schäden, deren Klassennummer sich
   # bei unveränderter Reserve ändert; alter = Anteil, der bei unveränderter Reserve ein Jahr später in einer anderen Klasse steht (gleiche Einteilung).
   x <- do.call(rbind, mclapply(2013:2022, function(t) { cl <- current_claims(ecd, t, first); cl <- cl[cl$R >= 1 & cl$d < TT - 1 & !cl$id %in% special, ]
      do.call(rbind, lapply(c(7, 11), function(K) { s <- 13; r0 <- pool_rows(ecd, (t - 9):t, special); r1 <- pool_rows(ecd, (t - 8):(t + 1), special); G0 <- alle_v(r0, K, s); G1 <- alle_v(r1, K, s)
         do.call(rbind, lapply(names(G0), function(n) { a <- be_je_schaden(klassen_be(r0, G0[[n]], TT, growth), cl); b <- be_je_schaden(klassen_be(r1, G1[[n]], TT, growth), cl)
            data.frame(t, K, variante = n, summe = abs(sum(b) / sum(a) - 1), je_schaden = sum(abs(b - a)) / sum(a), klasse = mean(klasse_im_jahr(cl$R, cl$d + 1, G0[[n]]) != klasse_im_jahr(cl$R, cl$d + 1, G1[[n]])),
               alter = mean(klasse_im_jahr(cl$R, cl$d + 1, G0[[n]]) != klasse_im_jahr(cl$R, cl$d + 2, G0[[n]]))) })) })) }, mc.cores = KERNE))
   a <- aggregate(100 * cbind(summe, je_schaden, klasse, alter) ~ variante + K, x, mean); aus(a, "beispiel_stabilitaet")
}

if ("hoehe" %in% was) {
   # E[Y | R, Jahr] = R * exp(Jahreseffekt + b * ln R): b = 0 heißt proportional (Welt A), Welt B und C haben bei der Zahlung b < 0. Fehler: Bootstrap über Schäden
   stuf <- function(d) cut(d, c(2, 3, 4, 5, 7, 9, 13, 17, 25, 51), right = FALSE)
   b1 <- function(r) { r <- r[r$R >= 1 & r$d <= 50, ]; r$g <- droplevels(stuf(r$d)); r$l <- log(r$R / 1e5); f <- function(y, off) unname(coef(suppressWarnings(glm(y ~ g + l, quasipoisson(), r, offset = off)))["l"])
      c(zahlung = f(pmax(r$Z, 0), log(r$R)), endreserve = f(r$X, log(r$R)), schliessen = f(as.numeric(r$X < 1), NULL)) }
   ids <- split(seq_len(nrow(rows)), rows$id); bs <- simplify2array(mclapply(1:200, function(b) { set.seed(b); b1(rows[unlist(ids[sample.int(length(ids), replace = TRUE)]), ]) }, mc.cores = KERNE))
   y <- data.frame(quelle = "Beispieldaten", groesse = rownames(bs), b = b1(rows), se = apply(bs, 1, sd), row.names = NULL)
   for (n in c("A", "B", "C", "D")) { set.seed(5); v <- b1(neuer_bestand(neue_welt(n), 300)$rows); y <- rbind(y, data.frame(quelle = paste("Welt", n), groesse = names(v), b = v, se = NA, row.names = NULL)) }
   aus(y, "beispiel_hoehe")
}

if ("sonder" %in% was) {
   # Sonderschäden in den Pools oder nicht (im Bestand nie), 7 Klassen
   rs <- pool_rows(ecd, years); x <- do.call(rbind, lapply(c(13, 17), function(s) do.call(rbind, lapply(c(ohne = "ohne", mit = "mit"), function(a) { r <- if (a == "mit") rs else rows; G <- alle_v(r, 7, s)
      do.call(rbind, lapply(names(G), function(n) { v <- be_je_schaden(klassen_be(r, G[[n]], TT, growth), claims, level) / 1e6; data.frame(s, sonderschaeden_im_pool = a, variante = n, be = sum(v), gross = sum(v[top]), row.names = NULL) })) }))))
   aus(x, "beispiel_sonder")
}
