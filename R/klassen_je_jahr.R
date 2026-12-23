# Reserveklassen je Abwicklungsjahr für sicr 1.1.1 (nur base R). Herleitung: paper/klassen_je_jahr.pdf.
# Braucht R/klassen_tail.R (tail_f, classes_optimal, classes_volume).
#
# Eine Einteilung G ist eine Liste der Länge s = start_of_tail. G[[d]] = Untergrenzen der Klassen 1..K_d für die
# EINGANGSreserve im Jahr d (d = 2..s, die erste Grenze ist 1). G[[s]] gilt im ganzen Tail, G[[1]] bleibt leer.
# Die Reserve am Ende des Jahres d ist die Eingangsreserve des Jahres d + 1 und wird deshalb nach G[[d + 1]] eingestuft.


#' Dieselben Grenzen in jedem Jahr: das ist sicr
klassen_fest <- function(reserve_classes, s) c(list(NULL), rep(list(as.numeric(reserve_classes)), s - 1L))


# Prüft eine Einteilung, damit ein Fehler nicht erst als falsche Zahl auffällt
pruefe_klassen <- function(G, s) {
   stopifnot("G braucht je Jahr 2..s ein Element" = is.list(G) && length(G) == s,
             "jede Einteilung beginnt mit 1 und steigt" =
                all(vapply(G[-1], function(g) length(g) >= 1 && g[1] == 1 && !is.unsorted(g, strictly = TRUE), NA)))
   invisible(G)
}


# Klasse (0 = geschlossen) der Reserven r, die im Jahr d Eingangsreserven sind
klasse_im_jahr <- function(r, d, G) {
   k <- integer(length(r)); s <- length(G); y <- pmin(d, s)
   for (i in split(seq_along(r), y)) k[i] <- findInterval(r[i], G[[y[i[1]]]])
   k
}


# Klasse des Folgejahres, in der die geometrische Mitte der bisherigen Klasse liegt; oberste bleibt oberste, 0 bleibt 0
folgeklasse <- function(von, nach) {
   K <- length(von)
   c(0L, if (K > 1) findInterval(sqrt(von[-K] * von[-1]), nach), length(nach))
}


#' Exakter Best Estimate mit Klassen je Jahr, ohne Simulation
#'
#' Wie sicr_be() aus aktuar7, aber mit rechteckigen Übergangsmatrizen: Zeilen = Klassen nach G[[d]], Spalten nach G[[d + 1]].
#' @param rows Ausgabe von pool_rows(), @param G Einteilung, @param end_of_tail T, @param growth 1 + künftige Inflation
#' @param w Gewicht je Zeile (Bootstrap)
#' @param leer Leerer Pool: Zahlung 0, der Schaden kommt in die Klasse des Folgejahres, in der die Mitte seiner bisherigen Klasse
#'   liegt ("mitte"), oder behält die Klassennummer ("nummer": das rechnet sicr mit überschriebenen Klassennummern).
#' @returns Liste: V[Klasse + 1, d] = Best Estimate am Ende des Jahres d, Klasse nach G[[d + 1]]; n[Klasse + 1, d] = Poolgrößen
klassen_be <- function(rows, G, end_of_tail, growth = 1, w = NULL, leer = c("mitte", "nummer")) {
   leer <- match.arg(leer); s <- length(G); eot <- end_of_tail; pruefe_klassen(G, s); stopifnot(s >= 3, eot >= s, eot == round(eot))
   if (is.null(w)) w <- rep(1, nrow(rows))
   use <- rows$d <= eot & w > 0; d <- rows$d[use]; w <- w[use]
   K <- max(lengths(G)) + 1L                                    # Klassen 0..K-1; ungenutzte Nummern sind leere Pools
   k <- klasse_im_jahr(rows$R[use], d, G) + 1L
   j <- klasse_im_jahr(rows$X[use], d + 1L, G) + 1L
   y <- pmin(d, s) - 1L; D <- s - 1L; cell <- k + (y - 1L) * K
   sums <- function(x, i, m) { r <- numeric(m); a <- rowsum(x, i, reorder = FALSE); r[as.integer(rownames(a))] <- a; r }
   n <- sums(w, cell, K * D); mu <- sums(w * rows$Z[use] / tail_f(d, s, eot), cell, K * D)
   P <- sums(w, cell + (j - 1L) * K * D, K * D * K); dim(P) <- c(K * D, K)
   # Eine einzige Klasse sagt nichts über die Höhe. Ist ihr Pool leer, kämen alle offenen Schäden in die oberste (mitte) oder unterste (nummer) Klasse.
   einzeln <- which(lengths(G)[-1] == 1 & lengths(G)[pmin(2:s + 1L, s)] > 1 & n[2L + (seq_len(D) - 1L) * K] == 0) + 1L
   if (length(einzeln)) warning("Jahr ", paste(einzeln, collapse = ", "), " hat keine offenen Zeilen und nur eine Klasse: Grenzen eines Nachbarjahrs verwenden")
   for (cc in which(n == 0)) {
      kk <- (cc - 1L) %% K + 1L; col <- (cc - 1L) %/% K + 2L     # Klasse + 1, Jahr
      ziel <- kk
      if (leer == "mitte" && kk <= length(G[[col]]) + 1L) ziel <- folgeklasse(G[[col]], G[[min(col + 1L, s)]])[kk] + 1L
      P[cc, ziel] <- 1
   }
   nn <- ifelse(n == 0, 1, n); mu <- mu / nn; P <- P / nn
   V <- matrix(0, K, eot)
   for (y in seq(eot, 2)) {
      i <- seq_len(K) + (min(y, s) - 2L) * K
      V[, y - 1L] <- growth * (mu[i] * tail_f(y, s, eot) + P[i, , drop = FALSE] %*% V[, y])
   }
   list(V = V, n = cbind(NA, matrix(n, K)), mu = cbind(NA, matrix(mu, K)), P = P, G = G, end_of_tail = eot)
}


#' Best Estimate je Schaden: Schaden am Ende des Jahres d mit Reserve R, eingestuft nach G[[d + 1]]
be_je_schaden <- function(fit, claims, level = 1) {
   v <- numeric(nrow(claims)); ok <- claims$d < fit$end_of_tail
   v[ok] <- fit$V[cbind(klasse_im_jahr(claims$R[ok], claims$d[ok] + 1L, fit$G) + 1L, claims$d[ok])]
   v * level
}


#' Zahl der genutzten Pools: Klassen >= 1 mit mindestens einer Zeile
genutzte_pools <- function(fit) sum(fit$n[-1, -1] > 0)


#' sicr mit Klassen je Jahr rechnen: Klassennummern überschreiben
#'
#' Nach prepare_data() und vor generate_pools() und generate_claims_list() anwenden. generate_pools() bekommt danach als
#' reserve_classes die längste Einteilung (nur ihre Länge zählt). sicr bleibt unverändert. In leeren Pools behält sicr die
#' Nummer (leer = "nummer"). Diagramme, die reserve_classes als Grenzen lesen, stimmen danach nicht mehr.
klassen_in_sicr <- function(extended_claims_data, G) {
   e <- extended_claims_data; d <- e$Dev_year_since_large; i <- which(d >= 1); pruefe_klassen(G, length(G))
   e$Entry_reserve_class[i] <- ifelse(d[i] >= 2, klasse_im_jahr(e$Ind_entry_cl_reserve[i], pmax(d[i], 2), G), e$Entry_reserve_class[i])
   e$Exit_reserve_class[i] <- klasse_im_jahr(e$Ind_cl_reserve[i], d[i] + 1L, G)
   attr(e, "reserve_classes") <- G[[which.max(lengths(G))]]      # wie bei generate_pools(), sonst warnt sicr()
   e
}


# ----- Einteilungen aus Daten. rows = Poolzeilen, K = Anzahl der Klassen, min_n = Mindestbesetzung je Klasse und Jahr -----

# Legt Klassen eines Jahres zusammen, bis jede min_n Zeilen hat: die kleinste geht in den kleineren Nachbarn
zusammenlegen <- function(g, r, min_n) {
   repeat {
      n <- tabulate(findInterval(r, g), length(g)); k <- which.min(n)
      if (length(g) == 1 || n[k] >= min_n) return(g)
      weg <- if (k == 1) 2L else if (k == length(g)) k else if (n[k - 1] <= n[k + 1]) k else k + 1L     # diese Untergrenze fällt weg
      g <- g[-weg]
   }
}

# Dünne Jahre bekommen die Einteilung des nächstgelegenen Jahres mit genug Zeilen (bei Gleichstand des früheren); die Mindestbesetzung gilt in ihnen nicht.
# Sonst blieben ihnen nur wenige Klassen, und kleine und große Schäden bekämen dort fast denselben Best Estimate. Dünn heißt: weniger offene Zeilen als
# 35 (bei min_n = 5 reichen sie nicht für 7 Klassen), als 2 * min_n oder als die Hälfte des Medians der Jahre vor dem Tail. Die letzte Bedingung verhindert,
# dass ein Jahr knapp über der festen Schwelle schlechter dasteht als knapp darunter; für Blöcke aus mehreren Jahren gilt sie nicht, sie sind verschieden lang.
# Erreicht kein Jahr die Schwelle, gilt die Einteilung des vollsten. Bleibt so für alle Jahre nur eine Einteilung übrig, kommt eine Warnung.
# g = Einteilungen der Jahre 2..s, n = offene Zeilen je Jahr, block = Nummer des Blocks je Jahr (es zählen die Zeilen des ganzen Blocks)
duenne_jahre <- function(g, n, min_n, block = seq_along(n)) {
   n <- ave(as.numeric(n), block, FUN = sum)
   schwelle <- max(35, 2 * min_n, if (!anyDuplicated(block)) median(n[-length(n)]) / 2)
   voll <- which(n >= min(schwelle, max(n, 1)))
   if (length(voll)) for (y in setdiff(seq_along(n), voll)) g[[y]] <- g[[voll[which.min(abs(voll - y))]]]
   if (length(unique(block[voll])) == 1 && length(unique(block)) > 1)
      warning("zu wenige offene Zeilen für Klassen je Jahr: Die Einteilung von Jahr ", paste(unique(range(voll + 1L)), collapse = " bis "), " gilt für alle Jahre")
   g
}

#' Wie classes_optimal() aus aktuar7 (gleiche Grenzen), aber über Matrizen und damit viel schneller. Liefert die Grenzen für 1..K Klassen;
#' lässt min_n weniger als K zu, ist die Liste kürzer.
optimale_grenzen <- function(reserves, K, lambda = .5, min_n = 20, grid = if (length(reserves) < 1000) 100 else 300) {
   r <- sort(reserves[reserves >= 1]); N <- length(r); if (N < 2 * min_n || r[1] == r[N]) return(list(1))
   br <- unique(findInterval(exp(seq(log(r[1]), log(r[N]), length.out = grid + 1)), r))
   ends <- unique(c(br[br >= 1 & br < N], N)); G <- length(ends); w <- r^(-2 * lambda)
   S <- function(x) c(0, cumsum(x)[ends]); d <- function(z) outer(z[-1], z[seq_len(G)], `-`)       # [b, a] = Summe der Blöcke a..b
   A0 <- d(S(w)); A1 <- d(S(w * r)); C <- pmax(d(S(w * r^2)) - A1^2 / A0, 0); C[d(c(0, ends)) < min_n | upper.tri(C)] <- Inf
   L <- C[, 1]; from <- matrix(NA_integer_, K, G); alle <- list(1)
   for (k in seq_len(K)[-1]) {
      M <- C + rep(c(Inf, L[-G]), each = G); i <- max.col(-M, "first"); L <- M[cbind(seq_len(G), i)]; from[k, ] <- i
      if (!is.finite(L[G])) break
      g <- numeric(0); b <- G; for (q in k:2) { a <- from[q, b]; g <- c(mean(r[ends[a - 1] + 0:1]), g); b <- a - 1L }
      alle[[k]] <- c(1, g)
   }
   alle
}
nimm <- function(alle, K) alle[[min(K, length(alle))]]

# offene Reserven je Jahr 2..s (s = ganzer Tail)
reserven_je_jahr <- function(rows, s, end_of_tail) {
   i <- rows$R >= 1 & rows$d <= end_of_tail
   split(rows$R[i], structure(as.integer(pmin(rows$d[i], s)) - 1L, levels = as.character(2:s), class = "factor"))
}

# Median je Jahr, geglättet: ln Median als quadratisches Polynom in ln d, gewichtet mit der Zeilenzahl.
# Bei weniger als drei Jahren mit mindestens 5 Zeilen sinkt der Grad, ganz ohne solche Jahre wandern die Grenzen nicht.
glatter_median <- function(rj, s, tail_d) {
   if (!is.finite(tail_d)) tail_d <- s                            # keine offenen Zeilen im Tail
   n <- lengths(rj); x <- log(c(2:(s - 1), tail_d)); ok <- n >= 5; if (!any(ok)) return(rep(1, s - 1))
   grad <- 0:min(2, sum(ok) - 1)
   m <- vapply(rj[ok], function(r) log(median(r)), 0); u <- x[ok]
   exp(as.numeric(outer(x, grad, `^`) %*% lm.wfit(outer(u, grad, `^`), m, n[ok])$coefficients))
}

#' Eine Form, je Jahr mit (geglätteter Median / mittlerer Median)^theta skaliert
#' @param theta 0 = feste Grenzen, 1 = Grenzen wandern voll mit dem Median, @param anzahl Klassen je Jahr 2..s, sonst überall K
#' @param m Skala je Jahr 2..s, sonst der geglättete Median
klassen_skaliert <- function(rows, K, s, end_of_tail, min_n = 5, theta = 1, anzahl = NULL, m = NULL) {
   rj <- reserven_je_jahr(rows, s, end_of_tail)
   if (is.null(m)) m <- glatter_median(rj, s, mean(rows$d[rows$R >= 1 & rows$d >= s & rows$d <= end_of_tail]))
   f <- (m / exp(weighted.mean(log(m), lengths(rj))))^theta
   if (is.null(anzahl)) anzahl <- rep(K, s - 1L)
   alle <- optimale_grenzen(unlist(Map(function(r, f) pmax(r / f, 1), rj, f)), max(anzahl))
   c(list(NULL), duenne_jahre(lapply(seq_len(s - 1L), function(y) {
      g <- nimm(alle, anzahl[y])[-1] * f[y]; zusammenlegen(c(1, g[g > 1]), rj[[y]], min_n) }), lengths(rj), min_n))
}

#' Zahl der Klassen je Jahr nach K_d ~ (A_d^2 n_d)^(1/3), im Mittel K. A_d = ln(95-%- / 5-%-Quantil), n_d = Poolzeilen
klassen_anzahl <- function(rows, K, s, end_of_tail) {
   rj <- reserven_je_jahr(rows, s, end_of_tail)
   x <- vapply(rj, function(r) if (length(r) < 10) 0 else (log(quantile(r, .95) / quantile(r, .05))^2 * length(r))^(1 / 3), 0)
   pmax(2L, as.integer(round(K * x / mean(x))))
}

#' Feste Grenzen, nur zu dünne Klassen werden je Jahr zusammengelegt
klassen_festmin <- function(rows, reserve_classes, s, end_of_tail, min_n = 5) {
   rj <- reserven_je_jahr(rows, s, end_of_tail)
   c(list(NULL), duenne_jahre(lapply(rj, function(x) zusammenlegen(as.numeric(reserve_classes), x, min_n)), lengths(rj), min_n))
}

#' Gleiche Anteile der Schäden je Jahr (Murphy/McLennan verallgemeinert). Die Anteile sind die der festen Einteilung über alle Jahre.
klassen_quantil <- function(rows, K, s, end_of_tail, min_n = 5) {
   rj <- reserven_je_jahr(rows, s, end_of_tail); r <- unlist(rj)
   u <- vapply(nimm(optimale_grenzen(r, K), K)[-1], function(b) mean(r < b), 0)
   c(list(NULL), duenne_jahre(lapply(rj, function(x) if (length(x) < 2 * min_n) 1 else zusammenlegen(unique(c(1, unname(quantile(x, u)))), x, min_n)), lengths(rj), min_n))
}

#' Gleiches Reservevolumen je Jahr
klassen_volumen <- function(rows, K, s, end_of_tail, min_n = 5) {
   rj <- reserven_je_jahr(rows, s, end_of_tail)
   c(list(NULL), duenne_jahre(lapply(rj, function(x) if (length(x) < 2 * min_n) 1 else zusammenlegen(classes_volume(x, K), x, min_n)), lengths(rj), min_n))
}

#' Je Block von Jahren eine eigene optimale Einteilung. bloecke = letztes Jahr jedes Blocks, das letzte ist s.
#' bloecke = 2:s: freie Grenzen je Jahr; c(s - 1, s): eigene Einteilung nur im Tail; s: feste Grenzen
klassen_block <- function(rows, K, s, end_of_tail, bloecke, min_n = 5) {
   rj <- reserven_je_jahr(rows, s, end_of_tail); b <- findInterval(2:s, bloecke, left.open = TRUE) + 1L
   je <- lapply(split(rj, b), function(l) nimm(optimale_grenzen(unlist(l), K, .5, min_n), K))
   c(list(NULL), duenne_jahre(unname(je[b]), lengths(rj), min_n, b))
}

#' Freie Grenzen, über Nachbarjahre gemittelt und zur festen Einteilung geschrumpft (alles in ln der Grenzen)
#' @param anteil 0 = feste Einteilung, 1 = nur über die Nachbarjahre (d - h .. d + h) geglättet
klassen_glatt <- function(rows, K, s, end_of_tail, min_n = 5, anteil = .5, h = 2, frei = NULL) {
   fest <- nimm(optimale_grenzen(rows$R[rows$d <= end_of_tail], K), K)
   if (is.null(frei)) frei <- klassen_block(rows, K, s, end_of_tail, 2:s, min_n)
   rj <- reserven_je_jahr(rows, s, end_of_tail); L <- length(fest); if (L == 1) return(klassen_fest(1, s))
   B <- vapply(frei[-1], function(g) if (length(g) == L) log(g[-1]) else rep(NA_real_, L - 1), numeric(L - 1)); dim(B) <- c(L - 1L, s - 1L)
   c(list(NULL), duenne_jahre(lapply(seq_len(s - 1L), function(y) {
      m <- rowMeans(B[, abs(seq_len(s - 1L) - y) <= h, drop = FALSE], na.rm = TRUE); m[is.nan(m)] <- log(fest[-1])[is.nan(m)]
      zusammenlegen(c(1, exp(anteil * m + (1 - anteil) * log(fest[-1]))), rj[[y]], min_n) }), lengths(rj), min_n))
}

#' Zahlungsquote je Jahr mal Reserve, ganz ohne Klassen. Liefert a_d: Best Estimate = R * a_d.
#' Ein Jahr ohne offene Zeilen zählt wie ein leerer Pool: keine Zahlung, die Reserve bleibt.
quote_be <- function(rows, s, end_of_tail, growth = 1) {
   r <- rows[rows$R >= 1 & rows$d <= end_of_tail, ]; y <- factor(pmin(r$d, s), 2:s); sm <- function(x) as.numeric(tapply(x, y, sum, default = 0))
   R <- pmax(sm(r$R), 1e-9); p <- sm(r$Z / tail_f(r$d, s, end_of_tail)) / R; q <- sm(r$X) / R; q[table(y) == 0] <- 1
   a <- numeric(end_of_tail)
   for (y in seq(end_of_tail, 2)) { i <- min(y, s) - 1L; a[y - 1L] <- growth * (p[i] * tail_f(y, s, end_of_tail) + q[i] * a[y]) }
   a
}
