# Zahlen zu den Sätzen des Papers. Aufruf aus dem Repo-Verzeichnis, sicr muss installiert sein. Schreibt theorie_*.csv
source("analyse/varianten.R"); source("analyse/daten.R"); E <- "analyse/ergebnisse/"
aus <- function(x, n) { i <- vapply(x, is.double, NA); x[i] <- lapply(x[i], signif, 6); write.csv(x, paste0(E, n, ".csv"), row.names = FALSE); cat("\n", n, "\n"); print(x, digits = 3) }

# 1. Satz 2: Bruch zwischen Endreserven des Jahres d und Eingangsreserven des nächsten Pools, je Klasse von G[[d + 1]]
bruch <- function(r, G, TT = 50) { s <- length(G); r <- r[r$d <= TT, ]
   do.call(rbind, lapply(2:(s - 1), function(d) { g <- G[[d + 1]]; x <- r$X[r$d == d & r$X >= 1]; e <- r$R[pmin(r$d, s) == d + 1 & r$R >= 1]
      jx <- factor(findInterval(x, g), seq_along(g)); je <- factor(findInterval(e, g), seq_along(g))
      me <- as.numeric(tapply(e, je, mean)); mx <- as.numeric(tapply(x, jx, mean)); n <- as.numeric(table(jx)); ok <- n > 0 & is.finite(me)
      data.frame(d, netto = sum(n[ok] * (me[ok] - mx[ok])) / sum(x), brutto = sum(n[ok] * abs(me[ok] - mx[ok])) / sum(x)) })) }
x <- do.call(rbind, lapply(c(13, 17), function(s) { v <- varianten(rows[rows$d <= 50, ], 7, s)[c("festK", "tail", "skaliert", "frei")]
   do.call(rbind, lapply(names(v), function(n) { b <- bruch(rows, v[[n]]); l <- b$d == s - 1
      data.frame(s, variante = n, netto_vor_tail = mean(b$netto[!l]), betrag_vor_tail = mean(abs(b$netto[!l])), netto_in_tail = b$netto[l], brutto_in_tail = b$brutto[l]) })) }))
x[-(1:2)] <- 100 * x[-(1:2)]; aus(x, "theorie_bruch")

# 2. Satz 3: Summe bei wild gewürfelten Klassen je Jahr, Beispieldaten (Pool nicht geschlossen), gegen eine Klasse
set.seed(3); s <- 13; r <- rows[rows$d <= 50, ]
be <- function(G) { v <- be_je_schaden(klassen_be(r, G, 50, growth), claims, level) / 1e6; top <- claims$R >= quantile(claims$R[claims$R > 0], .9); c(sum(v), sum(v[top])) }
wild <- t(replicate(200, be(c(list(NULL), lapply(2:s, function(y) c(1, sort(exp(runif(sample(3:8, 1) - 1, log(3e4), log(1.5e6))))))))))
fest <- t(replicate(200, be(klassen_fest(c(1, sort(exp(runif(sample(3:8, 1) - 1, log(3e4), log(1.5e6))))), s))))
aus(data.frame(art = c("je Jahr zufällig", "fest zufällig", "eine Klasse"), summe = c(mean(wild[, 1]), mean(fest[, 1]), be(klassen_fest(1, s))[1]), sd_summe = c(sd(wild[, 1]), sd(fest[, 1]), NA),
   gross = c(mean(wild[, 2]), mean(fest[, 2]), be(klassen_fest(1, s))[2]), sd_gross = c(sd(wild[, 2]), sd(fest[, 2]), NA)), "theorie_summe")

# 3. Satz 4: Anzahl je Jahr K_d = (A_d^2 n_d / (6 c^2))^(1/3) mit c = 1, Beispieldaten
rj <- reserven_je_jahr(rows, 13, 50); A <- vapply(rj, function(r) log(quantile(r, .95) / quantile(r, .05)), 0); n <- lengths(rj)
aus(data.frame(d = c(2:12, "Tail"), n, q05 = vapply(rj, quantile, 0, .05) / 1e3, q95 = vapply(rj, quantile, 0, .95) / 1e3, spanne = exp(A), K = (A^2 * n / 6)^(1 / 3), median = vapply(rj, median, 0) / 1e3, glatt = glatter_median(rj, 13, mean(rows$d[rows$d >= 13 & rows$d <= 50 & rows$R >= 1])) / 1e3, row.names = NULL), "theorie_anzahl")

# 4. Satz 5: Preis der Freiheit. Reserven eines Jahres lognormal, Streuung 1,1. Mehrverlust D gegenüber den wahren optimalen Grenzen,
#    wenn die Grenzen aus n Zeilen geschätzt sind; dagegen der Mehrverlust von Grenzen, die um den Faktor f falsch liegen.
sig <- 1.1; gross <- exp(qnorm(ppoints(4e4), 0, sig)) * 1e5; w <- 1 / gross
verlust <- function(g) { k <- findInterval(gross, g) + 1L; a <- rowsum(cbind(w, w * gross, w * gross^2), k); sum(a[, 3] - a[, 2]^2 / a[, 1]) }
y <- do.call(rbind, lapply(c(4, 7, 11), function(K) { g0 <- nimm(optimale_grenzen(gross, K, .5, 20, 600), K); D0 <- verlust(g0)
   rbind(do.call(rbind, lapply(c(50, 100, 200, 400, 800, 1600, 3200), function(n) { set.seed(n + K)
      z <- replicate(200, { g <- nimm(optimale_grenzen(exp(rnorm(n, 0, sig)) * 1e5, K, .5, 5, 300), K); c(verlust(g) / D0 - 1, length(g)) })
      data.frame(K, art = "geschätzt", n, f = NA, mehr = 100 * mean(z[1, ]), se = 100 * sd(z[1, ]) / sqrt(200), klassen = mean(z[2, ])) })),
      do.call(rbind, lapply(c(1.1, 1.25, 1.5, 2, 3), function(f) data.frame(K, art = "verschoben", n = NA, f, mehr = 100 * mean(c(verlust(c(1, g0[-1] * f)), verlust(c(1, g0[-1] / f))) / D0 - 1), se = NA, klassen = K)))) }))
aus(y, "theorie_freiheit")
