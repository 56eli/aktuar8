# Aufruf aus dem Repo-Verzeichnis: Rscript tests/test_klassen_je_jahr.R. Mit SICR_TEST=pflicht ist ein fehlendes sicr ein Fehler.
source("R/klassen_tail.R"); source("R/klassen_je_jahr.R"); source("analyse/welt_aktuar7.R")
ok <- function(x, text) { if (!isTRUE(x)) stop("FEHLER: ", text, call. = FALSE); cat("ok:", text, "\n") }
fehlt <- function(x) inherits(try(x, silent = TRUE), "try-error")
set.seed(1); W <- welt("linear"); b <- bestand(W, 20); r <- b$rows; cl <- b$claims; s <- 13; T <- 50

# 1. gleiche Grenzen = sicr_be()
for (rc in list(1, c(1, 2e5, 4e5, 7e5, 1.4e6), as.numeric(classes_optimal(r$R, 12, .5)))) for (ss in c(3, 13, 17)) {
   x <- be_je_schaden(klassen_be(r, klassen_fest(rc, ss), T, 1.03), cl); y <- be_per_claim(sicr_be(r, rc, ss, T, 1.03), cl)
   ok(max(abs(x - y)) < 1e-9 * max(y), paste("gleiche Grenzen = sicr_be, K =", length(rc), "s =", ss)) }
w <- claim_weights(r); rc <- c(1, 2e5, 1e6)
ok(all.equal(klassen_be(r, klassen_fest(rc, s), T, 1.03, w)$V, sicr_be(r, rc, s, T, 1.03, w)$V), "ebenso mit Bootstrap-Gewichten")

# 2. leere Pools: gleiche Grenzen = sicr, sonst Mitte der bisherigen Klasse
l <- r[!(r$d %in% c(4, 7) & r$R > 7e5) & !(r$d >= s & r$R > 1.4e6), ]; rc <- c(1, 2e5, 7e5, 1.4e6)
for (art in c("mitte", "nummer")) ok(all.equal(klassen_be(l, klassen_fest(rc, s), T, 1.03, leer = art)$V, sicr_be(l, rc, s, T, 1.03)$V), paste("leere Pools bei festen Grenzen wie sicr:", art))
ok(identical(folgeklasse(c(1, 100, 10000), c(1, 500, 2000, 1e6)), c(0L, 1L, 2L, 4L)), "folgeklasse: Mitte 10 -> 1, 1000 -> 2, oberste -> oberste")
q <- data.frame(id = 1:2, d = c(2, 4), R = c(1000, 1000), Z = c(10, 7), X = c(1000, 1000))     # Jahr 3 leer, Reserve 1000 ist im Jahr 3 Klasse 2, im Jahr 4 Klasse 1
G <- list(NULL, c(1, 500), c(1, 500, 2000), c(1, 5000)); f <- klassen_be(q, G, 4)
ok(all.equal(be_je_schaden(f, data.frame(d = 1, R = 1000)), 17), "leerer Pool, Regel mitte: von Hand 10 + 0 + 7")
ok(all.equal(be_je_schaden(klassen_be(q, G, 4, leer = "nummer"), data.frame(d = 1, R = 1000)), 10), "Regel nummer: von Hand 10 + 0 + 0")

# 3. rechteckige Übergänge von Hand
# Jahr 3 hat eine Zeile mehr als aus Jahr 2 kommt: mit den Grenzen aus Jahr 2 käme 20 + (5 + 50 + 20) / 3 = 45 heraus
q <- data.frame(id = 1:5, d = c(2, 2, 3, 3, 3), R = c(100, 100, 100, 900, 900), Z = c(10, 30, 5, 50, 20), X = c(100, 900, 0, 0, 0))
ok(all.equal(be_je_schaden(klassen_be(q, list(NULL, 1, c(1, 500)), 3), data.frame(d = 1, R = 100)), 20 + (5 + (50 + 20) / 2) / 2), "K_2 = 1, K_3 = 2 von Hand: 40")

# 4. Summe hängt bei geschlossenem Pool nicht an den Klassen, auch nicht je Jahr (Satz 3 im Paper)
g <- do.call(rbind, lapply(2:s, function(y) { x <- r[r$d == 2, ][1:200, ]; x$id <- 1:200; x$d <- y; x }))
for (y in 3:s) g$R[g$d == y] <- g$X[g$d == y - 1] <- g$R[g$d == y - 1] * rep(c(.5, 1, 1.3, 0), 50); g$Z <- .1 * g$R + 5
summe <- function(G) sum(be_je_schaden(klassen_be(g, G, s), data.frame(d = 1, R = g$R[g$d == 2])))
wild <- c(list(NULL), lapply(2:s, function(y) c(1, sort(runif(sample(1:6, 1), 1e4, 1e6)))))
ok(abs(summe(wild) / summe(klassen_fest(1, s)) - 1) < 1e-9, "geschlossener Pool: Summe für beliebige Klassen je Jahr gleich")

# 5. Einteilungen: gültig, Mindestbesetzung eingehalten
for (n in c(5, 20)) for (l in c(0, .5)) { a <- optimale_grenzen(r$R, 9, l, n, 300); b0 <- attr(classes_optimal(r$R, 9, l, n), "alle")
   ok(isTRUE(all.equal(a, b0)), paste("optimale_grenzen = classes_optimal aus aktuar7, min_n =", n, "lambda =", l)) }
G <- list(skaliert = klassen_skaliert(r, 7, s, T), quantil = klassen_quantil(r, 7, s, T), volumen = klassen_volumen(r, 7, s, T),
          frei = klassen_block(r, 7, s, T, 2:s), tail = klassen_block(r, 7, s, T, c(s - 1, s), 5), glatt = klassen_glatt(r, 7, s, T))
for (g in names(G)) { pruefe_klassen(G[[g]], s); n <- klassen_be(r, G[[g]], T)$n
   if (g != "tail") ok(all(sapply(2:s, function(y) min(n[1 + seq_along(G[[g]][[y]]), y])) >= 5), paste(g, ": mindestens 5 Zeilen je Klasse und Jahr")) }
f <- as.numeric(classes_optimal(r$R[r$d <= T], 7, .5, 5))
ok(all.equal(klassen_block(r, 7, s, T, s)[[2]], f), "ein einziger Block = feste optimale Grenzen")
f <- as.numeric(classes_optimal(r$R[r$d <= T], 7, .5)); ok(all.equal(klassen_skaliert(r, 7, s, T, 0, 0), klassen_fest(f, s)), "skaliert mit theta = 0 = feste Grenzen")
ok(fehlt(klassen_be(r, list(NULL, c(1, 5, 3), 1), T)) && fehlt(klassen_be(r, list(NULL, 2, 1), T)), "ungültige Grenzen brechen ab")
a <- quote_be(r, 17, T, 1.03); ok(abs(sum(cl$R * a[pmin(cl$d, T)]) / sum(cl$v) - 1) < .25, "quote_be liegt in der Größenordnung der Wahrheit")

# 5b. Jahr ohne offene Zeilen: Einteilung des Nachbarjahrs, keine Schäden in der falschen Klasse
l <- r[!(r$d == 7 & r$R > 0), ]; j <- cl[cl$d <= 6, ]; fest <- as.numeric(classes_optimal(r$R[r$d <= T], 7, .5))
G <- list(skaliert = klassen_skaliert(l, 7, s, T), quantil = klassen_quantil(l, 7, s, T), volumen = klassen_volumen(l, 7, s, T), festmin = klassen_festmin(l, fest, s, T),
          frei = klassen_block(l, 7, s, T, 2:s), glatt = klassen_glatt(l, 7, s, T))
for (g in names(G)) { v <- be_je_schaden(klassen_be(l, G[[g]], T, 1.03), j)
   ok(identical(G[[g]][[7]], G[[g]][[6]]) && abs(sum(v) / sum(j$v) - 1) < .25, paste(g, ": Jahr 7 ohne offene Zeilen, Summe in der Größenordnung der Wahrheit")) }
# Dünne Jahre (3, 12 und 34 Zeilen) ebenso: mit einer oder zwei Klassen im Jahr 7 läge der Fehler je Schaden weit über dem der festen Grenzen
auf <- which(r$d == 7 & r$R > 0); fehler <- function(v) sqrt(mean((v - j$v)^2))
for (m in c(3, 12, 34)) { set.seed(m); l <- r[-setdiff(auf, sample(auf, m)), ]; f0 <- fehler(be_je_schaden(klassen_be(l, klassen_fest(fest, s), T, 1.03), j))
   G <- list(skaliert = klassen_skaliert(l, 7, s, T), quantil = klassen_quantil(l, 7, s, T), volumen = klassen_volumen(l, 7, s, T), festmin = klassen_festmin(l, fest, s, T),
             frei = klassen_block(l, 7, s, T, 2:s), glatt = klassen_glatt(l, 7, s, T))
   for (g in names(G)) ok(identical(G[[g]][[7]], G[[g]][[6]]) && fehler(be_je_schaden(klassen_be(l, G[[g]], T, 1.03), j)) < 1.4 * f0, paste(g, ": Jahr 7 mit", m, "offenen Zeilen, Fehler je Schaden wie bei festen Grenzen")) }
g <- list(1, 2, 3, 4)
ok(identical(duenne_jahre(g, c(34, 35, 0, 90), 5), list(2, 2, 2, 4)) && identical(duenne_jahre(g, c(39, 40, 0, 90), 20), list(2, 2, 2, 4)), "Schwelle: 35 Zeilen, mindestens 2 * min_n")
ok(identical(suppressWarnings(duenne_jahre(g, c(3, 9, 0, 2), 5)), list(2, 2, 2, 2)) && identical(duenne_jahre(g, rep(0, 4), 5), g), "nur dünne Jahre: Einteilung des vollsten Jahres")
# Knapp über 35 Zeilen gilt dasselbe, solange das Jahr weniger als halb so viele hat wie der Median der Jahre vor dem Tail; der volle Tail zählt dabei nicht
set.seed(36); l <- r[-setdiff(auf, sample(auf, 36)), ]; ok(identical(klassen_block(l, 7, s, T, 2:s)[[7]], klassen_block(l, 7, s, T, 2:s)[[6]]), "36 Zeilen, unter dem halben Median: Einteilung des Nachbarjahrs")
ok(identical(duenne_jahre(g, c(200, 99, 200, 200), 5), list(1, 1, 3, 4)) && identical(duenne_jahre(g, c(200, 100, 200, 200), 5), g) && identical(duenne_jahre(g[1:2], c(200, 5000), 5), g[1:2]), "Schwelle: halber Median")
# Blöcke: Es zählen die Zeilen des ganzen Blocks, ohne die Regel vom halben Median
ok(identical(duenne_jahre(g, c(20, 20, 20, 90), 5, c(1, 1, 1, 2)), g) && identical(duenne_jahre(g, c(400, 400, 60, 90), 5, c(1, 1, 2, 3)), g), "Schwelle bei Blöcken")
l <- r[!(r$d < s & r$R > 0) | r$id %% 8 == 0, ]; G <- klassen_block(l, 7, s, T, c(s - 1, s)); ok(all(lengths(reserven_je_jahr(l, s, T))[-(s - 1)] < 35) && !identical(G[[2]], G[[s]]), "Block aus dünnen Jahren behält eine eigene Einteilung")
# min_n kommt bei der Schwelle an: 36 Zeilen reichen bei min_n = 5, nicht bei 20 (alle Jahre etwa gleich dünn, damit der halbe Median nicht greift)
l <- do.call(rbind, lapply(2:s, function(y) { x <- r[r$d == y & r$R > 0, ]; x[seq_len(if (y == 7) 36 else 60), ] })); lj <- reserven_je_jahr(l, s, T)
for (m in c(5, 20)) { G <- list(skaliert = klassen_skaliert(l, 7, s, T, m), quantil = klassen_quantil(l, 7, s, T, m), volumen = klassen_volumen(l, 7, s, T, m), festmin = klassen_festmin(l, fest, s, T, m),
                                frei = klassen_block(l, 7, s, T, 2:s, m), glatt = klassen_glatt(l, 7, s, T, m))
   ok(all(vapply(G, function(x) identical(x[[7]], x[[6]]), NA) == (m == 20)), paste("36 Zeilen, min_n =", m, if (m == 20) ": Einteilung des Nachbarjahrs" else ": eigene Einteilung")) }
# Überall zu wenige Zeilen: Es bleibt eine Einteilung für alle Jahre, das wird gemeldet
meldet <- function(x) tryCatch({ x; FALSE }, warning = function(w) grepl("zu wenige offene Zeilen für Klassen je Jahr", conditionMessage(w)))
l <- r[r$id %% 8 == 0, ]
ok(meldet(klassen_block(l, 7, s, T, 2:s)) && meldet(klassen_quantil(l, 7, s, T)) && !meldet(klassen_block(l, 7, s, T, c(s - 1, s))) && !meldet(klassen_block(l, 7, s, T, s)) && !meldet(klassen_block(r, 7, s, T, 2:s)), "Warnung, wenn von den Klassen je Jahr nur eine Einteilung übrig bleibt")
q <- data.frame(id = 1:4, d = c(2, 2, 4, 4), R = c(100, 1e6), Z = c(1, 1e4, 1, 5e5), X = c(100, 1e6, 0, 0)); g <- c(1, 500)
warnt <- function(x) tryCatch({ x; FALSE }, warning = function(w) grepl("Jahr 3 hat keine offenen Zeilen", conditionMessage(w)))
ok(warnt(klassen_be(q, list(NULL, g, 1, g), 4)) && !warnt(klassen_be(q, list(NULL, g, g, g), 4)) && !warnt(klassen_be(q, klassen_fest(1, 4), 4)), "leeres Jahr mit einer einzigen Klasse warnt")
q <- data.frame(d = 2:4, R = 100, Z = 10, X = 90)
ok(all.equal(quote_be(q[-2, ], 4, 4)[1:3], c(.19, .1, .1)), "quote_be: Jahr ohne offene Zeilen zahlt nichts, die Reserve bleibt")
# Kleine Bestände: zwei Jahre reichen für eine Gerade, ohne Tailzeilen gelten die Grenzen des letzten Jahres mit Zeilen
ok(all(lengths(klassen_skaliert(r, 7, 3, T, 0)[-1]) == 7), "skaliert mit s = 3: 7 Klassen, wenn keine zusammengelegt werden")
G <- klassen_skaliert(r[r$d < s, ], 7, s, T); pruefe_klassen(G, s); ok(identical(G[[s]], G[[s - 1]]), "skaliert ohne Zeilen im Tail")
ok(identical(glatter_median(rep(list(c(1, 2)), 3), 4, 4), rep(1, 3)), "glatter_median ohne Jahr mit 5 Zeilen: keine Wanderung")

# 6. unverändertes sicr 1.1.1 mit überschriebenen Klassennummern
da <- requireNamespace("sicr", quietly = TRUE)
if (!da && Sys.getenv("SICR_TEST") == "pflicht") stop("sicr ist nicht installiert")
if (!da) cat("ÜBERSPRUNGEN: Abgleich mit sicr, das Paket ist nicht installiert\n")
if (da) {
   source("analyse/daten.R"); alle <- current_claims(ecd, last, first); ra <- pool_rows(ecd, years); h <- generate_history_per_claim(ecd, "Cl_payment_cal", first, last)
   rechne <- function(G, name) {
      T <- 50; s <- length(G); e <- klassen_in_sicr(ecd, G); l <- generate_claims_list(e, first, last)
      p <- generate_pools(e, attr(e, "reserve_classes"), years, s, T, -Inf, Inf, pool_of_annuities_xmpl)
      v <- sum(be_je_schaden(klassen_be(ra, G, T, growth, leer = "nummer"), alle, level))
      options(warn = 2); on.exit(options(warn = 0))                       # sicr() darf nicht warnen: Klassen von Pools und Bestand passen zusammen
      y <- vapply(1:20, function(i) sum(sicr(large_claims_list = l, first_orig_year = first, last_orig_year = last, pools = p, indices = indices_xmpl,
         history = h, progress = FALSE, summary = FALSE, n = 10, seed = i)[, , "Claim_payments"][l$Claim_id, ]), 0)
      z <- (mean(y) - v) / (sd(y) / sqrt(20)); cat(name, ": sicr", mean(y) / 1e6, "exakt", v / 1e6, "z =", z, "\n"); ok(abs(z) < 3, paste("sicr 1.1.1 =", name)) }
   fak <- seq(1.6, .5, length.out = 16)
   rechne(c(list(NULL), lapply(fak, function(f) c(1, rc_vig[-1] * f))), "5 Klassen, Grenzen je Jahr skaliert, s = 17")
   rechne(c(list(NULL), lapply(2:13, function(y) if (y < 5) c(1, 5e5) else if (y < 9) c(1, 1e5, 3e5, 6e5, 1.2e6, 2e6) else c(1, 1e5, 8e5))), "K_d = 2, 6, 3, s = 13")
}
# 7. Codebeispiel aus dem README: läuft ohne Warnung und trifft den exakten Wert
if (da) {
   z <- readLines("README.md", encoding = "UTF-8"); a <- which(z == "```r")[1]; b <- a + which(z[-seq_len(a)] == "```")[1]; stopifnot(!is.na(b))
   u <- new.env(); options(warn = 2); eval(parse(text = z[(a + 1):(b - 1)], encoding = "UTF-8"), u); options(warn = 0)
   # Die Summe hängt kaum an den Klassen (Satz 3), deshalb auch die größten 10 % der Schäden vergleichen
   x <- rowSums(u$sim[, , "Claim_payments"][u$liste$Claim_id, ]); cl <- current_claims(u$ecd, 2023, 1989); top <- cl$R >= quantile(cl$R[cl$R > 0], .9)
   a <- c(sum(u$be) / u$summe_sicr, sum(u$be[top]) / sum(x[cl$id[top]])); cat("README: exakt / sicr, Summe und größte 10 %:", a, "\n")
   ok(all(abs(a - 1) < c(.03, .10)), "Codebeispiel im README: sicr = klassen_be")
}
cat("alle Tests bestanden\n")
