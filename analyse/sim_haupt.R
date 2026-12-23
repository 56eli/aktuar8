# Hauptsimulation nach analyse/plan.md. Aufruf: Rscript analyse/sim_haupt.R <welt> <m> <s>. Schreibt eine Datei je Einstellung,
# eine vorhandene wird übersprungen (für eine neue Rechnung vorher löschen, siehe README). Umgebungsvariable KERNE = Zahl der Prozesse.
source("analyse/varianten.R"); arg <- commandArgs(TRUE); welt <- arg[1]; m <- as.numeric(arg[2]); s <- as.numeric(arg[3])
ordner <- "analyse/ergebnisse/teile"; dir.create(ordner, FALSE); ziel <- function(x) sprintf("%s/%s_%s_%g_%g.csv", ordner, x, welt, m, s)
if (file.exists(ziel("eval"))) { cat("übersprungen, vorhanden:", ziel("eval"), "\n"); quit() }
W <- neue_welt(welt); O <- orakel_grenzen(W, s); Kw <- setdiff(Ks, if (m == 10) 25)
lauf <- function(seeds, f) { x <- mclapply(seeds, f, mc.cores = KERNE, mc.preschedule = FALSE); stopifnot(!vapply(x, inherits, NA, "try-error")); do.call(rbind, x) }
# 1. K wählen
x <- lauf(1:30, function(i) ein_bestand(W, m, s, i, O, Kw))
k <- aggregate(cbind(ges, einzel, gross, pools) ~ welt + m + s + variante + K, x, mean)
rund <- function(x) { i <- vapply(x, is.double, NA); x[i] <- lapply(x[i], signif, 6); x }
schreib(rund(k), ziel("wahl"))
K1 <- vapply(split(k, k$variante), function(z) z$K[which.min(z$einzel)], 0)
# 2. Auswertung auf neuen Seeds: bestes K und K = 7
y <- lauf(1000 + seq_len(if (m == 80) 60 else 200), function(i) { z <- ein_bestand(W, m, s, i, O, sort(unique(c(7, K1[!names(K1) %in% c("fest5", "fest7", "quote")])))) 
   rbind(cbind(art = "bestes K", z[z$K == K1[z$variante], ]), cbind(art = "K = 7", z[z$K == 7, ])) })
teil <- function(z) { f <- z[z$variante == "festK", ]; do.call(rbind, lapply(split(z, z$variante), function(v) {
   stopifnot(identical(v$seed, f$seed)); d <- 100 * (v$einzel - f$einzel); dg <- 100 * (abs(v$gross) - abs(f$gross)); n <- nrow(v)
   data.frame(v[1, c("welt", "m", "s", "art", "variante", "K")], n, pools = mean(v$pools), einzel = 100 * mean(v$einzel), diff = mean(d), se = sd(d) / sqrt(n),
      ges_bias = 100 * mean(v$ges), ges_rmse = 100 * rmse(v$ges), gross_bias = 100 * mean(v$gross), gross_rmse = 100 * rmse(v$gross),
      ges_diff = 100 * mean(abs(v$ges) - abs(f$ges)), ges_se = 100 * sd(abs(v$ges) - abs(f$ges)) / sqrt(n), gross_diff = mean(dg), gross_se = sd(dg) / sqrt(n)) })) }
schreib(rund(do.call(rbind, lapply(split(y, y$art), teil))), ziel("eval"))
