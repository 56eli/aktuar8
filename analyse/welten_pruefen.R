# Lage und Streuung der Reserven je Jahr in den Welten und den Beispieldaten; Wahrheit gegen unabhängige Simulation.
source("analyse/daten.R"); source("analyse/welten.R")
stufen <- c(2, 4, 6, 9, 13, 17, 25, 51); nam <- c("2-3", "4-5", "6-8", "9-12", "13-16", "17-24", "25+")
lage <- function(r, welt) { r <- r[r$R >= 1 & r$d <= 50, ]; g <- cut(r$d, stufen, nam, right = FALSE)
   data.frame(welt, jahre = nam, zeilen = as.numeric(table(g)), median = tapply(r$R, g, median) / 1e3, q95 = tapply(r$R, g, quantile, .95) / 1e3, sd_ln = tapply(log(r$R), g, sd),
              quote = tapply(r$Z, g, sum) / tapply(r$R, g, sum), row.names = NULL) }
namen <- c("A7", "A", "A_lang", "B", "C", "D"); Ws <- lapply(setNames(namen, namen), neue_welt)
rc7 <- c(1, 20001, 80001, 200001, 370001, 700001, 1440001)
g <- cut(rows$d[rows$R >= 1], stufen, nam, right = FALSE); k <- findInterval(rows$R[rows$R >= 1], rc7)
x <- lage(rows, "Beispieldaten"); x$unterste7 <- as.numeric(tapply(k == 1, g, sum)); x$oberste7 <- as.numeric(tapply(k == 7, g, sum))
set.seed(1); y <- do.call(rbind, lapply(namen, function(n) { z <- lage(neuer_bestand(Ws[[n]], 1000)$rows, n); z$zeilen <- z$zeilen / 50; z }))
y$unterste7 <- y$oberste7 <- NA
write.csv(rbind(x, y), "analyse/ergebnisse/welten_lage.csv", row.names = FALSE); print(rbind(x, y), digits = 3)
# Vorwärtssimulation einzelner Schäden, unabhängig von der Rekursion (nur schritt() und pay() gemeinsam)
p <- do.call(rbind, lapply(namen, function(n) do.call(rbind, lapply(list(c(1, 5e5), c(1, 3e6), c(5, 5e4), c(12, 1.5e6), c(20, 1e5)), function(a) {
   W <- Ws[[n]]; N <- 1e5; r <- rep(a[2], N); s <- numeric(N)
   for (y in (a[1] + 1):JMAX) { o <- r > 0; if (!any(o)) break; s[o] <- s[o] + W$growth^(y - a[1]) * r[o] * W$pay(y, r[o]); r[o] <- schritt(W, y, r[o]) }
   v <- wahrer_wert(W, a[1], a[2]); data.frame(welt = n, d = a[1], R = a[2], wahr = v, sim = mean(s), z = (mean(s) - v) / (sd(s) / sqrt(N))) }))))
write.csv(p, "analyse/ergebnisse/welten_wahrheit.csv", row.names = FALSE); print(p, digits = 4)
stopifnot(max(abs(p$z)) < 4)
