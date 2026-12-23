# Künstliche Bestände mit bekannter Wahrheit, auch wenn Zahlung und Abbau von der Höhe der Reserve abhängen.
# Ein Schritt im Jahr d für eine Eingangsreserve R: mittlere Zahlung R * pay(d, R); mit close(d, R) geschlossen, sonst
#   ln R' = ln R + ln(keep / (1 - close)) - ln(norm) + Sprung,  Sprung = N(-0.5, 0.6) mit Wahrscheinlichkeit pj(d), sonst N(0, 0.05),
# norm so, dass E[R'] = R * keep. Ab Jahr 17 fällt die Zahlung linear bis 0 nach Jahr 50 (tail_f), außer in A_lang.
#
#   A7      Welt "linear" aus aktuar7: Zahlung und Abbau proportional zur Reserve
#   A       wie A7, aber Median und Streuung der Reserven je Jahr an die Beispieldaten angepasst
#   A_lang  wie A, Zahlungen laufen nach Jahr 50 weiter (bis Jahr 80, konstant ab Jahr 17)
#   B       Zahlung und Abbau hängen an der absoluten Höhe der Reserve, nicht am Jahr
#   C       sie hängen am Rang der Reserve unter den offenen Schäden desselben Jahres
#   D       wie A, aber die Verteilung der Reserven ist in jedem Jahr gleich (Kontrolle)
JMAX <- 80; R0 <- 3e5
.gh <- function(n) { i <- seq_len(n - 1); e <- eigen(diag(0, n) + rbind(cbind(0, diag(sqrt(i), n - 1)), 0) + t(rbind(cbind(0, diag(sqrt(i), n - 1)), 0)), TRUE); list(x = e$values, w = e$vectors[1, ]^2) }
.norm <- function(pj) pj * exp(-.5 + .18) + (1 - pj) * exp(.00125)
.klemme <- function(x, a, b) pmin(b, pmax(a, x))

neue_welt <- function(name, growth = 1.03) {
   d <- seq_len(JMAX + 1)
   paydj <- c(0, .11, .10, .07, .07, .06, .06, .055, .055, .041, .041, .041, rep(.036, JMAX - 11))
   f <- if (name == "A_lang") as.numeric(d <= JMAX) else tail_f(d, 17, 50)
   W <- list(name = name, growth = growth, start = c(log(4.7e5), .75), pj = rep(.12, JMAX + 1), zero = pmin(.75, .05 * d), rho = 1,
             close = function(d, R) rep(.025, length(R)), pay = function(d, R) rep(paydj[d] * f[d], length(R)))
   if (name == "A7") W$keep <- function(d, R) rep(if (d <= 12) .92 else .945, length(R))
   if (name %in% c("A", "A_lang")) {
      W$start <- c(log(4.7e5), .82); W$pj <- ifelse(d <= 5, .20, ifelse(d <= 8, .12, .03))
      kd <- ifelse(d <= 5, .92, ifelse(d <= 8, .92, ifelse(d <= 24, .905, .95)))
      W$keep <- function(d, R) rep(kd[d], length(R))
   }
   if (name %in% c("B", "C")) {
      W$start <- c(log(4.7e5), .82); W$pj[] <- .20
      h <- function(d, R) R / R0                                 # B: absolute Höhe
      if (name == "C") h <- function(d, R) exp(1.1 * qnorm(.klemme(W$rang[[d]](log(R)), .001, .999)))
      W$h <- h
      W$pay <- function(d, R) .klemme(.06 * h(d, R)^-.35, .015, .20) * f[d]
      W$close <- function(d, R) .klemme(.03 * h(d, R)^-.4, .005, .20)
      W$keep <- function(d, R) .klemme(.92 * h(d, R)^-.04, .80, 1) * (1 - W$close(d, R))
   }
   if (name == "D") { W$rho <- .963; W$start <- c(log(R0), 1) }
   if (name == "C") {                                            # Rang je Jahr vorwärts aus einem sehr großen Bestand
      alt <- .Random.seed <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv()); set.seed(4711)
      W$rang <- vector("list", JMAX + 1); R <- rlnorm(2e5, W$start[1], W$start[2]); u <- seq(.0005, .9995, length.out = 400)
      for (y in 2:(JMAX + 1)) {
         q <- quantile(log(R[R > 0]), u); W$rang[[y]] <- approxfun(q, u, rule = 2, ties = "ordered")
         environment(W$h)$W <- W; environment(W$pay)$W <- W; environment(W$close)$W <- W; environment(W$keep)$W <- W
         o <- R > 0; R[o] <- schritt(W, y, R[o]); if (sum(R > 0) < 5000) R <- sample(R[R > 0], 2e5, TRUE)
      }
      if (!is.null(alt)) assign(".Random.seed", alt, globalenv())
   }
   W$u <- wahrheit(W)
   W
}

# neue Reserve am Ende des Jahres y
schritt <- function(W, y, r) {
   k <- length(r); cl <- W$close(y, r); jump <- runif(k) < W$pj[y]; eps <- ifelse(jump, rnorm(k, -.5, .6), rnorm(k, 0, .05))
   nr <- if (W$rho < 1) exp(log(R0) + W$rho * (log(r) - log(R0)) + eps + .5 * W$pj[y]) else r * W$keep(y, r) / (1 - cl) * exp(eps) / .norm(W$pj[y])
   nr[runif(k) < cl | nr < 1] <- 0
   nr
}

# Wahrer Best Estimate je Euro Reserve am Ende des Jahres d auf einem Raster in ln R, rückwärts mit Gauß-Hermite
xg <- seq(0, log(1e11), by = .05)
wahrheit <- function(W) {
   g1 <- .gh(15); g2 <- .gh(5); R <- exp(xg); u <- matrix(0, length(xg), JMAX)
   for (d in (JMAX - 1):1) {
      y <- d + 1; cl <- W$close(y, R); nxt <- function(lx) { v <- exp(lx) * approx(xg, u[, y], lx, rule = 2)$y; v[lx < 0] <- 0; v }
      m <- if (W$rho < 1) log(R0) + W$rho * (xg - log(R0)) + .5 * W$pj[y] else xg + log(W$keep(y, R) / (1 - cl)) - log(.norm(W$pj[y]))
      E <- 0
      for (i in seq_along(g1$x)) E <- E + W$pj[y] * g1$w[i] * nxt(m - .5 + .6 * g1$x[i])
      for (i in seq_along(g2$x)) E <- E + (1 - W$pj[y]) * g2$w[i] * nxt(m + .05 * g2$x[i])
      u[, d] <- W$growth * (R * W$pay(y, R) + (1 - cl) * E) / R
   }
   u
}
wahrer_wert <- function(W, d, R) { v <- numeric(length(R)); for (y in unique(d)) { i <- d == y & R > 0; v[i] <- R[i] * approx(xg, W$u[, y], log(R[i]), rule = 2)$y }; v }

# m neue Großschäden je Jahr, 54 Anfalljahre, Pool = letzte `years` Kalenderjahre, Bestand = offene Schäden am Stichtag
neuer_bestand <- function(W, m, years = 10, cohorts = 54) {
   n <- m * cohorts; age <- rep(seq_len(cohorts), each = m); R <- rlnorm(n, W$start[1], W$start[2]); out <- vector("list", cohorts)
   for (y in 2:cohorts) {
      act <- which(age >= y); r <- R[act]; k <- length(act); z <- nr <- numeric(k); o <- r > 0
      z[o] <- r[o] * W$pay(y, r[o]) * (runif(sum(o)) >= W$zero[y]) / (1 - W$zero[y]) * rgamma(sum(o), .5, .5)
      nr[o] <- schritt(W, y, r[o])
      out[[y]] <- data.frame(id = act, cal = -(age[act] - y), d = y, R = r, Z = z, X = nr)[age[act] - y < years, ]
      R[act] <- nr
   }
   cl <- data.frame(id = seq_len(n), d = age, R = R); cl <- cl[cl$R > 0, ]; cl$v <- wahrer_wert(W, cl$d, cl$R)
   list(rows = do.call(rbind, out), claims = cl)
}

# Fehlermaße gegen den wahren Best Estimate: ges = Summe, einzel = Summe der absoluten Fehler je Schaden, gross = größte 10 %
masse <- function(v, cl) { top <- cl$R >= quantile(cl$R, .9)
   c(ges = sum(v) / sum(cl$v) - 1, einzel = sum(abs(v - cl$v)) / sum(cl$v), gross = sum(v[top]) / sum(cl$v[top]) - 1) }
