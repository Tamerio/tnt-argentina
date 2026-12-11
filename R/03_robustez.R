# 03_robustez.R -- Filtro HP unilateral, cointegración y tablas en LaTeX para el paper
# Correr desde la raíz del proyecto: Rscript R/03_robustez.R  (requiere haber corrido 01_datos.R)
# Salidas: output/tab_principal.tex, output/tab_robustez.tex, output/tab_descriptivas.tex,
#          output/cointegracion.txt

suppressPackageStartupMessages({library(sandwich); library(lmtest)})
dir.create("output", showWarnings = FALSE)

# ---- Datos (misma preparación que 02_baseline.R) ----
tot <- read.csv("data/tot.csv");   names(tot) <- c("fecha", "tot")
rer <- read.csv("data/itcrm.csv"); names(rer) <- c("fecha", "itcrm")
tot$fecha <- as.Date(tot$fecha); rer$fecha <- as.Date(rer$fecha)
tot$ltot <- log(tot$tot)

hp <- function(y, lambda = 1600) {
  n <- length(y); D <- diff(diag(n), differences = 2)
  as.numeric(solve(diag(n) + lambda * crossprod(D), y))
}

# HP unilateral: en cada trimestre t se filtra la serie disponible hasta t y se conserva el último valor.
# Usa toda la historia de términos del intercambio desde 1990 y exige al menos 20 trimestres de ventana.
tot$perm_hp1 <- NA_real_
for (t in 20:nrow(tot)) tot$perm_hp1[t] <- tail(hp(tot$ltot[1:t]), 1)

d <- merge(tot, rer, by = "fecha")
d <- d[d$fecha <= as.Date("2025-10-01"), ]
d$lrer <- log(d$itcrm)
d$perm_hp <- hp(d$ltot);                          d$trans_hp <- d$ltot - d$perm_hp
d$perm_ma <- as.numeric(stats::filter(d$ltot, rep(1/12, 12), sides = 1)); d$trans_ma <- d$ltot - d$perm_ma
d$trans_hp1 <- d$ltot - d$perm_hp1
d$cepo <- as.integer((d$fecha >= as.Date("2011-10-01") & d$fecha <= as.Date("2015-10-01")) |
                     (d$fecha >= as.Date("2019-10-01") & d$fecha <= as.Date("2025-01-01")))

# ---- Estimación ----
hac <- function(m) NeweyWest(m, lag = 8, prewhite = FALSE, adjust = TRUE)
estimar <- function(desde, hasta, filtro, cepo = FALSE, dif = 0) {
  s <- d[d$fecha >= as.Date(desde) & d$fecha <= as.Date(hasta), ]
  s <- data.frame(lrer = s$lrer, P = s[[paste0("perm_", filtro)]], Tr = s[[paste0("trans_", filtro)]], cepo = s$cepo)
  s <- s[complete.cases(s), ]
  if (dif > 0) s <- as.data.frame(lapply(s, function(v) v - c(rep(NA, dif), head(v, -dif))))[-(1:dif), ]
  f <- if (cepo) lrer ~ P + Tr + cepo else lrer ~ P + Tr
  m <- lm(f, data = s); V <- hac(m); b <- coef(m)
  w <- (b["P"] - b["Tr"]) / sqrt(V["P", "P"] + V["Tr", "Tr"] - 2 * V["P", "Tr"])
  list(bP = b["P"], seP = sqrt(V["P", "P"]), bT = b["Tr"], seT = sqrt(V["Tr", "Tr"]),
       d = if (cepo) b["cepo"] else NA, seD = if (cepo) sqrt(V["cepo", "cepo"]) else NA,
       w = w, R2 = summary(m)$r.squared, n = nobs(m))
}

# ---- Formato LaTeX ----
num <- function(x, k = 2) ifelse(is.na(x), "", paste0("$", sub(".", "{,}", formatC(x, format = "f", digits = k), fixed = TRUE), "$"))
estrellas <- function(b, se) { t <- abs(b / se); ifelse(is.na(t), "", ifelse(t > 2.576, "^{***}", ifelse(t > 1.960, "^{**}", ifelse(t > 1.645, "^{*}", "")))) }
coefcel <- function(b, se) mapply(function(x, e) if (is.na(x)) "" else sub("\\$$", paste0(estrellas(x, e), "$"), num(x)), b, se)
secel <- function(se) ifelse(is.na(se), "", paste0("(", num(se), ")"))
fila <- function(nombre, celdas) paste0(nombre, " & ", paste(celdas, collapse = " & "), " \\\\")

tabla <- function(res, cabecera, archivo) {
  g <- function(k) sapply(res, function(r) r[[k]])
  lineas <- c(
    paste0("\\begin{tabular}{l", strrep("c", length(res)), "}"), "\\toprule",
    fila("", paste0("(", seq_along(res), ")")),
    fila("", cabecera), "\\midrule",
    fila("Componente persistente, $\\hat\\beta_P$", coefcel(g("bP"), g("seP"))),
    fila("", secel(g("seP"))),
    fila("Componente transitorio, $\\hat\\beta_T$", coefcel(g("bT"), g("seT"))),
    fila("", secel(g("seT"))),
    fila("Cepo, $\\hat\\delta$", coefcel(g("d"), g("seD"))),
    fila("", secel(g("seD"))), "\\midrule",
    fila("Estadístico $t$ de $\\beta_P=\\beta_T$", num(g("w"), 1)),
    fila("$R^2$", num(g("R2"))),
    fila("Observaciones", g("n")), "\\bottomrule", "\\end{tabular}")
  writeLines(lineas, archivo, useBytes = TRUE)
}

principal <- list(estimar("2003-01-01", "2025-10-01", "hp"),
                  estimar("2003-01-01", "2025-10-01", "ma"),
                  estimar("2003-01-01", "2025-10-01", "hp1"),
                  estimar("2003-01-01", "2025-10-01", "hp", cepo = TRUE))
tabla(principal, c("HP", "Media móvil", "HP unilateral", "HP"), "output/tab_principal.tex")

robustez <- list(estimar("2003-01-01", "2025-10-01", "ma", cepo = TRUE),
                 estimar("2003-01-01", "2025-10-01", "hp1", cepo = TRUE),
                 estimar("2003-01-01", "2017-10-01", "hp"),
                 estimar("1997-01-01", "2025-10-01", "hp"),
                 estimar("2003-01-01", "2025-10-01", "hp", dif = 8),
                 estimar("2003-01-01", "2025-10-01", "ma", dif = 8))
tabla(robustez, c("MM, cepo", "HP unil., cepo", "2003--2017", "1997--2025", "Dif. 8, HP", "Dif. 8, MM"),
      "output/tab_robustez.tex")

# ---- Raíz unitaria y cointegración (Engle y Granger, 1987) ----
# ADF con constante; rezagos elegidos por BIC entre 0 y 8.
adf <- function(y, pmax = 8) {
  dy <- diff(y); n <- length(dy)
  ajuste <- function(p) {
    X <- y[(pmax + 1):n]
    for (j in seq_len(p)) X <- cbind(X, dy[(pmax + 1 - j):(n - j)])
    lm(dy[(pmax + 1):n] ~ X)
  }
  bic <- sapply(0:pmax, function(p) BIC(ajuste(p)))
  p <- which.min(bic) - 1; m <- ajuste(p)
  c(t = unname(coef(summary(m))[2, "t value"]), rezagos = p)
}
# Valores críticos de MacKinnon (2010), regresión de cointegración con dos variables y constante.
mackinnon <- function(n) c(`1%` = -3.89644 - 10.9519 / n - 22.527 / n^2,
                           `5%` = -3.33613 - 6.1101 / n - 6.823 / n^2,
                           `10%` = -3.04445 - 4.2412 / n - 2.720 / n^2)
s <- d[d$fecha >= as.Date("2003-01-01"), ]
eg_res <- residuals(lm(lrer ~ ltot, data = s))
eg_res_p <- residuals(lm(lrer ~ perm_hp, data = s))
salida <- c(
  "Muestra 2003T1-2025T4. ADF con constante, rezagos por BIC (máx. 8).",
  sprintf("ADF ln ITCRM:            t = %6.2f (rezagos %d)", adf(s$lrer)[1], adf(s$lrer)[2]),
  sprintf("ADF ln ToT:              t = %6.2f (rezagos %d)", adf(s$ltot)[1], adf(s$ltot)[2]),
  sprintf("EG residuo lrer ~ ltot:  t = %6.2f (rezagos %d)", adf(eg_res)[1], adf(eg_res)[2]),
  sprintf("EG residuo lrer ~ perm:  t = %6.2f (rezagos %d)", adf(eg_res_p)[1], adf(eg_res_p)[2]),
  paste("Valores críticos MacKinnon (2010), n =", nrow(s), ":",
        paste(names(mackinnon(nrow(s))), round(mackinnon(nrow(s)), 2), collapse = "  ")),
  "Valores críticos ADF sin tendencia (aprox.): 5% -2.89, 10% -2.58.")
writeLines(salida, "output/cointegracion.txt", useBytes = TRUE); cat(salida, sep = "\n")

# ---- Estadísticas descriptivas ----
desc <- function(x) c(mean(x), sd(x), min(x), max(x))
vars <- list("$\\ln ITCRM_t$" = s$lrer, "$\\ln tot_t$" = s$ltot,
             "$\\tau_t$ (HP)" = s$perm_hp, "$x_t$ (HP)" = s$trans_hp,
             "$\\tau_t$ (media móvil)" = s$perm_ma, "$x_t$ (media móvil)" = s$trans_ma,
             "$\\tau_t$ (HP unilateral)" = s$perm_hp1, "$x_t$ (HP unilateral)" = s$trans_hp1)
lin <- c("\\begin{tabular}{lcccc}", "\\toprule", "Variable & Media & Desvío & Mínimo & Máximo \\\\", "\\midrule",
         sapply(names(vars), function(k) fila(k, num(desc(vars[[k]]), 3))), "\\bottomrule", "\\end{tabular}")
writeLines(lin, "output/tab_descriptivas.tex", useBytes = TRUE)
cat(sprintf("Correlación tau HP vs HP unilateral: %.3f\n", cor(s$perm_hp, s$perm_hp1)))
cat(sprintf("Desvío x_t HP: %.3f; HP unilateral: %.3f; MA: %.3f\n", sd(s$trans_hp), sd(s$trans_hp1), sd(s$trans_ma)))
print(do.call(rbind, lapply(c(principal, robustez), function(r) round(unlist(r), 3))))
