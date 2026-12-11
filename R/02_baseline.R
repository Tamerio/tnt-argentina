# 02_baseline.R -- Figura motivadora, regresiones base y gráfico de coeficientes
# Correr desde la raíz del proyecto: Rscript R/02_baseline.R  (requiere haber corrido 01_datos.R)
# Predicción del modelo TNT (notas/derivacion_TNT.pdf, ec. 13):
#   ln RER_t = a + bP * (componente persistente de ln ToT) + bT * (componente transitorio) + u_t
#   bP ~ -(1-gamma)*kappa < 0,  bT ~ 0.   ITCRM: sube = depreciación real.

suppressPackageStartupMessages({library(sandwich); library(lmtest); library(ggplot2)})
dir.create("output", showWarnings = FALSE)

# ---- Datos ----
tot <- read.csv("data/tot.csv");   names(tot) <- c("fecha", "tot")
rer <- read.csv("data/itcrm.csv"); names(rer) <- c("fecha", "itcrm")
d <- merge(tot, rer, by = "fecha")
d$fecha <- as.Date(d$fecha)
d <- d[d$fecha <= as.Date("2025-10-01"), ]          # último trimestre completo del ITCRM en la API
d$ltot <- log(d$tot); d$lrer <- log(d$itcrm)

# ---- Descomposición de ln ToT en persistente + transitorio ----
hp <- function(y, lambda = 1600) {                    # filtro HP (bilateral), sin paquetes
  n <- length(y); D <- diff(diag(n), differences = 2)
  as.numeric(solve(diag(n) + lambda * crossprod(D), y))
}
d$perm_hp <- hp(d$ltot);                          d$trans_hp <- d$ltot - d$perm_hp
d$perm_ma <- as.numeric(stats::filter(d$ltot, rep(1/12, 12), sides = 1))  # media móvil hacia atrás, 12 trim.
d$trans_ma <- d$ltot - d$perm_ma

# Cepo cambiario (codificación propia, por trimestre): 2011T4-2015T4 y 2019T4-2025T1
d$cepo <- as.integer((d$fecha >= as.Date("2011-10-01") & d$fecha <= as.Date("2015-10-01")) |
                     (d$fecha >= as.Date("2019-10-01") & d$fecha <= as.Date("2025-01-01")))

# ---- Regresiones ----
hac <- function(m) NeweyWest(m, lag = 8, prewhite = FALSE, adjust = TRUE)
estimar <- function(desde, hasta, filtro, cepo = FALSE, dif = 0) {
  s <- d[d$fecha >= as.Date(desde) & d$fecha <= as.Date(hasta), ]
  s <- data.frame(lrer = s$lrer, P = s[[paste0("perm_", filtro)]], Tr = s[[paste0("trans_", filtro)]], cepo = s$cepo)
  s <- s[complete.cases(s), ]
  if (dif > 0) s <- as.data.frame(lapply(s, function(v) v - dplyr::lag(v, dif)))[-(1:dif), ]
  f <- if (cepo) lrer ~ P + Tr + cepo else lrer ~ P + Tr
  m <- lm(f, data = s); V <- hac(m); b <- coef(m)
  w <- (b["P"] - b["Tr"]) / sqrt(V["P", "P"] + V["Tr", "Tr"] - 2 * V["P", "Tr"])   # Wald bP = bT
  data.frame(muestra = paste(substr(desde, 1, 4), substr(hasta, 1, 4), sep = "-"), filtro = filtro,
             cepo = cepo, especif = ifelse(dif == 0, "niveles", paste0("dif. ", dif, " trim.")),
             bP = b["P"], seP = sqrt(V["P", "P"]), bT = b["Tr"], seT = sqrt(V["Tr", "Tr"]),
             t_bP_igual_bT = w, R2 = summary(m)$r.squared, n = nobs(m), row.names = NULL)
}

res <- rbind(
  estimar("2003-01-01", "2025-10-01", "hp"),
  estimar("2003-01-01", "2025-10-01", "ma"),
  estimar("2003-01-01", "2025-10-01", "hp", cepo = TRUE),
  estimar("2003-01-01", "2025-10-01", "ma", cepo = TRUE),
  estimar("2003-01-01", "2017-10-01", "hp"),
  estimar("1997-01-01", "2025-10-01", "hp"),
  estimar("2003-01-01", "2025-10-01", "hp", dif = 8),
  estimar("2003-01-01", "2025-10-01", "ma", dif = 8))
res_r <- res; res_r[sapply(res_r, is.numeric)] <- lapply(res_r[sapply(res_r, is.numeric)], round, 3)
write.csv(res_r, "output/tabla_regresiones.csv", row.names = FALSE)
print(res_r)

# ---- Figura 1 (motivación): términos del intercambio vs. apreciación real ----
base04 <- function(x) 100 * x / mean(x[format(d$fecha, "%Y") == "2004"])
f1 <- rbind(data.frame(fecha = d$fecha, valor = base04(d$tot), serie = "Términos del intercambio (INDEC)"),
            data.frame(fecha = d$fecha, valor = base04(1 / d$itcrm), serie = "Apreciación real: 1/ITCRM (BCRA)"))
sombra <- data.frame(ini = as.Date(c("1997-01-01", "2011-10-01", "2019-10-01")),
                     fin = as.Date(c("2001-10-01", "2015-10-01", "2025-01-01")),
                     lab = c("Convertibilidad", "Cepo", "Cepo"))
g1 <- ggplot(f1, aes(fecha, valor, colour = serie)) +
  geom_rect(data = sombra, aes(xmin = ini, xmax = fin, ymin = -Inf, ymax = Inf), inherit.aes = FALSE,
            fill = "grey85", alpha = 0.6) +
  geom_text(data = sombra, aes(x = ini + (fin - ini) / 2, y = Inf, label = lab), inherit.aes = FALSE,
            vjust = 1.5, size = 3, colour = "grey30") +
  geom_line(linewidth = 0.9) + geom_hline(yintercept = 100, linewidth = 0.3, colour = "grey50") +
  scale_colour_manual(values = c("#1f5a96", "#c8553d")) +
  labs(x = NULL, y = "Índice, promedio 2004 = 100", colour = NULL,
       caption = "Fuente: INDEC y BCRA vía datos.gob.ar. Promedios trimestrales. Subir = Argentina más cara.") +
  theme_minimal(base_size = 11) + theme(legend.position = "top")
ggsave("output/fig1_tot_rer.png", g1, width = 8, height = 4.5, dpi = 200)

# ---- Figura 2 (resultado): coeficientes persistente vs. transitorio + predicción del modelo ----
f2 <- res[res$especif == "niveles" & res$muestra == "2003-2025" & !res$cepo, ]
f2 <- rbind(data.frame(filtro = f2$filtro, comp = "Persistente", b = f2$bP, se = f2$seP),
            data.frame(filtro = f2$filtro, comp = "Transitorio", b = f2$bT, se = f2$seT))
f2$filtro <- ifelse(f2$filtro == "hp", "Filtro HP", "Media móvil 12 trim.")
pred <- data.frame(comp = c("Persistente", "Transitorio"), lo = c(-0.75, -0.05), hi = c(-0.5, 0))
g2 <- ggplot(f2, aes(comp, b, colour = filtro)) +
  geom_rect(data = pred, aes(xmin = as.numeric(factor(comp)) - 0.35, xmax = as.numeric(factor(comp)) + 0.35,
                             ymin = lo, ymax = hi), inherit.aes = FALSE, fill = "#f2c14e", alpha = 0.45) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_pointrange(aes(ymin = b - 1.96 * se, ymax = b + 1.96 * se), position = position_dodge(width = 0.4)) +
  scale_colour_manual(values = c("#1f5a96", "#c8553d")) +
  labs(x = "Componente de los términos del intercambio", y = "Efecto sobre ln ITCRM",
       colour = NULL, caption = paste("MCO en niveles, 2003T1-2025T4; IC 95% Newey-West (8 rezagos).",
                                      "\nBanda amarilla: rango ilustrativo del modelo TNT (1-γ entre 0,5 y 0,6; κ entre 1 y 1,25).")) +
  theme_minimal(base_size = 11) + theme(legend.position = "top")
ggsave("output/fig2_coeficientes.png", g2, width = 7, height = 4.5, dpi = 200)
message("Listo: output/tabla_regresiones.csv, output/fig1_tot_rer.png, output/fig2_coeficientes.png")
