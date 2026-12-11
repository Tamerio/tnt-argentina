# 04_figuras_substack.R -- Las dos figuras del post de Substack, con rótulos para un lector no especialista
# Correr desde la raíz del proyecto: Rscript R/04_figuras_substack.R  (requiere 01_datos.R y 02_baseline.R)
# Salidas: substack/figura1_motivacion.png y figura2_resultado.png (300 dpi)

suppressPackageStartupMessages(library(ggplot2))
dir.create("substack", showWarnings = FALSE)

# ---- Figura 1: precios de exportación y lo cara que está Argentina ----
tot <- read.csv("data/tot.csv");   names(tot) <- c("fecha", "tot")
rer <- read.csv("data/itcrm.csv"); names(rer) <- c("fecha", "itcrm")
d <- merge(tot, rer, by = "fecha"); d$fecha <- as.Date(d$fecha)
d <- d[d$fecha <= as.Date("2025-10-01"), ]
base04 <- function(x) 100 * x / mean(x[format(d$fecha, "%Y") == "2004"])
f1 <- rbind(data.frame(fecha = d$fecha, valor = base04(d$tot), serie = "Precio de lo que exportamos (relativo a lo que importamos)"),
            data.frame(fecha = d$fecha, valor = base04(1 / d$itcrm), serie = "Qué tan cara está Argentina frente al resto del mundo"))
sombra <- data.frame(ini = as.Date(c("1997-01-01", "2011-10-01", "2019-10-01")),
                     fin = as.Date(c("2001-10-01", "2015-10-01", "2025-01-01")),
                     lab = c("Convertibilidad", "Cepo", "Cepo"))
g1 <- ggplot(f1, aes(fecha, valor, colour = serie)) +
  geom_rect(data = sombra, aes(xmin = ini, xmax = fin, ymin = -Inf, ymax = Inf), inherit.aes = FALSE,
            fill = "grey88", alpha = 0.7) +
  geom_text(data = sombra, aes(x = ini + (fin - ini) / 2, y = Inf, label = lab), inherit.aes = FALSE,
            vjust = 1.5, size = 3.3, colour = "grey30") +
  geom_hline(yintercept = 100, linewidth = 0.3, colour = "grey60") +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("#c8553d", "#1f5a96")) +
  guides(colour = guide_legend(ncol = 1)) +
  labs(x = NULL, y = "Índice (2004 = 100)", colour = NULL,
       caption = "Fuente: INDEC (términos del intercambio) y BCRA (inversa del tipo de cambio real multilateral).\nPromedios trimestrales. Que la línea azul suba quiere decir que Argentina se encarece.") +
  theme_minimal(base_size = 13) + theme(legend.position = "top", plot.caption = element_text(hjust = 0))
ggsave("substack/figura1_motivacion.png", g1, width = 8, height = 5, dpi = 300, bg = "white")

# ---- Figura 2: cuánto se encarece Argentina si los precios de exportación suben 10% ----
r <- read.csv("output/tabla_regresiones.csv")
r <- r[r$especif == "niveles" & r$muestra == "2003-2025" & !r$cepo, ]
f2 <- rbind(data.frame(filtro = r$filtro, comp = "Suba que dura\n(tendencia de fondo)", b = -10 * r$bP, se = 10 * r$seP),
            data.frame(filtro = r$filtro, comp = "Suba pasajera\n(salto de corto plazo)", b = -10 * r$bT, se = 10 * r$seT))
f2$comp <- factor(f2$comp, levels = unique(f2$comp))
f2$filtro <- ifelse(f2$filtro == "hp", "Medición 1", "Medición 2")
modelo <- data.frame(comp = factor(levels(f2$comp), levels = levels(f2$comp)), lo = c(5, 0), hi = c(7.5, 0.5))
g2 <- ggplot(f2, aes(comp, b, colour = filtro)) + geom_blank() +
  geom_rect(data = modelo, aes(xmin = as.numeric(comp) - 0.35, xmax = as.numeric(comp) + 0.35, ymin = lo, ymax = hi),
            inherit.aes = FALSE, fill = "#f2c14e", alpha = 0.5) +
  annotate("text", x = 1.38, y = 6.25, label = "Lo que\npredice\nla teoría", hjust = 0, size = 3.3, colour = "#8a6d00") +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_pointrange(aes(ymin = b - 1.96 * se, ymax = b + 1.96 * se), position = position_dodge(width = 0.4),
                  linewidth = 0.9, size = 0.6) +
  scale_colour_manual(values = c("#1f5a96", "#c8553d")) +
  labs(x = NULL, y = "Cuánto se encarece Argentina (%)", colour = NULL,
       caption = "Efecto estimado de una suba del 10% en los precios de exportación, 2003-2025. Las barras verticales\nmarcan el rango de incertidumbre (95%). Medición 1 y 2: dos formas de separar lo que dura de lo pasajero.") +
  theme_minimal(base_size = 13) + theme(legend.position = "top", plot.caption = element_text(hjust = 0))
ggsave("substack/figura2_resultado.png", g2, width = 8, height = 5, dpi = 300, bg = "white")
message("Listo: substack/figura1_motivacion.png y figura2_resultado.png")
