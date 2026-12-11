# =============================================================================
# GUIA DE APRENDIZAJE No. 2 - Actividad 2: Analisis Exploratorio de Datos (EDA)
# Conjunto de datos: ChickWeight (R base) | Crecimiento de pollitos por dieta
# SENA - Procesamiento de Datos para Modelos de Inteligencia Artificial
# Ficha: 3533558 | Centro de Materiales y Ensayos
# Integrantes: Juan Carlos Guerrero Aranzazu, Mario Alejandro Gonzalez Acosta,
#              Andres David Torres
# -----------------------------------------------------------------------------
# INSTRUCCIONES DE EJECUCION
#   1. Abrir en RStudio con codificacion UTF-8 (File > Reopen with Encoding).
#   2. Ejecutar completo con Source (Ctrl+Shift+S) o linea por linea.
#   3. Las graficas se muestran en RStudio y se guardan en "figuras_chickweight".
#      Solo utiliza R base (sin paquetes externos).
# =============================================================================

# ---- Configuracion general ---------------------------------------------------
options(digits = 5, width = 100)
set.seed(2026)
dir_fig <- "figuras_chickweight"
if (!dir.exists(dir_fig)) dir.create(dir_fig)

grafico <- function(nombre, codigo, w = 1000, h = 700) {
  expr <- substitute(codigo)
  png(file.path(dir_fig, paste0(nombre, ".png")), width = w, height = h, res = 120)
  eval(expr, parent.frame())
  dev.off()
  eval(expr, parent.frame())
}

titulo <- function(txt) cat("\n", strrep("=", 78), "\n", txt, "\n", strrep("=", 78), "\n", sep = "")

# ---- Preparacion de datos y construccion de los 4 objetos requeridos --------
data(ChickWeight)
pollitos <- ChickWeight
pollitos$Chick <- factor(as.character(pollitos$Chick), levels = as.character(1:50))
pollitos$Diet  <- factor(pollitos$Diet)

col_dietas <- c("1" = "#1b9e77", "2" = "#d95f02", "3" = "#7570b3", "4" = "#e7298a")
dias_exp   <- sort(unique(pollitos$Time))

# =============================================================================
# FASE 1. CONOCER LOS DATOS
# =============================================================================
titulo("FASE 1. CONOCER LOS DATOS")

cat("\n-- Primeras filas --\n");  print(head(pollitos))
cat("\n-- Ultimas filas --\n");   print(tail(pollitos))
cat("\n-- Dimensiones (filas, columnas) --\n"); print(dim(pollitos))
cat("\n-- Estructura --\n");      str(pollitos)
cat("\n-- Resumen general --\n"); print(summary(pollitos))

cat("\n-- Tipo de cada variable --\n")
print(sapply(pollitos, class))

# Pollitos por dieta al inicio (dia 0)
inicio_dieta <- table(pollitos$Diet[pollitos$Time == 0])
cat("\n-- Cantidad de pollitos por dieta al inicio (Time == 0) --\n")
print(inicio_dieta)

# INTERPRETACION (Fase 1a):
# - Cada fila representa el peso corporal (weight, en gramos) medido a un pollito
#   (Chick, 50 individuos en total) en un dia especifico del experimento (Time:
#   dias 0, 2, 4, 6, 8, 10, 12, 14, 16, 18, 20 y 21) bajo una de cuatro dietas.
# - Al dia 0 hay 50 pollitos en total: 20 en la Dieta 1 (control) y 10 en cada una
#   de las Dietas 2, 3 y 4.
# - weight y Time son variables numericas; Chick y Diet son factores categoricos.

# PREGUNTA GUIA Y JUSTIFICACION (Fase 1b):
# Pregunta: ¿Que dieta genera mayor crecimiento corporal al finalizar las tres
# semanas (dia 21) y que tan homogeneos son los resultados dentro de cada grupo?
# Justificacion: Evaluar tanto el peso promedio final como la dispersion interna
# permite identificar formulaciones nutricionales eficaces sin comprometer la
# uniformidad ni la supervivencia del lote.

# =============================================================================
# FASE 2. CALIDAD Y LIMPIEZA (REGISTROS INCOMPLETOS O DESERCION)
# =============================================================================
titulo("FASE 2. CALIDAD Y LIMPIEZA")

cat("\n-- Valores faltantes (NA) por columna --\n")
print(colSums(is.na(pollitos)))
cat("Filas duplicadas:", sum(duplicated(pollitos)), "\n")

# Conteo de mediciones por pollito
mediciones_chick <- table(pollitos$Chick)
completos_ids    <- names(mediciones_chick[mediciones_chick == 12])
incompletos_ids  <- names(mediciones_chick[mediciones_chick < 12])

cat("\nTotal pollitos:", length(mediciones_chick),
    "| Completos (12 mediciones):", length(completos_ids),
    "| Incompletos:", length(incompletos_ids), "\n")
cat("IDs de pollitos incompletos:", paste(incompletos_ids, collapse = ", "), "\n")

# Creacion de pl, d21 y por_pollito
pl  <- pollitos[pollitos$Chick %in% completos_ids, ]
d21 <- pollitos[pollitos$Time == 21, ]

cat("¿Los pollitos en d21 son exactamente los mismos de pl?:",
    identical(sort(as.character(unique(d21$Chick))), sort(completos_ids)), "\n")

# Porcentajes excluidos
pct_filas    <- round(100 * (1 - nrow(pl) / nrow(pollitos)), 2)
pct_pollitos <- round(100 * (length(incompletos_ids) / length(mediciones_chick)), 2)
cat("Porcentaje excluido al crear pl:", pct_filas, "% de filas (38 de 578) y",
    pct_pollitos, "% de pollitos (5 de 50).\n")

# Dietas de los pollitos excluidos
info_incomp <- unique(pollitos[pollitos$Chick %in% incompletos_ids, c("Chick", "Diet")])
cat("\n-- Pollitos incompletos y su dieta --\n")
print(info_incomp, row.names = FALSE)
cat("\n-- Cantidad de excluidos por dieta --\n")
print(table(info_incomp$Diet))

# Construccion de por_pollito (1 fila por pollito completo)
p0  <- pl[pl$Time == 0,  c("Chick", "Diet", "weight")]; names(p0)[3]  <- "peso_d0"
p10 <- pl[pl$Time == 10, c("Chick", "weight")];         names(p10)[2] <- "peso_d10"
p21 <- pl[pl$Time == 21, c("Chick", "weight")];         names(p21)[2] <- "peso_d21"
por_pollito <- merge(merge(p0, p10, by = "Chick"), p21, by = "Chick")
por_pollito$ganancia_total <- por_pollito$peso_d21 - por_pollito$peso_d0
por_pollito <- por_pollito[order(as.numeric(as.character(por_pollito$Chick))), ]

# INTERPRETACION (Fase 2):
# No existen NA ni filas duplicadas, pero 5 pollitos (10.00% de los individuos;
# 6.57% de las filas) no completaron las 12 mediciones: 4 de la Dieta 1 (IDs 8, 15,
# 16, 18; 20% de ese grupo) y 1 de la Dieta 4 (ID 44; 10% de ese grupo), frente a
# 0 bajas en las Dietas 2 y 3. Este patron sugiere desercion no aleatoria.

# =============================================================================
# FASE 3. RESUMEN ESTADISTICO NUMERICO
# =============================================================================
titulo("FASE 3. RESUMEN ESTADISTICO")

resumen_num <- function(x) {
  c(n = length(x), media = mean(x), mediana = median(x), desv_est = sd(x),
    CV_pct = sd(x) / mean(x) * 100, minimo = min(x),
    Q1 = unname(quantile(x, 0.25)), Q3 = unname(quantile(x, 0.75)),
    maximo = max(x), IQR = IQR(x))
}

# (a) Resumen de weight en pl y valores distintos de Time
cat("\n-- Resumen estadistico de weight (pl: pollitos completos) --\n")
print(round(t(as.matrix(resumen_num(pl$weight))), 2))
cat("Valores distintos de Time:", paste(dias_exp, collapse = ", "), "\n")
cat("Nota sobre Time: su media o CV carecen de significado estadistico porque Time\n",
    "es el calendario fijo de medicion definido por el diseno experimental.\n", sep = "")

# (b) Resumen de weight al dia 21 (d21) por dieta
cat("\n-- Resumen estadistico al dia 21 (d21) por dieta --\n")
tab3b <- do.call(rbind, lapply(split(d21$weight, d21$Diet), function(x) {
  c(n = length(x), media = mean(x), mediana = median(x),
    desv_est = sd(x), CV_pct = sd(x) / mean(x) * 100)
}))
print(round(tab3b, 2))

media_d1 <- tab3b["1", "media"]
comp_d1  <- data.frame(
  Dieta = rownames(tab3b)[-1],
  dif_gramos = round(tab3b[-1, "media"] - media_d1, 2),
  dif_pct    = round((tab3b[-1, "media"] - media_d1) / media_d1 * 100, 2)
)
cat("\n-- Comparacion frente a Dieta 1 (control = 177.75 g) --\n")
print(comp_d1, row.names = FALSE)

# INTERPRETACION (Fase 3b):
# Todas las dietas suplementadas superan el control (Dieta 1 = 177.75 g).
# La Dieta 3 lidera en peso final (270.30 g; +92.55 g o +52.07%), seguida de la
# Dieta 4 (238.56 g; +34.21%) y la Dieta 2 (214.70 g; +20.79%). En uniformidad
# relativa destaca la Dieta 4 (menor CV = 18.17%), frente a la Dieta 2 (CV = 36.39%).

# =============================================================================
# FASE 4. ANALISIS UNIVARIADO
# =============================================================================
titulo("FASE 4. ANALISIS UNIVARIADO")

# (a) Histograma global de weight en pl
grafico("f4a_hist_weight_pl", {
  hist(pl$weight, freq = FALSE, breaks = 18, col = "lightblue", border = "white",
       main = "Distribucion global de weight (pollitos completos - pl)",
       xlab = "Peso (g)", ylab = "Densidad")
  lines(density(pl$weight), lwd = 2, col = "darkblue")
  abline(v = mean(pl$weight),   col = "red",       lwd = 2, lty = 1)
  abline(v = median(pl$weight), col = "darkgreen", lwd = 2, lty = 2)
  legend("topright", bty = "n", lwd = 2, lty = c(1, 2, 1),
         col = c("red", "darkgreen", "darkblue"),
         legend = c(paste("Media =", round(mean(pl$weight), 1), "g"),
                    paste("Mediana =", round(median(pl$weight), 1), "g"), "Densidad"))
})
asim_pl <- sum((pl$weight - mean(pl$weight))^3) / nrow(pl) /
           (sum((pl$weight - mean(pl$weight))^2) / nrow(pl))^1.5
cat("\nAsimetria global weight (pl):", round(asim_pl, 2),
    "-> Asimetria positiva causada por mezclar todas las edades (dias 0 a 21).\n")

# (b) Histogramas al dia 21 por dieta + barras agrupadas inicio vs completos
br21   <- seq(50, 400, by = 50)
ymax21 <- max(sapply(split(d21$weight, d21$Diet),
                     function(x) max(hist(x, breaks = br21, plot = FALSE)$counts)))
grafico("f4b1_hist_d21_por_dieta", {
  par(mfrow = c(2, 2))
  for (d in levels(d21$Diet)) {
    x <- d21$weight[d21$Diet == d]
    hist(x, breaks = br21, xlim = c(50, 400), ylim = c(0, ymax21),
         col = col_dietas[d], border = "white",
         main = paste("Peso dia 21 - Dieta", d), xlab = "Peso (g)", ylab = "Frecuencia")
    abline(v = median(x), lty = 2, lwd = 2)
  }
  par(mfrow = c(1, 1))
})

fin_dieta <- table(d21$Diet)
mat_bar   <- rbind(Inicio = inicio_dieta, Completos = fin_dieta)
grafico("f4b2_barras_inicio_vs_completos", {
  mp <- barplot(mat_bar, beside = TRUE, col = c("gray70", "steelblue"),
                ylim = c(0, max(mat_bar) + 4),
                main = "Pollitos al inicio vs completos por dieta",
                xlab = "Dieta", ylab = "Cantidad de pollitos")
  text(mp, mat_bar, labels = mat_bar, pos = 3)
  legend("topright", legend = c("Inicio (dia 0)", "Completos (dia 21)"),
         fill = c("gray70", "steelblue"), bty = "n")
})

# (c) Grafico Q-Q en d21, CV por dia (0, 10, 21) y boxplots por dia en pl
grafico("f4c1_qqplot_d21", {
  qqnorm(d21$weight, pch = 19, col = col_dietas[as.character(d21$Diet)],
         main = "Grafico Q-Q de weight al dia 21 (d21)",
         xlab = "Cuantiles teoricos", ylab = "Cuantiles muestrales (g)")
  qqline(d21$weight, lwd = 2, col = "black")
  legend("topleft", legend = paste("Dieta", 1:4), col = col_dietas, pch = 19, bty = "n")
})

cv_dias <- sapply(c(0, 10, 21), function(t) {
  x <- pl$weight[pl$Time == t]
  c(dia = t, media = round(mean(x), 2), desv_est = round(sd(x), 2),
    CV_pct = round(sd(x) / mean(x) * 100, 2))
})
cat("\n-- Evolucion de dispersion (dias 0, 10 y 21 en pl) --\n")
print(t(cv_dias))

grafico("f4c2_boxplot_weight_por_dia", {
  boxplot(weight ~ Time, data = pl, col = "lightblue",
          main = "Evolucion de weight por dia (pl)", xlab = "Dia (Time)", ylab = "Peso (g)")
})

# INTERPRETACION (Fase 4):
# - La distribucion global de pl (media = 124.95 g > mediana = 106.50 g) muestra
#   asimetria positiva al combinar todas las edades.
# - Al dia 21 la Dieta 3 se desplaza hacia los rangos superiores (250-373 g).
# - Los boxplots por dia revelan un marcado efecto abanico en la dispersion:
#   CV pasa de 2.77% (dia 0) a 20.43% (dia 10) y 32.70% (dia 21).

# =============================================================================
# FASE 5. VALORES ATIPICOS (REGLA DE TUKEY: 1.5 x IQR)
# =============================================================================
titulo("FASE 5. VALORES ATIPICOS")

atipicos_tukey <- function(x) {
  x <- x[!is.na(x)]
  q <- quantile(x, c(0.25, 0.75)); iqr <- q[2] - q[1]
  x[x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr]
}

cat("\nAtipicos globales en d21:", length(atipicos_tukey(d21$weight)), "\n")
cat("Atipicos por dieta en d21:\n")
print(tapply(d21$weight, d21$Diet, function(x) length(atipicos_tukey(x))))

grafico("f5b_boxplot_d21_por_dieta", {
  boxplot(weight ~ Diet, data = d21, col = col_dietas, outpch = 19, outcol = "red",
          main = "Peso al dia 21 por dieta (d21)", xlab = "Dieta", ylab = "Peso (g)")
})

# INTERPRETACION (Fase 5):
# Bajo la regla de Tukey (1.5 x IQR) se detectaron 0 valores atipicos tanto a
# nivel global como por dieta. Aunque existen ejemplares rezagados (pollito 24
# en Dieta 2 con 74 g) o de alto crecimiento (373 g en Dieta 3), el tamano
# muestral reducido por dieta (n = 9 a 16) ensancha el IQR y absorbe los extremos,
# que corresponden a variabilidad biologica real y se conservan integramente.

# =============================================================================
# FASE 6. ANALISIS BIVARIADO
# =============================================================================
titulo("FASE 6. ANALISIS BIVARIADO")

# (a) Dispersion Time vs weight en pl
r_tw <- cor(pl$Time, pl$weight)
grafico("f6a_dispersion_time_weight", {
  plot(pl$Time, pl$weight, col = col_dietas[as.character(pl$Diet)], pch = 19,
       main = paste("Time vs weight en pl (r =", round(r_tw, 4), ")"),
       xlab = "Dia (Time)", ylab = "Peso (g)")
  abline(lm(weight ~ Time, data = pl), lwd = 2)
  legend("topleft", legend = paste("Dieta", 1:4), col = col_dietas, pch = 19, bty = "n")
})
cat("\nCorrelacion lineal Time vs weight (pl): r =", round(r_tw, 4), "\n")

# (b) Matriz de dispersion y mapa de calor en por_pollito
vars_pp <- c("peso_d0", "peso_d10", "peso_d21", "ganancia_total")
grafico("f6b1_matriz_dispersion_pollito", {
  pairs(por_pollito[, vars_pp], pch = 19, col = adjustcolor("steelblue", 0.7),
        main = "Matriz de dispersion: pesos y ganancia total (por_pollito)")
}, w = 1000, h = 900)

R_pp <- cor(por_pollito[, vars_pp])
cat("\n-- Matriz de correlaciones (por_pollito) --\n")
print(round(R_pp, 4))

mapa_calor <- function(m, titulo_g) {
  n <- ncol(m)
  paleta <- colorRampPalette(c("firebrick", "white", "steelblue"))(100)
  par(mar = c(5, 7, 4, 2))
  image(1:n, 1:n, t(m[n:1, ]), col = paleta, zlim = c(-1, 1),
        axes = FALSE, xlab = "", ylab = "", main = titulo_g)
  axis(1, at = 1:n, labels = colnames(m))
  axis(2, at = 1:n, labels = rev(rownames(m)), las = 1)
  for (i in 1:n) for (j in 1:n) text(j, n - i + 1, labels = sprintf("%.2f", m[i, j]))
  box()
}
grafico("f6b2_mapa_calor_pollito",
        mapa_calor(R_pp, "Mapa de calor de correlaciones (por_pollito)"), w = 900, h = 750)

# INTERPRETACION (Fase 6):
# - Time y weight exhiben una correlacion positiva muy fuerte (r = 0.8388), con
#   interpretacion descriptiva por las 12 medidas repetidas por pollito.
# - En por_pollito (n = 45), peso_d21 y ganancia_total presentan correlacion
#   perfecta (r = 1.000); peso_d0 no predice el peso final (r = -0.302); y
#   peso_d10 ya perfila el desempeno al dia 21 (r = 0.693).

# =============================================================================
# FASE 7. ANALISIS MULTIVARIADO
# =============================================================================
titulo("FASE 7. ANALISIS MULTIVARIADO")

# (a) Curvas de crecimiento promedio por dieta y tabla de medias por dia y dieta
medias_dd <- tapply(pl$weight, list(pl$Time, pl$Diet), mean)
cat("\n-- Tabla de pesos promedio por dia y dieta (pl) --\n")
print(round(medias_dd, 2))

grafico("f7a_curvas_crecimiento_dieta", {
  matplot(dias_exp, medias_dd, type = "b", pch = 19, lty = 1, lwd = 2, col = col_dietas,
          xaxt = "n", main = "Curvas de crecimiento promedio por dieta (pl)",
          xlab = "Dia (Time)", ylab = "Peso promedio (g)")
  axis(1, at = dias_exp)
  legend("topleft", legend = paste("Dieta", 1:4), col = col_dietas, pch = 19, lty = 1, lwd = 2, bty = "n")
})

# Criterio numerico de separacion: primer dia en que una dieta supera en >15% a Dieta 1
dif_rel_d1 <- sweep(medias_dd[, -1], 1, medias_dd[, "1"], function(x, y) (x - y) / y * 100)
cat("\n-- Diferencia porcentual respecto a Dieta 1 por dia --\n")
print(round(dif_rel_d1, 2))

# (b) PCA sobre dias 0, 8, 14 y 21 (sin ganancia_total para evitar colinealidad exacta)
p8  <- pl[pl$Time == 8,  c("Chick", "weight")]; names(p8)[2]  <- "peso_d8"
p14 <- pl[pl$Time == 14, c("Chick", "weight")]; names(p14)[2] <- "peso_d14"
pca_df <- merge(merge(p0, p8, by = "Chick"), merge(p14, p21, by = "Chick"), by = "Chick")
pca_df <- pca_df[order(as.numeric(as.character(pca_df$Chick))), ]

pca_cw  <- prcomp(pca_df[, c("peso_d0", "peso_d8", "peso_d14", "peso_d21")], scale. = TRUE)
var_cw  <- pca_cw$sdev^2 / sum(pca_cw$sdev^2)
cat("\n-- Varianza explicada PCA (dias 0, 8, 14 y 21) --\n")
print(data.frame(PC = paste0("PC", 1:4),
                 varianza = round(var_cw, 4),
                 acumulada = round(cumsum(var_cw), 4)), row.names = FALSE)
cat("\n-- Cargas (loadings) PCA --\n")
print(round(pca_cw$rotation, 4))

grafico("f7b_pca_pollitos", {
  plot(pca_cw$x[, 1], pca_cw$x[, 2], col = col_dietas[as.character(pca_df$Diet)], pch = 19,
       xlab = paste0("PC1 (", round(100 * var_cw[1], 2), "%)"),
       ylab = paste0("PC2 (", round(100 * var_cw[2], 2), "%)"),
       main = "PCA de trayectorias de crecimiento (dias 0, 8, 14 y 21)")
  abline(h = 0, v = 0, lty = 3)
  legend("topright", legend = paste("Dieta", 1:4), col = col_dietas, pch = 19, bty = "n")
})

# INTERPRETACION (Fase 7):
# - Las curvas parten casi identicas al dia 0 (40.70 a 41.56 g). La separacion
#   superior al 15% frente a la Dieta 1 inicia en el dia 6 con la Dieta 4
#   (+23.61%) y la Dieta 3 (+15.09%); desde el dia 14 la Dieta 3 toma el liderazgo.
# - En el PCA, PC1 (66.97%) y PC2 (22.51%) retienen el 89.49% de la varianza:
#   PC1 representa el crecimiento acumulado (dias 8, 14 y 21) y PC2 refleja el
#   peso inicial al dia 0 (-0.958) como dimension ortogonal.

# =============================================================================
# FASE 8. ANALISIS DE SENSIBILIDAD (EFECTO DE EXCLUIR POLLITOS INCOMPLETOS)
# =============================================================================
titulo("FASE 8. ANALISIS DE SENSIBILIDAD")

m_todas_orig <- tapply(pollitos$weight, pollitos$Diet, mean)
m_todas_pl   <- tapply(pl$weight,       pl$Diet,       mean)
m_d10_orig   <- tapply(pollitos$weight[pollitos$Time == 10], pollitos$Diet[pollitos$Time == 10], mean)
m_d10_pl     <- tapply(pl$weight[pl$Time == 10],             pl$Diet[pl$Time == 10],             mean)
m_d20_orig   <- tapply(pollitos$weight[pollitos$Time == 20], pollitos$Diet[pollitos$Time == 20], mean)
m_d20_pl     <- tapply(pl$weight[pl$Time == 20],             pl$Diet[pl$Time == 20],             mean)

tab8 <- data.frame(
  Dieta = 1:4,
  Todas_orig = round(m_todas_orig, 2),
  Todas_pl   = round(m_todas_pl, 2),
  Dif_todas_pct = round((m_todas_pl - m_todas_orig) / m_todas_orig * 100, 2),
  Dia10_orig = round(m_d10_orig, 2),
  Dia10_pl   = round(m_d10_pl, 2),
  Dif_d10_pct = round((m_d10_pl - m_d10_orig) / m_d10_orig * 100, 2),
  Dia20_orig = round(m_d20_orig, 2),
  Dia20_pl   = round(m_d20_pl, 2),
  Dif_d20_pct = round((m_d20_pl - m_d20_orig) / m_d20_orig * 100, 2)
)
cat("\n-- Comparacion pollitos vs pl por dieta --\n")
print(tab8, row.names = FALSE)

# Ultima observacion de cada pollito excluido vs promedio de su dieta a esa edad
cat("\n-- Desempeno de los pollitos excluidos en su ultima medicion --\n")
for (id in incompletos_ids) {
  sub <- pollitos[pollitos$Chick == id, ]
  ult <- sub[nrow(sub), ]
  prom_edad <- mean(pollitos$weight[pollitos$Diet == ult$Diet & pollitos$Time == ult$Time])
  cat(sprintf("Pollito %s (Dieta %s): ultimo dia = %d, peso = %.0f g vs media dieta = %.2f g (%.1f%%)\n",
              id, ult$Diet, ult$Time, ult$weight, prom_edad,
              (ult$weight - prom_edad) / prom_edad * 100))
}

# INTERPRETACION (Fase 8):
# Los 5 pollitos excluidos registraban pesos muy por debajo de la media de su
# dieta antes de salir (-12.25 g a -56.90 g), confirmando desercion no aleatoria.
# Excluirlos sobreestima la media global de la Dieta 1 en +4.87% y de la Dieta 4
# en +2.27%, sin modificar el orden de eficacia entre dietas.

# =============================================================================
# FASE 9. CONCLUSIONES Y LIMITACIONES
# =============================================================================
titulo("FASE 9. CONCLUSIONES")
cat("\n1) Evolucion temporal: el peso promedio crece de 41.07 g (CV = 2.77%) al dia 0\n",
    "   hasta 218.69 g (CV = 32.70%) al dia 21, con fuerte correlacion lineal (r = 0.8388).\n",
    "2) Comparacion entre dietas: al dia 21 la Dieta 3 lidera (270.30 g, +52.07% frente a los\n",
    "   177.75 g de la Dieta 1 control), seguida por la Dieta 4 (238.56 g, +34.21%) y la Dieta 2\n",
    "   (214.70 g, +20.79%). La separacion respecto al control supera el 15% desde el dia 6.\n",
    "3) Dispersion y atipicos: la Dieta 4 ofrece la mayor homogeneidad relativa al dia 21 (CV = 18.17%),\n",
    "   mientras que la Dieta 2 presenta la mayor variabilidad (CV = 36.39%). Bajo la regla de Tukey\n",
    "   se detectaron 0 valores atipicos.\n",
    "4) Impacto de registros incompletos: excluir al 10.00% de los pollitos incompletos (4 de Dieta 1\n",
    "   y 1 de Dieta 4) sobreestima la media global de la Dieta 1 en +4.87%, sin alterar el orden de\n",
    "   eficacia entre dietas.\n",
    "5) Limitaciones: tamano muestral reducido por dieta (n = 9 a 16 al dia 21), estructura de\n",
    "   medidas repetidas longitudinales (no independencia entre filas) y condiciones experimentales\n",
    "   controladas que exigen cautela antes de generalizar.\n", sep = "")

cat("\nFIN DEL SCRIPT. Figuras guardadas en:", normalizePath(dir_fig), "\n")