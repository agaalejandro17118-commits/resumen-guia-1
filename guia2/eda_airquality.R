# =============================================================================
# GUIA DE APRENDIZAJE No. 2 - Actividad 1: Analisis Exploratorio de Datos (EDA)
# Conjunto de datos: airquality (R base) | Objeto de trabajo: calidad_aire
# Calidad del aire en Nueva York (mayo a septiembre de 1973)
# SENA - Procesamiento de Datos para Modelos de Inteligencia Artificial
# Ficha: 3533558 | Centro de Materiales y Ensayos
# Integrantes: Juan Carlos Guerrero Aranzazu, Mario Alejandro Gonzalez Acosta,
#              Andres David Torres
# -----------------------------------------------------------------------------
# INSTRUCCIONES DE EJECUCION
#   1. Abrir en RStudio con codificacion UTF-8 (File > Reopen with Encoding).
#   2. Ejecutar completo con Source (Ctrl+Shift+S) o linea por linea.
#   3. Las graficas se muestran en RStudio y se guardan como PNG en la carpeta
#      "figuras_airquality". Solo utiliza R base (sin paquetes externos).
# =============================================================================

# ---- Configuracion general ---------------------------------------------------
options(digits = 5, width = 100)
set.seed(2026)                                  # reproducibilidad (chi-cuadrado simulado)
dir_fig <- "figuras_airquality"
if (!dir.exists(dir_fig)) dir.create(dir_fig)

# Funcion auxiliar: dibuja en pantalla y guarda el PNG con el mismo codigo
grafico <- function(nombre, codigo, w = 1000, h = 700) {
  expr <- substitute(codigo)
  png(file.path(dir_fig, paste0(nombre, ".png")), width = w, height = h, res = 120)
  eval(expr, parent.frame())
  dev.off()
  eval(expr, parent.frame())
}

# Funcion auxiliar para titulos de seccion en consola
titulo <- function(txt) cat("\n", strrep("=", 78), "\n", txt, "\n", strrep("=", 78), "\n", sep = "")

# ---- Preparacion: cargar datos y crear la variable Mes (factor con nombres) --
data(airquality)
calidad_aire <- airquality
calidad_aire$Mes <- factor(calidad_aire$Month, levels = 5:9, labels = c("May", "Jun", "Jul", "Ago", "Sep"))
vars <- c("Ozone", "Solar.R", "Wind", "Temp")   # variables numericas de interes
colores <- c(May = "#1b9e77", Jun = "#d95f02", Jul = "#7570b3", Ago = "#e7298a", Sep = "#66a61e")
col_mes <- unname(colores[as.character(calidad_aire$Mes)])  # color por observacion

# =============================================================================
# FASE 1. CONOCER LOS DATOS
# =============================================================================
titulo("FASE 1. CONOCER LOS DATOS")

# (a) Inspeccion basica
cat("\n-- Primeras filas --\n");  print(head(calidad_aire))
cat("\n-- Ultimas filas --\n");   print(tail(calidad_aire))
cat("\n-- Dimensiones (filas, columnas) --\n"); print(dim(calidad_aire))
cat("\n-- Estructura --\n");      str(calidad_aire)
cat("\n-- Resumen --\n");         print(summary(calidad_aire))

cat("\n-- Tipo de cada variable --\n")
print(sapply(calidad_aire, class))
cat("\n-- Columnas con NA (cantidad de NA por columna) --\n")
na_col <- colSums(is.na(calidad_aire))
print(na_col)
cat("Columnas con NA:", paste(names(na_col[na_col > 0]), collapse = ", "), "\n")

# INTERPRETACION (Fase 1a):
# - El conjunto contiene 153 observaciones diarias y 7 variables (6 originales
#   mas el factor Mes) registradas en Nueva York entre mayo y septiembre de 1973.
# - Ozone (ppb), Solar.R (Langleys) y Temp (grados F) son enteros cuantitativos;
#   Wind (mph) es numerica continua; Month y Day son enteros de calendario y
#   Mes es un factor ordenado cronologicamente.
# - Los valores faltantes (NA) se concentran exclusivamente en Ozone (37) y
#   Solar.R (7).

# (b) Pregunta guia y justificacion:
# Pregunta: ¿Como se relacionan la temperatura, el viento, la radiacion solar
# y el mes con los niveles de ozono?
# Justificacion: El ozono troposferico es un contaminante secundario que se
# sintetiza mediante reacciones fotoquimicas impulsadas por calor y radiacion
# solar, mientras que el viento favorece su dispersion atmosferica. Comprender
# estas asociaciones permite anticipar episodios criticos de contaminacion y
# seleccionar variables explicativas para futuros modelos predictivos.

# =============================================================================
# FASE 2. CALIDAD Y LIMPIEZA DE LOS DATOS
# =============================================================================
titulo("FASE 2. CALIDAD Y LIMPIEZA")

# (a) Faltantes y duplicados
na_cant <- colSums(is.na(calidad_aire[, c(vars, "Month", "Day")]))
na_pct  <- round(100 * na_cant / nrow(calidad_aire), 2)
cat("\n-- Valores faltantes por columna (cantidad y %) --\n")
print(data.frame(columna = names(na_cant), NA_cantidad = as.integer(na_cant), NA_porcentaje = na_pct,
                 row.names = NULL))
filas_con_na <- sum(!complete.cases(calidad_aire[, c(vars, "Month", "Day")]))
cat("\nFilas con al menos un NA:", filas_con_na, "\n")
duplicadas <- sum(duplicated(calidad_aire[, c("Ozone", "Solar.R", "Wind", "Temp", "Month", "Day")]))
cat("Filas duplicadas:", duplicadas, "\n")

# (b) Copia limpia (se conserva 'calidad_aire' como dato crudo original sin modificar)
calidad_aire_limpia <- calidad_aire[complete.cases(calidad_aire[, c(vars, "Month", "Day")]), ]
perdida_pct <- 100 * (1 - nrow(calidad_aire_limpia) / nrow(calidad_aire))
cat("\nFilas originales:", nrow(calidad_aire), "| Filas limpias:", nrow(calidad_aire_limpia),
    "| Porcentaje de filas perdido:", round(perdida_pct, 2), "%\n")

# Bitacora de cambios para trazabilidad (buena practica del caso Horizon)
bitacora <- data.frame(paso = 1, accion = "Eliminar filas con al menos un NA (listwise)",
                       filas_antes = nrow(calidad_aire), filas_despues = nrow(calidad_aire_limpia),
                       fecha = as.character(Sys.Date()))
print(bitacora)

# INTERPRETACION Y DECISION (Fase 2):
# - Existen 0 filas duplicadas y 42 filas con al menos un NA (37 en Ozone,
#   24.18%; 7 en Solar.R, 4.58%).
# - Al construir calidad_aire_limpia se pasa de 153 a 111 filas (perdida del
#   27.45%). Esta depuracion resulta razonable solo para exploracion inicial y
#   PCA tras verificar estabilidad en la Fase 8; para entrenar un modelo
#   predictivo formal conviene imputar (por mes o regresion) en lugar de
#   descartar mas de una cuarta parte de la muestra.
cat("\nINTERPRETACION: la eliminacion descarta", round(perdida_pct, 2),
    "% de las filas (153 a 111); se utiliza para exploracion y PCA, pero para modelar conviene imputar.\n")

# =============================================================================
# FASE 3. RESUMEN ESTADISTICO NUMERICO
# =============================================================================
titulo("FASE 3. RESUMEN ESTADISTICO")

# (a) Tabla de resumen global (omite NA por variable)
resumen_num <- function(x) {
  x <- x[!is.na(x)]
  c(n = length(x), media = mean(x), mediana = median(x), desv_est = sd(x),
    CV_pct = sd(x) / mean(x) * 100, minimo = min(x),
    Q1 = unname(quantile(x, 0.25)), Q3 = unname(quantile(x, 0.75)),
    maximo = max(x), IQR = IQR(x))
}
tabla3a <- round(t(sapply(calidad_aire[, vars], resumen_num)), 2)
cat("\n-- Tabla de resumen estadistico --\n")
print(tabla3a)

mayor_cv <- rownames(tabla3a)[which.max(tabla3a[, "CV_pct"])]
cat("\nINTERPRETACION 3a: la variable con mayor variacion relativa es", mayor_cv,
    "(CV =", tabla3a[mayor_cv, "CV_pct"], "%).\n")
cat("Se usa el CV (desviacion / media) porque las variables tienen unidades y escalas\n",
    "distintas (ppb, Langleys, mph, grados F); la desviacion estandar no es comparable\n",
    "directamente entre ellas, aunque la escala Fahrenheit carece de cero absoluto.\n", sep = "")

# (b) Media, moda y mediana por mes
moda <- function(x) {
  x <- x[!is.na(x)]
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]          # si hay empate devuelve la primera
}
stats_mes <- function(v) {
  g <- split(calidad_aire[[v]], calidad_aire$Mes)
  rbind(media = sapply(g, mean, na.rm = TRUE), moda = sapply(g, moda),
        mediana = sapply(g, median, na.rm = TRUE))
}
tab_mes <- lapply(c("Ozone", "Temp", "Wind"), stats_mes)
names(tab_mes) <- c("Ozone", "Temp", "Wind")
for (v in names(tab_mes)) { cat("\n--", v, "por mes --\n"); print(round(tab_mes[[v]], 2)) }

mes_calido <- names(which.max(tab_mes$Temp["media", ]))
mes_fresco <- names(which.min(tab_mes$Temp["media", ]))
cat("\nINTERPRETACION 3b:\n")
cat("Mes mas calido:", mes_calido, "(Temp media =", round(tab_mes$Temp["media", mes_calido], 2), "F);",
    "mes mas fresco:", mes_fresco, "(", round(tab_mes$Temp["media", mes_fresco], 2), "F).\n")
cat("Ozone medio en el mes mas calido:", round(tab_mes$Ozone["media", mes_calido], 2),
    "ppb vs", round(tab_mes$Ozone["media", mes_fresco], 2), "ppb en el mas fresco.\n")
cat("Viento medio en el mes mas calido:", round(tab_mes$Wind["media", mes_calido], 2),
    "mph vs", round(tab_mes$Wind["media", mes_fresco], 2), "mph en el mas fresco.\n")
cat("Los meses mas calidos (julio y agosto) y con menor ventilacion registran mas del\n",
    "doble de ozono promedio frente a mayo. En variables continuas la moda es poco\n",
    "informativa debido a multiples empates.\n", sep = "")

# =============================================================================
# FASE 4. ANALISIS UNIVARIADO
# =============================================================================
titulo("FASE 4. ANALISIS UNIVARIADO")

oz <- calidad_aire$Ozone[!is.na(calidad_aire$Ozone)]

# (a) Histograma de Ozone con densidad, media y mediana
grafico("f4a_hist_ozone", {
  hist(oz, freq = FALSE, breaks = 15, col = "lightblue", border = "white",
       main = "Distribucion de Ozone (ppb)", xlab = "Ozone (ppb)", ylab = "Densidad")
  lines(density(oz), lwd = 2, col = "darkblue")
  abline(v = mean(oz),   col = "red",       lwd = 2, lty = 1)
  abline(v = median(oz), col = "darkgreen", lwd = 2, lty = 2)
  legend("topright", bty = "n", lwd = 2, lty = c(1, 2, 1),
         col = c("red", "darkgreen", "darkblue"),
         legend = c(paste("Media =", round(mean(oz), 1)),
                    paste("Mediana =", round(median(oz), 1)), "Densidad"))
})
asim <- sum((oz - mean(oz))^3) / length(oz) / (sum((oz - mean(oz))^2) / length(oz))^1.5
cat("\nINTERPRETACION 4a: media =", round(mean(oz), 2), "| mediana =", round(median(oz), 2),
    "| coeficiente de asimetria =", round(asim, 2), "\n")
cat("La media supera ampliamente a la mediana (asimetria positiva = 1.23): predominan\n",
    "dias con niveles bajos o moderados de ozono junto a episodios puntuales severos\n",
    "que desplazan el promedio hacia la derecha.\n", sep = "")

# (b) Histogramas de Ozone por mes con escalas homogeneas
br   <- seq(0, ceiling(max(oz) / 20) * 20, by = 20)
ymax <- max(sapply(split(calidad_aire$Ozone, calidad_aire$Mes), function(x) max(hist(x[!is.na(x)], breaks = br, plot = FALSE)$counts)))
grafico("f4b_hist_ozone_por_mes", {
  par(mfrow = c(2, 3))
  for (m in levels(calidad_aire$Mes)) {
    x <- calidad_aire$Ozone[calidad_aire$Mes == m]; x <- x[!is.na(x)]
    hist(x, breaks = br, xlim = c(0, max(br)), ylim = c(0, ymax), col = colores[m], border = "white",
         main = paste("Ozone -", m), xlab = "Ozone (ppb)", ylab = "Frecuencia")
    abline(v = median(x), lty = 2, lwd = 2)
  }
  par(mfrow = c(1, 1))
}, w = 1300, h = 800)
asim_mes <- sapply(split(calidad_aire$Ozone, calidad_aire$Mes), function(x) { x <- x[!is.na(x)]; mean(x) - median(x) })
cat("\nINTERPRETACION 4b - Media menos mediana de Ozone por mes:\n")
print(round(asim_mes, 2))
cat("Julio (mediana = 60.0 ppb) y agosto (52.0 ppb) se desplazan a la derecha; la\n",
    "diferencia media-mediana es positiva en mayo, junio, agosto y septiembre,\n",
    "confirmando que la asimetria persiste dentro de la mayoria de los meses.\n", sep = "")

# (c) Barras: registros validos y faltantes de Ozone por mes
validos <- tapply(!is.na(calidad_aire$Ozone), calidad_aire$Mes, sum)
faltan  <- tapply(is.na(calidad_aire$Ozone),  calidad_aire$Mes, sum)
dias    <- as.numeric(table(calidad_aire$Mes))
pct_na  <- round(100 * faltan / dias, 1)
grafico("f4c_barras_validos_ozone", {
  mp <- barplot(validos, col = colores, ylim = c(0, max(validos) * 1.15),
                main = "Registros validos de Ozone por mes", xlab = "Mes", ylab = "Cantidad de registros")
  text(mp, validos, labels = validos, pos = 3)
}, w = 900, h = 650)
grafico("f4c_barras_faltantes_ozone", {
  mp <- barplot(faltan, col = colores, ylim = c(0, max(faltan) * 1.2),
                main = "Faltantes (NA) de Ozone por mes", xlab = "Mes", ylab = "Cantidad de NA")
  text(mp, faltan, labels = faltan, pos = 3)
}, w = 900, h = 650)
cat("\nINTERPRETACION 4c - Validos por mes:\n"); print(validos)
cat("Faltantes por mes y % sobre los dias del mes:\n"); print(rbind(NA_cantidad = faltan, NA_porcentaje = pct_na))
cat("Septiembre registra la mayor cobertura (29 validos; 3.3% NA) y junio la menor\n",
    "(9 validos y 21 NA; 70.0% de perdida), lo que reduce la confiabilidad comparativa\n",
    "del promedio mensual de junio.\n", sep = "")

# (d) Diagramas de caja
# i. Ozone global, horizontal, con fivenum e IQR
grafico("f4d1_boxplot_ozone_global", {
  boxplot(calidad_aire$Ozone, horizontal = TRUE, col = "lightblue", xlab = "Ozone (ppb)",
          main = "Ozone global (diagrama de caja)")
  mtext(paste("fivenum:", paste(fivenum(calidad_aire$Ozone), collapse = " | "),
              "  IQR =", IQR(calidad_aire$Ozone, na.rm = TRUE)), side = 3, line = 0.2, cex = 0.8)
}, w = 1000, h = 500)
cat("\nfivenum(Ozone) [min, Q1, mediana, Q3, max]:", fivenum(calidad_aire$Ozone), "| IQR =", IQR(calidad_aire$Ozone, na.rm = TRUE), "\n")

# ii. Ozone por mes, en orden cronologico y con un color por mes
grafico("f4d2_boxplot_ozone_por_mes", {
  boxplot(Ozone ~ Mes, data = calidad_aire, col = colores, xlab = "Mes", ylab = "Ozone (ppb)",
          main = "Ozone por mes")
})

# iii. Variables numericas estandarizadas con scale()
esc <- as.data.frame(scale(calidad_aire[, vars]))
grafico("f4d3_boxplot_estandarizadas", {
  boxplot(esc, col = c("lightblue", "khaki", "lightgreen", "salmon"), ylab = "Valor estandarizado (z)",
          main = "Variables numericas estandarizadas con scale()")
  abline(h = 0, lty = 2)
})
cat("INTERPRETACION 4d: al estandarizar (media 0, DE 1), Ozone exhibe la mayor asimetria\n",
    "positiva y valores extremos superiores, Wind presenta tres observaciones extremas\n",
    "altas, mientras que Solar.R y Temp son relativamente simetricas alrededor de la media.\n", sep = "")

# =============================================================================
# FASE 5. VALORES ATIPICOS (REGLA DE TUKEY: 1.5 x IQR)
# =============================================================================
titulo("FASE 5. VALORES ATIPICOS")

# (a) Funcion que ignora NA y devuelve los valores atipicos
atipicos_tukey <- function(x) {
  x <- x[!is.na(x)]
  q <- quantile(x, c(0.25, 0.75)); iqr <- q[2] - q[1]
  x[x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr]
}
cat("\n-- Cantidad de atipicos por variable (global) --\n")
print(sapply(calidad_aire[, vars], function(x) length(atipicos_tukey(x))))
cat("\nValores atipicos por variable:\n")
for (v in vars) cat(v, ":", atipicos_tukey(calidad_aire[[v]]), "\n")
cat("\n-- Atipicos de Ozone agrupado por mes --\n")
print(tapply(calidad_aire$Ozone, calidad_aire$Mes, function(x) length(atipicos_tukey(x))))
cat("\nNota: al agrupar por mes cada subconjunto define su propio Q1, Q3 e IQR (1 en mayo,\n",
    "1 en junio, 0 en julio, 1 en agosto y 4 en septiembre).\n", sep = "")

# (b) Visualizacion e identificacion del maximo de Ozone
grafico("f5b_boxplot_ozone_atipicos", {
  boxplot(Ozone ~ Mes, data = calidad_aire, col = colores, outpch = 19, outcol = "red",
          xlab = "Mes", ylab = "Ozone (ppb)", main = "Ozone por mes: atipicos de Tukey en rojo")
})
i_max <- which.max(calidad_aire$Ozone)
cat("\n-- Dia del valor maximo de Ozone --\n")
print(calidad_aire[i_max, c("Month", "Day", "Mes", "Ozone", "Solar.R", "Wind", "Temp")])
fila <- calidad_aire[i_max, ]
cat("\nINTERPRETACION 5b: el maximo global (168 ppb) ocurrio el dia", fila$Day, "de",
    as.character(fila$Mes), "con Temp =", fila$Temp, "F, Solar.R =", fila$Solar.R,
    "y Wind =", fila$Wind, "mph.\n")
cat("DECISION: al ser fisicamente coherente con un episodio fotoquimico real de calor,\n",
    "alta radiacion y estancamiento atmosferico, se conservan todos los valores extremos.\n", sep = "")

# =============================================================================
# FASE 6. ANALISIS BIVARIADO
# =============================================================================
titulo("FASE 6. ANALISIS BIVARIADO")

# (a) Dispersion Temp vs Ozone por mes, con recta lineal, curva lowess y r
ok <- complete.cases(calidad_aire$Temp, calidad_aire$Ozone)
r_global <- cor(calidad_aire$Temp, calidad_aire$Ozone, use = "complete.obs")
grafico("f6a_dispersion_temp_ozone", {
  plot(calidad_aire$Temp, calidad_aire$Ozone, col = col_mes, pch = 19, xlab = "Temp (grados F)", ylab = "Ozone (ppb)",
       main = paste("Temp vs Ozone  (r =", round(r_global, 3), ")"))
  abline(lm(Ozone ~ Temp, data = calidad_aire), lwd = 2)
  lines(lowess(calidad_aire$Temp[ok], calidad_aire$Ozone[ok]), lty = 2, lwd = 2, col = "gray40")
  legend("topleft", legend = c(levels(calidad_aire$Mes), "Recta lineal", "Lowess"), bty = "n",
         col = c(colores, "black", "gray40"), pch = c(rep(19, 5), NA, NA),
         lty = c(rep(NA, 5), 1, 2), lwd = c(rep(NA, 5), 2, 2))
})
cat("\nTratamiento de NA: cor(..., use = 'complete.obs') usa los", sum(ok), "pares completos.\n")
cat("INTERPRETACION 6a: la relacion Temp-Ozone es positiva y moderada-fuerte (r =",
    round(r_global, 3), "). Por encima de 80 F la curva lowess se separa hacia arriba\n",
    "de la recta lineal, evidenciando un crecimiento acelerado (no lineal) del ozono.\n", sep = "")

# (b) Matriz de dispersion y mapa de calor de correlaciones
grafico("f6b_matriz_dispersion", {
  pairs(calidad_aire[, vars], pch = 19, col = adjustcolor("steelblue", 0.6),
        main = "Matriz de dispersion: Ozone, Solar.R, Wind, Temp")
}, w = 1000, h = 900)

R_par  <- cor(calidad_aire[, vars], use = "pairwise.complete.obs")
R_comp <- cor(calidad_aire[, vars], use = "complete.obs")
cat("\n-- Correlaciones (pairwise.complete.obs) --\n"); print(round(R_par, 3))
cat("\n-- Correlaciones (complete.obs) --\n");           print(round(R_comp, 3))
cat("\nDECISION: se emplea 'pairwise.complete.obs' para aprovechar todos los pares\n",
    "validos disponibles, confirmando que las magnitudes coinciden con 'complete.obs'.\n", sep = "")

mapa_calor <- function(m, titulo_g) {
  n <- ncol(m)
  paleta <- colorRampPalette(c("firebrick", "white", "steelblue"))(100)
  par(mar = c(5, 6, 4, 2))
  image(1:n, 1:n, t(m[n:1, ]), col = paleta, zlim = c(-1, 1), axes = FALSE, xlab = "", ylab = "", main = titulo_g)
  axis(1, at = 1:n, labels = colnames(m))
  axis(2, at = 1:n, labels = rev(rownames(m)), las = 1)
  for (i in 1:n) for (j in 1:n) text(j, n - i + 1, labels = sprintf("%.2f", m[i, j]))
  box()
}
grafico("f6b_mapa_calor_correlaciones", mapa_calor(R_par, "Mapa de calor de correlaciones (r de Pearson)"),
        w = 900, h = 750)

ix <- which(upper.tri(R_par), arr.ind = TRUE)
pares <- data.frame(var1 = rownames(R_par)[ix[, 1]], var2 = colnames(R_par)[ix[, 2]], r = R_par[ix])
pares <- pares[order(-abs(pares$r)), ]
cat("\n-- Pares ordenados por |r| --\n"); print(pares, row.names = FALSE)
cat("\nINTERPRETACION 6b: la asociacion positiva mas fuerte ocurre entre Ozone y Temp\n",
    "(r = 0.698) y la negativa mas intensa entre Ozone y Wind (r = -0.602), reflejando\n",
    "la formacion fotoquimica con calor/radiacion y la dispersion atmosferica por viento.\n", sep = "")

# =============================================================================
# FASE 7. ANALISIS MULTIVARIADO
# =============================================================================
titulo("FASE 7. ANALISIS MULTIVARIADO")

# (a) Temp (X), Ozone (Y), Wind como tamano del punto, color por mes
tam <- 0.6 + 2.4 * (calidad_aire$Wind - min(calidad_aire$Wind, na.rm = TRUE)) / diff(range(calidad_aire$Wind, na.rm = TRUE))
grafico("f7a_burbujas_temp_ozone_wind", {
  plot(calidad_aire$Temp, calidad_aire$Ozone, col = col_mes, pch = 19, cex = tam, xlab = "Temp (grados F)", ylab = "Ozone (ppb)",
       main = "Temp vs Ozone (tamano = Wind, color = mes)")
  legend("topleft", legend = levels(calidad_aire$Mes), col = colores, pch = 19, bty = "n", title = "Mes")
  legend("bottomright", legend = c("Viento bajo", "Viento alto"), pch = 19, pt.cex = c(0.8, 2.6),
         col = "gray40", bty = "n", title = "Wind")
})
r_mes <- sapply(split(calidad_aire, calidad_aire$Mes), function(d) cor(d$Temp, d$Ozone, use = "complete.obs"))
cat("\nCorrelacion Temp-Ozone dentro de cada mes:\n"); print(round(r_mes, 3))
cat("Correlacion global:", round(r_global, 3), "\n")
cat("INTERPRETACION 7a: los episodios criticos de ozono se agrupan en julio y agosto\n",
    "con temperaturas altas y viento debil (puntos pequenos). El signo positivo se\n",
    "mantiene en los cinco meses (r entre 0.554 y 0.828 frente a 0.698 global),\n",
    "evidenciando que al unir todos los meses parte de la asociacion refleja estacionalidad.\n", sep = "")

# (b) PCA sobre Ozone, Solar.R, Wind y Temp (estandarizadas)
idx <- complete.cases(calidad_aire[, vars])
pca <- prcomp(calidad_aire[idx, vars], scale. = TRUE)
cat("\nPOR QUE ESTANDARIZAR: Solar.R tiene una varianza numerica mucho mayor que Wind;\n",
    "estandarizar (scale. = TRUE) evita que Solar.R domine los componentes por su escala.\n", sep = "")
var_exp <- pca$sdev^2 / sum(pca$sdev^2)
cat("\n-- Varianza explicada por componente --\n")
tab_var <- data.frame(PC = paste0("PC", seq_along(var_exp)), varianza = round(var_exp, 3),
                      acumulada = round(cumsum(var_exp), 3))
print(tab_var, row.names = FALSE)
cat("\n-- Cargas (loadings) --\n"); print(round(pca$rotation, 3))
grafico("f7b_pca_pc1_pc2", {
  plot(pca$x[, 1], pca$x[, 2], col = col_mes[idx], pch = 19,
       xlab = paste0("PC1 (", round(100 * var_exp[1], 1), "%)"),
       ylab = paste0("PC2 (", round(100 * var_exp[2], 1), "%)"), main = "PCA: PC1 vs PC2 por mes")
  abline(h = 0, v = 0, lty = 3)
  legend("topright", legend = levels(calidad_aire$Mes), col = colores, pch = 19, bty = "n")
})
cat("\nINTERPRETACION 7b: PC1 (59.0%) y PC2 (22.4%) acumulan el 81.4% de la varianza.\n",
    "PC1 contrapone Ozone (+0.589), Temp (+0.553) y Solar.R (+0.317) frente a Wind\n",
    "(-0.497), representando el eje de actividad fotoquimica calida frente a ventilacion,\n",
    "donde julio y agosto se separan hacia el extremo positivo frente a mayo.\n", sep = "")

# =============================================================================
# FASE 8. ANALISIS DE SENSIBILIDAD (EFECTO DE LOS VALORES FALTANTES)
# =============================================================================
titulo("FASE 8. SENSIBILIDAD")

# (a) Promedios con la base original (na.rm) vs base limpia
m_orig  <- sapply(calidad_aire[, vars],       mean, na.rm = TRUE)
m_clean <- sapply(calidad_aire_limpia[, vars], mean)
tab8 <- data.frame(variable = vars, media_original = round(m_orig, 2), media_limpia = round(m_clean, 2),
                   dif_pct = round((m_clean - m_orig) / m_orig * 100, 2), row.names = NULL)
cat("\n-- Comparacion de promedios --\n"); print(tab8)
mas_cambia <- tab8$variable[which.max(abs(tab8$dif_pct))]
cat("\nINTERPRETACION 8a: la mayor variacion ocurre en", mas_cambia, "(",
    tab8$dif_pct[tab8$variable == mas_cambia], "%); al ser todas las diferencias\n",
    "inferiores al 1%, las conclusiones descriptivas globales se mantienen estables.\n", sep = "")

# (b) Reparto de los faltantes de Ozone entre meses
tab_na <- table(Mes = calidad_aire$Mes, Ozone = ifelse(is.na(calidad_aire$Ozone), "Falta", "Valido"))
cat("\n-- Mes vs presencia del dato de Ozone --\n"); print(tab_na)
cat("\n-- Proporcion por fila (mes) --\n"); print(round(prop.table(tab_na, 1), 3))
prueba <- chisq.test(tab_na, simulate.p.value = TRUE, B = 10000)
cat("\nPrueba chi-cuadrado (p simulado) =", round(prueba$p.value, 4), "\n")
cat("INTERPRETACION 8b: con p = 0.0001 (< 0.05) se confirma que los faltantes de Ozone\n",
    "no son completamente aleatorios (MCAR), concentrandose en junio (70.0% de NA).\n", sep = "")

# =============================================================================
# FASE 9. CONCLUSIONES Y LIMITACIONES
# =============================================================================
titulo("FASE 9. CONCLUSIONES")
cat("\n1) Variable objetivo (Ozone): media", round(mean(oz), 2), "ppb, mediana", round(median(oz), 2),
    "ppb y asimetria positiva de", round(asim, 2), "(predominio de niveles moderados con episodios puntuales severos).\n")
cat("2) Estacionalidad: el mes mas calido es", mes_calido, "(Temp = 83.97 F, Ozone =",
    round(tab_mes$Ozone["media", mes_calido], 2), "ppb, Wind = 8.79 mph) frente a", mes_fresco,
    "(Ozone =", round(tab_mes$Ozone["media", mes_fresco], 2), "ppb, Wind = 11.62 mph).\n")
cat("3) Relaciones: r(Temp, Ozone) =", round(R_par["Temp", "Ozone"], 2), "; r(Wind, Ozone) =",
    round(R_par["Wind", "Ozone"], 2), "; r(Solar.R, Ozone) =", round(R_par["Solar.R", "Ozone"], 2), ".\n")
cat("4) Atipicos: Ozone presenta", length(atipicos_tukey(calidad_aire$Ozone)), "atipicos globales (maximo de",
    max(oz), "ppb el 25 de agosto), conservados por su coherencia fisica fotoquimica.\n")
cat("5) Impacto de la limpieza: se descarto el", round(perdida_pct, 2), "% de las filas sin alterar\n",
    "   significativamente las medias (< 1% de cambio), aunque junio perdio el 70% de sus registros.\n", sep = "")
cat("\nLIMITACIONES: muestra reducida a 153 dias de una sola estacion en Nueva York (1973);\n",
    "alta proporcion de NA de ozono en junio; imposibilidad de establecer causalidad a\n",
    "partir de correlaciones; posible autocorrelacion temporal entre dias consecutivos;\n",
    "y restriccion para generalizar los hallazgos a otras ciudades o periodos.\n", sep = "")

cat("\nFIN DEL SCRIPT. Figuras guardadas en:", normalizePath(dir_fig), "\n")