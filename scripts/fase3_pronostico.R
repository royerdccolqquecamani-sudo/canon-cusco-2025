# ====================================================
# FASE 3 - SERIES DE TIEMPO Y PRONOSTICO
# Inversion publica municipal de Cusco, 2015-2025
# Fuente: BCRPData - Serie RD14125DM
# Unidad: millones de soles
# ====================================================

# 1. Serie historica oficial del BCRP
# Respaldo de la tabla publicada ante error del API

valores <- c(
  # 2015
  0, 13, 65, 80, 82, 122, 256, 82, 137, 157, 154, 426,
  # 2016
  8, 69, 139, 114, 119, 132, 155, 121, 129, 101, 102, 222,
  # 2017
  10, 56, 113, 66, 100, 89, 122, 100, 118, 116, 119, 272,
  # 2018
  9, 74, 114, 89, 143, 118, 169, 146, 175, 203, 186, 355,
  # 2019
  2, 38, 77, 139, 98, 169, 112, 150, 182, 165, 159, 315,
  # 2020
  14, 71, 109, 30, 32, 48, 65, 103, 133, 159, 177, 356,
  # 2021
  6, 68, 161, 96, 123, 116, 119, 131, 144, 136, 166, 414,
  # 2022
  10, 81, 199, 147, 221, 194, 255, 247, 276, 326, 355, 601,
  # 2023
  4, 62, 178, 209, 242, 302, 286, 358, 338, 341, 370, 684,
  # 2024
  48, 185, 285, 310, 359, 241, 314, 307, 288, 288, 245, 444,
  # 2025
  28, 104, 205, 193, 216, 205, 255, 256, 253, 274, 238, 435
)

# 2. Generar las fechas mensuales

fechas <- seq(
  as.Date("2015-01-01"),
  as.Date("2025-12-01"),
  by = "month"
)

# 3. Construir la base

serie <- data.frame(
  fecha = fechas,
  inversion_millones = valores
)

# 4. Validar observaciones

stopifnot(
  nrow(serie) == 132,
  !anyNA(serie),
  !anyDuplicated(serie$fecha)
)

# 5. Exportar la base

write.csv(
  serie,
  "data_raw/bcrp_inversion_cusco_2015_2025.csv",
  row.names = FALSE
)

write.csv(
  serie,
  "data_clean/serie_inversion_cusco_2015_2025.csv",
  row.names = FALSE
)

# 6. Documentar fuente

writeLines(
  c(
    "Fuente: Banco Central de Reserva del Peru",
    "Serie: RD14125DM",
    "Periodo: enero 2015 - diciembre 2025",
    "Unidad: millones de soles",
    "Extraccion: tabla oficial ante error del API"
  ),
  "data_raw/fuente_bcrp.txt"
)

# 7. Mostrar resultados

cat("Observaciones:", nrow(serie), "\n")
head(serie)
tail(serie)
summary(serie$inversion_millones)
# ====================================================
# 8. CONSTRUIR LA SERIE TEMPORAL
# ====================================================

inversion_ts <- ts(
  serie$inversion_millones,
  start = c(2015, 1),
  frequency = 12
)

# Separar entrenamiento y prueba

entrenamiento <- window(
  inversion_ts, end = c(2024, 12)
)

prueba <- window(
  inversion_ts, start = c(2025, 1)
)

# ====================================================
# 9. MODELO HOLT-WINTERS ADITIVO
# ====================================================

modelo_hw <- HoltWinters(
  entrenamiento,
  seasonal = "additive"
)

print(modelo_hw)

# Pronostico para los 12 meses de 2025
pronostico_prueba <- pmax(0, as.numeric(
  predict(modelo_hw, n.ahead = 12)
))

# ====================================================
# 10. METRICAS DE ERROR FUERA DE MUESTRA
# ====================================================

real <- as.numeric(prueba)

RMSE <- sqrt(mean((real - pronostico_prueba)^2))

MAPE <- mean(
  abs((real - pronostico_prueba) / real)
) * 100

cat("RMSE:", RMSE, "millones de soles\n")
cat("MAPE:", MAPE, "%\n")

# Tabla comparativa

evaluacion <- data.frame(
  fecha = serie$fecha[121:132],
  inversion_real = real,
  inversion_pronosticada = pronostico_prueba
)

print(evaluacion)

write.csv(
  evaluacion,
  "outputs/tablas/10_evaluacion_pronostico_2025.csv",
  row.names = FALSE
)
# ====================================================
# 11. MODELO DE TENDENCIA Y DUMMIES ESTACIONALES
# ====================================================

datos_entrenamiento <- data.frame(
  inversion = as.numeric(entrenamiento),
  tendencia = 1:120,
  mes = factor(cycle(entrenamiento), levels = 1:12)
)

datos_prueba <- data.frame(
  tendencia = 121:132,
  mes = factor(cycle(prueba), levels = 1:12)
)

modelo_dummy <- lm(
  inversion ~ tendencia + mes,
  data = datos_entrenamiento
)

pronostico_dummy <- pmax(
  0, predict(modelo_dummy, newdata = datos_prueba)
)

# Modelo de referencia: repetir los meses de 2024
pronostico_ingenuo <- as.numeric(
  tail(entrenamiento, 12)
)

# Funciones para calcular errores

rmse <- function(real, pred) {
  sqrt(mean((real - pred)^2))
}

mape <- function(real, pred) {
  mean(abs((real - pred) / real)) * 100
}

# Comparar los tres modelos

comparacion <- data.frame(
  modelo = c(
    "Holt-Winters aditivo",
    "Tendencia + dummies",
    "Ingenuo estacional"
  ),
  RMSE = c(
    rmse(real, pronostico_prueba),
    rmse(real, pronostico_dummy),
    rmse(real, pronostico_ingenuo)
  ),
  MAPE = c(
    mape(real, pronostico_prueba),
    mape(real, pronostico_dummy),
    mape(real, pronostico_ingenuo)
  )
)

print(comparacion)

write.csv(
  comparacion,
  "outputs/tablas/11_comparacion_modelos.csv",
  row.names = FALSE
)
# ====================================================
# 12. REESTIMACION CON TODOS LOS DATOS 2015-2025
# ====================================================

datos_completos <- data.frame(
  inversion = as.numeric(inversion_ts),
  tendencia = 1:132,
  mes = factor(cycle(inversion_ts), levels = 1:12)
)

modelo_final <- lm(
  inversion ~ tendencia + mes,
  data = datos_completos
)

summary(modelo_final)

# ====================================================
# 13. PRONOSTICO MENSUAL 2026
# ====================================================

datos_futuros <- data.frame(
  tendencia = 133:144,
  mes = factor(1:12, levels = 1:12)
)

pronostico_2026 <- pmax(
  0, predict(modelo_final, newdata = datos_futuros)
)

# Pronostico alternativo Holt-Winters

modelo_hw_final <- HoltWinters(
  inversion_ts, seasonal = "additive"
)

hw_2026 <- pmax(
  0, as.numeric(predict(modelo_hw_final, n.ahead = 12))
)

# Tabla de pronosticos

mensual_2026 <- data.frame(
  fecha = seq(
    as.Date("2026-01-01"),
    as.Date("2026-12-01"),
    by = "month"
  ),
  modelo_principal = pronostico_2026,
  holt_winters = hw_2026
)

print(mensual_2026)

# ====================================================
# 14. PRONOSTICO POR TRIMESTRES
# ====================================================

mensual_2026$trimestre <- paste0(
  "2026-T", rep(1:4, each = 3)
)

trimestral_2026 <- aggregate(
  cbind(modelo_principal, holt_winters) ~ trimestre,
  data = mensual_2026,
  FUN = sum
)

print(trimestral_2026)

cat(
  "Inversion anual proyectada:",
  sum(pronostico_2026),
  "millones de soles\n"
)

# Exportacion

write.csv(
  mensual_2026,
  "outputs/tablas/12_pronostico_mensual_2026.csv",
  row.names = FALSE
)

write.csv(
  trimestral_2026,
  "outputs/tablas/13_pronostico_trimestral_2026.csv",
  row.names = FALSE
) 
# ====================================================
# 15. VISUALIZACION EDITORIAL
# ====================================================

library(ggplot2)

tema <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# GRAFICO 7: Serie historica y pronostico

g7 <- ggplot() +
  geom_line(
    data = serie,
    aes(fecha, inversion_millones, color = "Observado"),
    linewidth = 0.8
  ) +
  geom_line(
    data = mensual_2026,
    aes(fecha, modelo_principal, color = "Tendencia + dummies"),
    linewidth = 1
  ) +
  geom_line(
    data = mensual_2026,
    aes(fecha, holt_winters, color = "Holt-Winters"),
    linewidth = 0.9, linetype = "dashed"
  ) +
  geom_vline(
    xintercept = as.Date("2026-01-01"),
    linetype = "dashed", color = "gray50"
  ) +
  scale_color_manual(values = c(
    "Observado" = "#163A5F",
    "Tendencia + dummies" = "#D97706",
    "Holt-Winters" = "#059669"
  )) +
  labs(
    title = "Inversion publica municipal de Cusco",
    subtitle = "Serie historica 2015-2025 y pronostico 2026",
    x = "Anio", y = "Millones de soles",
    color = NULL,
    caption = "Fuente: BCRPData, RD14125DM. Elaboracion propia."
  ) + tema

ggsave(
  "outputs/figuras/fig7_serie_pronostico.png",
  g7, width = 12, height = 6, dpi = 300
)

# GRAFICO 8: Pronostico trimestral

datos_g8 <- rbind(
  data.frame(
    trimestre = trimestral_2026$trimestre,
    inversion = trimestral_2026$modelo_principal,
    modelo = "Tendencia + dummies"
  ),
  data.frame(
    trimestre = trimestral_2026$trimestre,
    inversion = trimestral_2026$holt_winters,
    modelo = "Holt-Winters"
  )
)

g8 <- ggplot(
  datos_g8,
  aes(trimestre, inversion, fill = modelo)
) +
  geom_col(position = "dodge") +
  geom_text(
    aes(label = round(inversion, 1)),
    position = position_dodge(0.9),
    vjust = -0.4, size = 3.5
  ) +
  scale_fill_manual(values = c("#059669", "#163A5F")) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Pronostico trimestral de inversion: 2026",
    x = "Trimestre", y = "Millones de soles",
    fill = NULL,
    caption = "Elaboracion propia con datos del BCRP."
  ) + tema

ggsave(
  "outputs/figuras/fig8_pronostico_trimestral.png",
  g8, width = 10, height = 6, dpi = 300
)

# GRAFICO 9: Evaluacion fuera de muestra

datos_g9 <- rbind(
  data.frame(
    fecha = serie$fecha[121:132],
    inversion = real,
    modelo = "Observado"
  ),
  data.frame(
    fecha = serie$fecha[121:132],
    inversion = pronostico_prueba,
    modelo = "Holt-Winters"
  ),
  data.frame(
    fecha = serie$fecha[121:132],
    inversion = pronostico_dummy,
    modelo = "Tendencia + dummies"
  )
)

g9 <- ggplot(
  datos_g9,
  aes(fecha, inversion, color = modelo)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = c(
    "Observado" = "#163A5F",
    "Tendencia + dummies" = "#D97706",
    "Holt-Winters" = "#059669"
  )) +
  labs(
    title = "Evaluacion de los modelos de pronostico",
    subtitle = "Valores observados y pronosticados durante 2025",
    x = "Mes", y = "Millones de soles",
    color = NULL
  ) + tema

ggsave(
  "outputs/figuras/fig9_evaluacion_modelos.png",
  g9, width = 11, height = 6, dpi = 300
)

cat("Graficos de la Fase 3 generados correctamente.\n")