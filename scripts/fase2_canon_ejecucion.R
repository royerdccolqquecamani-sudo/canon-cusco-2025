# ==============================================================================
# FASE 2 (UNIDAD II - SEMANA 11): ANALISIS DESCRIPTIVO, INDICADORES Y MODELADO
# Tema: Finanzas Publicas y Canon: Evaluacion de la ejecucion del gasto de
#       inversion publica municipal/regional en Cusco (Ano Fiscal 2025)
# Autores: Ccolqque Camani Royerd | Pazsoldan Huarilloclla Joset |
#          Tacuri Huaman Alejo Josue (UNSAAC - Economia)
# ==============================================================================

rm(list = ls())
options(scipen = 999, digits = 4)

# 1. Paquetes necesarios
paquetes <- c("dplyr", "tidyr", "ggplot2", "scales", "readr", "openxlsx", "broom", "sandwich", "lmtest")
instalar <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]
if (length(instalar) > 0) install.packages(instalar, dependencies = TRUE)

invisible(lapply(paquetes, library, character.only = TRUE))

# 2. Detectar carpeta de datos limpios y crear subcarpetas de salida
ruta_clean <- if (file.exists("data_clean/panel_municipal_cusco_2025.csv")) "data_clean" else "."
if (!file.exists(file.path(ruta_clean, "panel_municipal_cusco_2025.csv"))) {
  stop("No se encuentra 'panel_municipal_cusco_2025.csv'. Abre Canon_Cusco_Limpio.Rproj primero.")
}

dir.create("outputs", showWarnings = FALSE)
dir.create("outputs/tablas", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/figuras", showWarnings = FALSE, recursive = TRUE)

# 3. Cargar bases limpias de Fase 1
panel  <- read_csv(file.path(ruta_clean, "panel_municipal_cusco_2025.csv"), show_col_types = FALSE)
canon  <- read_csv(file.path(ruta_clean, "canon_cusco_2025.csv"), show_col_types = FALSE)
financ <- read_csv(file.path(ruta_clean, "financiamiento_cusco_2025.csv"), show_col_types = FALSE)
region <- read_csv(file.path(ruta_clean, "region_cusco_2025.csv"), show_col_types = FALSE)

cat("Base municipal cargada: N =", nrow(panel), "municipalidades de Cusco (2025).\n")

# Variables derivadas para contraste de H1 y H2
panel <- panel %>%
  mutate(
    tipo_muni = factor(tipo_muni, levels = c("Distrital", "Provincial")),
    brecha_inv_soles = pim_inv - dev_inv,
    desvio_ejec_mediana = ejec_inv - median(ejec_inv, na.rm = TRUE),
    grupo_canon = ifelse(canon_reg_pc >= median(canon_reg_pc, na.rm = TRUE),
                         "Alto Canon per capita (>= Mediana)",
                         "Bajo Canon per capita (< Mediana)"),
    grupo_gestion = ifelse(autonomia_fiscal >= median(autonomia_fiscal, na.rm = TRUE),
                           "Alta Autonomia Fiscal (>= Mediana)",
                           "Baja Autonomia Fiscal (< Mediana)"),
    meta_ejec_85 = as.integer(ejec_inv >= 0.85),
    ln_n_proyectos = log(n_proyectos),
    ln_poblacion   = log(poblacion),
    ln_pim_inv_pc  = log(pim_inv_pc)
  )

# ==============================================================================
# BLOQUE 1: TABLERO DE INDICADORES ECONOMICOS, PARTICIPACIONES Y GINI/LORENZ
# ==============================================================================
cat("\n--- [1/3] GENERANDO TABLERO DE INDICADORES Y DESIGUALDAD (GINI / LORENZ) ---\n")

# 1A. Participaciones por tipo de Canon (Nivel Local Cusco 2025)
tab_part_canon <- canon %>%
  filter(nivel_gob == "Local") %>%
  group_by(tipo_canon) %>%
  summarise(
    municipalidades_con_monto = sum(canon_soles > 0, na.rm = TRUE),
    monto_soles = sum(canon_soles, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    participacion_pct = (monto_soles / sum(monto_soles)) * 100,
    monto_millones = monto_soles / 1e6,
    deflactor_base_2025 = 100
  ) %>%
  arrange(desc(monto_soles))

# 1B. Participaciones por Fuente de Financiamiento (usando recaudado_soles y pim_soles)
tab_part_fuente <- financ %>%
  group_by(nivel_gob, fuente_fin) %>%
  summarise(
    monto_recaudado_soles = sum(recaudado_soles, na.rm = TRUE),
    monto_pim_soles       = sum(pim_soles, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(nivel_gob) %>%
  mutate(participacion_recaudado_pct = (monto_recaudado_soles / sum(monto_recaudado_soles)) * 100) %>%
  ungroup()

# 1C. Estadisticos descriptivos censales (peso = 1 por entidad) + Ponderado por poblacion
vars_tablero <- c("ejec_inv", "ejec_inv_g26", "canon_mas_regalia", "canon_reg_pc",
                  "share_canon", "autonomia_fiscal", "rdr_pc", "ejec_corriente",
                  "n_proyectos", "poblacion", "pim_inv_pc")

etiquetas_vars <- c(
  ejec_inv          = "Ejecucion Inversion Proyectos (Dev/PIM) [Dependiente]",
  ejec_inv_g26      = "Ejecucion Inversion Generica 2.6 (Dev/PIM) [Robustez]",
  canon_mas_regalia = "Canon + Regalia Minera Total (S/ corrientes 2025)",
  canon_reg_pc      = "Canon + Regalia Per Capita (S/ por habitante)",
  share_canon       = "Participacion del Canon en Financiamiento Total",
  autonomia_fiscal  = "Autonomia Fiscal (RDR / Financiamiento Total) [Proxy]",
  rdr_pc            = "Recaudacion Directa Per Capita (S/ hab.) [Proxy]",
  ejec_corriente    = "Ejecucion del Gasto Corriente (Dev/PIM) [Proxy]",
  n_proyectos       = "Tamano de Cartera (N de proyectos de inversion) [Proxy]",
  poblacion         = "Poblacion Distrital Proyectada INEI 2025 (Hab.) [Control]",
  pim_inv_pc        = "PIM de Inversion Per Capita (S/ hab.) [Control]"
)

calc_gini <- function(x) {
  x <- sort(x[!is.na(x) & is.finite(x)])
  n <- length(x)
  sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x))
}

tab_descriptivos <- lapply(vars_tablero, function(v) {
  x <- panel[[v]]
  w <- panel$poblacion
  data.frame(
    variable = v,
    descripcion = etiquetas_vars[v],
    n = sum(!is.na(x)),
    media_censal_peso1 = mean(x, na.rm = TRUE),
    media_pond_poblacion = weighted.mean(x, w, na.rm = TRUE),
    desv_est = sd(x, na.rm = TRUE),
    minimo = min(x, na.rm = TRUE),
    p10 = quantile(x, 0.10, na.rm = TRUE),
    p25 = quantile(x, 0.25, na.rm = TRUE),
    mediana_p50 = median(x, na.rm = TRUE),
    p75 = quantile(x, 0.75, na.rm = TRUE),
    p90 = quantile(x, 0.90, na.rm = TRUE),
    maximo = max(x, na.rm = TRUE),
    coef_gini = calc_gini(x),
    row.names = NULL
  )
}) %>% bind_rows()

print(tab_descriptivos %>% select(variable, media_censal_peso1, mediana_p50, desv_est, coef_gini))

# 1D. Coordenadas exactas de Curva de Lorenz
construir_lorenz <- function(x, nombre_serie) {
  x <- sort(x[!is.na(x) & is.finite(x)])
  n <- length(x)
  data.frame(
    serie = nombre_serie,
    prop_entidades = c(0, seq_len(n) / n),
    prop_acumulada = c(0, cumsum(x) / sum(x))
  )
}

df_lorenz <- bind_rows(
  construir_lorenz(panel$canon_reg_pc, sprintf("Canon y Regalia Per Capita (Gini = %.4f)", calc_gini(panel$canon_reg_pc))),
  construir_lorenz(panel$ejec_inv,     sprintf("Tasa de Ejecucion Inversion (Gini = %.4f)", calc_gini(panel$ejec_inv)))
)

write_csv(tab_part_canon,   "outputs/tablas/01_participacion_tipo_canon.csv")
write_csv(tab_part_fuente,  "outputs/tablas/02_participacion_fuentes_fin.csv")
write_csv(tab_descriptivos, "outputs/tablas/03_tablero_indicadores_gini.csv")

# ==============================================================================
# BLOQUE 2: GALERIA DE GRAFICOS DE CALIDAD EDITORIAL (GGPLOT2 CAPA POR CAPA)
# ==============================================================================
cat("\n--- [2/3] GENERANDO GALERIA DE GRAFICOS EDITORIALES (300 DPI) ---\n")

tema_editorial <- theme_minimal(base_size = 11.5) +
  theme(
    plot.title = element_text(face = "bold", size = 13.5, color = "#1B2631"),
    plot.subtitle = element_text(size = 10.5, color = "#4D5656", margin = margin(b = 10)),
    plot.caption = element_text(size = 8.5, color = "#626567", hjust = 0),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 10)
  )

# GRAFICO 1: Curva de Lorenz y Coeficiente de Gini
g1_lorenz <- ggplot(df_lorenz, aes(x = prop_entidades, y = prop_acumulada, color = serie, linetype = serie)) +
  geom_abline(intercept = 0, slope = 1, color = "#7F8C8D", linetype = "dotted", linewidth = 0.9) +
  geom_ribbon(
    data = df_lorenz %>% filter(grepl("Canon", serie)),
    aes(ymin = prop_acumulada, ymax = prop_entidades),
    fill = "#0072B2", alpha = 0.12, color = NA
  ) +
  geom_line(linewidth = 1.25) +
  scale_color_manual(values = c("#0072B2", "#D55E00")) +
  scale_x_continuous(labels = percent_format(accuracy = 1), expand = c(0.01, 0)) +
  scale_y_continuous(labels = percent_format(accuracy = 1), expand = c(0.01, 0)) +
  annotate("text", x = 0.28, y = 0.34, label = "Linea de Equidistribucion (Gini = 0)",
           angle = 37, size = 3.4, color = "#566573") +
  labs(
    title = "Desigualdad Territorial: Curva de Lorenz en Municipalidades de Cusco",
    subtitle = "Comparacion entre Canon Per Capita y Ejecucion Presupuestal de Inversion (N = 116, Ano 2025)",
    x = "Proporcion acumulada de municipalidades (ordenadas de menor a mayor)",
    y = "Proporcion acumulada del indicador",
    color = NULL, linetype = NULL,
    caption = "Fuente: Elaboracion propia con registros administrativos MEF (Datos Abiertos) e INEI 2025."
  ) +
  tema_editorial

ggsave("outputs/figuras/fig1_curva_lorenz_gini.png", g1_lorenz, width = 8.5, height = 6, dpi = 300)

# GRAFICO 2: Participacion estructural por Tipo de Canon
g2_canon <- ggplot(tab_part_canon %>% filter(monto_soles > 0),
                   aes(x = reorder(tipo_canon, monto_soles), y = monto_millones)) +
  geom_col(fill = "#0072B2", width = 0.65) +
  geom_text(aes(label = sprintf("S/ %.1f M (%.1f%%)", monto_millones, participacion_pct)),
            hjust = -0.08, size = 3.6, fontface = "bold", color = "#1B2631") +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(prefix = "S/ ", suffix = " M"),
                     expand = expansion(mult = c(0, 0.25))) +
  labs(
    title = "Composicion del Canon Municipal en la Region Cusco (2025)",
    subtitle = "Transferencias recaudadas en el Rubro 18 por tipo de canon (Soles corrientes 2025)",
    x = NULL,
    y = "Monto Recaudado (Millones de Soles)",
    caption = "Fuente: MEF Datos Abiertos (2025-Ingreso-Recaudado-Diario.csv). Nivel de Gobierno Local (116 municipalidades)."
  ) +
  tema_editorial

ggsave("outputs/figuras/fig2_composicion_canon_cusco.png", g2_canon, width = 8.5, height = 5, dpi = 300)

# GRAFICO 3: Boxplot + Jitter de Ejecucion de Inversion por Provincia y Tipo de Muni
ejec_gore <- region$ejec_inv[1]

g3_cajas <- ggplot(panel, aes(x = reorder(provincia_inei, ejec_inv, FUN = median), y = ejec_inv)) +
  geom_boxplot(fill = "#EBF5FB", color = "#2874A6", outlier.shape = NA, width = 0.55) +
  geom_jitter(aes(color = tipo_muni, shape = tipo_muni), width = 0.18, size = 2.4, alpha = 0.85) +
  geom_hline(yintercept = ejec_gore, color = "#D55E00", linetype = "dashed", linewidth = 0.9) +
  annotate("text", x = 2.3, y = ejec_gore + 0.025,
           label = sprintf("GORE Cusco: %.1f%%", ejec_gore * 100),
           color = "#D55E00", fontface = "bold", size = 3.3) +
  coord_flip() +
  scale_color_manual(values = c("#009E73", "#D55E00")) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0.35, 1.02)) +
  labs(
    title = "Distribucion de la Ejecucion de Inversion Publica por Provincia",
    subtitle = "Ratio Devengado / PIM en proyectos de inversion municipal (Cusco, 2025)",
    x = NULL,
    y = "Tasa de Ejecucion Presupuestal (Devengado / PIM)",
    color = "Tipo de Municipalidad", shape = "Tipo de Municipalidad",
    caption = "Fuente: Elaboracion propia con base en MEF 2025. Linea punteada muestra ejecucion del Gobierno Regional."
  ) +
  tema_editorial

ggsave("outputs/figuras/fig3_boxplot_ejecucion_provincias.png", g3_cajas, width = 9, height = 6.2, dpi = 300)

# GRAFICO 4: Dispersion y Contraste Visual de H1 y H2
g4_disp <- ggplot(panel, aes(x = log1p_canon_reg_pc, y = ejec_inv, color = grupo_gestion)) +
  geom_point(aes(size = poblacion / 1000), alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE, alpha = 0.15, linewidth = 1.1) +
  scale_color_manual(values = c("#0072B2", "#E69F00")) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_size_continuous(range = c(2, 7), name = "Poblacion (miles)") +
  labs(
    title = "Canon Per Capita y Ejecucion de Inversion segun Capacidad de Gestion",
    subtitle = "Contraste empirico de H1 y H2 en 116 municipalidades de Cusco (2025)",
    x = "Log(1 + Canon y Regalia Per Capita en S/)",
    y = "Tasa de Ejecucion de Inversion (Devengado / PIM)",
    color = "Capacidad de Gestion (Proxy)",
    caption = "Fuente: MEF e INEI 2025. Lineas muestran ajuste lineal OLS con intervalo de confianza al 95%."
  ) +
  tema_editorial

ggsave("outputs/figuras/fig4_dispersion_h1_h2.png", g4_disp, width = 9.5, height = 6, dpi = 300)

# ==============================================================================
# BLOQUE 3: INFERENCIA ESTADISTICA (PRUEBAS DE HIPOTESIS Y MODELOS OLS)
# ==============================================================================
cat("\n--- [3/3] EJECUTANDO PRUEBAS DE HIPOTESIS Y REGRESION OLS ---\n")

probar_grupos <- function(df, var_num, var_grp, etiqueta) {
  g_vals <- unique(df[[var_grp]])
  x1 <- df[[var_num]][df[[var_grp]] == g_vals[1]]
  x2 <- df[[var_num]][df[[var_grp]] == g_vals[2]]
  tt <- t.test(x1, x2, var.equal = FALSE)
  wt <- wilcox.test(x1, x2)
  data.frame(
    contraste = etiqueta,
    grupo_1 = as.character(g_vals[1]),
    n_1 = length(x1),
    media_1 = mean(x1, na.rm = TRUE),
    grupo_2 = as.character(g_vals[2]),
    n_2 = length(x2),
    media_2 = mean(x2, na.rm = TRUE),
    diferencia_medias = mean(x1, na.rm = TRUE) - mean(x2, na.rm = TRUE),
    estadistico_t = as.numeric(tt$statistic),
    p_valor_t_welch = tt$p.value,
    p_valor_mann_whitney = wt$p.value,
    row.names = NULL
  )
}

tab_hipotesis <- bind_rows(
  probar_grupos(panel, "ejec_inv", "tipo_muni",     "Ejecucion: Distrital vs Provincial"),
  probar_grupos(panel, "ejec_inv", "grupo_canon",   "Ejecucion: Alto Canon pc vs Bajo Canon pc (H1)"),
  probar_grupos(panel, "ejec_inv", "grupo_gestion", "Ejecucion: Alta Autonomia vs Baja Autonomia (H2)")
)

# Prueba de diferencia de proporciones (Meta >= 85% de ejecucion segun nivel de canon)
tab_prop <- table(panel$grupo_canon, panel$meta_ejec_85)
test_prop_canon <- prop.test(tab_prop[, 2], rowSums(tab_prop))
cat(sprintf("Prueba de proporciones (Ejecucion >= 85%% Alto vs Bajo Canon): Chi2 = %.3f, p = %.4f\n",
            test_prop_canon$statistic, test_prop_canon$p.value))

# Estimacion de los 4 Modelos OLS (Errores Estandar Robustos HC1)
m1_simple <- lm(ejec_inv ~ log1p_canon_reg_pc, data = panel)

m2_multiple <- lm(ejec_inv ~ log1p_canon_reg_pc + autonomia_fiscal + rdr_pc +
                    ejec_corriente + ln_n_proyectos + ln_poblacion +
                    tipo_muni + ln_pim_inv_pc, data = panel)

m3_interaccion <- lm(ejec_inv ~ log1p_canon_reg_pc * autonomia_fiscal + rdr_pc +
                       ejec_corriente + ln_n_proyectos + ln_poblacion +
                       tipo_muni + ln_pim_inv_pc, data = panel)

m4_robustez_g26 <- lm(ejec_inv_g26 ~ log1p_canon_reg_pc + autonomia_fiscal + rdr_pc +
                        ejec_corriente + ln_n_proyectos + ln_poblacion +
                        tipo_muni + ln_pim_inv_pc, data = panel)

extraer_ols_robusto <- function(mod, nombre_mod) {
  rob <- coeftest(mod, vcov = vcovHC(mod, type = "HC1"))
  data.frame(
    modelo = nombre_mod,
    termino = rownames(rob),
    estimacion = rob[, 1],
    error_est_robusto_HC1 = rob[, 2],
    estadistico_t = rob[, 3],
    p_valor = rob[, 4],
    r2 = summary(mod)$r.squared,
    r2_ajustado = summary(mod)$adj.r.squared,
    n_obs = nobs(mod),
    row.names = NULL
  )
}

tab_modelos_ols <- bind_rows(
  extraer_ols_robusto(m1_simple,       "M1: Simple (H1)"),
  extraer_ols_robusto(m2_multiple,     "M2: Multiple Controles (H1)"),
  extraer_ols_robusto(m3_interaccion,  "M3: Interaccion Gestion (H2)"),
  extraer_ols_robusto(m4_robustez_g26, "M4: Robustez Generica 2.6")
)

print(tab_hipotesis)
print(tab_modelos_ols %>% filter(modelo %in% c("M1: Simple (H1)", "M2: Multiple Controles (H1)", "M3: Interaccion Gestion (H2)")))

write_csv(tab_hipotesis,   "outputs/tablas/04_pruebas_hipotesis.csv")
write_csv(tab_modelos_ols, "outputs/tablas/05_modelos_ols_robustos.csv")

capture.output({
  cat("====================================================================\n")
  cat("RESUMEN ECONOMETRICO - FASE 2 (CUSCO 2025, N = 116 MUNICIPALIDADES)\n")
  cat("====================================================================\n\n")
  cat("--- PRUEBA DE PROPORCIONES (META >= 85% EJECUCION) ---\n")
  print(test_prop_canon)
  cat("\n--- MODELO 1: REGRESION SIMPLE (H1) ---\n")
  print(coeftest(m1_simple, vcov = vcovHC(m1_simple, type = "HC1")))
  cat("R2:", summary(m1_simple)$r.squared, "\n\n")
  cat("--- MODELO 2: REGRESION MULTIPLE CON CONTROLES Y PROXIES (H1) ---\n")
  print(coeftest(m2_multiple, vcov = vcovHC(m2_multiple, type = "HC1")))
  cat("R2:", summary(m2_multiple)$r.squared, "| R2 Ajustado:", summary(m2_multiple)$adj.r.squared, "\n\n")
  cat("--- MODELO 3: REGRESION CON INTERACCION CAPACIDAD DE GESTION (H2) ---\n")
  print(coeftest(m3_interaccion, vcov = vcovHC(m3_interaccion, type = "HC1")))
  cat("R2:", summary(m3_interaccion)$r.squared, "| R2 Ajustado:", summary(m3_interaccion)$adj.r.squared, "\n\n")
  cat("--- MODELO 4: ROBUSTEZ CON GENERICA 2.6 ---\n")
  print(coeftest(m4_robustez_g26, vcov = vcovHC(m4_robustez_g26, type = "HC1")))
  cat("R2:", summary(m4_robustez_g26)$r.squared, "| R2 Ajustado:", summary(m4_robustez_g26)$adj.r.squared, "\n")
}, file = "outputs/tablas/06_resumen_econometrico_completo.txt")

# Exportar libro Excel consolidado con todas las tablas de Fase 2
wb <- createWorkbook()
addWorksheet(wb, "1_Part_Canon")
addWorksheet(wb, "2_Part_Fuentes")
addWorksheet(wb, "3_Tablero_Gini")
addWorksheet(wb, "4_Pruebas_Hipotesis")
addWorksheet(wb, "5_Modelos_OLS")

writeData(wb, "1_Part_Canon",        tab_part_canon)
writeData(wb, "2_Part_Fuentes",      tab_part_fuente)
writeData(wb, "3_Tablero_Gini",      tab_descriptivos)
writeData(wb, "4_Pruebas_Hipotesis", tab_hipotesis)
writeData(wb, "5_Modelos_OLS",     tab_modelos_ols)
# Exportar Resumen Econometrico directamente a Word en docs/
for (pkg_w in c("officer", "flextable")) {
  if (!(pkg_w %in% installed.packages()[, "Package"])) install.packages(pkg_w)
}
library(officer)
library(flextable)

dir.create("docs", showWarnings = FALSE)

doc <- read_docx() %>%
  body_add_par("INFORME ECONOMETRICO - ENTREGA 2 (CUSCO 2025, N = 116)", style = "heading 1") %>%
  body_add_par("Autores: Ccolqque Camani Royerd | Pazsoldan Huarilloclla Joset | Tacuri Huaman Alejo Josue", style = "Normal") %>%
  body_add_par("1. Tablero de Indicadores Censales, Percentiles y Gini", style = "heading 2") %>%
  body_add_flextable(autofit(flextable(tab_descriptivos))) %>%
  body_add_par("2. Pruebas de Hipotesis (Welch y Mann-Whitney)", style = "heading 2") %>%
  body_add_flextable(autofit(flextable(tab_hipotesis))) %>%
  body_add_par("3. Modelos de Regresion OLS (Errores Robustos HC1)", style = "heading 2") %>%
  body_add_flextable(autofit(flextable(tab_modelos_ols))) %>%
  body_add_par("4. Galeria Grafica Editorial", style = "heading 2") %>%
  body_add_img("outputs/figuras/fig1_curva_lorenz_gini.png", width = 6, height = 4.2) %>%
  body_add_img("outputs/figuras/fig2_composicion_canon_cusco.png", width = 6, height = 3.5) %>%
  body_add_img("outputs/figuras/fig3_boxplot_ejecucion_provincias.png", width = 6, height = 4.2) %>%
  body_add_img("outputs/figuras/fig4_dispersion_h1_h2.png", width = 6, height = 3.8)

print(doc, target = "docs/Resumen_Econometrico_Fase2_Cusco_2025.docx")
cat("-> Documento Word generado en: docs/Resumen_Econometrico_Fase2_Cusco_2025.docx\n")

saveWorkbook(wb, "outputs/resultados_fase2_cusco_2025.xlsx", overwrite = TRUE)

cat("\n[LISTO] Fase 2 ejecutada con exito. Revisa 'outputs/tablas/', 'outputs/figuras/' y 'outputs/resultados_fase2_cusco_2025.xlsx'.\n")