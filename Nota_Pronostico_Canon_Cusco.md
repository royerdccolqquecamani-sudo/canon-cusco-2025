# Nota técnica: pronóstico de inversión municipal en Cusco

**Proyecto:** Finanzas públicas y canon — Cusco 2025  
**Material de apoyo del equipo, elaborado a partir del informe final.**

## Serie y estrategia de evaluación

El ejercicio utiliza la serie mensual RD14125DM de BCRPData, correspondiente a inversión bruta fija de los gobiernos locales de Cusco, en millones de soles, entre enero de 2015 y diciembre de 2025. La serie de respaldo contiene 132 observaciones.

El entrenamiento emplea 120 observaciones comprendidas entre 2015 y 2024. Las 12 observaciones de 2025 se reservan para evaluar el desempeño fuera de muestra. Luego se reestiman los modelos utilizando el periodo completo.

## Comparación de modelos

| Modelo | RMSE (millones de S/) | MAPE (%) |
|---|---:|---:|
| Holt-Winters aditivo | 58.96 | 33.59 |
| Tendencia y dummies mensuales | 53.23 | 45.84 |
| Ingenuo estacional | 68.57 | 33.31 |

La tendencia con dummies mensuales se selecciona como escenario principal porque minimiza el RMSE entre los tres modelos evaluados. El ingenuo estacional registra el menor MAPE. Esta diferencia demuestra que la selección depende de la medida de error utilizada.

## Proyecciones de 2026

| Trimestre | Tendencia y estacionalidad (millones de S/) | Holt-Winters (millones de S/) |
|---|---:|---:|
| T1 | 532.28 | 253.34 |
| T2 | 744.91 | 567.56 |
| T3 | 866.55 | 670.51 |
| T4 | 1119.19 | 896.79 |

El escenario principal suma aproximadamente S/ 3263 millones. El mayor nivel proyectado corresponde al cuarto trimestre. Los resultados tienen corte informativo en diciembre de 2025 y no constituyen ejecución observada de 2026.

## Interpretación y recomendación

La concentración prevista hacia fin de año justifica planificar los expedientes, adquisiciones y cronogramas desde los primeros trimestres. Los errores de predicción son considerables; se recomienda actualizar periódicamente el modelo y emplear escenarios alternativos en la gestión presupuestaria.

**Referencias internas para la revisión:** `Informe_Final_Canon_Cusco.html`, `outputs/tablas/11_comparacion_modelos.csv` y `outputs/tablas/13_pronostico_trimestral_2026.csv`.

*Esta nota sintetiza información del informe final; no constituye una certificación de revisión independiente.*
