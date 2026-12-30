# Nota metodológica: fuentes y consistencia de los indicadores

**Proyecto:** Finanzas públicas y canon — Cusco 2025  
**Material de apoyo del equipo, elaborado a partir del informe final.**

## Fuentes y unidad de análisis

El estudio combina los registros de ingreso recaudado y gasto devengado del MEF, las proyecciones distritales de población del INEI y una serie mensual de inversión de BCRPData. El análisis transversal corresponde a los gobiernos locales de Cusco durante 2025: 116 municipalidades agrupadas en 13 provincias.

Se emplea la población proyectada para 2025 (1 406 165 habitantes en la base consolidada). La corrección del año de población modifica los indicadores per cápita, no los montos presupuestarios del MEF ni las tasas de ejecución.

## Lectura de los indicadores

| Ámbito | Ejecución agregada |
|---|---:|
| Cusco | 83.93 % |
| Perú | 73.04 % |
| Diferencia Cusco–Perú | 10.89 puntos porcentuales |

La ejecución agregada se calcula como el cociente entre la suma del devengado y la suma del PIM. No equivale al promedio simple de las tasas municipales. La media municipal de Cusco es 82.84 %.

## Alcance económico

Una mayor disponibilidad de recursos no garantiza una inversión ejecutada oportunamente. La preparación de expedientes, la contratación y las capacidades administrativas podrían explicar diferencias de desempeño. La autonomía fiscal es una aproximación, no una medida completa de capacidad de gestión.

El modelo transversal identifica asociaciones estadísticas, no efectos causales. Por ello, no debe interpretarse el coeficiente estimado del canon como el impacto de una asignación adicional de recursos sin supuestos de identificación adicionales.

## Reproducibilidad

La versión local conserva las bases originales del MEF. Los dos CSV de mayor tamaño están excluidos del repositorio remoto mediante `.gitignore`; se conservan las bases depuradas y los scripts de procesamiento.

**Referencias internas para la revisión:** `Informe_Final_Canon_Cusco.html`, `docs/02_Ficha_Tecnica_Fuentes.md`, `data_clean/auditoria_poblacion_2025.csv` y `outputs/tablas/08_comparacion_cusco_nacional.csv`.

*Esta nota sintetiza información del informe final; no constituye una certificación de revisión independiente.*
