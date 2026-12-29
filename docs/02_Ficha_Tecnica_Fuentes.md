---
title: "Ficha Técnica de Fuentes — Fase 1, Unidad I"
---

| Campo | MEF — Ingreso Recaudado 2025 | MEF — Gasto 2025 | INEI — Población distrital proyectada |
|---|---|---|---|
| Institución | Ministerio de Economía y Finanzas (Datos Abiertos) | Ministerio de Economía y Finanzas (Datos Abiertos) | Instituto Nacional de Estadística e Informática |
| Contenido | Ingresos recaudados por entidad, fuente y rubro (canon = rubro 18) | PIM y devengado por entidad, genérica, fuente y proyecto | Población total proyectada por distrito al 30 de junio |
| Tipo | Registro administrativo | Registro administrativo | Proyección demográfica |
| Cobertura | Entidades públicas del país; se filtra Cusco | Entidades del país; se filtra Cusco, niveles Local y Regional | Distritos del país; se usan los 116 de Cusco |
| Periodo | 2025 | 2025 | 2018–2026 (se usa 2025) |
| Formato | CSV | CSV | Excel oficial, preparado a mano a CSV |
| Unidad | Soles corrientes | Soles corrientes | Habitantes |
| URL base | https://fs.datosabiertos.mef.gob.pe/datastorefiles/ | idem | https://www.inei.gob.pe |
| Fecha de descarga y MD5 | Automático en `data_clean/bitacora_fase1.csv` | idem | Completar a mano |

## Evaluación de metadatos y sesgos de cobertura

- **Actualización del MEF:** los archivos se actualizan durante el año. Un corte parcial subestima montos y ejecución; hay que indicar la fecha de descarga.
- **PIM de gasto:** si el archivo trae filas por mes, el script se detiene, porque sumar el PIM mensual lo multiplicaría.
- **Ubicación:** se filtra por la ubicación de la ejecutora, no de la meta del proyecto; el gasto se atribuye a quien ejecuta, no a donde se construye la obra.
- **Definición de inversión:** no es única. Se usa "proyecto" (principal) y "genérica 2.6" (robustez); los resultados pueden diferir.
- **Canon:** la clasificación por tipo se hace por texto del clasificador y puede dejar montos en "Otros rubro 18". Se revisa con los `control_*.csv`.
- **Población:** es proyección, no censo; puede sesgar los indicadores per cápita en distritos pequeños.
- **Cobertura:** municipalidades sin PIM de inversión quedan con ejecución indefinida (NA, bandera `pim_inv_cero`).
- **Atípicos y duplicados:** se marcan o reportan, no se eliminan.
