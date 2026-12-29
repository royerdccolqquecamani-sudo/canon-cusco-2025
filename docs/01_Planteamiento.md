---
title: "Documento de Planteamiento — Fase 1, Unidad I"
---

**Tema elegido:** Finanzas Públicas y Canon: Evaluación de la ejecución del gasto de inversión pública municipal/regional

**Alumnos:** Ccolqque Camani Royerd · Pazsoldan Huarilloclla Joset · Tacuri Huaman Alejo Josue

## 1. Pregunta económica

¿Cómo influyeron las transferencias por concepto de Canon en el nivel de ejecución presupuestal de la inversión pública (Devengado/PIM) en las municipalidades de la región Cusco durante el año 2025, y en qué medida la capacidad de gestión de los gobiernos locales condicionó dicho resultado?

## 2. Unidad de análisis

Cada municipalidad (provincial o distrital) de la región Cusco, identificada por su ubigeo de 6 dígitos. Se espera una base de corte transversal de hasta 116 municipalidades. Como contexto se incluye una fila del Gobierno Regional.

## 3. Ámbito y periodo

- **Ámbito:** región Cusco, gobiernos locales (y Gobierno Regional solo como contexto).
- **Periodo:** año fiscal 2025. Montos en soles corrientes (un solo año, no requiere deflactar).

## 4. Variables principales

| Rol | Variable | Definición |
|---|---|---|
| Dependiente | `ejec_inv` | Devengado / PIM de inversión (proyectos; alternativa: genérica 2.6) |
| Explicativa | `canon_mas_regalia`, `canon_reg_pc`, `share_canon` | Canon y regalía: total, per cápita y como proporción del financiamiento |
| Capacidad de gestión (proxies) | `autonomia_fiscal`, `rdr_pc`, `ejec_corriente`, `n_proyectos` | Recursos directamente recaudados sobre el total; recaudación per cápita; ejecución del gasto corriente; tamaño de la cartera |
| Control | `poblacion`, `tipo_muni`, `pim_inv_pc` | Tamaño, tipo de municipalidad y presupuesto de inversión per cápita |

## 5. Hipótesis de trabajo

- H1: mayor canon per cápita se asocia con menor ejecución de la inversión (más recursos que capacidad para gastarlos).
- H2: una mayor capacidad de gestión atenúa esa relación.

Son hipótesis a contrastar en las fases siguientes, no resultados.

## 6. Diseño y alcance de esta fase

Los datos son registros administrativos (censo de entidades), no una encuesta. Por eso no se aplican factores de expansión ni `svyset`/`survey`; cada municipalidad pesa 1. La Fase 1 entrega la base limpia, la bitácora de calidad y el diccionario de variables.

## 7. Limitaciones previstas

- "Capacidad de gestión" se mide con proxies, no es observable directamente.
- Canon y ejecución pueden ser simultáneos; la relación inicial es descriptiva, no causal.
- Un solo año limita el análisis temporal.
