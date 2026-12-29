# Complementos de la Fase 2 — Cusco 2025

## Comparación territorial

Se utiliza el gasto de inversión definido como proyectos (TIPO_ACT_PROY contiene PROYECTO), ejecutado por gobiernos locales, con el PIM y devengado anual del MEF. La tasa agregada es suma del devengado dividida por suma del PIM, no el promedio simple de tasas municipales. Se proporciona también el promedio municipal para compararlo con el tablero original. Perú incluye Cusco; la categoría Resto del Perú lo excluye.

La comprobación independiente de los archivos originales produjo una tasa agregada de Cusco de 83.93 %, nacional 73.04 % y resto del país 71.78 %. La diferencia Cusco–Perú es 10.89 puntos porcentuales. Es una comparación descriptiva, no causal. Los montos de Cusco coinciden con la base de la Fase 1.

## Mapa

Se agregan las 116 municipalidades a sus 13 provincias mediante los cuatro primeros dígitos del UBIGEO. Se calcula Devengado/PIM con los montos acumulados por provincia. El script genera el shapefile a partir de los límites referenciales de INEI obtenidos mediante el paquete geoperu y verifica las 13 correspondencias. La geometría puede corresponder a una referencia anterior a 2025; los indicadores económicos corresponden a 2025. Fuente cartográfica y versión se registran al ejecutar.

## Duplicados

Se revisó el archivo original de gasto de 2025: no se encontraron filas completas idénticas en los registros de Cusco revisados; 31 622 filas repetidas surgen al comparar solamente las columnas seleccionadas por la Fase 1. Por tanto, no se consideran evidencia suficiente para eliminar registros económicos: pueden diferir en dimensiones que no se conservaron. Se mantiene el criterio de la primera entrega.

## Ejecución

Los resultados tabulares incluidos se calcularon independientemente con Python sobre los archivos aportados y la población corregida. Para reproducirlos y generar las imágenes en R, ejecutar los dos scripts nuevos desde la raíz del proyecto. Los scripts de R no se pudieron ejecutar en el entorno de preparación (R no instalado). El mapa requiere una descarga de geoperu/INEI y confirmar que se generan 13 polígonos. El shapefile no está incluido hasta ejecutar el script.
