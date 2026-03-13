# Evaluación de Asistencia a Sesiones

Este repositorio contiene el código y los resultados del análisis de asistencia a las sesiones de un programa. El objetivo es limpiar los datos de participantes, determinar la asistencia única por persona, identificar a los participantes con menor desempeño (menor número de asistencias) y visualizar la evolución de la asistencia.

## Archivos en este repositorio

*   `base.xlsx`: Base de datos original con la información de los participantes y su asistencia.
*   `Prueba.R`: Script de R que realiza todo el procesamiento y análisis.
*   `peor_desempeno.xlsx`: Archivo de resultados con la lista de los participantes que tuvieron el menor número de asistencias.
*   `README.md`: Este archivo, con la documentación del proyecto.

## Proceso de Análisis (Resumen del Script)

El script `Prueba.R` realiza los siguientes pasos:

1.  **Carga de librerías y datos:** Carga `readxl`, `tidyverse`, `stringr` y lee el archivo `base.xlsx`.
2.  **Limpieza de datos:**
    *   Define funciones para limpiar texto (nombres) y correos electrónicos, eliminando caracteres especiales, espacios extras y normalizando a mayúsculas/minúsculas.
    *   Limpia los valores de asistencia, convirtiendo `NA` o vacíos en `0`.
3.  **Consolidación de participantes únicos:** Agrupa por correo electrónico limpio para obtener un registro por persona, consolidando su asistencia (si una persona asistió en al menos una de las cuatro bases, se le asigna `1` en esa sesión).
4.  **Formato de nombre completo:** Crea una columna con el nombre completo en formato Title Case (capitalizado) y sin acentos.
5.  **Identificación del menor desempeño:** Calcula el total de asistencias por persona y filtra a aquellos con el mínimo de asistencias (en este análisis, 0 asistencias). Exporta estos resultados a `peor_desempeno.xlsx`.
6.  **Visualización:** Genera un gráfico de línea que muestra la evolución de la asistencia en las 5 sesiones.

## Cómo ejecutar el análisis

1.  Asegúrate de tener instaladas las librerías de R necesarias:
    `install.packages(c("readxl", "tidyverse", "stringr", "writexl", "ggplot2"))`
2.  Coloca todos los archivos de este repositorio en tu directorio de trabajo de R.
3.  Ejecuta el script `analisis_asistencia.R`.
4.  El script generará (o sobrescribirá) el archivo `peor_desempeno.xlsx` y mostrará el gráfico de evolución de asistencia.

## Resultados Clave

*   **Número total de participantes únicos:** 547
*   **Participantes con menor desempeño:** Se identificaron 123 participantes que no asistieron a ninguna sesión. La lista completa se encuentra en el archivo `peor_desempeno.xlsx`.
