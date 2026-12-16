# Excel para el análisis de datos — Máster PGPE

Álvaro Briz-Redón · Departamento de Estadística e Investigación Operativa · Universitat de València · Curso 2026–2027.

Seminario de tres horas. El objetivo es analizar datos con Excel y combinarlo con R para tareas estadísticas específicas y generación automática de informes.

## Antes de comenzar

1. Descargar y descomprimir el repositorio completo. No abrir el ZIP como si fuese una carpeta de trabajo.
2. Abrir `Curso_Excel_Produccion_PGPE.pdf`. El archivo `.tex` permite editar la presentación (compilar dos veces con pdfLaTeX).
3. Se recomienda Excel de escritorio, con Herramientas para análisis activado. Algunas opciones, especialmente Hoja de previsión, varían entre versiones y sistemas operativos.
4. Instalar R y RStudio y abrir `Excel_R_PGPE.Rproj`. Instalar el paquete `openxlsx` una sola vez: `install.packages("openxlsx")`. Ejecutar los scripts por bloques, desde la raíz del proyecto. Si no se dispone de R, se pueden consultar los resultados ya calculados.

## Organización de la sesión

| Minutos | Contenido | Material |
|---|---|---|
| 0–15 | Preparación de los datos | Ventas |
| 15–50 | Tablas dinámicas e indicadores | Ventas, Pedidos |
| 50–80 | Descriptiva y contraste de Welch | Comparacion |
| 80–90 | Descanso | |
| 90–125 | Series temporales y evaluación | Semanas |
| 125–160 | Regresión lineal y diagnóstico en R | stackloss, script 01 |
| 160–180 | Automatización de informes | script 02 |

La distribución de tiempos es orientativa. Adaptar el número de ejercicios al tiempo disponible. Para comparar los cuatro métodos de previsión se necesita calcular previamente el suavizado exponencial del ejercicio 7 (alfa = 0.2).

## Datos

- `Data/ventas_seminario.xlsx`: **datos simulados** para docencia, 7.781 líneas, 3.089 pedidos, 12 productos, 3 países, 100 semanas completas (04/01/2010–04/12/2011). No se corresponden con transacciones reales. La hoja Ventas no contiene Total para que los alumnos lo calculen. Las hojas Pedidos, Comparacion y Semanas ya contienen los agregados correspondientes a los datos iniciales; no se actualizan automáticamente si se modifican los datos originales. Comparacion incluye dos columnas de longitudes distintas (UK 1.704, Francia 772); seleccionar únicamente las celdas no vacías en cada contraste. Los precios se expresan en libras.
- `Data/stackloss.xlsx`: datos reales de `datasets::stackloss` (21 observaciones), de un proceso industrial de oxidación de amoníaco. Referencia: Brownlee, K. A. (1965), *Statistical Theory and Methodology in Science and Engineering*, 2.ª ed. Wiley.
## Scripts

| Script | Finalidad | Salida |
|---|---|---|
| 01_Diagnostico_regresion.R | Regresión lineal múltiple, residuos, Mahalanobis y Cook, análisis de sensibilidad | Resultados/diagnostico_generado.xlsx |
| 02_Generacion_informe.R | Agregación y exportación de indicadores por país, producto y semana | Resultados/informe_ventas.xlsx |
| 03_Series_temporales.R | Comparar previsiones ingenua, media de 4 semanas, suavizado exponencial simple y regresión lineal | Resultados/prevision_R.xlsx |

Los scripts no modifican la base de origen. Se han escrito para R + openxlsx; no han podido ejecutarse en el entorno de creación del repositorio, que no dispone de R. Los resultados de referencia sí se han calculado y comprobado de forma independiente con Python.

## Resultados de referencia

`Resultados/soluciones_ventas.xlsx` contiene resúmenes por país y producto, descriptiva, contraste de Welch bilateral y evaluación de los cuatro métodos (con fórmulas). La pestaña Prevision sigue la disposición de columnas indicada en las diapositivas. El suavizado exponencial simple usa alfa = 0.2; ETS se menciona como otra funcionalidad de Excel, sin ejercicio específico.

`Resultados/diagnostico_stackloss.xlsx` incluye el diagnóstico y los coeficientes del ajuste, calculados de forma independiente, y permite seguir el seminario sin ejecutar el script 01. El resultado que genera R puede presentar pequeñas diferencias de redondeo o de formato.

## Material adicional

- `Material_adicional/Excel_y_R.md`: guía breve actualizada de openxlsx (lectura, escritura, estilos y plantillas).
- `Material_adicional/Excel_y_R_original.pdf`: material del curso anterior; usar la guía actualizada para los argumentos de lectura/escritura.
- `Material_adicional/serie_temporal_plantilla.xlsx`: plantilla original de airquality, para práctica adicional de imputación; no necesaria para la sesión principal.
- `Material_adicional/Ejercicios_complementarios.md`: actividades opcionales, incluido un pequeño dashboard de indicadores.

`Resultados/informe_ventas_ejemplo.xlsx` contiene una versión precalculada del informe de ventas, útil si el script 02 no se puede ejecutar durante la sesión. `Plantillas/informe_ventas_plantilla.xlsx` sirve para el ejemplo de actualización de plantillas de la guía Excel y R.
