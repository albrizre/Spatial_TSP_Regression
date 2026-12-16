# Ejercicios complementarios

## 1. Pequeño panel de indicadores en Excel

1. A partir de Ventas, crear una tabla dinámica con facturación mensual por país y un gráfico de líneas.
2. Crear otra tabla con unidades vendidas por producto y un gráfico de barras.
3. A partir de Pedidos, calcular el número de pedidos y el importe medio por país.
4. Reunir gráficos e indicadores en una hoja Panel. Añadir segmentadores a las tablas que comparten el mismo origen. Las tablas basadas en Pedidos requieren sus propios filtros si no se ha creado un modelo de datos común.
5. Explicar en dos frases qué diferencias hay entre los países según facturación e importe medio por pedido.

## 2. Serie temporal y datos ausentes

Abrir `Material_adicional/serie_temporal_plantilla.xlsx`, con datos de `airquality`. Localizar los datos faltantes de cada variable. Comparar media global e interpolación lineal para huecos internos, si los hay; distinguir valores faltantes de ceros. En R, `approx()` puede interpolar observaciones interiores usando sus índices temporales (no usar observaciones posteriores al periodo de entrenamiento para evaluar una previsión). No imputar automáticamente si no se conoce el mecanismo de ausencia.

## 3. Previsiones en R

Ejecutar el script 03. Comparar los MAE de los cuatro métodos con un mismo periodo de evaluación. Repetir con otra fecha de corte. El suavizado exponencial simple no incluye tendencia ni estacionalidad; no equivale necesariamente a ETS de Excel.
