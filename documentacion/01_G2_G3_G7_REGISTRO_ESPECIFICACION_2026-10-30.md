# Registro técnico — exploración posterior de soluciones fijas

**Fecha:** 30/10/2026. **Estado:** código preparado y comprobado con datos artificiales, antes de ejecutar los análisis complementarios reales. Especificación autorizada por el autor a partir del registro de desviaciones comunicado por Claude y pegado en el chat. Este archivo documenta la implementación; no reemplaza el plan principal ni afirma una prerregistración ciega.

## Soluciones y procedencia

G = 3 es la candidata; G = 2 y G = 7 son comparaciones. Se recuperan los modelos ya guardados en la exploración original del 04 (`20261029_103248083487`). Los tres pertenecen a la familia VVV y tienen componente de ruido. No se seleccionan de nuevo G ni la familia.

Se conservan las cuatro columnas P_3y, V_3y, Drawdown y BetaSP, sus transformaciones y la división fija por gestor del 03. Las matrices tienen 12.333 y 12.638 observaciones. La copia de continuidad del 03 contiene la misma división original. El manifiesto fija las rutas concretas y sus hashes, sin usar búsquedas de «último resultado» en la ejecución complementaria.

## 1. Diagnóstico de inicializaciones

Veinte subconjuntos originales por solución, semilla EM 20010531 + número de partida, tamaño 2.000 entre candidatos no inicializados como ruido. Se comprueba que los subconjuntos regenerados coinciden exactamente con los guardados. Se conservan el ruido inicial y Vinv originales.

Para cada partida se guardan el modelo, BIC, log-verosimilitud, ΔBIC y ARI respecto al mejor de las veinte; además se informa ΔBIC y ARI respecto a la solución original del 04. Esta última sigue siendo la referencia en las etapas posteriores. No se redefine la tolerancia de 0,01 BIC ni la mayoría (> 10 de 20). Fallos y advertencias permanecen visibles.

## 2. Bootstrap por gestor

Cien sorteos con reposición de la lista de gestores de exploración, con semillas 20010532 + número de remuestra. Se mantienen todas las carteras de cada gestor sorteado y su multiplicidad. Se aplica una inicialización por remuestra, igual que en el 06; por ello la variación combina muestreo y optimización. Los sorteos y subconjuntos iniciales son comunes a los tres G.

Las etiquetas gaussianas se alinean por máxima superposición con la solución original correspondiente; el ruido queda como 0. Jaccard se calcula sobre las carteras presentes, cada ID una vez. El ajuste, las probabilidades alineadas y los centroides conservan las multiplicidades. Se almacenan IDs, gestores sorteados, subconjuntos, modelos, mapa de etiquetas, probabilidades, centroides y Jaccard.

La lectura se basa en el Jaccard medio por perfil: ≥ 0,75 estable, < 0,50 disuelto, resto intermedio. Se muestran cien intentos y el número de ajustes/Jaccards válidos; no se sustituyen intentos fallidos por sorteos nuevos.

## 3. Reestimación fija en la mitad ya utilizada

Se predicen las 12.638 carteras mediante cada modelo original de exploración y se reestima el mismo G/familia con veinte inicializaciones. Se conserva la regla MCD (centro, covarianza y corte) estimada en exploración y su Vinv; no se vuelve a estimar el MCD, la transformación ni la división.

Se escoge el mayor BIC válido dentro de cada G/familia fija. No se buscan otros G ni se descartan soluciones por tamaños o AvePP para mejorar el resultado; esas características se informan. El ARI compara las dos particiones sobre las mismas carteras e incluye el ruido como etiqueta. Se informa también el ARI excluyendo el ruido de ambas, con su n. Referencia fijada: ARI ≥ 0,65.

Esta mitad ya se utilizó en el 08 y sus resultados eran conocidos al proponer los candidatos. Por tanto, la etapa es exploratoria posterior y no constituye una nueva validación independiente.

## Ejecución y separación

Tres accesos CMD, uno por etapa, con checkpoints por ajuste y resultados separados. No se editan los scripts 00–12 ni los resultados principales. No se incorpora el multiverso de reglas ni se altera el criterio principal de cuatro de siete. No se añaden análisis distales, hipótesis ni selección de umbrales en este módulo.
