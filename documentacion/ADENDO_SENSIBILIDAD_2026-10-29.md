# Adenda del 29/10/2026: sensibilidad sin Drawdown

Decisión autorizada por el autor y codificada antes de iniciar el script 04. El registro previo y la comprobación de ausencia de ejecuciones del 04 están en `../../GPT output/sensibilidade_sem_drawdown_2026-10-29/antes.rds` y `CONTINUIDAD_RESULTADOS.json`. Los registros de fecha se expresan en Europe/Budapest.

Se mantiene la regla general de redundancia, |rho de Spearman| > 0,85, pero se registra una excepción para V_3y y Drawdown_3y: en las 12.333 carteras de exploración su correlación fue -0,91576. Se mantienen ambos indicadores en la especificación principal por su distinción teórica (dispersión de rendimientos frente a caída máxima entre pico y valle), el conjunto de cuatro indicadores fijado previamente y la comprobación auxiliar de clustvarsel, que conservó los cuatro. Esta decisión es posterior a conocer las correlaciones de exploración, no un prerregistro anterior a observarlas. No se cambia el umbral para evitar reconocer la excepción.

Como comprobación adicional, el script `09_multiverso.R` reestima el modelo sin Drawdown:

- Mismas **12.333 carteras de exploración**, en el mismo orden y con los parámetros de transformación y estandarización guardados en el 03. No se recuperan casos excluidos por faltantes ni se usa la confirmación.
- Tres indicadores: **P_3y, V_3y y BetaSP**. La especificación principal mantiene los cuatro.
- Misma grade principal: **14 familias, G = 1:10, 20 puntos de partida**, semilla EM 20010531, inicialización con submuestra de hasta 2.000 y componente uniforme de ruido. Se aplica la misma regla de decisión, sin escoger una regla nueva según el resultado.
- La inicialización robusta del ruido y el hipervolumen se calculan en el espacio de tres indicadores, por el mismo procedimiento del 04. No se traslada indebidamente una covarianza de cuatro dimensiones a tres.
- Se informa **G seleccionado y ARI frente a la solución principal**, sobre las mismas carteras, incluyendo el ruido (etiqueta 0) como un grupo en el cálculo del ARI. No se filtran las observaciones asignadas a ruido.
- Se guarda aparte; **no cuenta entre las siete alternativas ni modifica el criterio de cuatro de siete**. No se comparan directamente los BIC de tres y cuatro dimensiones.

Esta comparación se ejecutará cuando corresponda el 09, después de disponer del resultado principal del 04. No se ejecuta una estimación adicional con datos reales para registrar esta adenda.

Salidas adicionales en la carpeta de resultados del 09:

- `sensibilidad_sin_Drawdown.rds`: ajuste, grade, regla, criterios, parámetros de inicialización del ruido, metadatos y asignaciones.
- `sensibilidad_sin_Drawdown_resumen.csv`: G, modelo, G principal, ARI, tamaño comparado y recuentos de ruido.
- `sensibilidad_sin_Drawdown_criterios.csv`: criterios por G.
- `sensibilidad_sin_Drawdown_asignaciones.csv`: ID y etiquetas de ambas soluciones.
- `SENSIBILIDAD_SIN_DRAWDOWN.md`: resumen legible.

## Continuidad de resultados ya calculados

El control de compatibilidad firma todos los scripts numerados, incluso los de pasos futuros. Por ello, cambiar únicamente el 09 haría que el cargador rechazase el 01-03 aunque sus cálculos no dependan de este cambio.

Se conservaron intactas las carpetas originales y se crearon copias explícitas de continuidad, con sufijo `20261029_020135663934_continuidad_sin_reestimacion`, en cada uno de los resultados del 01, 02 y 03. No son nuevas ejecuciones analíticas. Todos los archivos de resultados se copiaron byte a byte; el cambio de firma se documenta en sus metadatos, junto con la firma y los metadatos originales. La verificación solo admite como diferencia de código `09_multiverso.R`; los datos y los demás scripts deben seguir idénticos.

La división del 03 y sus transformaciones permanecen **idénticas y fijas**. No se repitieron ni el sorteo ni el clustvarsel. El cargador normal del 04 acepta la copia de continuidad verificada.

## Comprobaciones técnicas

Se comprobó el contrato de las 12.333 filas y los 20 arranques sin ajustar perfiles reales, se ejecutó una prueba con 300 observaciones artificiales y se comparó el flujo previo/nuevo con estimadores simulados: la tabla de las siete alternativas y el criterio de cuatro de siete quedaron idénticos. Las pruebas verifican el tratamiento de la etiqueta de ruido, la alineación por ID y el rechazo de faltantes inesperados. Los resultados artificiales no son resultados del TFM.

Evidencia: `../../GPT output/sensibilidade_sem_drawdown_2026-10-29/PRUEBAS_09.json` y `CONTINUIDAD_RESULTADOS.json`. Los cambios de redacción en LaTeX y la integración en el PDF del plan quedan a cargo del autor con Claude; esta adenda es el registro de la implementación ya fijada.
