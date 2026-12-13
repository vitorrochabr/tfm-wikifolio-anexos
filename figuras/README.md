# Figuras desde resultados guardados

Ejecutar desde `analisis/principal`. Los scripts de `fuentes` conservan las expresiones originales de presentación y solo cambian el prefijo relativo `../../GPT output/` por `../../figuras/fuentes/`.

1. `Rscript ../../figuras/fuentes/pacote_redacao_cap3_cap4_2026-10-31/extraer.R` lee los objetos históricos ya guardados y genera el paquete intermedio; no ajusta modelos. Su guardia impide reemplazar una extracción ya existente.
2. `Rscript ../../figuras/fuentes/figuras_cap4_16cm_2026-11-02/generar_figuras.R` utiliza ese paquete, la descomposición HJ recuperada y las elipses guardadas, además de los objetos complementarios de G3, para la presentación común del capítulo 4.
3. `Rscript ../../figuras/fuentes/figuras_06_risco_revisadas_2026-11-02/generar_riesgo.R` dibuja las rectas desde coeficientes guardados, sin volver a ajustar GAM ni regresiones.
4. `Rscript ../../figuras/01_mclustdr_guardado.R` representa MclustDR mediante álgebra de los parámetros gaussianos del modelo original. Excluye el ruido como el script 10. No ejecuta EM ni reestima la mixtura; reproduce el 91,62 % de separación de las dos primeras direcciones.

Los insumos RDS y datos individuales se excluyen de este repositorio. Se necesitan las salidas históricas autorizadas en las rutas declaradas para ejecutar estas exportaciones. No se proporciona un GAM reconstruido: ese objeto no fue serializado en la ejecución original.
