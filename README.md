# Código del TFM: estructura latente de carteras de Wikifolio

Este repositorio reúne el código y la documentación del Trabajo de Fin de Máster sobre la estructura latente de las carteras de Wikifolio. Incluye la recogida de datos, el análisis principal, los análisis complementarios y la preparación de las figuras.

**Repositorio:** https://github.com/vitorrochabr/tfm-wikifolio-anexos

**Disponibilidad de datos:** la base de datos no se publica como parte de esta entrega. Tampoco se incluyen los JSON de las carteras, los identificadores de los gestores, los modelos serializados ni los resultados individuales. El código y la documentación se comparten para describir los procedimientos empleados; su ejecución completa requiere los insumos originales, que no forman parte del repositorio.

## Estructura y directorio de trabajo

```text
analisis/principal/                      # scripts 00 a 12 y funciones
  recolecta_2026_10_28/                  # código de la recogida definitiva
  COMPLEMENTARES_2026-10-30/
    01_G2_G3_G7/                        # arranques, bootstrap, mitad reutilizada
    02_G4_G10/                          # los mismos pasos en G4 y G10
    03_Capital_atencao/                 # segunda etapa de los cinco G
  externo/                             # dos rectas; fuente GPL-3
figuras/                               # presentación desde objetos guardados
documentacion/                         # versiones, semillas y procedencia
```

La recogida está dentro de la raíz analítica para conservar sus rutas relativas originales. Antes de ejecutar R, establecer como directorio de trabajo `analisis/principal`. No utilizar el directorio del módulo complementario como directorio de trabajo.

## Dependencias y entorno registrado

R 4.6.0. Dependencias directas: data.table, mclust, clustvarsel, MASS, car, sandwich, lmtest, emmeans, mgcv, clue, ggplot2, jsonlite, httr y xml2. Para las figuras se usan también scales y ragg. Los archivos de sessionInfo de las ejecuciones finales se conservan en `documentacion/entorno`; las versiones históricas de los paquetes adicionales se consultan allí. statuser no estaba instalado: el script 12 usó el código fuente 0.3.1 incluido en `externo`.

| Componente | Versión registrada |
|---|---|
| R | 4.6.0 |
| mclust | 6.1.3 |
| clustvarsel | 2.3.5 |
| MASS | 7.3-66 |
| sandwich | 3.1-3 |
| lmtest | 0.9-40 |
| emmeans | 2.0.4 |
| mgcv | 1.9-4 |
| data.table | 1.18.6.1 |
| ggplot2 | 4.0.3 |
| statuser | No usado como paquete; fuente vendorizada 0.3.1 |

## Orden de ejecución

1. **Recogida histórica:** `source("recolecta_2026_10_28/INICIAR_DIA_28.R")`. Integra búsqueda, piloto y recogida. También existen entradas 01–04 para las fases. La campaña definitiva fue el 28/10/2026, con creación hasta el 28/10/2023. Ejecutar nuevamente la recogida consulta las páginas actuales y obtiene valores de otra fecha; no reproduce las observaciones históricas. La configuración de fechas se conserva como parte del código histórico.

2. **Análisis principal:** con la base de trabajo en `datos/recolecta_2026-10-28/colecta/datos_elegibles.csv`, ejecutar 01, 02 y 03–12 en orden desde la raíz analítica. Los 00 son configuración y auxiliares; no son doce pasos previos. El 02 consulta páginas públicas; las copias históricas son necesarias para la validación exacta. Cada ejecución crea una subcarpeta fechada de `resultados` y guarda configuración, sessionInfo, tablas y objetos RDS.

3. **Complementarios:** preparar entradas de 01_G2_G3_G7 y ejecutar `Rscript COMPLEMENTARES_2026-10-30/01_G2_G3_G7/ejecutar.R 1`, luego `2`, luego `3`; repetir en 02_G4_G10. Después preparar las entradas de 03_Capital_atencao y ejecutar su `ejecutar.R`. Los modelos de exploración ya estimados son la fuente de la clasificación. Estos módulos documentan los diagnósticos, el bootstrap, la reestimación en la mitad reutilizada y la segunda etapa de las soluciones complementarias.

4. **Figuras:** requieren exclusivamente los objetos derivados guardados. Véase `figuras/README.md`; no ejecutan ajustes estadísticos.

## Alcance de la reproducción

La ausencia de datos y checkpoints es deliberada: este repositorio no se ejecuta completo por sí solo. Los preparadores complementarios conservan los nombres de las ejecuciones originales, sus verificaciones de tamaño, versión y firmas. Para repetir exactamente esa cadena se necesitan los objetos y manifiestos históricos originales. Una ejecución nueva genera marcas de tiempo y firmas propias; sus rutas de entrada y manifiestos deben corresponder a las salidas de esa ejecución.

Las correcciones de rutas públicas se enumeran en `documentacion/MANIFIESTO_CODIGO.csv`; no cambian las expresiones de cálculo. Se excluye el auxiliar anterior de julio `00_preparar_datos_con_gestor.R`, que no participó en la recogida definitiva.

Los módulos conservan la fecha 30/10 de especificación. La segunda etapa complementaria se ejecutó el 02/11; su etiqueta de carpeta no es una fecha de ejecución ni una nueva recogida. La mitad de confirmación ya examinada se reutilizó de forma exploratoria. Los resultados complementarios no sustituyen los resultados principales.

## Scripts principales y productos

| Archivo | Función | Productos |
|---|---|---|
| `00_auditoria_investibilidad.R` | Concordancia entre certificados, búsqueda y capital | Tablas de auditoría |
| `00_clustvarsel.R` | Comprobación de indicadores basada en modelos | Resultado de clustvarsel en el 03 |
| `00_configuracion.R` | Parámetros, indicadores, semillas y poblaciones | Configuración común |
| `00_funciones.R` | Funciones de estimación, clasificación y exportación | Funciones compartidas |
| `00_informe_validacion.R` | Informe de la validación de campos y horizontes | Informe de validación |
| `00_validacion_web.R` | Lectura de páginas y extracción para la validación | Funciones de validación |
| `01_auditoria_datos.R` | Auditoría, plausibilidad y estados observados | datos_clasificados.rds; tablas |
| `02_releer_paginas_guardadas.R` | Lectura de copias locales de la validación | Comparación con páginas guardadas |
| `02_validacion_extraccion.R` | Validación aleatoria y extrema de la extracción | JSON y comparación de 40 fichas |
| `03_division_y_transformacion.R` | División por gestor, muestra analítica y transformación | division.rds; clustvarsel; correlaciones |
| `04_lpa_exploracion.R` | Rejilla de modelos y selección principal | lpa_exploracion.rds; criterios |
| `05_blrt.R` | BLRT auxiliar dentro de la familia seleccionada | blrt.rds |
| `06_estabilidad_bootstrap.R` | Reamostrado por gestor y estabilidad Jaccard | bootstrap.rds; 100 réplicas |
| `07_kmedias.R` | Comparación descriptiva con K-medias | kmedias.rds; ARI |
| `08_confirmacion.R` | Reestimación y selección en la mitad reservada | confirmacion.rds |
| `09_multiverso.R` | Siete alternativas y sensibilidad sin pérdida máxima | multiverso.rds |
| `10_descripcion_perfiles.R` | Centroides, metadatos y representación | perfiles.rds; HJ-Biplot; MclustDR |
| `11_variables_distales.R` | BCH y modelos de capital y atención | distales.rds; contrastes; IC |
| `12_riesgo_rentabilidad.R` | Relación entre volatilidad y rendimiento | riesgo_rentabilidad.rds; dos rectas |
| `ejecutar_en_orden.R` | Ejecución secuencial de la cadena principal | Salidas sucesivas de los scripts |

Las semillas base y sus valores derivados se enumeran en los CSV de `documentacion`. La corrección BCH se calcula con las probabilidades de todas las carteras activas analíticas antes de restringir la población del desenlace.

## Licencia y autoría

GPL-3.0; texto completo en `LICENSE`. Se conserva la atribución y la licencia del código de Simonsohn en `licencias/TERCEROS.md`. La licencia del código no autoriza por sí misma la redistribución de datos del portal. No se incluyen nombres civiles de gestores ni tablas que permitan identificarlos.

Los scripts que utilizan los insumos derivados de la comparación de reglas (`REGLAS_DESCRIPTIVAS.rds`, `TABLA_REGLAS_DESCRIPTIVA.csv` y el diagnóstico de veinte arranques) conservan las rutas históricas bajo `documentacion/insumos_derivados`. Estos insumos no se incluyen en la entrega pública. Las entradas necesarias para preparar las figuras se describen en `figuras/README.md`.
