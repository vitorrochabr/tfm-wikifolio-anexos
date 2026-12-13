# Segunda etapa exploratoria: capital y atención

**Especificación del 30/10/2026, antes de ejecutar los nuevos modelos distales.** El autor solicitó comparar capital y atención en los nuevos G y reunir las exploraciones relacionadas. Después transmitió la especificación de Claude para G3; esta se incorpora a la misma ampliación. La base sigue siendo la recogida del 28/10/2026.

## Alcance

- G2, G3, G4, G7 y G10: segunda etapa exploratoria con modelos originales del 04, sin reestimar perfiles. G9 se exporta del 11 principal ya concluido como referencia, sin recalcularlo.
- G3: se aplican las mismas reglas operacionales de referencia, H1 y H2 del 10/11. En los demás G se presentan comparaciones descriptivas, sin asignarles nuevos perfiles de hipótesis.
- Todo es exploración posterior. Las fallas de estabilidad de cada G se conservan y acompañan su interpretación; la segunda etapa no convierte en estables las particiones anteriores.

## Reglas de G3, fijadas sin utilizar los desenlaces para nombrar los perfiles

Referencia = perfil modal más numeroso. H1 = máximo de la media de z(V_3y) y -z(Drawdown), con centroides ponderados por las probabilidades originales. H2 = máximo de mediana(P_3y)/mediana(V_3y), por asignación modal.

El script de preparación calcula estas reglas. En los objetos originales de G3 resultan **referencia perfil_1, H1 perfil_3 y H2 perfil_1**. H2 coincide con la referencia y su contraste no se estima; se registra explícitamente. La familia de hipótesis contiene solamente H1/referencia en cada variable y mitad. Con un solo contraste Holm no modifica el p. La información del perfil asociado a H2 queda en la familia descriptiva de todos los pares y en las tablas.

No se redefine H2 buscando otro perfil ni se elige la referencia en la mitad reutilizada. Los perfiles y referencia se conservan de exploración a réplica.

## Poblaciones y estimaciones, iguales a las del 11

1. Presencia de capital: principal entre las carteras con certificado emitido identificado (incluye las 49 en cierre); todas las carteras de esta segunda etapa como sensibilidad.
2. Cuantía: log del capital entre carteras con capital positivo; razones de medias geométricas en los modelos.
3. Watchlistings: modelo binomial negativo en los grupos observados de la segunda etapa.
4. BCH: proporciones y medias sin covariables. Calibración con todas las activas analíticas de cada mitad, incluido el componente de ruido, antes de restringir a certificados o capital positivo. Los estados observados se presentan separadamente por asignación modal.
5. Modelos por atribución modal con edad y covarianza agrupada por gestor: logit, lineal en logaritmos y binomial negativo. Volatilidad nula y pérdida extrema entran como estados observados; el ruido queda fuera de estos modelos y se describe aparte.

La segunda etapa incluye las carteras activas con indicadores completos y los estados observados de cada mitad. No incorpora las activas excluidas por faltantes del LPA. Las cuotas descriptivas de capital y watchlistings declaran ese universo y sus denominadores; incluyen estados y ruido en el reparto total, sin tratarlo como un contraste inferencial.

## Multiplicidad

Para G3, familia de hipótesis separada: único contraste H1/referencia por variable y mitad; sin contraste H2/referencia cuando coinciden. Todos los pares entre perfiles y estados forman otra familia descriptiva con Holm dentro de cada variable/modelo, mitad y G. La sensibilidad de presencia en todas las carteras es una especificación separada.

Los IC de los pares usan Bonferroni para la misma familia; no se llaman «IC de Holm». Las razones de H1 son perfil H1 / referencia. Los pares descriptivos indican expresamente primer grupo / segundo grupo del contraste. No hay control global de multiplicidad entre todos los G, mitades y modelos; no se proclama una nueva familia confirmatoria global.

## Intervalos y réplica

Se reutilizan las cien remuestras por gestor ya estimadas para cada G, con las probabilidades y etiquetas alineadas; no se vuelve a ajustar ningún LPA ni se generan nuevos sorteos. Se recalculan los pesos y las medias BCH dentro de cada remuestra. Intervalos percentiles 2,5–97,5% solo en exploración, como en el 11. Se guardan denominadores válidos, fallos y valores/límites fuera del dominio sin truncarlos.

La otra mitad se clasifica con cada modelo original de exploración. No se utilizan las etiquetas locales de la reestimación fija de la etapa 03 ni se recalculan referencia/H1/H2. Es réplica exploratoria en una mitad ya utilizada, sin nuevos intervalos bootstrap para esa mitad.

## Ejecución

Nuevo atajo central `04_Capital_atencao_todos_Gs.cmd`. Guarda checkpoints de exploración, cien cálculos BCH y réplica por G. Conserva modelos, tablas de pares, hipótesis de G3, tamaños muestrales, advertencias y estados de convergencia/no estimabilidad. Se reanudan tareas pendientes, sin reemplazar errores registrados para obtener resultados favorables.

No se modifica el 11 principal ni se repite el 12, que no depende de los perfiles. Los scripts y documentos históricos permanecen byte a byte tras la reorganización, con caminos antiguos como enlaces de compatibilidad y verificación de 1.122 archivos por MD5.
