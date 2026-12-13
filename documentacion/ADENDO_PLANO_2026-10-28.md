# Adenda: campaña íntegra del 28/10/2026

Decisión del autor registrada y preparada el 27/10/2026, antes de la nueva
búsqueda, del nuevo piloto y de la nueva recogida. Zona horaria de referencia:
Europe/Budapest. Esta adenda sustituye las decisiones de fecha y campaña de
la adenda del 27/10; conserva su historial y las decisiones analíticas previas.

## Decisión y universo

El autor ha decidido recoger toda la base candidata a definitiva durante una
sola fecha civil: 28 de octubre de 2026 en Budapest. Se ha detenido normalmente
la campaña del día 27, con 3.622 carteras guardadas y cero fallos. Sus archivos
y los de la campaña anterior se conservan como auditoría y material técnico;
no se reutilizan sus observaciones para completar la base del día 28.

La búsqueda pública se repetirá durante el día 28, incluyendo carteras no
invertibles y carteras nuevas que hayan alcanzado tres años. Se fija el corte
de creación en el 28/10/2023 inclusive, confirmado en la ficha de cada cartera.
El total del día 28 todavía no se conoce: no se traslada automáticamente el
recuento de 28.582 de la búsqueda del día 27. Se deduplican los símbolos y se
contrasta su recuento con el total global que informa la búsqueda pública.
Los símbolos antiguos ausentes quedan separados sin atribuirles un motivo.

## Ejecución y límite de fecha

La campaña se guarda separadamente en
RStudio/TFM_R/datos/recolecta_2026-10-28. Sus scripts están en
RStudio/TFM_R/recolecta_2026_10_28. Un único punto de entrada ejecuta, en orden,
la búsqueda, un piloto técnico nuevo de 40 carteras y la recogida completa.
No se ha programado un inicio automático. El autor lo ejecutará a partir de
las 00:01 del 28/10, hora de Budapest. Un iniciador de doble clic permite
ejecutar las tres etapas sin introducir comandos adicionales.

Se mantiene el acceso secuencial sin pausa adicional, sin paralelismo. Se
conservan los límites de reintentos y la parada ante rechazo del portal. No
se eluden bloqueos. Doce horas es un objetivo operativo, no una duración
garantizada; el ritmo observado determina la estimación restante.

Por indicación posterior del autor, no se programa el inicio ni se establece
una barrera de calendario o una parada automática a medianoche. Se retiró
esa implementación durante la preparación, antes de cualquier consulta de
esta campaña. El autor iniciará y supervisará la ejecución manualmente.
El piloto 02 se ejecuta completo: 40 carteras nuevas, seguido de la recogida
completa. Las marcas temporales permiten comprobar la ventana efectiva al
cerrar. Una interrupción puede retomarse con la cache de esta campaña;
la fecha real siempre queda registrada.

## Qué significa una sola fecha

Se mantiene para cada cartera el instante UTC de consulta.
El día 28 de Budapest comprende desde el 27/10 a las 23:00 UTC
hasta antes del 28/10 a las 23:00 UTC. Por tanto, una fecha UTC que muestre 27
al inicio no significa que se haya consultado en el día 27 local.

La fecha común corresponde a la captura. No implica observación simultánea
de todas las carteras ni acredita un cierre de mercado común de todas las
métricas publicadas. Se conservan las marcas temporales y la ventana efectiva;
no se modifica una fecha para aparentar simultaneidad. Si la recogida no
termina ese día, se documenta su estado incompleto y el autor decide la
siguiente campaña antes de mezclar fechas.

## Alineación del texto con el código: clustvarsel

El 27/10/2026 se comprobó que el código aún no incluía clustvarsel y se
preparó inicialmente un recorte del texto. El autor aclaró después que desea
conservar la comprobación prevista y solicitó implementarla. Esa instrucción
posterior sustituye la propuesta de retirar la subsección 3.6.3, el párrafo P2
de la sección 4.4 y la fila del paquete en la tabla de software: los tres se
mantienen. Los recortes anteriores quedan como historial superado.

Se incorpora al final de 03_division_y_transformacion.R la función auxiliar
de 00_clustvarsel.R. Se aplica clustvarsel a los cuatro indicadores
transformados y estandarizados de la mitad de exploración, con G = 1:8,
búsqueda greedy forward-backward y semilla 20010536. Las familias gaussianas
son las 14 registradas en la configuración. La búsqueda puede inicializar el
agrupamiento jerárquico con hasta 2.000 filas; el ajuste posterior usa toda la
mitad de exploración. No interviene la confirmación ni las variables distales.

Es una comprobación, no una regla de decisión: guarda las variables que
conserva o descarta, las diferencias de BIC de sus pasos, el objeto completo,
las opciones, las versiones y un informe. No modifica el vector de cuatro
indicadores del LPA ni su regla de elección de perfiles. Una discrepancia se
informa y discute. Esta comprobación usa mezclas gaussianas estándar sin el
componente de ruido uniforme del modelo principal; no se presenta como una
validación idéntica de ese modelo. Se conserva el estado aleatorio y las
opciones de mclust para no alterar los pasos posteriores. La comprobación no
forma parte de la descarga del día 28: se ejecutará en el 03 analítico, una
vez auditada e integrada la base definitiva.

## Población de la primera parte del capital y metadatos descriptivos

Antes de interpretar el dominio del capital, el script 01 cruza
Investible_busqueda con capital positivo, cero y no evaluable, manteniendo
los estados desconocidos y sin mezclar capital negativo con cero. Exporta
el cruce general y por estado, y las carteras con capital positivo pero
marcadas como no invertibles. Añade un contraste con Certificado_ConISIN y
conserva en los casos los campos de ISIN, emisión y fechas disponibles.
Las discrepancias se revisan antes del 03; no se recodifica el campo ni se
excluyen carteras automáticamente. Ausencia de contradicciones no demuestra
equivalencia entre investibilidad actual y certificado emitido.

El 27/10/2026 el autor trasladó la decisión acordada con Claude: la primera
parte del capital se estima entre las carteras invertibles, tanto en la
proporción BCH como en el logit con edad, y se repite con todas las carteras
como sensibilidad. Se aplica en exploración y en la réplica de confirmación,
manteniendo la referencia de exploración y las familias de Holm ya fijadas.
La segunda parte, entre carteras con capital positivo, y los watchlistings
conservan sus poblaciones y modelos anteriores.

En BCH se calcula la matriz de pesos con todas las carteras activas
clasificadas de la mitad, sin filtrar primero por investibilidad. Solo la
media del indicador de presencia de capital se restringe a las invertibles.
En cada remuestra por gestor se sigue el mismo orden, conservando las
multiplicidades. La sensibilidad con todas usa esos mismos pesos. Se
registran las poblaciones y los casos con investibilidad ausente; una
ausencia no se convierte en no invertible. Si la referencia fija no tiene
observaciones en el dominio principal, se informa que ese logit no es
estimable sin sustituirla ni cancelar los otros modelos.

El script 10 añade la proporción de carteras con sello Real Money y la
mediana de la posición en el ranking por perfil modal y por estado, como
descripción de la exploración. La proporción usa los sellos observados y
expone su denominador y los ausentes; para el ranking se usan posiciones
positivas finitas, no el score. La tabla por estado comprende todas las
carteras de exploración de cada estado, incluidas las activas excluidas
del LPA. No se añaden hipótesis ni indicadores al modelo de perfiles.

## Integración y cierre

El parser de métricas y la whitelist se mantienen. Los cuatro indicadores del
LPA siguen siendo P_3y, V_3y, Drawdown_3y y BetaSP_3y, con identificación por
UUID, sección y horizonte. Drawdown_Max permanece separado. Los campos extra
no añaden indicadores ni hipótesis automáticamente. Se mantienen los cuatro
alineamientos ya aprobados y las comprobaciones de integración de la adenda
anterior, incluidos Trader_ID y el criterio de estados observados.

El piloto técnico no sustituye la validación visual de 30 carteras aleatorias
y 10 extremas prevista en el plan. Al cerrar se auditarán universo, fechas,
fallos, duplicados, elegibilidad, faltantes, moneda y correspondencia de los
campos. Los recuentos efectivos se registrarán como resultados, no como
decisiones supuestamente conocidas antes de la recogida. No se ha estimado
ningún modelo final; los capítulos LaTeX originales y el Overleaf se conservan
sin cambios. La propuesta anterior de recortes del texto queda superada por
la implementación solicitada; no debe aplicarse a los capítulos vigentes.

## Registro posterior a la recogida: decisión del 28/10/2026

La recogida terminó con 28.587 carteras, sin fallos ni pendientes, observadas
entre las 00:05:29 y las 11:42:56 del 28/10 en Europe/Budapest. Estos son
resultados de la auditoría, no decisiones conocidas antes de la recogida.
Se conserva cada JSON y su hora UTC; no se mezclan valores de otras rondas.

La inspección individual de 38 carteras con capital positivo e
Investible_busqueda=FALSE mostró en todas un certificado y el aviso de
cierre en curso, con Status_Codigo=155. La base contiene 49 carteras con ese
código y certificado identificado: 38 con capital positivo, nueve con cero
y dos con capital negativo, que se trata como faltante conforme al plan.
La renovación cada 90 días corresponde al sello Real Money, no al estado de
investibilidad. El capital mostrado se refiere a certificados en circulación,
no a la suma histórica de aportaciones.

El autor decide incluir las 49 junto con las demás carteras con certificado
en la población principal del capital, sin crear otro grupo de comparación.
Se precisa operativamente el término invertible del análisis como
Certificado_ConISIN=TRUE: son 9.288 carteras, frente a 9.239 actualmente
invertibles en la búsqueda. No se modifica Investible_busqueda. La regla
usa la existencia del certificado en toda la base, nunca Capital>0 como
criterio de inclusión. La proporción BCH y el logit de presencia aplican esta
definición; se mantiene la sensibilidad con todas. Los pesos BCH se calculan
antes del filtro. La cuantía positiva, los watchlistings y los cuatro
indicadores del LPA no cambian por esta decisión. Capital cero o ausencia
de certificado no se consideran ruido ni motivos automáticos de exclusión
del LPA.

La configuración analítica pasa al CSV elegible de la ronda del 28/10, con
fecha de referencia 2026-10-28 y agrupación por Trader_ID. Para los estados
observados se integra Drawdown_Max como pérdida histórica; el indicador
del LPA permanece en Drawdown_3y. Así se implementa la distinción ya
registrada en la adenda del 25/10, sin sustituir ambos horizontes entre sí.
Cada gestor se asignará a una sola mitad, con todas sus carteras; no se
duplicarán las carteras en exploración y confirmación.

Se han probado la lectura y las reglas con datos reales y casos artificiales,
y se ejecuta de nuevo el 01. Antes del 03 quedan la validación de 30 carteras
aleatorias y 10 extremas y la revisión de los avisos de plausibilidad. Esta
decisión es posterior a conocer las descriptivas de la nueva base y anterior
al sorteo definitivo y a cualquier estimación final. No se presenta como
prerregistro anterior a la recogida. Los cambios de los capítulos LaTeX quedan
a cargo del autor con Claude.
