# ==============================================================================

# Dependencias adicionales instaladas dentro del proyecto, sin modificar R global.
biblioteca_tfm <- file.path("bibliotecas_R")
if (dir.exists(biblioteca_tfm)) .libPaths(c(normalizePath(biblioteca_tfm), .libPaths()))
# 00_configuracion.R
# Parámetros comunes a todos los scripts. Las reglas reproducen el plan de
# análisis fechado (24/10/2026) y su adenda (25/10/2026).
# ==============================================================================

# --- Datos de entrada ---------------------------------------------------------
ruta_datos <- file.path("datos", "recolecta_2026-10-28", "colecta", "datos_elegibles.csv")
hoja_excel <- 1                                 # solo para Excel: número o nombre de la hoja
fecha_referencia <- as.Date("2026-10-28")

# Nombres de las columnas en el archivo de datos (izquierda: nombre interno;
# derecha: nombre en el archivo). Cambie solo la parte derecha si hace falta.
columnas <- c(
  id        = "Symbol",
  gestor    = "Trader_ID",
  P_1y      = "P_1y",
  P_3y      = "P_3y",
  P_5y      = "P_5y",
  V_1y      = "V_1y",
  V_3y      = "V_3y",
  V_5y      = "V_5y",
  Drawdown  = "Drawdown",
  BetaSP    = "BetaSP",
  Sharpe    = "Sharpe",
  Sortino   = "Sortino",
  RetRisk   = "RetRisk",
  Alpha     = "Alpha",
  Capital   = "Capital",
  Watch     = "Watch",
  Edad      = "Edad"
)
# Si la edad no está en el archivo pero sí la fecha de creación, indique aquí
# el nombre de esa columna; la edad se calculará en años hasta la fecha de
# referencia. Déjelo en NA si existe la columna Edad.
columna_fecha_creacion <- "Criacao"

# Decision del 28/10: invertible es el criterio ANALITICO de certificado
# emitido identificado, incluidas las carteras en cierre. El campo bruto
# Investible_busqueda conserva la investibilidad actual de la plataforma.
# No son indicadores del LPA; un metadato ausente sigue siendo NA.
columnas_metadatos <- c(invertible = "Certificado_ConISIN",
                       real_money = "RealMoney_Tag",
                       ranking_puesto = "Ranking_Puesto")

# --- Semillas -----------------------------------------------------------------
semilla_division   <- 20010530   # división en mitades por gestor
semilla_em         <- 20010531   # puntos de partida del EM
semilla_bootstrap  <- 20010532   # remuestras por gestor
semilla_kmedias    <- 20010533
semilla_multiverso <- 20010534   # sorteo de una cartera por gestor
semilla_validacion <- 20010535   # muestra de páginas para validar la extracción

# --- Estados de las carteras (tabla 3.5) --------------------------------------
umbral_volatilidad_nula <- 0.001   # V_3y < 0,1 %
umbral_perdida_extrema  <- -0.99   # perdida maxima historica <= -99 %; prioridad
columna_perdida_estado <- "Drawdown_Max"  # distinta del Drawdown_3y del LPA

# --- Plausibilidad en las carteras activas (tabla 3.6) ------------------------
plaus_P1y_min     <- -1   # se excluye
plaus_V3y_max     <- 3    # se verifica en la web
plaus_beta_absmax <- 5    # se verifica en la web
# Identificadores confirmados como error tras la verificación en la web
# (se excluyen en el script 03). Rellenar después de revisar la lista del 01.
ids_error_confirmado <- character(0)

# --- Indicadores --------------------------------------------------------------
indicadores <- c("P_3y", "V_3y", "Drawdown", "BetaSP")
indicador_log <- "V_3y"                         # logaritmo natural
indicadores_yj <- c("P_3y", "Drawdown", "BetaSP", "P_1y")  # Yeo-Johnson
metricas_candidatas <- c("P_1y", "P_3y", "V_1y", "V_3y", "Drawdown",
                         "BetaSP", "Sharpe", "Sortino", "RetRisk")
umbral_redundancia <- 0.85

# Comprobacion auxiliar de 3.6.3: no modifica el vector 'indicadores'.
clustvarsel_G <- 1:8
semilla_clustvarsel <- 20010536L
# Submuestra solo para inicializar el agrupamiento jerarquico; el ajuste
# posterior usa TODA la mitad de exploracion. No incluye la confirmacion.
clustvarsel_tam_hc <- 2000L

# --- Estimación del LPA --------------------------------------------------------
G_max          <- 10
modelos_mclust <- c("EII", "VII", "EEI", "VEI", "EVI", "VVI", "EEE",
                    "VEE", "EVE", "VVE", "EEV", "VEV", "EVV", "VVV")
modelos_diagonales  <- c("EII", "VII", "EEI", "VEI", "EVI", "VVI")
n_arranques    <- 20     # puntos de partida en la exploración
tam_submuestra <- 2000   # submuestra del agrupamiento jerárquico inicial
# Puntos de partida en la confirmación y en el multiverso (límite de cálculo).
n_arranques_secundario <- 20
usar_ruido <- TRUE
# Inicialización del ruido: carteras con distancia de Mahalanobis robusta
# (MCD) por encima de este cuantil de la chi-cuadrado.
cuantil_ruido_inicial <- 0.999

# --- Regla de decisión (3.7.5 y adenda) ----------------------------------------
umbral_tam_min   <- 0.01   # proporción mínima de un perfil gaussiano
umbral_codo      <- 0.05   # 5 % del aumento del BIC entre 1 y 2 perfiles
umbral_avepp     <- 0.80
delta_bic_equiv  <- 10     # soluciones equivalentes

# --- Validación y robustez -----------------------------------------------------
nboot_blrt        <- 99
B_bootstrap       <- 100
jaccard_estable   <- 0.75
jaccard_disuelve  <- 0.50
umbral_ari        <- 0.65
min_alternativas  <- 4      # de 7 especificaciones alternativas
kmedias_nstart    <- 50

# --- Interpretación ------------------------------------------------------------
umbral_nombre_z <- 0.5      # desviaciones típicas para nombrar un perfil

# --- Segunda etapa ---------------------------------------------------------------
# Muestra de la segunda etapa: mitad de exploración, con réplica en la de
# confirmación.
replicar_distales_en_confirmacion <- TRUE

# --- Validación de la extracción (script 02) -------------------------------------
n_validacion_azar     <- 30
n_validacion_extremas <- 10
url_plantilla <- "https://www.wikifolio.com/de/de/w/%s"   # %s = identificador
url_en_minusculas <- TRUE
pausa_segundos <- 2
# "web" consulta el portal; "archivos" lee HTML/JSON guardados manualmente.
# Una pagina de bloqueo no cuenta como cartera validada.
modo_validacion <- "web"
carpeta_validacion_manual <- file.path("datos", "validacion_manual")
max_bloqueos_validacion <- 1L

# --- Prueba de las dos rectas (script 12) ----------------------------------------
# Código original de Simonsohn (2018). Si el paquete statuser está instalado,
# se usa el paquete; si no, este archivo.
ruta_twolines <- file.path("externo", "twolines_simonsohn.R")

# --- Modo de prueba ---------------------------------------------------------------
# TRUE reduce arranques y remuestras para comprobar que todo funciona.
# Para los resultados definitivos debe ser FALSE.
modo_prueba <- FALSE
if (modo_prueba) {
  n_arranques <- 2; n_arranques_secundario <- 1
  B_bootstrap <- 5; nboot_blrt <- 5; G_max <- 5
  tam_submuestra <- 500
}
