# ==============================================================================
# CAPÍTULO V: MODELADO REFLECTIVO PLS-SEM CON SEMinR
# ==============================================================================
# Este capítulo cubre desde la configuración hasta la evaluación de fiabilidad.
# ==============================================================================

# --- Paso 1: Instalación y Carga de Librerías ---
if(!require(seminr)) install.packages("seminr")
library(seminr)

# --- Paso 2: Carga e Inspección de Datos ---
data(mobi)
corp_rep_data <- seminr::corp_rep_data

# Auditoría estadística básica
head(corp_rep_data)
summary(corp_rep_data)

# --- Paso 3: Especificación del Modelo de Medida (Reflexivo) ---
corp_rep_mm <- constructs(
  composite("COMP", multi_items("comp_", 1:3)),
  composite("LIKE", multi_items("like_", 1:3)),
  composite("CUSA", single_item("cusa")),
  composite("CUSL", multi_items("cusl_", 1:3))
)

# --- Paso 4: Especificación del Modelo Estructural ---
corp_rep_sm <- relationships(
  paths(from = c("COMP", "LIKE"), to = c("CUSA", "CUSL")),
  paths(from = c("CUSA"),         to = c("CUSL"))
)

# Visualización previa del modelo teórico
plot(corp_rep_sm)

# --- Paso 5: Estimación del Modelo PLS ---
corp_rep_pls_model <- estimate_pls(
  data = corp_rep_data,
  measurement_model = corp_rep_mm,
  structural_model  = corp_rep_sm,
  inner_weights = path_weighting,
  missing = mean_replacement,
  missing_value = "-99"
)

# --- Paso 6: Evaluación de Cargas Externas (Outer Loadings) ---
# Generar el objeto resumen (Usaremos este nombre para todo el análisis)
summary_corp_rep <- summary(corp_rep_pls_model)

# Extraer Cargas y fiabilidad
# Las cargas muestran la correlación de cada ítem con su constructo
cat("\n--- MATRIZ DE CARGAS Y FIABILIDAD ---\n")
print(summary_corp_rep$reliability)

# Inspección visual rápida de ítems
plot(summary_corp_rep$reliability)


# --- Paso 7: Evaluación de Fiabilidad y Validez (Tabla Resumen) ---
# Extraer tabla que contiene: alpha, rhoA, composite_reliability (CR), ave
fiabilidad_tabla <- summary_corp_rep$reliability

# Visualizar la tabla de resultados
cat("\n--- TABLA RESUMEN DE FIABILIDAD Y VALIDEZ ---\n")
print(fiabilidad_tabla)

# Visualización Gráfica para detectar valores bajo el umbral (0.7)
plot(summary_corp_rep$reliability)

# --- Paso 8: Análisis de Rutas e Iteraciones ---
cat("\n--- COEFICIENTES DE RUTA (PATHS) ---\n")
print(summary_corp_rep$paths)

cat("\n--- NÚMERO DE ITERACIONES PARA CONVERGENCIA ---\n")
print(summary_corp_rep$iterations)

# --- Paso 9: Auditoría de Descriptivos ---
cat("\n--- ESTADÍSTICAS DESCRIPTIVAS: ÍTEMS ---\n")
print(summary_corp_rep$descriptives$statistics$items)

cat("\n--- ESTADÍSTICAS DESCRIPTIVAS: CONSTRUCTOS ---\n")
print(summary_corp_rep$descriptives$statistics$constructs)

# --- Paso 10: Visualización Final del Modelo Estimado ---
# Gráfico con cargas externas, coeficientes path y R-cuadrado
plot(corp_rep_pls_model)