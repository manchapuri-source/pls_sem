# ==============================================================================
# CAPÍTULO VI: DISEÑO Y EVALUACIÓN DE MODELOS FORMATIVOS (MODE B)
# Manual de Apoyo PLS-SEM - Procedimiento Completo
# ==============================================================================

# --- 1. CONFIGURACIÓN INICIAL Y CARGA DE DATOS ---

if(!require(seminr)) {
  install.packages("seminr")
  library(seminr)
}

# Fijar semilla para que el Bootstrapping sea replicable
set.seed(123)

# Cargar el dataset de Reputación Corporativa
data <- seminr::corp_rep_data

# --- 2. ESPECIFICACIÓN DEL MODELO DE MEDIDA MIXTO ---
# Nota: Definimos qué constructos son Formativos (Mode B) y cuáles Reflexivos (Mode A)

corp_rep_mm_ext <- constructs(
  # A) Constructos FORMATIVOS (Mode B): Las flechas entran al círculo
  composite("QUAL", multi_items("qual_", 1:8), weights = mode_B),
  composite("PERF", multi_items("perf_", 1:5), weights = mode_B),
  composite("CSOR", multi_items("csor_", 1:5), weights = mode_B),
  composite("ATTR", multi_items("attr_", 1:3), weights = mode_B),
  
  # B) Constructos REFLEXIVOS (Mode A): Las flechas salen del círculo
  composite("COMP", multi_items("comp_", 1:3)),
  composite("LIKE", multi_items("like_", 1:3)),
  composite("CUSA", single_item("cusa")),
  composite("CUSL", multi_items("cusl_", 1:3))
)

# --- 3. ESPECIFICACIÓN DEL MODELO ESTRUCTURAL ---
corp_rep_sm_ext <- relationships(
  paths(from = c("QUAL", "PERF", "CSOR", "ATTR"), to = c("COMP", "LIKE")),
  paths(from = c("COMP", "LIKE"), to = c("CUSA", "CUSL")),
  paths(from = "CUSA", to = "CUSL")
)

# --- 4. ESTIMACIÓN DEL MODELO PLS ---
message("Estimando modelo PLS-SEM Extendido...")
corp_rep_pls_model_ext <- estimate_pls(
  data = data,
  measurement_model = corp_rep_mm_ext,
  structural_model = corp_rep_sm_ext,
  inner_weights = path_weighting,
  missing = mean_replacement,
  missing_value = "-99"
)

# --- 5. GENERACIÓN DEL RESUMEN (PASO CRÍTICO) ---
# Se crea el objeto 'summary' necesario para las validaciones posteriores
summary_corp_rep_ext <- summary(corp_rep_pls_model_ext)

# --- 6. EVALUACIÓN DE COLINEALIDAD (VIF) ---
# En modelos formativos, un VIF > 3 sugiere problemas de redundancia.

raw_vif <- summary_corp_rep_ext$validity$vif_items
raw_vif_vector <- if (is.list(raw_vif)) unlist(raw_vif) else as.vector(raw_vif)

vif_df <- data.frame(
  Indicador = names(raw_vif_vector),
  VIF = as.numeric(raw_vif_vector)
)
vif_df <- na.omit(vif_df[vif_df$VIF > 0, ])
vif_df$Estado <- ifelse(vif_df$VIF < 3, "✅ IDEAL", 
                        ifelse(vif_df$VIF < 5, "⚠️ ACEPTABLE", "❌ CRÍTICO"))

cat("\n--- REPORTE DE COLINEALIDAD PARA INDICADORES FORMATIVOS ---\n")
print(vif_df[order(vif_df$VIF, decreasing = TRUE), ], row.names = FALSE)

# --- 7. VALIDACIÓN MEDIANTE BOOTSTRAPPING (SIGNIFICANCIA) ---
message("Ejecutando Bootstrapping (5,000 submuestras)... Por favor espere.")

boot_corp_rep_ext <- bootstrap_model(
  seminr_model = corp_rep_pls_model_ext,
  nboot = 5000,
  cores = parallel::detectCores(),
  seed = 123
)

summary_boot <- summary(boot_corp_rep_ext, alpha = 0.05)

# --- 8. VISUALIZACIÓN DE HIPÓTESIS (FOREST PLOT) ---
if(!require(ggplot2)) install.packages("ggplot2")
library(ggplot2)

boot_paths <- as.data.frame(summary_boot$bootstrapped_paths)
boot_paths$Relacion <- rownames(boot_paths)
colnames(boot_paths)[1:3] <- c("Coeficiente", "CI_Low", "CI_High")

ggplot(boot_paths, aes(x = Coeficiente, y = reorder(Relacion, Coeficiente))) +
  geom_errorbarh(aes(xmin = CI_Low, xmax = CI_High), height = 0.2, color = "#2c3e50") +
  geom_point(size = 3, color = "#e74c3c") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(title = "Contraste de Hipótesis (Intervalos de Confianza 95%)",
       subtitle = "Si la barra no cruza el 0, la relación es significativa.",
       y = "Rutas Estructurales") +
  theme_minimal()



# --- 9. PROTOCOLO DE DECISIÓN DE ÍTEMS (HAIR ET AL., 2022) ---
# Evaluamos Pesos (Weights) y Cargas (Loadings) para decidir qué conservar.

# A) Extraer Pesos del Bootstrap
boot_w <- as.data.frame(summary_boot$bootstrapped_weights)

# B) Extraer Cargas del Modelo Original
loadings_m <- corp_rep_pls_model_ext$outer_loadings
cargas_vector <- as.vector(loadings_m[loadings_m != 0])

# C) Construir Tabla de Decisión
reporte_final <- data.frame(
  Peso = round(boot_w[, "Original Est."], 3),
  T_Stat = round(boot_w[, "T Stat."], 3),
  Carga = round(cargas_vector, 3)
)

reporte_final$Decision <- ifelse(abs(reporte_final$T_Stat) > 1.96, "✅ MANTENER (Peso Sig.)",
                                 ifelse(reporte_final$Carga >= 0.50, "⚠️ RESCATAR (Carga Alta)", 
                                        "❌ ELIMINAR (Irrelevante)"))

cat("\n--- PROTOCOLO DE DECISIÓN DE INDICADORES FORMATIVOS ---\n")
print(reporte_final)

# --- 10. DIAGRAMA FINAL DEL MODELO ESTIMADO ---
plot(boot_corp_rep_ext, title = "Modelo Formativo-Reflexivo de Reputación Corporativa")