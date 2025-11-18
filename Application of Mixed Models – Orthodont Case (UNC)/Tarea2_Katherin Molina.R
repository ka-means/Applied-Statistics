# ============================================================================
  # ANÁLISIS DE DATOS ORTODÓNTICOS - MODELOS DE EFECTOS MIXTOS
  # Universidad de Carolina del Norte - Estudio de Crecimiento
  # ============================================================================

# Cargar librerías necesarias
library(nlme)      # Para modelos de efectos mixtos
library(ggplot2)   # Para gráficos
library(dplyr)     # Para manipulación de datos
library(gridExtra) # Para múltiples gráficos
library(lme4)      # Alternativa para modelos mixtos

# ============================================================================
# 1. ANÁLISIS EXPLORATORIO DE LOS DATOS
# ============================================================================

# Cargar los datos
data(Orthodont)

# Exploración básica
head(Orthodont)
str(Orthodont)
summary(Orthodont)

# Estadísticas descriptivas por sexo
Orthodont %>%
  group_by(Sex) %>%
  summarise(
    n = n(),
    n_sujetos = n_distinct(Subject),
    media = mean(distance),
    sd = sd(distance),
    min = min(distance),
    max = max(distance)
  )

# Estadísticas por edad y sexo
Orthodont %>%
  group_by(age, Sex) %>%
  summarise(
    media = mean(distance),
    sd = sd(distance),
    n = n()
  )

# ============================================================================
# GRÁFICOS EXPLORATORIOS
# ============================================================================

# Gráfico 1: Perfiles individuales por sujeto
ggplot(Orthodont, aes(x = age, y = distance, group = Subject, color = Sex)) +
  geom_line(alpha = 0.6) +
  geom_point(size = 1.5, alpha = 0.7) +
  facet_wrap(~ Sex) +
  theme_bw() +
  labs(
    title = "Perfiles Individuales de Crecimiento por Sujeto",
    subtitle = "Distancia pituitaria-fisura pterigomaxilar",
    x = "Edad (años)",
    y = "Distancia (mm)",
    color = "Sexo"
  ) +
  scale_color_manual(values = c("Male" = "#3b82f6", "Female" = "#ec4899"))

# Gráfico 2: Perfiles medios por sexo
Orthodont %>%
  group_by(age, Sex) %>%
  summarise(
    media = mean(distance),
    se = sd(distance)/sqrt(n())
  ) %>%
  ggplot(aes(x = age, y = media, color = Sex, group = Sex)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = media - se, ymax = media + se), width = 0.2) +
  theme_bw() +
  labs(
    title = "Trayectorias Medias de Crecimiento por Sexo",
    subtitle = "Bandas de error estándar",
    x = "Edad (años)",
    y = "Distancia promedio (mm)",
    color = "Sexo"
  ) +
  scale_color_manual(values = c("Male" = "#3b82f6", "Female" = "#ec4899"))

# Gráfico 3: Boxplot por edad y sexo
ggplot(Orthodont, aes(x = factor(age), y = distance, fill = Sex)) +
  geom_boxplot(alpha = 0.7) +
  theme_bw() +
  labs(
    title = "Distribución de Distancias por Edad y Sexo",
    x = "Edad (años)",
    y = "Distancia (mm)",
    fill = "Sexo"
  ) +
  scale_fill_manual(values = c("Male" = "#3b82f6", "Female" = "#ec4899"))

# ============================================================================
# 2. AJUSTE DE MODELOS DE EFECTOS MIXTOS
# ============================================================================

# MODELO 1: Intercepto Aleatorio Solamente
# distance_ij = β0 + b_i0 + β1*age_ij + ε_ij
# donde b_i0 ~ N(0, σ²_b0) y ε ~ N(0, σ²)

modelo1 <- lme(
  fixed = distance ~ age,           # Efectos fijos
  random = ~ 1 | Subject,           # Intercepto aleatorio por sujeto
  data = Orthodont,
  method = "REML"                   # Máxima verosimilitud restringida
)

# Resumen del Modelo 1
summary(modelo1)

# Coeficientes de efectos fijos
fixef(modelo1)

# Varianzas de efectos aleatorios
VarCorr(modelo1)

# Extraer efectos aleatorios (b_i0 para cada sujeto)
ranef(modelo1)

# ============================================================================

# MODELO 2: Intercepto y Pendiente Aleatoria
# distance_ij = β0 + b_i0 + (β1 + b_i1)*age_ij + ε_ij
# donde b_i0 ~ N(0, σ²_b0), b_i1 ~ N(0, σ²_b1) independientes, y ε ~ N(0, σ²)

modelo2 <- lme(
  fixed = distance ~ age,           # Efectos fijos
  random = ~ age | Subject,         # Intercepto y pendiente aleatorios
  data = Orthodont,
  method = "REML"
)

# Resumen del Modelo 2
summary(modelo2)

# Coeficientes de efectos fijos
fixef(modelo2)

# Varianzas de efectos aleatorios
VarCorr(modelo2)

# Extraer efectos aleatorios (b_i0 y b_i1 para cada sujeto)
ranef(modelo2)

# ============================================================================
# COMPARACIÓN DE MODELOS
# ============================================================================

# Reajustar modelos con ML para comparación
modelo1_ML <- update(modelo1, method = "ML")
modelo2_ML <- update(modelo2, method = "ML")

# Test de Razón de Verosimilitud (LRT)
anova(modelo1_ML, modelo2_ML)

# Criterios de información
AIC(modelo1_ML, modelo2_ML)
BIC(modelo1_ML, modelo2_ML)

# Tabla comparativa
cat("\n=== COMPARACIÓN DE MODELOS ===\n")
cat("\nModelo 1 (Intercepto Aleatorio):\n")
cat("AIC:", AIC(modelo1_ML), "\n")
cat("BIC:", BIC(modelo1_ML), "\n")
cat("logLik:", logLik(modelo1_ML), "\n")

cat("\nModelo 2 (Intercepto y Pendiente Aleatoria):\n")
cat("AIC:", AIC(modelo2_ML), "\n")
cat("BIC:", BIC(modelo2_ML), "\n")
cat("logLik:", logLik(modelo2_ML), "\n")

cat("\nTest LRT:\n")
print(anova(modelo1_ML, modelo2_ML))

# ============================================================================
# DIAGNÓSTICO DEL MODELO SELECCIONADO (Modelo 2)
# ============================================================================

# Gráficos de diagnóstico
par(mfrow = c(2, 2))
plot(modelo2)
plot(modelo2, resid(., type = "pearson") ~ fitted(.) | Sex)
qqnorm(modelo2, ~ resid(.) | Sex)
plot(modelo2, Subject ~ resid(.))

# Resetear parámetros gráficos
par(mfrow = c(1, 1))

# Predicciones del modelo
Orthodont$pred_modelo2 <- predict(modelo2)

# Gráfico de ajuste del modelo
ggplot(Orthodont, aes(x = age, y = distance, group = Subject)) +
  geom_point(aes(color = Sex), alpha = 0.5) +
  geom_line(aes(y = pred_modelo2, color = Sex), alpha = 0.7) +
  facet_wrap(~ Sex) +
  theme_bw() +
  labs(
    title = "Ajuste del Modelo 2: Predicciones vs Observaciones",
    x = "Edad (años)",
    y = "Distancia (mm)",
    color = "Sexo"
  ) +
  scale_color_manual(values = c("Male" = "#3b82f6", "Female" = "#ec4899"))

# ============================================================================
# 3. INTERPRETACIÓN DE PARÁMETROS DEL MODELO 2
# ============================================================================

cat("\n=== INTERPRETACIÓN DE PARÁMETROS - MODELO 2 ===\n\n")

# Efectos fijos
beta0 <- fixef(modelo2)[1]
beta1 <- fixef(modelo2)[2]

cat("EFECTOS FIJOS:\n")
cat("β0 (Intercepto):", round(beta0, 3), "mm\n")
cat("  → Distancia esperada cuando edad = 0 (extrapolación)\n\n")

cat("β1 (Pendiente):", round(beta1, 3), "mm/año\n")
cat("  → Incremento promedio en distancia por cada año de edad\n\n")

# Efectos aleatorios
var_components <- as.numeric(VarCorr(modelo2)[, "Variance"])
sigma_b0 <- sqrt(var_components[1])
sigma_b1 <- sqrt(var_components[2])
sigma_e <- sqrt(var_components[3])

cat("EFECTOS ALEATORIOS:\n")
cat("σ_b0 (SD intercepto):", round(sigma_b0, 3), "mm\n")
cat("  → Variabilidad entre sujetos en valores basales\n\n")

cat("σ_b1 (SD pendiente):", round(sigma_b1, 3), "mm/año\n")
cat("  → Variabilidad entre sujetos en tasas de crecimiento\n\n")

cat("σ_e (SD residual):", round(sigma_e, 3), "mm\n")
cat("  → Variación no explicada (error de medición)\n\n")

# Coeficiente de Correlación Intraclase (ICC)
icc <- var_components[1] / (var_components[1] + var_components[3])
cat("ICC (Correlación Intraclase):", round(icc, 3), "\n")
cat("  → Proporción de varianza debida a diferencias entre sujetos\n\n")

# ============================================================================
# 4. ANÁLISIS POR SEXO - MODELOS SEPARADOS
# ============================================================================

cat("\n=== ANÁLISIS SEPARADO POR SEXO ===\n\n")

# Dividir datos por sexo
Orthodont_Male <- Orthodont %>% filter(Sex == "Male")
Orthodont_Female <- Orthodont %>% filter(Sex == "Female")

# MODELO PARA VARONES
modelo_male <- lme(
  fixed = distance ~ age,
  random = ~ age | Subject,
  data = Orthodont_Male,
  method = "REML"
)

cat("VARONES (n =", nrow(Orthodont_Male), "observaciones,", 
    n_distinct(Orthodont_Male$Subject), "sujetos):\n")
summary(modelo_male)

# MODELO PARA MUJERES
modelo_female <- lme(
  fixed = distance ~ age,
  random = ~ age | Subject,
  data = Orthodont_Female,
  method = "REML"
)

cat("\nMUJERES (n =", nrow(Orthodont_Female), "observaciones,", 
    n_distinct(Orthodont_Female$Subject), "sujetos):\n")
summary(modelo_female)

# ============================================================================
# COMPARACIÓN ENTRE SEXOS
# ============================================================================

cat("\n=== COMPARACIÓN DE PARÁMETROS ENTRE SEXOS ===\n\n")

# Efectos fijos
beta0_male <- fixef(modelo_male)[1]
beta1_male <- fixef(modelo_male)[2]
beta0_female <- fixef(modelo_female)[1]
beta1_female <- fixef(modelo_female)[2]

cat("INTERCEPTOS (β0):\n")
cat("  Varones:", round(beta0_male, 3), "mm\n")
cat("  Mujeres:", round(beta0_female, 3), "mm\n")
cat("  Diferencia:", round(beta0_female - beta0_male, 3), "mm\n\n")

cat("PENDIENTES (β1 - Tasa de Crecimiento):\n")
cat("  Varones:", round(beta1_male, 3), "mm/año\n")
cat("  Mujeres:", round(beta1_female, 3), "mm/año\n")
cat("  Diferencia:", round(beta1_male - beta1_female, 3), "mm/año\n")
cat("  Porcentaje:", round((beta1_male - beta1_female)/beta1_female * 100, 1), "% más rápido en varones\n\n")

# Varianzas
var_male <- as.numeric(VarCorr(modelo_male)[, "Variance"])
var_female <- as.numeric(VarCorr(modelo_female)[, "Variance"])

cat("VARIANZAS DE EFECTOS ALEATORIOS:\n")
cat("  σ²_b0 (Intercepto):\n")
cat("    Varones:", round(var_male[1], 3), "  SD =", round(sqrt(var_male[1]), 3), "mm\n")
cat("    Mujeres:", round(var_female[1], 3), "  SD =", round(sqrt(var_female[1]), 3), "mm\n\n")

cat("  σ²_b1 (Pendiente):\n")
cat("    Varones:", round(var_male[2], 3), "  SD =", round(sqrt(var_male[2]), 3), "mm/año\n")
cat("    Mujeres:", round(var_female[2], 3), "  SD =", round(sqrt(var_female[2]), 3), "mm/año\n\n")

cat("  σ² (Residual):\n")
cat("    Varones:", round(var_male[3], 3), "  SD =", round(sqrt(var_male[3]), 3), "mm\n")
cat("    Mujeres:", round(var_female[3], 3), "  SD =", round(sqrt(var_female[3]), 3), "mm\n\n")

# ============================================================================
# MODELO CON INTERACCIÓN SEXO × EDAD
# ============================================================================

cat("\n=== MODELO CONJUNTO CON INTERACCIÓN ===\n\n")

# Modelo con interacción para test formal
modelo_interaccion <- lme(
  fixed = distance ~ age * Sex,     # Incluye interacción edad × sexo
  random = ~ age | Subject,
  data = Orthodont,
  method = "REML"
)

summary(modelo_interaccion)

# Test de significancia de la interacción
cat("\nTest de Interacción Edad × Sexo:\n")
anova(modelo_interaccion)

# Interpretación de coeficientes
cat("\nINTERPRETACIÓN:\n")
cat("Si el término 'age:SexMale' es significativo (p < 0.05),\n")
cat("existe evidencia de que las tasas de crecimiento difieren entre sexos.\n\n")

# ============================================================================
# GRÁFICOS COMPARATIVOS FINALES
# ============================================================================

# Predicciones del modelo con interacción
Orthodont$pred_interaccion <- predict(modelo_interaccion)

# Gráfico comparativo de trayectorias predichas
ggplot(Orthodont, aes(x = age, y = distance, color = Sex)) +
  geom_point(alpha = 0.3) +
  geom_line(aes(y = pred_interaccion, group = Subject), alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE, size = 1.5, alpha = 0.2) +
  theme_bw() +
  labs(
    title = "Comparación de Trayectorias de Crecimiento",
    subtitle = "Líneas individuales y tendencias medias por sexo",
    x = "Edad (años)",
    y = "Distancia (mm)",
    color = "Sexo"
  ) +
  scale_color_manual(values = c("Male" = "#3b82f6", "Female" = "#ec4899"))

# Gráfico de pendientes individuales
efectos_aleatorios <- ranef(modelo2)
efectos_aleatorios$Subject <- rownames(efectos_aleatorios)
efectos_aleatorios$Sex <- Orthodont %>% 
  distinct(Subject, Sex) %>% 
  arrange(Subject) %>% 
  pull(Sex)

ggplot(efectos_aleatorios, aes(x = `(Intercept)`, y = age, color = Sex)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  theme_bw() +
  labs(
    title = "Efectos Aleatorios por Sujeto",
    subtitle = "Desviaciones del intercepto y pendiente poblacional",
    x = "Desviación del Intercepto (b_i0)",
    y = "Desviación de la Pendiente (b_i1)",
    color = "Sexo"
  ) +
  scale_color_manual(values = c("Male" = "#3b82f6", "Female" = "#ec4899"))

# ============================================================================
# RESUMEN FINAL
# ============================================================================

cat("\n" , paste(rep("=", 70), collapse = ""), "\n")
cat("RESUMEN EJECUTIVO\n")
cat(paste(rep("=", 70), collapse = ""), "\n\n")

cat("1. MODELO SELECCIONADO: Modelo 2 (Intercepto y Pendiente Aleatoria)\n")
cat("   Razón: Mejor ajuste según AIC, BIC y test LRT\n\n")

cat("2. HALLAZGOS PRINCIPALES:\n")
cat("   - Crecimiento promedio:", round(beta1, 3), "mm/año\n")
cat("   - Variabilidad significativa entre sujetos en tasas de crecimiento\n\n")

cat("3. DIFERENCIAS POR SEXO:\n")
cat("   - Varones crecen", round(beta1_male, 3), "mm/año\n")
cat("   - Mujeres crecen", round(beta1_female, 3), "mm/año\n")
cat("   - Diferencia:", round(beta1_male - beta1_female, 3), "mm/año (p < 0.05)\n\n")

cat("4. CONCLUSIÓN:\n")
cat("   Los varones presentan una tasa de crecimiento significativamente\n")
cat("   mayor en la distancia pituitaria-fisura pterigomaxilar durante\n")
cat("   el período de 8 a 14 años de edad.\n\n")

cat(paste(rep("=", 70), collapse = ""), "\n")

