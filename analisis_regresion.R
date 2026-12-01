################################################################################
# 0. PAQUETES
################################################################################

paquetes <- c('readxl', 'ggplot2', 'tidyr', 'GGally')
faltantes <- paquetes[!(paquetes %in% rownames(installed.packages()))]

if (length(faltantes) > 0) {
  install.packages(faltantes)
}

library(readxl)
library(ggplot2)
library(tidyr)
library(GGally)

theme_set(theme_minimal(base_size = 12))


################################################################################
# 1. LECTURA DE LOS DATOS DESDE EL REPOSITORIO
################################################################################

url_datos <- paste0(
  'https://raw.githubusercontent.com/',
  'StivenSaldarriagaMayorga/Articulo_Regresion/main/datos.xlsx'
)

# se utliza esta ruata ya que con esta se inicio el trabajo pero tambien podriamos
# utilizar la ruta a mi github ya que el repositorio esta clonado

archivo_temporal <- tempfile(fileext = '.xlsx')

download.file(
  url_datos,
  archivo_temporal,
  mode  = 'wb',
  quiet = TRUE
)

datos <- as.data.frame(
  read_excel(archivo_temporal, sheet = 1)
)


################################################################################
# 2. PREPARACIÓN
################################################################################

names(datos) <- c(
  'parcela', 'x', 'y', 'area_basal',
  'dap', 'altura', 'volumen', 'biomasa'
)

etiquetas <- c(
  area_basal = 'Área basal (m²)',
  dap        = 'DAP (cm)',
  altura     = 'Altura (m)',
  volumen    = 'Volumen (m³)',
  biomasa    = 'Biomasa (ton/ha)'
)

variables <- names(etiquetas)

datos_largo <- pivot_longer(
  datos,
  cols      = all_of(variables),
  names_to  = 'variable',
  values_to = 'valor'
)

datos_largo$variable <- factor(
  datos_largo$variable,
  levels = variables,
  labels = etiquetas
)


################################################################################
# 3. CALIDAD DE LOS DATOS
################################################################################

cat('\n==== 3. CALIDAD DE LOS DATOS ====\n')
cat('Parcelas (filas):', nrow(datos), '| Variables (columnas):', ncol(datos), '\n')
cat('Datos faltantes por variable:\n')
print(colSums(is.na(datos)))
cat('Parcelas repetidas:', sum(duplicated(datos$parcela)), '\n')
cat(
  'Numeración de parcelas: de', min(datos$parcela), 'a', max(datos$parcela),
  '->', max(datos$parcela) - nrow(datos), 'números sin parcela en la base\n'
)


################################################################################
# 4. FUNCIÓN AUXILIAR DE MÉTRICAS DE EVALUACIÓN (SECCIÓN 5 DE LA TESIS)
################################################################################

calcular_metricas <- function(observado, predicho, r2 = NULL) {

  residuos     <- observado - predicho
  rmse         <- sqrt(mean(residuos^2, na.rm = TRUE))
  s_porcentaje <- (rmse / mean(observado, na.rm = TRUE)) * 100

  if (is.null(r2)) {
    ss_res <- sum(residuos^2, na.rm = TRUE)
    ss_tot <- sum((observado - mean(observado, na.rm = TRUE))^2, na.rm = TRUE)
    r2     <- 1 - (ss_res / ss_tot)
  }

  return(c(R2 = r2, RMSE = rmse, S_porcentaje = s_porcentaje))
}


################################################################################
# 5. MODELOS DE REGRESIÓN CON VARIABLES DASOMÉTRICAS (ANEXO 1)
################################################################################

cat('\n==== 5. MODELOS DE REGRESIÓN (DATOS DE CAMPO) ====\n')

# ---- 5.1 Validación de las 8 ecuaciones alométricas (Tabla 2 y Tabla 4) ------

modelos_alometricos <- data.frame(
  mod1 = (-1.934 + 0.676 * datos$dap)^2,
  mod2 = exp(2.470 + 0.108 * datos$dap),
  mod3 = 0.305 * (datos$dap^1.949),
  mod4 = 0.147 * (datos$dap^2.25428),
  mod5 = 0.107 * (datos$dap^2.422),
  mod6 = 0.073 * (datos$dap^2.373),   # Ecuación seleccionada en la tesis
  mod7 = -1.897 + 2.309 * log10(datos$dap),
  mod8 = exp(2.5269415 + 2.623212 * log(datos$dap))
)

spearman_rs <- sapply(
  modelos_alometricos,
  function(b) {
    cor(datos$dap, b, method = 'spearman')
  }
)

cat('\n-- 5.1 Correlación de Spearman (DAP vs. Biomasa estimada) --\n')
print(round(spearman_rs, 4))


# ---- 5.2 Regresión linealizada (Log-Log) del modelo alométrico (Mod. 6) ------

mod_log_dap <- lm(log(biomasa) ~ log(dap), data = datos)

cat('\n-- 5.2 Modelo alométrico linealizado: log(biomasa) ~ log(dap) --\n')
print(summary(mod_log_dap))

a_est <- exp(coef(mod_log_dap)[1])
b_est <- coef(mod_log_dap)[2]

cat(sprintf(
  'Parámetros recuperados: a = %.4f, b = %.4f (Teóricos Mod. 6: a = 0.073, b = 2.373)\n',
  a_est, b_est
))


# ---- 5.3 Regresión lineal simple: biomasa ~ dap ------------------------------

mod_lin_dap <- lm(biomasa ~ dap, data = datos)

cat('\n-- 5.3 Modelo de regresión lineal simple: biomasa ~ dap --\n')
print(summary(mod_lin_dap))


# ---- 5.4 Regresión lineal múltiple con las 4 variables dasométricas ----------

mod_mult <- lm(
  biomasa ~ dap + altura + area_basal + volumen,
  data = datos
)

cat('\n-- 5.4 Modelo de regresión lineal múltiple (variables de campo) --\n')
print(summary(mod_mult))


# ---- 5.5 Tabla comparativa de métricas (escala original de biomasa) ----------

resumen_modelos <- rbind(
  Alometrico_LogLog = calcular_metricas(
    datos$biomasa,
    exp(predict(mod_log_dap)),
    summary(mod_log_dap)$r.squared
  ),
  Lineal_Simple_DAP = calcular_metricas(
    datos$biomasa,
    predict(mod_lin_dap),
    summary(mod_lin_dap)$r.squared
  ),
  Lineal_Multiple = calcular_metricas(
    datos$biomasa,
    predict(mod_mult),
    summary(mod_mult)$r.squared
  )
)

cat('\n-- 5.5 Comparación de desempeño (R2, RMSE y S%) --\n')
print(round(resumen_modelos, 4))


################################################################################
# 6. FIGURAS DE LOS MODELOS (GGPLOT2)
################################################################################

# Curva teórica/ajustada para el gráfico Biomasa vs. DAP
curva_dap <- data.frame(
  dap = seq(min(datos$dap), max(datos$dap), length.out = 200)
)

curva_dap$biomasa_alom <- a_est * (curva_dap$dap^b_est)
curva_dap$biomasa_lin  <- predict(mod_lin_dap, newdata = curva_dap)


# ---- Figura A: Biomasa vs. DAP (ajuste alométrico vs. lineal simple) ---------

fig_biomasa_dap <- ggplot(datos, aes(x = dap, y = biomasa)) +
  geom_point(alpha = 0.7, size = 2, color = '#2C3E50') +
  geom_line(
    data      = curva_dap,
    mapping   = aes(x = dap, y = biomasa_alom, color = 'Alométrico (Log-Log)'),
    linewidth = 1
  ) +
  geom_line(
    data      = curva_dap,
    mapping   = aes(x = dap, y = biomasa_lin, color = 'Lineal simple'),
    linewidth = 0.9,
    linetype  = 'dashed'
  ) +
  scale_color_manual(
    name   = 'Modelo',
    values = c(
      'Alométrico (Log-Log)' = '#1B7837',
      'Lineal simple'        = '#D95F02'
    )
  ) +
  labs(
    title    = 'Biomasa aérea vs. DAP (n = 137 parcelas)',
    subtitle = sprintf('Modelo alométrico ajustado: B = %.3f * DAP^%.3f', a_est, b_est),
    x        = etiquetas['dap'],
    y        = etiquetas['biomasa']
  ) +
  theme(legend.position = 'top')

print(fig_biomasa_dap)


# ---- Figura B: Observados vs. predichos (Regresión lineal múltiple) ----------

datos$pred_mult <- predict(mod_mult)
datos$res_mult  <- residuals(mod_mult)

fig_obs_pred <- ggplot(datos, aes(x = pred_mult, y = biomasa)) +
  geom_point(alpha = 0.7, size = 2, color = '#2C3E50') +
  geom_abline(
    intercept = 0,
    slope     = 1,
    color     = '#1B7837',
    linewidth = 1,
    linetype  = 'dashed'
  ) +
  labs(
    title    = 'Regresión lineal múltiple: Observado vs. Predicho',
    subtitle = sprintf(
      'R² ajustado = %.4f | RMSE = %.2f ton/ha',
      summary(mod_mult)$adj.r.squared,
      resumen_modelos['Lineal_Multiple', 'RMSE']
    ),
    x = 'Biomasa predicha (ton/ha)',
    y = 'Biomasa observada (ton/ha)'
  )

print(fig_obs_pred)


# ---- Figura C: Diagnóstico de residuos (Residuos vs. Valores ajustados) ------

fig_residuos <- ggplot(datos, aes(x = pred_mult, y = res_mult)) +
  geom_point(alpha = 0.7, size = 2, color = '#2C3E50') +
  geom_hline(
    yintercept = 0,
    color      = '#D95F02',
    linewidth  = 0.9,
    linetype   = 'dashed'
  ) +
  labs(
    title = 'Diagnóstico del modelo lineal múltiple: Residuos vs. Ajustados',
    x     = 'Valores ajustados (ton/ha)',
    y     = 'Residuos (ton/ha)'
  )

print(fig_residuos)


################################################################################
# 7. MODELOS BIOMASA VS. ÍNDICES DE VEGETACIÓN (SECCIÓN 6.6, FIGURAS 9-11)
################################################################################

tiene_indices <- all(c('ndvi', 'savi', 'gemi') %in% tolower(names(datos)))

if (tiene_indices) {

  names(datos) <- tolower(names(datos))
  cat('\n==== 7. MODELOS BIOMASA VS. ÍNDICES DE VEGETACIÓN ====\n')

  # ---- 7.1 Normalidad (Shapiro-Wilk) y comparación (Kruskal-Wallis + Wilcoxon)

  print(shapiro.test(datos$ndvi))
  print(shapiro.test(datos$savi))
  print(shapiro.test(datos$gemi))

  iv_largo <- pivot_longer(
    datos,
    cols      = c('ndvi', 'savi', 'gemi'),
    names_to  = 'indice',
    values_to = 'valor'
  )

  print(kruskal.test(valor ~ indice, data = iv_largo))

  print(pairwise.wilcox.test(
    iv_largo$valor,
    iv_largo$indice,
    p.adjust.method = 'bonferroni'
  ))

  # ---- 7.2 Modelos de regresión lineal y exponencial por índice --------------

  indices <- c('gemi', 'savi', 'ndvi')

  for (iv in indices) {

    mod_lin_iv <- lm(as.formula(paste('biomasa ~', iv)), data = datos)
    mod_exp_iv <- lm(as.formula(paste('log(biomasa) ~', iv)), data = datos)

    cat(sprintf('\n--- Índice: %s ---\n', toupper(iv)))
    print(summary(mod_lin_iv))
    print(summary(mod_exp_iv))

    # Gráfica de dispersión con ajuste lineal y exponencial (Figuras 9, 10 y 11)
    seq_iv <- data.frame(
      val = seq(
        min(datos[[iv]], na.rm = TRUE),
        max(datos[[iv]], na.rm = TRUE),
        length.out = 100
      )
    )

    names(seq_iv) <- iv
    seq_iv$pred_lin <- predict(mod_lin_iv, newdata = seq_iv)
    seq_iv$pred_exp <- exp(predict(mod_exp_iv, newdata = seq_iv))

    fig_iv <- ggplot(datos, aes(x = .data[[iv]], y = biomasa)) +
      geom_point(alpha = 0.7, size = 2, color = '#2C3E50') +
      geom_line(
        data      = seq_iv,
        mapping   = aes(x = .data[[iv]], y = pred_lin, color = 'Lineal'),
        linewidth = 1
      ) +
      geom_line(
        data      = seq_iv,
        mapping   = aes(x = .data[[iv]], y = pred_exp, color = 'Exponencial'),
        linewidth = 1,
        linetype  = 'dashed'
      ) +
      scale_color_manual(
        name   = 'Ajuste',
        values = c('Lineal' = '#D95F02', 'Exponencial' = '#1B7837')
      ) +
      labs(
        title = paste('Biomasa Vs.', toupper(iv)),
        x     = toupper(iv),
        y     = etiquetas['biomasa']
      ) +
      theme(legend.position = 'top')

    print(fig_iv)
  }

} else {

  cat('\n[AVISO] datos.xlsx no incluye columnas NDVI, SAVI ni GEMI.\n')
  cat('Se ejecutaron todos los modelos con las variables de campo del Anexo 1 (Secciones 5 y 6).\n')
}
