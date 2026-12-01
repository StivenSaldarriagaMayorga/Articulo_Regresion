# 0. Paquetes -----------------------------------------------------------------

paquetes  <- c("readxl", "tidyr")
faltantes <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltantes) > 0) install.packages(faltantes)

library(readxl)
library(tidyr)


# 1. Lectura de los datos desde el repositorio --------------------------------

url_datos <- paste0("https://raw.githubusercontent.com/",
                    "StivenSaldarriagaMayorga/Articulo_Regresion/main/datos.xlsx")

archivo_temporal <- tempfile(fileext = ".xlsx")
download.file(url_datos, archivo_temporal, mode = "wb", quiet = TRUE)
datos <- as.data.frame(read_excel(archivo_temporal, sheet = 1))


# 2. Preparación ---------------------------------------------------------------

names(datos) <- c("parcela", "x", "y", "area_basal",
                  "dap", "altura", "volumen", "biomasa")

etiquetas <- c(area_basal = "Área basal (m²)",
               dap        = "DAP (cm)",
               altura     = "Altura (m)",
               volumen    = "Volumen (m³)",
               biomasa    = "Biomasa (ton/ha)")
variables <- names(etiquetas)

datos_largo <- pivot_longer(datos, cols = all_of(variables),
                            names_to = "variable", values_to = "valor")
datos_largo$variable <- factor(datos_largo$variable,
                               levels = variables, labels = etiquetas)


# 3. Calidad de los datos ------------------------------------------------------

cat("\n==== 3. CALIDAD DE LOS DATOS ====\n")
cat("Parcelas (filas):", nrow(datos), "| Variables (columnas):", ncol(datos), "\n")
cat("Datos faltantes por variable:\n")
print(colSums(is.na(datos)))
cat("Parcelas repetidas:", sum(duplicated(datos$parcela)), "\n")
cat("Numeración de parcelas: de", min(datos$parcela), "a", max(datos$parcela),
    "->", max(datos$parcela) - nrow(datos), "números sin parcela en la base\n")


# 4. Métricas de evaluación (R2, RMSE y S%) ------------------------------------

calcular_metricas <- function(observado, predicho, r2 = NULL) {
  residuos     <- observado - predicho
  rmse         <- sqrt(mean(residuos^2, na.rm = TRUE))
  s_porcentaje <- (rmse / mean(observado, na.rm = TRUE)) * 100
  if (is.null(r2)) {
    ss_res <- sum(residuos^2, na.rm = TRUE)
    ss_tot <- sum((observado - mean(observado, na.rm = TRUE))^2, na.rm = TRUE)
    r2     <- 1 - (ss_res / ss_tot)
  }
  c(R2 = r2, RMSE = rmse, S_porcentaje = s_porcentaje)
}

# 5. Modelos de regresión lineal -----------------------------------------------

cat("\n==== 5. MODELOS DE REGRESIÓN LINEAL ====\n")

# 5.1 Regresión lineal simple: biomasa ~ dap
mod_lin_dap <- lm(biomasa ~ dap, data = datos)
cat("\n-- 5.1 Modelo lineal simple: biomasa ~ dap --\n")
print(summary(mod_lin_dap))

# 5.2 Modelo alométrico linealizado (Log-Log): log(biomasa) ~ log(dap)
mod_log_dap <- lm(log(biomasa) ~ log(dap), data = datos)
cat("\n-- 5.2 Modelo alométrico linealizado: log(biomasa) ~ log(dap) --\n")
print(summary(mod_log_dap))

a_est <- exp(coef(mod_log_dap)[1])
b_est <- coef(mod_log_dap)[2]
cat(sprintf("Parámetros recuperados: a = %.4f, b = %.4f\n", a_est, b_est))

# 5.3 Regresión lineal múltiple: biomasa ~ dap + altura + area_basal + volumen
mod_mult <- lm(biomasa ~ dap + altura + area_basal + volumen, data = datos)
cat("\n-- 5.3 Modelo lineal múltiple: biomasa ~ dap + altura + area_basal + volumen --\n")
print(summary(mod_mult))

# 5.4 Comparación de desempeño (escala original de biomasa)
resumen_modelos <- rbind(
  Lineal_Simple_DAP = calcular_metricas(datos$biomasa, predict(mod_lin_dap),
                                        summary(mod_lin_dap)$r.squared),
  Alometrico_LogLog = calcular_metricas(datos$biomasa, exp(predict(mod_log_dap)),
                                        summary(mod_log_dap)$r.squared),
  Lineal_Multiple   = calcular_metricas(datos$biomasa, predict(mod_mult),
                                        summary(mod_mult)$r.squared)
)

cat("\n-- 5.4 Comparación de métricas (R2, RMSE y S%) --\n")
print(round(resumen_modelos, 4))
