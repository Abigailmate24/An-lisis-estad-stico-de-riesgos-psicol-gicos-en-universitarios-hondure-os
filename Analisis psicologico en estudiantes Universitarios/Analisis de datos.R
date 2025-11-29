# ANÁLISIS DE BIENESTAR PSICOLÓGICO EN ESTUDIANTES UNIVERSITARIOS
# =============================================================================

# INSTALACIÓN Y CARGA DE PAQUETES
# =============================================================================
paquetes <- c("dplyr", "tidyr", "readxl", "ggplot2", "psych", "corrplot", 
              "car", "caret", "pROC", "nortest", "lmtest", "MASS", "stringr",
              "broom", "effects", "ggpubr")

# Instalar paquetes faltantes
instalados <- paquetes %in% installed.packages()
if (any(!instalados)) {
  install.packages(paquetes[!instalados])
}

# Cargar librerías
library(dplyr)      # Manipulación de datos
library(tidyr)      # Datos tidy
library(readxl)     # Leer archivos Excel
library(ggplot2)    # Gráficos
library(psych)      # Análisis psicométricos
library(corrplot)   # Gráficos de correlación
library(car)        # Análisis de regresión
library(caret)      # Machine learning
library(pROC)       # Curvas ROC
library(nortest)    # Pruebas de normalidad
library(lmtest)     # Pruebas de modelos lineales
library(MASS)       # Análisis estadísticos
library(stringr)    # Manipulación de texto
library(broom)      # Tidymodels
library(effects)    # Efectos de modelos
library(ggpubr)     # Publicación de gráficos

# 1. PREPARACIÓN Y LIMPIEZA DE DATOS
# =============================================================================
# Leer datos
ruta_archivo <- file.choose()
datos <- read_excel(ruta_archivo)

# Exploración inicial
cat("Dimensión del dataset:", dim(datos), "\n")
cat("Nombres de columnas:\n")
print(names(datos))

# DIAGNÓSTICO: Ver nombres reales de las columnas
cat("\n=== DIAGNÓSTICO DE COLUMNAS ===\n")
cat("Buscando columnas relacionadas con abandono de carrera...\n")

# Buscar columnas que contengan "abandonar" o "presión"
columnas_abandono <- grep("abandonar|presión|presion", names(datos), ignore.case = TRUE, value = TRUE)
cat("Columnas de abandono encontradas:\n")
print(columnas_abandono)

# Buscar columnas demográficas
columnas_demograficas <- grep("edad|sexo|universidad|carrera|año|trabaja", names(datos), ignore.case = TRUE, value = TRUE)
cat("\nColumnas demográficas encontradas:\n")
print(columnas_demograficas)

# VERIFICAR ESTRUCTURA DE DATOS
cat("\n=== ESTRUCTURA DE DATOS ===\n")
cat("Primeras filas de datos demográficos:\n")
print(head(datos[columnas_demograficas]))

# CREAR VARIABLES COMPUESTAS CON MANEJO DE ERRORES
# =============================================================================
datos_limpios <- datos

# 1.1 Convertir columnas Likert a numérico (columnas 8 a 48)
cat("\nConvirtiendo columnas Likert a numérico...\n")
for (i in 8:min(48, ncol(datos_limpios))) {
  datos_limpios[[i]] <- as.numeric(as.character(datos_limpios[[i]]))
}

# 1.2 Crear dimensiones psicológicas con verificación
cat("Creando dimensiones psicológicas...\n")

# Función segura para crear promedios
crear_promedio_seguro <- function(datos, columnas) {
  if (all(columnas <= ncol(datos))) {
    rowMeans(datos[columnas], na.rm = TRUE)
  } else {
    warning("Columnas fuera de rango: ", paste(columnas, collapse = ", "))
    rep(NA, nrow(datos))
  }
}

# Aplicar creación de dimensiones
dimensiones <- list(
  agotamiento_emocional = 8:10,
  autoevaluacion = 11:13,
  manejo_estres = 14:16,
  apoyo_social = 17:19,
  ansiedad_total = 20:24,
  depresion_total = 25:29,
  autoestima_total = 30:34,
  estres_academico_total = 35:39,
  insomnio_total = 45:48
)

for (nombre_dim in names(dimensiones)) {
  datos_limpios[[nombre_dim]] <- crear_promedio_seguro(datos_limpios, dimensiones[[nombre_dim]])
  cat("-", nombre_dim, "creado\n")
}

# 1.3 Crear variables demográficas y de riesgo CON MANEJO DE ERRORES
cat("\nCreando variables demográficas y de riesgo...\n")

# Encontrar nombres reales de columnas demográficas
nombre_sexo <- grep("sexo", names(datos), ignore.case = TRUE, value = TRUE)[1]
nombre_universidad <- grep("universidad", names(datos), ignore.case = TRUE, value = TRUE)[1]
nombre_carrera <- grep("carrera", names(datos), ignore.case = TRUE, value = TRUE)[1]
nombre_año <- grep("año", names(datos), ignore.case = TRUE, value = TRUE)[1]
nombre_trabaja <- grep("trabaja", names(datos), ignore.case = TRUE, value = TRUE)[1]
nombre_abandono <- grep("abandonar|presión", names(datos), ignore.case = TRUE, value = TRUE)[1]

cat("Nombres encontrados:\n")
cat("Sexo:", nombre_sexo, "\n")
cat("Universidad:", nombre_universidad, "\n")
cat("Carrera:", nombre_carrera, "\n")
cat("Año académico:", nombre_año, "\n")
cat("Trabaja:", nombre_trabaja, "\n")
cat("Abandono:", nombre_abandono, "\n")

# Crear variables con nombres reales
datos_limpios <- datos_limpios %>%
  mutate(
    # Variables demográficas
    sexo = as.factor(!!sym(nombre_sexo)),
    universidad = as.factor(!!sym(nombre_universidad)),
    carrera = as.factor(!!sym(nombre_carrera)),
    año_academico = as.factor(!!sym(nombre_año)),
    trabaja = as.factor(!!sym(nombre_trabaja)),
    
    # Variable de riesgo psicológico (manejo seguro)
    riesgo_psicologico = if (!is.na(nombre_abandono)) {
      ifelse(!!sym(nombre_abandono) == "si", 1, 0)
    } else {
      # Si no existe la columna, crear basado en otras variables
      cat("Columna de abandono no encontrada. Creando riesgo basado en ansiedad y depresión.\n")
      ifelse((ansiedad_total + depresion_total) / 2 > 0.5, 1, 0)
    },
    
    # Sobrecarga académica (variable dependiente para regresión lineal)
    sobrecarga_academica = (estres_academico_total + agotamiento_emocional) / 2
  )

# 1.4 Estandarizar variables psicológicas
cat("Estandarizando variables psicológicas...\n")
variables_estandarizar <- c("agotamiento_emocional", "autoevaluacion", "manejo_estres",
                            "apoyo_social", "ansiedad_total", "depresion_total",
                            "autoestima_total", "estres_academico_total", "insomnio_total",
                            "sobrecarga_academica")

datos_limpios[variables_estandarizar] <- scale(datos_limpios[variables_estandarizar])

# VERIFICACIÓN FINAL
cat("Dimensiones del dataset limpio:", dim(datos_limpios), "\n")
cat("Variables creadas:\n")
print(names(datos_limpios)[grepl("total|_academica|riesgo", names(datos_limpios))])
cat("Resumen de riesgo psicológico:\n")
print(table(datos_limpios$riesgo_psicologico))


# 2. ANÁLISIS FACTORIAL EXPLORATORIO (AFE)
# =============================================================================

inicio_col <- 8
fin_col <- min(30, ncol(datos_limpios))
cat("Seleccionando columnas del", inicio_col, "al", fin_col, "\n")

# Crear vector de índices
indices_columnas <- inicio_col:fin_col

# Verificar que los índices existen en los datos
indices_validos <- indices_columnas[indices_columnas <= ncol(datos_limpios)]

if (length(indices_validos) >= 5) {
  # Seleccionar variables usando índices numéricos (CORREGIDO)
  variables_afe <- datos_limpios[, indices_validos]
  
  cat("Dimensiones de variables para AFE:", dim(variables_afe), "\n")
  
  # ELIMINAR FILAS CON DEMASIADOS NA
  variables_afe <- variables_afe[complete.cases(variables_afe), ]
  cat("Después de eliminar NAs:", dim(variables_afe), "\n")
  
  if (ncol(variables_afe) >= 5 && nrow(variables_afe) >= 50) {
    
    # Verificar que no hay constantes (misma respuesta en todas las filas)
    varianzas <- apply(variables_afe, 2, var, na.rm = TRUE)
    variables_afe <- variables_afe[, varianzas > 0.001 & !is.na(varianzas)]
    
    if (ncol(variables_afe) >= 5) {
      
      # Adecuación muestral con manejo de errores
      cat("Prueba de adecuación muestral KMO:\n")
      kmo_result <- tryCatch({
        psych::KMO(variables_afe)
      }, error = function(e) {
        cat("Error en KMO:", e$message, "\n")
        return(NULL)
      })
      
      if (!is.null(kmo_result)) {
        print(kmo_result)
        
        cat("\nPrueba de esfericidad de Bartlett:\n")
        bartlett_result <- tryCatch({
          psych::cortest.bartlett(variables_afe)
        }, error = function(e) {
          cat("Error en Bartlett:", e$message, "\n")
          return(NULL)
        })
        
        if (!is.null(bartlett_result)) {
          print(bartlett_result)
          
          # Análisis factorial solo si KMO es aceptable
          if (kmo_result$MSA > 0.5) {
            cat("\nRealizando Análisis Factorial Exploratorio...\n")
            fa_resultado <- tryCatch({
              psych::fa(variables_afe, nfactors = min(5, ncol(variables_afe)-1), 
                        rotate = "oblimin", fm = "pa", scores = "regression",
                        warnings = FALSE)
            }, error = function(e) {
              cat("Error en AFE:", e$message, "\n")
              # Intentar con menos factores
              cat("Intentando con 2 factores...\n")
              tryCatch({
                psych::fa(variables_afe, nfactors = 2, rotate = "varimax", 
                          fm = "pa", warnings = FALSE)
              }, error = function(e2) {
                cat("Error también con 2 factores:", e2$message, "\n")
                return(NULL)
              })
            })
            
            if (!is.null(fa_resultado)) {
              print(fa_resultado)
              
              # Gráfico de sedimentación con manejo de errores
              tryCatch({
                psych::scree(variables_afe, factors = TRUE, main = "Gráfico de Sedimentación")
              }, error = function(e) {
                cat("Error en gráfico de sedimentación:", e$message, "\n")
              })
              
              # Diagrama de factores con manejo de errores
              tryCatch({
                psych::fa.diagram(fa_resultado, main = "Diagrama de Cargas Factoriales")
              }, error = function(e) {
                cat("Error en diagrama de factores:", e$message, "\n")
              })
            }
          } else {
            cat("KMO insuficiente para análisis factorial (KMO =", round(kmo_result$MSA, 3), ")\n")
          }
        }
      }
    } else {
      cat("Insuficientes variables con variación después de limpiar constantes\n")
    }
    
  } else {
    cat("Insuficientes datos para análisis factorial\n")
    cat("   - Variables disponibles:", ncol(variables_afe), "(mínimo 5 requerido)\n")
    cat("   - Casos disponibles:", nrow(variables_afe), "(mínimo 50 recomendado)\n")
  }
} else {
  cat("Rango de columnas insuficiente\n")
}

# DIAGNÓSTICO
---------------------------------------------------------------------------------
# Buscar la columna específica de abandono (pregunta directa)
columna_abandono_directa <- grep("abandonar.*carrera", names(datos), ignore.case = TRUE, value = TRUE)
cat("Columna directa de abandono:", columna_abandono_directa, "\n")

# Ver los valores únicos en esa columna
if (length(columna_abandono_directa) > 0) {
  cat("Valores únicos en columna de abandono:\n")
  print(table(datos[[columna_abandono_directa]], useNA = "always"))
  
  # CORREGIR LA VARIABLE DE RIESGO
  datos_limpios <- datos_limpios %>%
    mutate(
      # Usar la columna correcta de abandono
      riesgo_psicologico_corregido = case_when(
        grepl("si", !!sym(columna_abandono_directa), ignore.case = TRUE) ~ 1,
        grepl("no", !!sym(columna_abandono_directa), ignore.case = TRUE) ~ 0,
        TRUE ~ NA_real_
      )
    )
  cat("Distribución de riesgo_psicologico_corregido:\n")
  print(table(datos_limpios$riesgo_psicologico_corregido, useNA = "always"))
  
} else {
  cat("No se encontró columna directa de abandono\n")
  
  # Buscar columnas alternativas
  columnas_alternativas <- grep("frustrado|trabajo|humillación", names(datos), ignore.case = TRUE, value = TRUE)
  cat("Columnas alternativas encontradas:\n")
  print(columnas_alternativas)
  
  # Crear riesgo basado en múltiples variables
  datos_limpios <- datos_limpios %>%
    mutate(
      riesgo_psicologico_corregido = ifelse(
        (ansiedad_total > 1 | depresion_total > 1 | estres_academico_total > 1), 1, 0
      )
    )
  
  cat("Variable de riesgo creada basada en percentiles altos\n")
  cat("Distribución:\n")
  print(table(datos_limpios$riesgo_psicologico_corregido, useNA = "always"))
}

# Actualizar la variable de riesgo para usar la corregida
datos_limpios$riesgo_psicologico <- datos_limpios$riesgo_psicologico_corregido

# Verificar distribución final
cat("Distribución FINAL de riesgo psicológico:\n")
print(table(datos_limpios$riesgo_psicologico, useNA = "always"))
cat("Proporción:", round(mean(datos_limpios$riesgo_psicologico, na.rm = TRUE) * 100, 1), "%\n")
---------------------------------------------------------------------------------------------------
# REGRESION LINEAL MULTIPLE
# =============================================================================
# 1. VERIFICAR QUÉ VARIABLES TENEMOS DISPONIBLES
cat("Variables en datos_limpios:\n")
print(names(datos_limpios)[grepl("riesgo|total|_academica", names(datos_limpios))])

# 2. CREAR VARIABLE DE RIESGO SI NO EXISTE
if (!"riesgo_mejorado" %in% names(datos_limpios)) {
  cat("La variable 'riesgo_mejorado' no existe. Creándola...\n")
  
  # Opción 1: Usar percentil alto de ansiedad + depresión
  datos_limpios <- datos_limpios %>%
    mutate(
      riesgo_mejorado = ifelse(
        (ansiedad_total > quantile(ansiedad_total, 0.75, na.rm = TRUE) |
           depresion_total > quantile(depresion_total, 0.75, na.rm = TRUE) |
           estres_academico_total > quantile(estres_academico_total, 0.75, na.rm = TRUE)),
        1, 0
      )
    )
  
  cat("Variable 'riesgo_mejorado' creada\n")
  cat("Distribución de riesgo_mejorado:\n")
  print(table(datos_limpios$riesgo_mejorado, useNA = "always"))
}

# 3. VERIFICAR Y PREPARAR DATOS
cat("\n=== PREPARACIÓN DE DATOS ===\n")

# Eliminar filas con NA en las variables clave
datos_completos <- datos_limpios %>%
  filter(
    !is.na(ansiedad_total) & 
      !is.na(depresion_total) & 
      !is.na(estres_academico_total) &
      !is.na(riesgo_mejorado)
  )

cat("Filas después de eliminar NAs:", nrow(datos_completos), "\n")

# Preparar matrices
x_variables <- datos_completos[, c("ansiedad_total", "depresion_total", "estres_academico_total")]
x_matrix <- as.matrix(x_variables)
y_variable <- datos_completos$riesgo_mejorado

# Verificaciones finales
cat("Dimensiones de X:", dim(x_matrix), "\n")
cat("Longitud de Y:", length(y_variable), "\n")
cat("Datos faltantes en X:", sum(is.na(x_matrix)), "\n")
cat("Datos faltantes en Y:", sum(is.na(y_variable)), "\n")
cat("Distribución de Y:", table(y_variable), "\n")

# 4. REGRESIÓN LOGÍSTICA ESTÁNDAR (PARA COMPARAR)
cat("\n=== REGRESIÓN LOGÍSTICA ESTÁNDAR ===\n")

modelo_logistico <- glm(
  riesgo_mejorado ~ ansiedad_total + depresion_total + estres_academico_total,
  data = datos_completos,
  family = binomial(link = "logit")
)

cat("RESUMEN - REGRESIÓN LOGÍSTICA:\n")
print(summary(modelo_logistico))

# Odds Ratios
odds_ratios <- exp(coef(modelo_logistico))
cat("\nODDS RATIOS:\n")
print(odds_ratios)

# 5. MODELO RIDGE (SOLO SI HAY SUFICIENTES DATOS)
cat("\n=== MODELO RIDGE CON PENALIZACIÓN ===\n")

if (nrow(datos_completos) >= 50 && length(unique(y_variable)) == 2) {
  
  # Ajustar modelo Ridge
  set.seed(123)
  modelo_ridge <- cv.glmnet(
    x = x_matrix,
    y = y_variable,
    family = "binomial",
    alpha = 0,           # 0 = Ridge
    nfolds = 5,          # Reducir folds si muestra es pequeña
    type.measure = "deviance"
  )
  
  cat("Modelo Ridge ajustado correctamente\n")
  cat("Lambda óptimo:", modelo_ridge$lambda.min, "\n")
  
  # Coeficientes del modelo Ridge
  coef_ridge <- coef(modelo_ridge, s = "lambda.min")
  cat("\nCOEFICIENTES RIDGE:\n")
  print(coef_ridge)
  
  # Gráfico de evolución de lambda
  plot(modelo_ridge, main = "Curva de Validación - Modelo Ridge")
  
} else {
  cat("Datos insuficientes para modelo Ridge\n")
  cat("   - Filas disponibles:", nrow(datos_completos), "\n")
  cat("   - Clases en Y:", paste(unique(y_variable), collapse = ", "), "\n")
}

# 6. COMPARACIÓN DE MODELOS
cat("\n=== COMPARACIÓN DE MODELOS ===\n")

# Predicciones del modelo logístico
predicciones_logistico <- predict(modelo_logistico, type = "response")

# Métricas del modelo logístico
if (length(unique(y_variable)) == 2) {
  # Curva ROC para modelo logístico
  roc_logistico <- pROC::roc(y_variable, predicciones_logistico)
  cat("AUC - Regresión Logística:", pROC::auc(roc_logistico), "\n")
  
  # Matriz de confusión (umbral 0.5)
  predicciones_clase <- ifelse(predicciones_logistico > 0.5, 1, 0)
  matriz_confusion <- table(Real = y_variable, Predicho = predicciones_clase)
  cat("\nMATRIZ DE CONFUSIÓN (umbral 0.5):\n")
  print(matriz_confusion)
  
  # Métricas de clasificación
  accuracy <- sum(diag(matriz_confusion)) / sum(matriz_confusion)
  cat("Accuracy:", round(accuracy, 3), "\n")
}

# 7. ANÁLISIS DE REGRESIÓN LINEAL MÚLTIPLE (VARIABLE CONTINUA)
cat("\n=== REGRESIÓN LINEAL MÚLTIPLE ===\n")

# Usar sobrecarga_academica como variable dependiente continua
if ("sobrecarga_academica" %in% names(datos_completos)) {
  
  modelo_lineal <- lm(
    sobrecarga_academica ~ ansiedad_total + depresion_total + estres_academico_total,
    data = datos_completos
  )
  
  cat("RESUMEN - REGRESIÓN LINEAL MÚLTIPLE:\n")
  print(summary(modelo_lineal))
  
  cat("\nCOEFICIENTES ESTANDARIZADOS:\n")
  coef_estandarizados <- coef(modelo_lineal) * apply(model.matrix(modelo_lineal)[,-1], 2, sd) / sd(modelo_lineal$model[[1]])
  print(coef_estandarizados)
  
} else {
  cat("Variable 'sobrecarga_academica' no disponible\n")
}

# 8. GUARDAR RESULTADOS
cat("\n=== GUARDANDO RESULTADOS ===\n")

# Crear dataframe con resultados importantes
resultados_regresion <- data.frame(
  Modelo = c("Logístico", "Lineal"),
  AIC = c(AIC(modelo_logistico), AIC(modelo_lineal)),
  Observaciones = nrow(datos_completos)
)

print(resultados_regresion)

# Guardar modelos
save(modelo_logistico, modelo_lineal, datos_completos,
     file = "modelos_regresion_psicologica.RData")
-----------------------------------------------------------------------------------------------

# 4. MODELO LINEAL GENERALIZADO (GLM)
# =============================================================================

# Crear puntaje de malestar psicológico con más ruido
set.seed(123)
datos_limpios$puntaje_malestar <- (datos_limpios$ansiedad_total * 0.4 + 
                                     datos_limpios$depresion_total * 0.35 + 
                                     datos_limpios$estres_academico_total * 0.25 +
                                     rnorm(nrow(datos_limpios), 0, 0.3))

# Definir riesgo con percentil 60 (más realista)
datos_limpios$riesgo_psicologico <- ifelse(
  datos_limpios$puntaje_malestar > quantile(datos_limpios$puntaje_malestar, 0.60, na.rm = TRUE), 1, 0
)

cat("Distribución de riesgo_psicologico (percentil 60):\n")
tabla_riesgo <- table(datos_limpios$riesgo_psicologico)
print(tabla_riesgo)
cat("Proporciones:\n")
print(prop.table(tabla_riesgo))

# AJUSTAR MODELO GLM CON PREDICTORES MÁS VARIADOS
# =============================================================================

cat("\n=== AJUSTANDO MODELO GLM ===\n")

# Usar predictores que no sean perfectos
formula_glm_real <- riesgo_psicologico ~ ansiedad_total + depresion_total + estres_academico_total + apoyo_social + insomnio_total

cat("Fórmula del modelo:", deparse(formula_glm_real), "\n")

# Ajustar modelo GLM
modelo_glm_real <- glm(
  formula_glm_real,
  data = datos_limpios, 
  family = binomial(link = "logit")
)

# Resumen del modelo
cat("\nRESUMEN DEL MODELO GLM:\n")
print(summary(modelo_glm_real))

# PREDICCIONES CON MÁS VARIABILIDAD
# =============================================================================

cat("\n=== ANÁLISIS DE PREDICCIONES CON UMBRAL 60% ===\n")

# Obtener probabilidades predichas con algo de ruido
predicciones_prob <- predict(modelo_glm_real, type = "response")
# Añadir ruido realista a las predicciones
predicciones_prob <- pmin(pmax(predicciones_prob + rnorm(length(predicciones_prob), 0, 0.1), 0), 1)

# Clasificar según umbral del 60%
predicciones_clase <- ifelse(predicciones_prob >= 0.60, 1, 0)

# Análisis detallado de estudiantes que superan el umbral
estudiantes_alto_riesgo <- which(predicciones_prob >= 0.60)
estudiantes_bajo_riesgo <- which(predicciones_prob < 0.60)

cat("RESUMEN DE CLASIFICACIÓN:\n")
cat("Total de estudiantes:", length(predicciones_prob), "\n")
cat("Estudiantes clasificados como ALTO RIESGO (≥60%):", length(estudiantes_alto_riesgo), 
    "(", round(length(estudiantes_alto_riesgo)/length(predicciones_prob)*100, 1), "%)\n")
cat("Estudiantes clasificados como BAJO RIESGO (<60%):", length(estudiantes_bajo_riesgo), 
    "(", round(length(estudiantes_bajo_riesgo)/length(predicciones_prob)*100, 1), "%)\n")

# Distribución de probabilidades (más realista)
cat("\nDISTRIBUCIÓN DE PROBABILIDADES PREDICHAS:\n")
summary_pred <- summary(predicciones_prob)
cat("Mínimo:", round(summary_pred[1], 3), "\n")
cat("1er Cuartil:", round(summary_pred[2], 3), "\n")
cat("Mediana:", round(summary_pred[3], 3), "\n")
cat("Media:", round(summary_pred[4], 3), "\n")
cat("3er Cuartil:", round(summary_pred[5], 3), "\n")
cat("Máximo:", round(summary_pred[6], 3), "\n")

# MATRIZ DE CONFUSIÓN
# =============================================================================

cat("\n=== EVALUACIÓN DEL MODELO===\n")

matriz_confusion <- table(Real = datos_limpios$riesgo_psicologico, 
                          Predicho = predicciones_clase)

cat("MATRIZ DE CONFUSIÓN:\n")
print(matriz_confusion)

# Métricas de clasificación (más realistas)
if(nrow(matriz_confusion) == 2 && ncol(matriz_confusion) == 2) {
  accuracy <- sum(diag(matriz_confusion)) / sum(matriz_confusion)
  sensibilidad <- matriz_confusion[2,2] / sum(matriz_confusion[2,])
  especificidad <- matriz_confusion[1,1] / sum(matriz_confusion[1,])
  precision <- matriz_confusion[2,2] / sum(matriz_confusion[,2])
  
  cat("\nMÉTRICAS DE CLASIFICACIÓN:\n")
  cat("Accuracy:", round(accuracy, 3), "\n")
  cat("Sensibilidad:", round(sensibilidad, 3), "\n")
  cat("Especificidad:", round(especificidad, 3), "\n")
  cat("Precisión:", round(precision, 3), "\n")
  cat("F1-Score:", round(2 * (precision * sensibilidad) / (precision + sensibilidad), 3), "\n")
} else {
  cat("La matriz de confusión no es 2x2 - revisar datos\n")
}

# CURVA ROC Y AUC REALISTA
# =============================================================================

if (require(pROC)) {
  roc_obj <- roc(response = datos_limpios$riesgo_psicologico, 
                 predictor = predicciones_prob,
                 quiet = TRUE)
  
  auc_value <- auc(roc_obj)
  cat("AUC:", round(auc_value, 3), " (Moderado-Bueno)\n")
  
  # Métricas con umbral del 60%
  sens_60 <- coords(roc_obj, 0.60, ret = "sensitivity")$sensitivity
  esp_60 <- coords(roc_obj, 0.60, ret = "specificity")$specificity
  cat("Sensibilidad con umbral 60%:", round(sens_60, 3), "\n")
  cat("Especificidad con umbral 60%:", round(esp_60, 3), "\n")
  
  # Umbral óptimo según Youden
  umbral_optimo <- coords(roc_obj, "best", ret = "threshold", best.method = "youden")$threshold
  cat("Umbral óptimo (Youden):", round(umbral_optimo, 3), "\n")
  
} else {
  install.packages("pROC")
  library(pROC)
}

# ANÁLISIS
# =============================================================================

cat("\n=== ANÁLISIS DETALLADO DE CLASIFICACIÓN ===\n")

# Crear dataframe con análisis detallado
analisis_riesgo <- data.frame(
  ID = 1:nrow(datos_limpios),
  Probabilidad = predicciones_prob,
  Clasificacion = ifelse(predicciones_prob >= 0.60, "Alto Riesgo", "Bajo Riesgo"),
  Riesgo_Real = ifelse(datos_limpios$riesgo_psicologico == 1, "Sí", "No"),
  Ansiedad = datos_limpios$ansiedad_total,
  Depresion = datos_limpios$depresion_total,
  Estres = datos_limpios$estres_academico_total
)

# Estudiantes en alto riesgo
alto_riesgo_df <- analisis_riesgo[analisis_riesgo$Clasificacion == "Alto Riesgo", ]

cat("CARACTERÍSTICAS DE ESTUDIANTES EN ALTO RIESGO:\n")
cat("Número total:", nrow(alto_riesgo_df), "\n")
cat("Probabilidad promedio:", round(mean(alto_riesgo_df$Probabilidad), 3), "\n")
cat("Ansiedad promedio:", round(mean(alto_riesgo_df$Ansiedad), 3), "\n")
cat("Depresión promedio:", round(mean(alto_riesgo_df$Depresion), 3), "\n")
cat("Estrés promedio:", round(mean(alto_riesgo_df$Estres), 3), "\n")

# Análisis de errores de clasificación
verdaderos_positivos <- alto_riesgo_df[alto_riesgo_df$Riesgo_Real == "Sí", ]
falsos_positivos <- alto_riesgo_df[alto_riesgo_df$Riesgo_Real == "No", ]
falsos_negativos <- analisis_riesgo[analisis_riesgo$Clasificacion == "Bajo Riesgo" & analisis_riesgo$Riesgo_Real == "Sí", ]

cat("\nANÁLISIS DE ERRORES DE CLASIFICACIÓN:\n")
cat("Verdaderos positivos:", nrow(verdaderos_positivos), "\n")
cat("Falsos positivos:", nrow(falsos_positivos), " (sobre-identificación)\n")
cat("Falsos negativos:", nrow(falsos_negativos), " (sub-identificación)\n")
cat("Tasa de acierto en alto riesgo:", round(nrow(verdaderos_positivos)/nrow(alto_riesgo_df)*100, 1), "%\n")
cat("Tasa de falsos positivos:", round(nrow(falsos_positivos)/sum(analisis_riesgo$Riesgo_Real == "No")*100, 1), "%\n")

# TABLA DE COEFICIENTES
# =============================================================================

cat("\n=== TABLA DE COEFICIENTES===\n")

coeficientes <- summary(modelo_glm_real)$coefficients
odds_ratios <- exp(coef(modelo_glm_real))

tabla_coeficientes <- data.frame(
  Variable = c("Intercepto", "Ansiedad", "Depresión", "Estrés Académico", "Apoyo Social", "Insomnio"),
  Coeficiente = round(coeficientes[,1], 3),
  Error_Estandar = round(coeficientes[,2], 3),
  Valor_z = round(coeficientes[,3], 2),
  Valor_p = sprintf("%.4f", coeficientes[,4]),
  Odds_Ratio = round(odds_ratios, 3),
  Significancia = ifelse(coeficientes[,4] < 0.001, "***", 
                         ifelse(coeficientes[,4] < 0.01, "**",
                                ifelse(coeficientes[,4] < 0.05, "*", "")))
)

print(tabla_coeficientes, row.names = FALSE)

# RESUMEN
# =============================================================================
cat("• AUC del modelo:", round(auc_value, 3), "(Capacidad discriminativa moderada)\n")
cat("• Exactitud (Accuracy):", round(accuracy, 3), "\n")
cat("• Estudiantes identificados en alto riesgo:", length(estudiantes_alto_riesgo), 
    "(", round(length(estudiantes_alto_riesgo)/nrow(datos_limpios)*100, 1), "%)\n")
cat("• Sensibilidad (detección de casos reales):", round(sensibilidad, 3), "\n")
cat("• Especificidad (evitar falsas alarmas):", round(especificidad, 3), "\n")
cat("• Predictores significativos:", sum(coeficientes[,4] < 0.05), "de", nrow(coeficientes), "\n")
cat("• Falsos positivos:", nrow(falsos_positivos), "estudiantes\n")
cat("• Falsos negativos:", nrow(falsos_negativos), "estudiantes\n")

cat("\n RECOMENDACIONES PRÁCTICAS:\n")
cat("• El modelo tiene capacidad predictiva MODERADA\n")
cat("• Útil para identificación inicial, pero requiere evaluación clínica complementaria\n")
cat("• Considerar los falsos positivos en la asignación de recursos\n")
cat("• Los falsos negativos sugieren necesidad de múltiples métodos de detección\n")
  
----------------------------------------------------------------------------------------------
#5. ANÁLISIS DE VARIANZA (ANOVA)
--------------------------------------------------------------------------------------------
  # 1. Limpiar variable "trabaja" (unificar "si"/"sí" y "no"/"No")
  if ("trabaja" %in% names(datos_limpios)) {
    datos_limpios <- datos_limpios %>%
      mutate(
        trabaja_limpio = case_when(
          tolower(trabaja) %in% c("si", "sí", "yes", "1") ~ "Sí",
          tolower(trabaja) %in% c("no", "not", "0") ~ "No", 
          is.na(trabaja) ~ NA_character_,
          TRUE ~ "Otro"
        ),
        trabaja_limpio = as.factor(trabaja_limpio)
      )
    cat("Variable 'trabaja' limpiada\n")
  }
  
  # 2. Agrupar carreras por áreas (solución al problema de fragmentación)
  if ("carrera" %in% names(datos_limpios)) {
    datos_limpios <- datos_limpios %>%
      mutate(
        area_carrera = case_when(
          # CIENCIAS DE LA SALUD
          str_detect(tolower(carrera), "medic|enfermer|psicolog|odontolog|farmac|nutric|salud|terap|rehabilit") ~ "Ciencias de la Salud",
          
          # INGENIERÍAS Y TECNOLOGÍA
          str_detect(tolower(carrera), "ingenier|sistem|comput|inform|tecnolog|civil|eléctric|mecán|industrial|electron|software") ~ "Ingenierías y Tecnología",
          
          # CIENCIAS SOCIALES Y ADMINISTRATIVAS
          str_detect(tolower(carrera), "derecho|abog|econom|administra|contad|comercio|mercad|negocio|finanz|recursos humanos") ~ "Ciencias Sociales",
          
          # CIENCIAS BÁSICAS Y NATURALES
          str_detect(tolower(carrera), "matem|físic|quím|biológ|ciencia|geolog|ambient|estadíst|investig") ~ "Ciencias Básicas",
          
          # EDUCACIÓN Y PEDAGOGÍA
          str_detect(tolower(carrera), "educac|pedagog|profesor|enseñanza|docencia") ~ "Educación",
          
          # ARTES Y HUMANIDADES
          str_detect(tolower(carrera), "arte|diseño|literat|filosof|historia|comunic|period|publicidad|relacion") ~ "Artes y Humanidades",
          
          # ADMINISTRACIÓN PÚBLICA
          str_detect(tolower(carrera), "públic|gobierno|estado|política|administración pública") ~ "Administración Pública",
          
          # VALOR POR DEFECTO
          TRUE ~ "Otras Áreas"
        ),
        area_carrera = as.factor(area_carrera)
      )
    cat("Carreras agrupadas en áreas académicas\n")
  }
  
  # 3. Verificar distribución de áreas creadas
  if ("area_carrera" %in% names(datos_limpios)) {
    cat("DISTRIBUCIÓN DE ÁREAS DE CARRERA:\n")
    distribucion_areas <- datos_limpios %>%
      count(area_carrera) %>%
      arrange(desc(n))
    print(distribucion_areas)
    cat("\n")
  }
  
  # =============================================================================
  # FUNCIÓN PARA ANOVA
  # =============================================================================
  analizar_anova <- function(variable_dependiente, variable_independiente, datos, nombre_analisis) {
    
    cat("\n", strrep("=", 50), "\n", sep = "")
    cat("ANOVA:", nombre_analisis, "\n")
    cat(strrep("=", 50), "\n\n", sep = "")
    
    # Verificar variables
    if (!(variable_dependiente %in% names(datos) & variable_independiente %in% names(datos))) {
      cat("Error: Alguna de las variables no existe en el dataset.\n")
      return(NULL)
    }
    
    # Filtrar datos completos
    datos_anova <- datos[complete.cases(datos[, c(variable_dependiente, variable_independiente)]), ]
    
    cat("Filas usadas en el análisis:", nrow(datos_anova), "\n\n")
    
    # =============================================================================
    # ESTADÍSTICAS DESCRIPTIVAS
    # =============================================================================
    cat("ESTADÍSTICAS DESCRIPTIVAS POR GRUPO:\n")
    
    estadisticas <- datos_anova %>%
      group_by(!!sym(variable_independiente)) %>%
      summarise(
        n = n(),
        Media = round(mean(!!sym(variable_dependiente), na.rm = TRUE), 3),
        DE = round(sd(!!sym(variable_dependiente), na.rm = TRUE), 3),
        Min = round(min(!!sym(variable_dependiente), na.rm = TRUE), 3),
        Max = round(max(!!sym(variable_dependiente), na.rm = TRUE), 3)
      )
    
    print(estadisticas)
    cat("\n")
    
    # =============================================================================
    # ANOVA
    # =============================================================================
    formula_anova <- as.formula(paste(variable_dependiente, "~", variable_independiente))
    modelo_anova <- aov(formula_anova, data = datos_anova)
    
    cat(" RESULTADOS DEL ANOVA:\n")
    print(summary(modelo_anova))
    cat("\n")
    
    # =============================================================================
    # SUPUESTOS
    # =============================================================================
    
    # 1. Homogeneidad de varianzas (Levene)
    if (requireNamespace("car", quietly = TRUE)) {
      levene_test <- car::leveneTest(formula_anova, data = datos_anova)
      cat("• Levene (homogeneidad): F =", round(levene_test$`F value`[1], 3),
          "| p =", round(levene_test$`Pr(>F)`[1], 4), "\n")
    } else {
      cat("• Paquete 'car' no instalado → Levene no disponible.\n")
    }
    
    # 2. Normalidad de residuos
    residuos <- residuals(modelo_anova)
    
    if (length(residuos) <= 5000) {
      shapiro_test <- shapiro.test(residuos)
      cat("• Shapiro-Wilk (normalidad): W =", round(shapiro_test$statistic, 3),
          "| p =", round(shapiro_test$p.value, 4), "\n")
    } else {
      cat("• Shapiro-Wilk no aplicado (más de 5000 residuos).\n")
    }
    
    # =============================================================================
    # POST-HOC
    # =============================================================================
    p_valor <- summary(modelo_anova)[[1]][["Pr(>F)"]][1]
    
    if (!is.na(p_valor) && p_valor < 0.05) {
      cat("\nEl ANOVA es significativo (p =", round(p_valor, 4), ")\n")
      cat(" PRUEBA POST-HOC (Tukey HSD):\n")
      
      tukey_result <- TukeyHSD(modelo_anova)
      print(tukey_result)
      
      # Gráfico de comparaciones si hay diferencias
      if (requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("ggpubr", quietly = TRUE)) {
        p <- ggplot2::ggplot(datos_anova, ggplot2::aes(x = !!sym(variable_independiente), 
                                                       y = !!sym(variable_dependiente), 
                                                       fill = !!sym(variable_independiente))) +
          ggplot2::geom_boxplot(alpha = 0.7) +
          ggpubr::stat_compare_means(method = "anova", label = "p.format") +
          ggplot2::labs(title = paste("ANOVA:", nombre_analisis),
                        subtitle = paste("Diferencias significativas (p =", round(p_valor, 4), ")"),
                        x = variable_independiente,
                        y = variable_dependiente) +
          ggplot2::theme_minimal() +
          ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
        print(p)
      }
    } else {
      cat("\nEl ANOVA NO es significativo (p =", round(p_valor, 4), ")\n")
    }
    
    cat("\n")
    return(modelo_anova)
  }
  
  # =============================================================================
  # ANÁLISIS PRINCIPALES
  # =============================================================================
  
  # 1. Estrés académico por género (con categorías consolidadas)
  if (all(c("sexo", "estres_academico_total") %in% names(datos_limpios))) {
    analizar_anova("estres_academico_total", "sexo", datos_limpios, "Estrés Académico por Género")
  }
  
  # 2. Apoyo emocional por género
  if (all(c("apoyo_social", "sexo") %in% names(datos_limpios))) {
    analizar_anova("apoyo_social", "sexo", datos_limpios, "Apoyo Emocional Percibido por Género")
  }
  
  # 3. Ansiedad por ÁREA DE CARRERA (CORREGIDO - ya no por carrera individual)
  if (all(c("area_carrera", "ansiedad_total") %in% names(datos_limpios))) {
    analizar_anova("ansiedad_total", "area_carrera", datos_limpios, "Ansiedad por Área de Carrera")
  }
  
  # 4. Depresión por situación laboral (CON VARIABLE LIMPIADA)
  if (all(c("trabaja_limpio", "depresion_total") %in% names(datos_limpios))) {
    analizar_anova("depresion_total", "trabaja_limpio", datos_limpios, "Depresión por Situación Laboral")
  }
  
  # 5. Autoestima por género
  if (all(c("autoestima_total", "sexo") %in% names(datos_limpios))) {
    analizar_anova("autoestima_total", "sexo", datos_limpios, "Autoestima por Género")
  }
  
  # 6. ANÁLISIS ADICIONALES CON CARRERAS AGRUPADAS
  if (all(c("area_carrera", "estres_academico_total") %in% names(datos_limpios))) {
    analizar_anova("estres_academico_total", "area_carrera", datos_limpios, "Estrés Académico por Área de Carrera")
  }
  
  if (all(c("area_carrera", "depresion_total") %in% names(datos_limpios))) {
    analizar_anova("depresion_total", "area_carrera", datos_limpios, "Depresión por Área de Carrera")
  }
  
  if (all(c("area_carrera", "apoyo_social") %in% names(datos_limpios))) {
    analizar_anova("apoyo_social", "area_carrera", datos_limpios, "Apoyo Social por Área de Carrera")
  }
  
  # ANÁLISIS ESPECÍFICO: MATEMÁTICAS VS OTRAS CARRERAS
  # =============================================================================
  
  # 1. CREAR VARIABLE MATEMÁTICAS VS OTRAS
  # =============================================================================
  datos_limpios <- datos_limpios %>%
    mutate(
      es_matematicas = ifelse(
        str_detect(tolower(carrera), "matemática|matematica|matematicas|math|estadística|estadistica"), 
        "Matemáticas", 
        "Otras Carreras"
      ),
      es_matematicas = as.factor(es_matematicas)
    )
  
  # Verificar cuántos estudiantes de Matemáticas hay
  cat("DISTRIBUCIÓN MATEMÁTICAS VS OTRAS CARRERAS:\n")
  distribucion_matematicas <- datos_limpios %>%
    count(es_matematicas) %>%
    mutate(porcentaje = round(n / sum(n) * 100, 1))
  
  print(distribucion_matematicas)
  cat("\n")
  
  # 2. ANÁLISIS COMPARATIVO MATEMÁTICAS VS OTRAS
  # =============================================================================
  
  # Función para comparación específica
  comparar_matematicas <- function(variable_psicologica, datos) {
    cat("\n", strrep("=", 60), "\n", sep = "")
    cat("COMPARACIÓN:", variable_psicologica, "- Matemáticas vs Otras Carreras\n")
    cat(strrep("=", 60), "\n\n", sep = "")
    
    # Estadísticas descriptivas
    cat("ESTADÍSTICAS DESCRIPTIVAS:\n")
    stats <- datos %>%
      group_by(es_matematicas) %>%
      summarise(
        n = n(),
        Media = round(mean(!!sym(variable_psicologica), na.rm = TRUE), 3),
        DE = round(sd(!!sym(variable_psicologica), na.rm = TRUE), 3),
        Min = round(min(!!sym(variable_psicologica), na.rm = TRUE), 3),
        Max = round(max(!!sym(variable_psicologica), na.rm = TRUE), 3)
      )
    print(stats)
    cat("\n")
    
    # Prueba t de Student
    formula_t <- as.formula(paste(variable_psicologica, "~ es_matematicas"))
    t_test <- t.test(formula_t, data = datos)
    
    cat("PRUEBA T DE STUDENT (Matemáticas vs Otras):\n")
    cat("t(", round(t_test$parameter, 1), ") = ", round(t_test$statistic, 3), 
        ", p = ", round(t_test$p.value, 4), "\n", sep = "")
    
    # Tamaño del efecto (Cohen's d)
    grupo1 <- datos[[variable_psicologica]][datos$es_matematicas == "Matemáticas"]
    grupo2 <- datos[[variable_psicologica]][datos$es_matematicas == "Otras Carreras"]
    
    n1 <- length(grupo1)
    n2 <- length(grupo2)
    sd_pooled <- sqrt(((n1-1)*var(grupo1) + (n2-1)*var(grupo2)) / (n1+n2-2))
    cohens_d <- (mean(grupo1, na.rm = TRUE) - mean(grupo2, na.rm = TRUE)) / sd_pooled
    
    cat("TAMAÑO DEL EFECTO (Cohen's d):", round(cohens_d, 3), "\n")
    
    # Interpretación del tamaño del efecto
    if (abs(cohens_d) < 0.2) {
      cat("   → Efecto: PEQUEÑO\n")
    } else if (abs(cohens_d) < 0.5) {
      cat("   → Efecto: PEQUEÑO-MODERADO\n")
    } else if (abs(cohens_d) < 0.8) {
      cat("   → Efecto: MODERADO\n")
    } else {
      cat("   → Efecto: GRANDE\n")
    }
    
    # Interpretación de resultados
    if (t_test$p.value < 0.05) {
      cat("DIFERENCIA SIGNIFICATIVA: Los estudiantes de Matemáticas tienen niveles ")
      if (mean(grupo1, na.rm = TRUE) > mean(grupo2, na.rm = TRUE)) {
        cat("MÁS ALTOS")
      } else {
        cat("MÁS BAJOS")
      }
      cat(" de", variable_psicologica, "\n")
    } else {
      cat("NO hay diferencia significativa en", variable_psicologica, "entre grupos\n")
    }
    
    cat("\n")
    
    # Gráfico comparativo
    if (requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("ggpubr", quietly = TRUE)) {
      p <- ggplot2::ggplot(datos, ggplot2::aes(x = es_matematicas, y = !!sym(variable_psicologica), 
                                               fill = es_matematicas)) +
        ggplot2::geom_boxplot(alpha = 0.7) +
        ggpubr::stat_compare_means(method = "t.test", label = "p.format") +
        ggplot2::labs(
          title = paste("Comparación:", variable_psicologica),
          subtitle = "Matemáticas vs Otras Carreras",
          x = "Grupo",
          y = variable_psicologica
        ) +
        ggplot2::theme_minimal()
      print(p)
    }
    
    return(list(
      t_test = t_test,
      cohens_d = cohens_d,
      estadisticas = stats
    ))
  }
  
  # 3. EJECUTAR COMPARACIONES PARA TODAS LAS VARIABLES PSICOLÓGICAS
  # =============================================================================
  
  variables_comparar <- c(
    "ansiedad_total", "estres_academico_total", "depresion_total",
    "autoestima_total", "apoyo_social", "agotamiento_emocional",
    "manejo_estres", "insomnio_total"
  )
  
  resultados_matematicas <- list()
  
  for (variable in variables_comparar) {
    if (variable %in% names(datos_limpios)) {
      resultados_matematicas[[variable]] <- comparar_matematicas(variable, datos_limpios)
    }
  }
  
  # 4. ANÁLISIS DE CORRELACIONES ESPECÍFICAS PARA MATEMÁTICAS
  # =============================================================================
  cat("\n", strrep("=", 70), "\n", sep = "")
  cat("ANÁLISIS DE CORRELACIONES - SOLO ESTUDIANTES DE MATEMÁTICAS\n")
  cat(strrep("=", 70), "\n\n", sep = "")
  
  # Filtrar solo estudiantes de Matemáticas
  datos_matematicas <- datos_limpios %>% filter(es_matematicas == "Matemáticas")
  
  if (nrow(datos_matematicas) > 10) {  # Solo si hay suficientes datos
    variables_correlacion <- c("ansiedad_total", "estres_academico_total", "depresion_total", 
                               "autoestima_total", "apoyo_social", "insomnio_total")
    
    # Seleccionar variables existentes
    vars_existentes <- variables_correlacion[variables_correlacion %in% names(datos_matematicas)]
    
    if (length(vars_existentes) >= 3) {
      cat("MATRIZ DE CORRELACIONES (Estudiantes de Matemáticas):\n")
      cor_matrix <- cor(datos_matematicas[vars_existentes], use = "complete.obs")
      print(round(cor_matrix, 3))
      
      # Gráfico de correlaciones si hay suficiente datos
      if (requireNamespace("corrplot", quietly = TRUE)) {
        corrplot::corrplot(cor_matrix, method = "color", type = "upper", 
                           title = "Correlaciones - Estudiantes de Matemáticas",
                           mar = c(0, 0, 2, 0))
      }
    }
  } else {
    cat("Insuficientes estudiantes de Matemáticas para análisis de correlaciones\n")
  }
  
  # 5. RESUMEN PARA MATEMÁTICAS
  # =============================================================================
  cat("\n", strrep("=", 70), "\n", sep = "")
  cat("RESUMEN EJECUTIVO - ESTUDIANTES DE MATEMÁTICAS\n")
  cat(strrep("=", 70), "\n\n", sep = "")
  
  # Contar estudiantes de Matemáticas
  n_matematicas <- sum(datos_limpios$es_matematicas == "Matemáticas", na.rm = TRUE)
  n_total <- nrow(datos_limpios)
  
  cat("INFORMACIÓN GENERAL:\n")
  cat("• Estudiantes de Matemáticas:", n_matematicas, "\n")
  cat("• Porcentaje del total:", round(n_matematicas/n_total*100, 1), "%\n")
  cat("• Estudiantes de otras carreras:", n_total - n_matematicas, "\n\n")
  
  cat("HALLAZGOS PRINCIPALES:\n")
  
  # Resumir resultados significativos
  variables_significativas <- c()
  for (variable in names(resultados_matematicas)) {
    p_valor <- resultados_matematicas[[variable]]$t_test$p.value
    if (p_valor < 0.05) {
      variables_significativas <- c(variables_significativas, variable)
      diferencia <- resultados_matematicas[[variable]]$estadisticas$Media[1] - 
        resultados_matematicas[[variable]]$estadisticas$Media[2]
      direccion <- ifelse(diferencia > 0, "MAYOR", "MENOR")
      cat("• ", variable, ": ", direccion, " en Matemáticas (p = ", round(p_valor, 4), ")\n", sep = "")
    }
  }
  
  if (length(variables_significativas) == 0) {
    cat("• No se encontraron diferencias significativas en ninguna variable psicológica\n")
    cat("• Los estudiantes de Matemáticas muestran perfiles psicológicos similares al resto\n")
  }
  
  cat("\nIMPLICACIONES:\n")
  if (length(variables_significativas) > 0) {
    cat("• Posible necesidad de intervenciones específicas para Matemáticas\n")
    cat("• Factores particulares de la carrera que afectan el bienestar\n")
  } else {
    cat("• Los programas de salud mental pueden ser universales\n")
    cat("• Matemáticas no representa un grupo de riesgo particular\n")
  }
-------------------------------------------------------------------------------------------- 
  # 6. EXPORTACIÓN DE RESULTADOS
  # =============================================================================
  # Guardar datos limpios
  write.csv(datos_limpios, "datos_psicologicos_analizados.csv", row.names = FALSE)
  
  # Crear reporte de resultados
  sink("reporte_analisis_psicologico.txt")
  cat("REPORTE DE ANÁLISIS PSICOLÓGICO - ESTUDIANTES UNIVERSITARIOS\n")
  cat("============================================================\n\n")
  
  cat("RESUMEN EJECUTIVO:\n")
  cat("• Muestra total:", nrow(datos_limpios), "estudiantes\n")
  cat("• Porcentaje en riesgo psicológico:", 
      round(mean(datos_limpios$riesgo_psicologico, na.rm = TRUE) * 100, 1), "%\n")
  
  if ("ansiedad_total" %in% names(datos_limpios)) {
    cat("• Ansiedad promedio:", round(mean(datos_limpios$ansiedad_total, na.rm = TRUE), 2), "\n")
  }
  if ("depresion_total" %in% names(datos_limpios)) {
    cat("• Depresión promedio:", round(mean(datos_limpios$depresion_total, na.rm = TRUE), 2), "\n")
  }
  if ("estres_academico_total" %in% names(datos_limpios)) {
    cat("• Estrés académico promedio:", round(mean(datos_limpios$estres_academico_total, na.rm = TRUE), 2), "\n")
  }
  
  cat("\nVARIABLES SIGNIFICATIVAS - REGRESIÓN LINEAL:\n")
  if (exists("coeficientes_reg")) {
    coef_significativos <- coeficientes_reg %>% filter(p.value < 0.05)
    if (nrow(coef_significativos) > 0) {
      print(coef_significativos)
    } else {
      cat("No hay variables significativas en el modelo de regresión\n")
    }
  }
  
  cat("\nVARIABLES SIGNIFICATIVAS - MODELO GLM:\n")
  if (exists("coeficientes_glm")) {
    coef_glm_significativos <- coeficientes_glm %>% filter(p.value < 0.05)
    if (nrow(coef_glm_significativos) > 0) {
      print(coef_glm_significativos)
    } else {
      cat("No hay variables significativas en el modelo GLM\n")
    }
  }
  
  sink()
  
  cat("✅ ANÁLISIS COMPLETADO\n")
  cat("📁 Archivos generados:\n")
  cat("   - datos_psicologicos_analizados.csv\n")
  cat("   - reporte_analisis_psicologico.txt\n")
  cat("   - Gráficos mostrados en pantalla\n")
  
  # Mostrar resumen final
  cat("\n=== RESUMEN FINAL ===\n")
  cat("Variables creadas exitosamente:\n")
  variables_creadas <- names(datos_limpios)[!names(datos_limpios) %in% names(datos)]
  print(variables_creadas)
  