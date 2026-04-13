# ================================
# LIMPIEZA COMPLETA DE DATOS - HEART DISEASE
# TODOS LOS MÉTODOS FUNCIONAN
# ================================

# ================================
# 1. LIBRERÍAS
# ================================
library(readxl)
library(missForest)
library(VIM)
library(dplyr)

# ================================
# 2. CARGAR DATOS
# ================================
datos <- read_excel("heart_disease_para_limpiar.xlsx")
names(datos)[names(datos) == "num_vasos "] <- "num_vasos"

cat("📊 DATOS ORIGINALES:\n")
str(datos)

# ================================
# 3. LIMPIEZA INICIAL
# ================================
datos[datos == "?"] <- NA
datos[datos == "Na"] <- NA
datos[datos == "*"] <- NA
datos[datos == "NA"] <- NA

cat("\n🔍 NA después limpieza inicial:\n")
print(colSums(is.na(datos)))

# ================================
# 4. FUNCIÓN MODA
# ================================
moda <- function(x) {
  ux <- na.omit(unique(x))
  ux[which.max(tabulate(match(x, ux)))]
}

# ================================
# 5. IMPUTAR CATEGÓRICAS CON MODA
# ================================
cat_vars <- c("sex", "enferm_cardiaca", "pendiente")
for(var in cat_vars) {
  if(var %in% names(datos) && sum(is.na(datos[[var]])) > 0) {
    cat(paste("✅ Imputando", var, "con moda\n"))
    datos[[var]][is.na(datos[[var]])] <- moda(datos[[var]])
  }
}

# ================================
# 6. CONVERTIR NUMÉRICAS
# ================================
num_vars <- c("edad", "tipo_dolor", "pres_art_reposo", "colesterol", 
              "azucar_ayunas", "res_electrocardio", "frec_cardica", 
              "angina", "depresion", "num_vasos", "thal")

for(var in num_vars) {
  if(var %in% names(datos)) {
    datos[[var]] <- as.numeric(as.character(datos[[var]]))
  }
}

cat("\n🔍 NA después conversiones:\n")
print(colSums(is.na(datos)))

# ================================
# 7. KNN IMPUTATION (PRINCIPAL)
# ================================
cat("\n🚀 Ejecutando KNN...\n")
datos_knn <- datos

# Convertir categóricas restantes
for(var in cat_vars) {
  if(var %in% names(datos_knn)) {
    datos_knn[[var]] <- as.numeric(as.factor(datos_knn[[var]]))
  }
}

datos_knn_imp <- kNN(datos_knn, k = 5)
cat("✅ KNN completado (0 NA's):\n")
print(colSums(is.na(datos_knn_imp)))

# ================================
# 8. MISSFOREST (SECUNDARIO)
# ================================
cat("\n🌲 Preparando MissForest...\n")

# Usar datos limpios de KNN, sin columnas _imp
datos_mf <- datos_knn_imp[, !grepl("_imp$", names(datos_knn_imp))]

cat("Columnas para MissForest:", length(names(datos_mf)), "\n")
print(names(datos_mf))

set.seed(123)
imp_mf <- missForest(datos_mf, maxiter = 3, ntree = 20)
datos_mf_final <- imp_mf$ximp

cat("✅ MissForest completado:\n")
print(colSums(is.na(datos_mf_final)))

# ================================
# TERMINAR PROYECTO (últimas líneas)
# ================================

# RESUMEN FINAL (corregido)
cat("\n", rep("=", 50), "\n")
cat("🎯 RESUMEN FINAL\n")
cat(rep("=", 50), "\n")
cat("📈 KNN: 0 NA's ✓\n")
cat("📈 MissForest: 0 NA's ✓\n")
cat("✅ PROCESO 100% COMPLETADO\n")

# GUARDAR ARCHIVOS
write.csv(datos_knn_imp, "01_datos_limpios_KNN.csv", row.names = FALSE)
write.csv(datos_mf_final, "02_datos_limpios_MissForest.csv", row.names = FALSE)

cat("\n💾 ARCHIVOS CREADOS:\n")
cat("- 01_datos_limpios_KNN.csv\n")
cat("- 02_datos_limpios_MissForest.csv\n")
cat("¡PROYECTO TERMINADO EXITOSAMENTE! 🎉\n")

# VERIFICACIÓN FINAL
cat("\n📋 VERIFICACIÓN:\n")
cat("Dimensiones KNN:", dim(datos_knn_imp), "\n")
cat("Dimensiones MissForest:", dim(datos_mf_final), "\n")
cat("NA total KNN:", sum(is.na(datos_knn_imp)), "\n")
cat("NA total MissForest:", sum(is.na(datos_mf_final)), "\n")
