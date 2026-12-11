#


#######################################################################
#funcion para evaluar modelos
evaluar_modelo <- function(modelo, datos_test, variable_real = "PM25",tipoModelo,y_test) {
  predicciones <- predict(modelo, newdata = datos_test)
  
  
  if(tipoModelo=="XGB"){
    valores_reales <- y_test
  }
  else{
    valores_reales <- datos_test[[variable_real]]
  }
  # Extraer los valores reales de la variable objetivo
  
  df <- data.frame(predicciones=predicciones, valores_reales=valores_reales)
  df <- df[df$predicciones>0,]
  # Calcular metricas
  r2 <- cor(df$predicciones, df$valores_reales)^2
  pearson <- cor(df$valores_reales, df$predicciones, method = "pearson")
  rmse <- sqrt(mean((df$predicciones - df$valores_reales)^2))
  bias <- mean(df$predicciones - df$valores_reales)
  
  # Resultados
  resultados <- data.frame(
    R2 = round(r2, 5),
    Pearson = round(pearson, 3),
    RMSE = round(rmse, 3),
    Bias = round(bias, 3),
    Min_Pred = round(min(df$predicciones), 3),
    Max_Pred = round(max(df$predicciones), 3)
  )
  
  return(resultados)
}

rm(list = setdiff(ls(), "evaluar_modelo"))
## Modelo predictivo SVR  temporal ----
estacion <- "CH"
modelo <- "1"
dir <- paste0("D:/Josefina/Proyectos/ProyectoChile/", estacion, "/modelos/ParticionDataSet/")
#Data 
# test_data <- read.csv(paste("D:/Josefina/Proyectos/ProyectoChile/",estacion,"/modelos/ParticionDataSet/Modelo_",modelo,"/M",modelo,"_test_",estacion,".csv",sep=""))
# train_data <- read.csv(paste("D:/Josefina/Proyectos/ProyectoChile/",estacion,"/modelos/ParticionDataSet/Modelo_",modelo,"/M",modelo,"_train_",estacion,".csv",sep=""))

# Lectura de datasets
train_data <- read.csv( paste0(dir, "Modelo_", modelo, "_V02/M", modelo,"_train_", estacion, ".csv"))
test_data <- read.csv(paste0(dir, "Modelo_", modelo, "_V02/M", modelo,"_test_", estacion, ".csv"))

#Guardar modelo
setwd(paste("D:/Josefina/Proyectos/Tesis/",estacion,"/modelos/",sep=""))
getwd()



objetos <- load("D:/Josefina/Proyectos/Tesis/CH/modelos/01-SVR-CV-Temp_M1-07122026_CH_sAOD_V02.RData")

# Asignar el objeto a una variable con el nombre que quieras
model <- get(objetos[1])

# Metricas
resultados <- evaluar_modelo(modelo=model, datos_test=test_data, variable_real = "PM25",tipoModelo="SVR",y_test=NA)
print(estacion)
print(resultados)




################################################################################

# Funcion para evaluar modelos
evaluar_xgb <- function(modelo, datos_test, variables, variable_real = "PM25") {
  
  # Preparar datos para prediccion
  dtest <- xgb.DMatrix(
    data = as.matrix(datos_test[, variables])
  )
  
  # Generar predicciones
  predicciones <- predict(modelo, dtest)
  
  # Extraer valores reales
  valores_reales <- datos_test[[variable_real]]
  
  # Dataframe de evaluacion
  df <- data.frame(
    predicciones = predicciones,
    valores_reales = valores_reales
  )
  
  df <- df[complete.cases(df), ]
  df <- df[df$predicciones > 0, ]
  
  # Calcular metricas
  r2 <- cor(df$predicciones, df$valores_reales)^2
  pearson <- cor(df$valores_reales, df$predicciones)
  rmse <- sqrt(mean((df$predicciones - df$valores_reales)^2))
  bias <- mean(df$predicciones - df$valores_reales)
  
  # Resultados
  resultados <- data.frame(
    R2 = round(r2, 5),
    Pearson = round(pearson, 3),
    RMSE = round(rmse, 3),
    Bias = round(bias, 3),
    Min_Pred = round(min(df$predicciones), 3),
    Max_Pred = round(max(df$predicciones), 3)
  )
  
  return(resultados)
}


estacion <- "CH"
modelo <- "1"

dir <- paste0(
  "D:/Josefina/Proyectos/ProyectoChile/",
  estacion,
  "/modelos/ParticionDataSet/"
)

# Lectura de datasets
train_data <- read.csv(
  paste0(dir, "Modelo_", modelo, "_V02/M", modelo, "_train_", estacion, ".csv")
)

test_data <- read.csv(
  paste0(dir, "Modelo_", modelo, "_V02/M", modelo, "_test_", estacion, ".csv")
)


variables <- c("AOD_055",
  "ndvi", "BCSMASS_dia","DUSMASS_dia", #"sp_mean",
  "SO2SMASS_dia", "SO4SMASS_dia", "SSSMASS_dia", "blh_mean", 
  "d2m_mean", "t2m_mean", 
  "v10_mean","u10_mean",  "tp_mean", "DEM",
  "dayWeek")
target <- "PM25"


objetos <- load("D:/Josefina/Proyectos/Tesis/CH/modelos/01-XGB-CV-Temp_M1-30112026_CHV02.RData")

# Asignar el objeto a una variable con el nombre que quieras
model <- get(objetos[1])

resultados <- evaluar_xgb(
  modelo = model,
  datos_test = test_data,
  variables = variables
)

print(estacion)
print(resultados)
