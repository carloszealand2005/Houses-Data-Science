## ----------------
## RETO DE KAGGLE PARA PREDECIR EL PRECIO DE UNA CASA EN BASE A 70+ VARIABLES DISPONIBLES
## ----------------

## POR: CARLOS SÁNCHEZ, SANTIAGO MATUTE, ANDRÉS CUENCA
## -------------------------------------------

## El método usado para hacer la predicción es bosques de decisión aleatorios. 


##------
# ESTE ARCHIVO HARÁ LA PREDICCIÓN DE LAS CASAS Y EXPORTARÁ EL ARCHIVO FINAL
# EL ARCHIVO FINAL CONTENDRÁ EL ID DE LA CASA Y EL PRECIO PREDICHO PARA COMPARAR CON EL DATASET ORIGINAL
##------


library(dplyr)
library(ggplot2)
library(caret)
library(randomForest)


housesWithPrice = read.csv("Proyecto kaggle/houses_with_price.csv")
str(housesWithPrice)

# ------------
# Limpieza rápida de variables que daban problema en los árboles de decisión
# ------------

# Eliminar valores N.A de MasVnrArea
housesWithPrice$MasVnrArea[is.na(housesWithPrice$MasVnrArea)] = 0

# Agregar a la calidad de garaje valor NONE a los que son N.A 
housesWithPrice$GarageQual[is.na(housesWithPrice$GarageQual)] = "NONE"


# Agregar a la calidad del sótano terminado a valor NONE a los que son N.A
housesWithPrice$BsmtFinType1[is.na(housesWithPrice$BsmtFinType1)] = "NONE"

# Agregar 0 a los que sean habitaciones N.A
housesWithPrice$Bedroom[is.na(housesWithPrice$Bedroom)] = 0

# Transformar en No Garage los que son 
housesWithPrice$GarageFinish[is.na(housesWithPrice$GarageFinish)] = "No Garage"

housesWithPrice$BsmtQual[is.na(housesWithPrice$BsmtQual)] = "No basement"

str(housesWithPrice)


# Ingeniería de variables

# Crear una variable que calcule el total del área del sótano y del primer/segundo piso
housesWithPrice$TotalSF = housesWithPrice$TotalBsmtSF + housesWithPrice$X1stFlrSF + housesWithPrice$X2ndFlrSF


housesWithPrice$TotalBath =
  housesWithPrice$FullBath +
  0.5*housesWithPrice$HalfBath +
  housesWithPrice$BsmtFullBath +
  0.5*housesWithPrice$BsmtHalfBath


housesWithPrice$HouseAge =
  housesWithPrice$YrSold - housesWithPrice$YearBuilt

housesWithPrice$RemodAge =
  housesWithPrice$YrSold -
  housesWithPrice$YearRemodAdd

housesWithPrice$OutdoorArea =
  housesWithPrice$WoodDeckSF +
  housesWithPrice$OpenPorchSF +
  housesWithPrice$ScreenPorch +
  housesWithPrice$EnclosedPorch +
  housesWithPrice$PoolArea


housesWithPrice$QualityArea =
  housesWithPrice$OverallQual * housesWithPrice$TotalSF


# ----------
# Predicción
# ---------
summary(housesWithPrice$SalePrice)


# 80% de los entrenamiento, 20% prueba y generar un vector con los índices de las observaciones seleccionadas
set.seed(88)

# Seleccionar indeces de datos aleatorios de df_clean$Survived
train_index = createDataPartition(housesWithPrice$SalePrice, p = 0.8, list = FALSE)

train_data = housesWithPrice[train_index, ] # Datos de entrenamiento. Seleccionar solo una parte
test_data = housesWithPrice[-train_index, ] # Datos de prueba. Los que no fueron seleccionados aleatoriamente 


set.seed(88)

# Predicción logaritmica
# ANTES: SalePrice ~
# AHORA: log(SalePrice) ~
rf_model = randomForest(log(SalePrice) ~ OverallQual + GrLivArea + GarageCars +
                          BsmtQual + TotalSF + 
                          ExterQual + Fireplaces + 
                          BsmtFinType1 + LotArea + MasVnrArea +
                          OverallCond + BsmtFinSF1 + TotRmsAbvGrd +
                          Neighborhood + TotalBath + HouseAge + RemodAge + OutdoorArea, 
                        data = train_data, ntree = 500, mtry = 4)

rf_pred_log = predict(rf_model, test_data)
rf_pred = exp(rf_pred_log)


mae = mean(abs(rf_pred - test_data$SalePrice)) 
print(paste("Mean Absolute Error (MAE):", round(mae, 2)))

mse = mean((rf_pred - test_data$SalePrice)^2) 
print(paste("Mean Squared Error (MSE):", round(mse, 2)))

rmse = sqrt(mse) 
print(paste("Root Mean Squared Error (RMSE):", round(rmse, 2)))

print(rf_model)
varImpPlot(rf_model)

# Output de la predicción comparando con el archivo que no tiene las casas 
houses = read.csv("Proyecto kaggle/houses.csv")

str(houses)

# Aplicar las mismas condiciones de limpieza al dataset que no tiene el precio de las casas
houses$MasVnrArea[is.na(houses$MasVnrArea)] = 0
houses$GarageQual[is.na(houses$GarageQual)] = "NONE"
houses$BsmtFinType1[is.na(houses$BsmtFinType1)] = "NONE"
houses$Bedroom[is.na(houses$Bedroom)] = 0
houses$GarageFinish[is.na(houses$GarageFinish)] = "No Garage"
houses$BsmtQual[is.na(houses$BsmtQual)] = "No basement"


sum(is.na(kaggle_pred))
which(is.na(kaggle_pred))
houses$Id[which(is.na(kaggle_pred))]


# Corregir N.A del demonio de las casas
houses$BsmtFinSF1[is.na(houses$BsmtFinSF1)] <- 0
houses$TotalBsmtSF[is.na(houses$TotalBsmtSF)] <- 0
houses$BsmtFullBath[is.na(houses$BsmtFullBath)] <- 0
houses$BsmtHalfBath[is.na(houses$BsmtHalfBath)] <- 0

houses$GarageCars[is.na(houses$GarageCars)] <-
  median(houses$GarageCars, na.rm = TRUE)


# Crear las mismas variables que se aplicaron en ingeniería de variables
houses$TotalSF =
  houses$TotalBsmtSF +
  houses$X1stFlrSF +
  houses$X2ndFlrSF

houses$TotalBath =
  houses$FullBath +
  0.5*houses$HalfBath +
  houses$BsmtFullBath +
  0.5*houses$BsmtHalfBath

houses$HouseAge =
  houses$YrSold -
  houses$YearBuilt

houses$RemodAge =
  houses$YrSold -
  houses$YearRemodAdd

houses$OutdoorArea =
  houses$WoodDeckSF +
  houses$OpenPorchSF +
  houses$ScreenPorch +
  houses$EnclosedPorch +
  houses$PoolArea


# Predecir
kaggle_pred = predict(rf_model, houses)
sum(is.na(kaggle_pred))
which(is.na(kaggle_pred))
houses$Id[which(is.na(kaggle_pred))]




# Crear archivo output solo con el ID de la casa y el precio predicho
houses_output = data.frame(
  Id = houses$Id,
  SalePrice = kaggle_pred
)



write.csv(
  houses_output,
  "houses_output.csv",
  row.names = FALSE
)


