## Archivo de saluda OUTPUT para Kaggle

##----------------
# Este archivo genera el archivo de salida usando el modelo evaluado en @Prediccion_Casas.R
# Este archivo usará el 100% de los datos disponibles, a diferencia del 80% en el entrenamiento
##---------------

library(dplyr)
library(randomForest)

#-------------------------
# 1. Dataset de entrenamiento. 
#Usar la limpieza y creación de variables igual que en el archivo anterior
#-------------------------

housesWithPrice = read.csv("Proyecto kaggle/houses_with_price.csv")

# Limpieza 
housesWithPrice$MasVnrArea[is.na(housesWithPrice$MasVnrArea)] = 0
housesWithPrice$GarageQual[is.na(housesWithPrice$GarageQual)] = "NONE"
housesWithPrice$BsmtFinType1[is.na(housesWithPrice$BsmtFinType1)] = "NONE"
housesWithPrice$Bedroom[is.na(housesWithPrice$Bedroom)] = 0
housesWithPrice$GarageFinish[is.na(housesWithPrice$GarageFinish)] = "No Garage"
housesWithPrice$BsmtQual[is.na(housesWithPrice$BsmtQual)] = "No basement"

# Ingeniería de variables
housesWithPrice$TotalSF =
  housesWithPrice$TotalBsmtSF +
  housesWithPrice$X1stFlrSF +
  housesWithPrice$X2ndFlrSF

housesWithPrice$TotalBath =
  housesWithPrice$FullBath +
  0.5*housesWithPrice$HalfBath +
  housesWithPrice$BsmtFullBath +
  0.5*housesWithPrice$BsmtHalfBath

housesWithPrice$HouseAge =
  housesWithPrice$YrSold -
  housesWithPrice$YearBuilt

housesWithPrice$RemodAge =
  housesWithPrice$YrSold -
  housesWithPrice$YearRemodAdd

housesWithPrice$OutdoorArea =
  housesWithPrice$WoodDeckSF +
  housesWithPrice$OpenPorchSF +
  housesWithPrice$ScreenPorch +
  housesWithPrice$EnclosedPorch +
  housesWithPrice$PoolArea

# --------------------------
# Modelo con el 100% de data
set.seed(88)

# Aplicar precio logarítmico
rf_model = randomForest(
  log(SalePrice) ~
    OverallQual +
    GrLivArea +
    GarageCars +
    BsmtQual +
    TotalSF +
    ExterQual +
    Fireplaces +
    BsmtFinType1 +
    LotArea +
    MasVnrArea +
    OverallCond +
    BsmtFinSF1 +
    TotRmsAbvGrd +
    Neighborhood +
    TotalBath +
    HouseAge +
    RemodAge +
    OutdoorArea,
  data = housesWithPrice,
  ntree = 500,
  mtry = 6
)

## Dataset de Kaggle para predicción
houses = read.csv("Proyecto kaggle/houses.csv")

# Limpieza e ingeniería de variables para que ambos tengan consistencia
houses$MasVnrArea[is.na(houses$MasVnrArea)] = 0
houses$GarageQual[is.na(houses$GarageQual)] = "NONE"
houses$BsmtFinType1[is.na(houses$BsmtFinType1)] = "NONE"
houses$Bedroom[is.na(houses$Bedroom)] = 0
houses$GarageFinish[is.na(houses$GarageFinish)] = "No Garage"
houses$BsmtQual[is.na(houses$BsmtQual)] = "No basement"

# NA adicionales
houses$BsmtFinSF1[is.na(houses$BsmtFinSF1)] = 0
houses$TotalBsmtSF[is.na(houses$TotalBsmtSF)] = 0
houses$BsmtFullBath[is.na(houses$BsmtFullBath)] = 0
houses$BsmtHalfBath[is.na(houses$BsmtHalfBath)] = 0

houses$GarageCars[is.na(houses$GarageCars)] =
  median(houses$GarageCars, na.rm = TRUE)

#-----------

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


#-------
# Predicción: 

# Predicción logarítmica
rf_pred_log = predict(rf_model, houses)

# Transformar la predicción logarítmica a precio real de las casas
kaggle_pred = exp(rf_pred_log)

sum(is.na(kaggle_pred))


# Exportar:
houses_output = data.frame(
  Id = houses$Id,
  SalePrice = kaggle_pred
)

write.csv(
  houses_output,
  "houses_output.csv",
  row.names = FALSE
)


