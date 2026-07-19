## ----------------
## RETO DE KAGGLE PARA PREDECIR EL PRECIO DE UNA CASA EN BASE A 70+ VARIABLES DISPONIBLES
## ----------------

## POR: CARLOS SÁNCHEZ, SANTIAGO MATUTE, ANDRÉS CUENCA
## -------------------------------------------

## El método usado para hacer la predicción es bosques de decisión aleatorios. 


##------
# Este archivo será para analizar las variables que contiene el dataset
# Para posteriormente hacer una predicción más adecuada
##------


library(dplyr)
library(ggplot2)
library(caret)
library(randomForest)


houses = read.csv("Proyecto kaggle/houses.csv")
str(houses)
View(houses)
summary(houses)


## Conocer las variables más importantes para la predicción

# ---------------------
# Variables categóricas
# --------------------

# Condición general del sótano.
# Ex	Excellent (0)
# Gd	Bueno (57)
# TA	Típico - humedad leve permitida (1295)
# Fa	Fair - humedad y grietas percibidas (59)
# Po	Poor - Griteas severas o humedad muy pronunciada (3)
# NA	No Basement (0)

table(houses$BsmtCond)


# Calidad o puntuación del sótano 1 (solo toma en cuenta del área terminada)
# GLQ	Instalaciones de alta calidad (431)
# ALQ	Instalaciones para vivir promedio (209)
# BLQ	Instalaciones debajo del promedio (121)	
# Rec	Average Rec Room? (155)
# LwQ	Baja calidad (80)
# Unf	Sin terminar (421)
# NA	No SÓTANO (0)
table(houses$BsmtFinType1)


# Calidad general de la casa, incluye materiales, construcción y el terminado de la casa
#10	Formidable (13)
#9	Excelente (64)
#8	Muy buena (174)
#7	Buena (281)
#6	Encima del promedio (357)
#5	Promedio (428)
#4	Debajo del promedio (110)
#3	Regular (20)
#2	Mala (10)
#1	Muy mala (2)
table(houses$OverallQual)



# Capacidad de carros que se pueden guardar en el garaje
# 0 (76) (No tiene garaje o el garaje es demasiado pequeño)
# 1 (407)
# 2 (770)
# 3 (193)
# 4 (11)
# 5 (1)
table(houses$GarageCars)






# Calidad del garaje de la casa
#Ex	Excellent (0)
#Gd	Good (10)
#TA	Typical/Average (1293)
#Fa	Fair-Regular (76)
#Po	Poor (2)
#NA	No Garage (0?)
table(houses$GarageQual)
sum(is.na(houses$GarageQual))

# Año de construcción
# 2007: 60
# 2005: 78
# 2010: 2
# 1968: 23
# 1967: 25
# 1879: 1
# 1940: 18
table(houses$YearBuilt)
summary(houses$YearBuilt)


# Número de chimeneas
# 0 -> 730
# 1 -> 618
# 2 -> 104
# 3 -> 6
# 4 -> 1
table(houses$Fireplaces)

# Número de baños completos encima del sótano. 
# 0 -> 3
# 1 -> 659
# 2 -> 762
# 3 -> 31
# 4 -> 4
table(houses$FullBath)


# Calidad de material del exterior
# Ex	Excellent (55)
# Gd	Good (491)
# TA	Average/Typical (892)
# Fa	Regular (21)
# Po	Poor (0)
table(houses$ExterQual)

# Calidad de la cocina
# Excelente 105
# Buena 565
# Promedio 757
# Regular 31
# Mala 0
table(houses$KitchenQual)


# Número de habitaciones por encima del sótano
# 0: 2
# 1: 53
# 2: 384
# 3: 792
# 4: 187
# 5: 27
# 6: 14
table(houses$Bedroom)


# 3: 8
# 4: 99
# 5: 308
# 6: 442
# 7: 320
# 8: 160
# 9: 68
# 10: 33
# 11: 14
# 12: 5
# 13: 1
# 15: 1
table(houses$TotRmsAbvGrd)

# La 'Driveway' está pavimentada. 
# NO: 126, PARCIALMENTE: 32, SÍ: 1301
table(houses$PavedDrive)


# Que tan plano es el terreno
# Lvl Totalmente plano (puede tener ligeras subidas): 1311
# Bnk: Ligera subida notable de la calle a la casa: 54
# HLS: Subida e irregularidades considerables de punta a punt: 70
# Low: Terreno con depresión: 24
table(houses$LandContour)


# Condición general de la casa
# 10 Muy Excelente: 0
# 9 Excelente: 19
# ...
# 6: 279
# 5: 824
# 1: 6
table(houses$OverallCond)


# Inclinación del terreno
# Ligera inclinación o no inclinación: 1396
# Moderada: 60
# Severa: 3
table(houses$LandSlope)


# Altura del sótano
table(houses$BsmtQual)

## -------------------
## Variables numéricas
## -------------------

# Tamaño del garaje en pies cuadrados
# Min 0.0
# 1st Qu: 318
# Avergae: 472-480
# 3rd Qu: 576
# Max: 1488
#CONTIENE UN NA's
summary(houses$GarageArea)



# Área habitable sobre el nivel del suelo en area square feet (pies cuadrados)
# Min: 407
# 1st Qu: 1118
# Average: 1432-1486
# 3st Qu: 1721
# Max: 5092
summary(houses$GrLivArea)

# Tamaño del terreno en pies cuadrados
# Min: 1470
# 1st Qu: 7391
# Average: 9399-9818
# 3rd Qu: 11518
# Max: 56600
summary(houses$LotArea)


# Área de la mampostería en pies cuadrados
# área del revestimiento de mampostería (ladrillo, piedra o similar)
# que cubre parte de la fachada de la casa

# Min: 0
# 1st Qu: 0
# Average: 100.7
# Median: 0 (Al menos la mitad de las casas no tienen revestimiento de mampostería!)
# 3rd Qu: 164
# Max: 1290 
summary(houses$MasVnrArea)


# Pies cuadrados del área del primer piso
# Min: 407
# 1st Qu: 873
# Average: 1079-1156
# 3rd Qu: 1382
# Max: 5095
summary(houses$X1stFlrSF)

# Pies cuadrados del área del segundo piso
# Min: 0
# 1st Qu: 0
# Average: 326
# Median: 0 (Al menos la mitad de las casas no tienen segundo piso!)
# 3rd Qu: 676
# Max: 1862
summary(houses$X2ndFlrSF)
