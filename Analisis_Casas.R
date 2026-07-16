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

