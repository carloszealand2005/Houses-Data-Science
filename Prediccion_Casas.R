## ----------------
## RETO DE KAGGLE PARA PREDECIR EL PRECIO DE UNA CASA EN BASE A 70+ VARIABLES DISPONIBLES
## ----------------

## POR: CARLOS SÁNCHEZ, SANTIAGO MATUTE, ANDRÉS CUENCA
## -------------------------------------------

## El método usado para hacer la predicción es bosques de decisión aleatorios. 

library(dplyr)
library(ggplot2)
library(caret)
library(randomForest)


houses = read.csv("Proyecto kaggle/houses.csv")
str(houses)
View(houses)
