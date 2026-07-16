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
