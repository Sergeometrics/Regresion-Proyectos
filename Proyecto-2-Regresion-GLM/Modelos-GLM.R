### Librerías
library(readxl)
library(ggplot2)
library(dplyr)
library(tidyverse)
library(mctest)
library(car)
library(tseries)
library(lmtest)
library(GGally)

### Cargar datos
Cons_med <- read_excel("1. Cons_med.xlsx", sheet = "Sheet1")
View(Cons_med)
attach(Cons_med)

### Análisis descriptivo
## Variable respuesta: Num_dias_inc

ggpairs(Cons_med[c("Sexo", "Edad", "Ing_JH", "Med_prep", "Sisben", "Num_enf", "Percep", "tcond1",
  "tcond2", "num_con_doc", "num_con_no_doc", "Num_hosp", "Num_dia_hosp", "medicine", "prescrip",
  "no_prescrip", "Num_dias_inc")])

