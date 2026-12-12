### Librerías
library(readxl)
library(ggplot2)
library(dplyr)
library(tidyverse)
library(car)
library(GGally)
library(pscl)
library(AER)
library(MASS)
library(MuMIn)

### Cargar datos
Cons_med <- read_excel("1. Cons_med.xlsx", sheet = "Sheet1")
View(Cons_med)
attach(Cons_med)

### Análisis descriptivo
## Variable respuesta: Num_dias_inc

hist(Num_dias_inc) # Parece estar inflado en cero

ggpairs(Cons_med[c("Sexo", "Edad", "Ing_JH", "Med_prep", "Sisben", "Num_enf", "Percep", "tcond1",
  "tcond2", "num_con_doc", "num_con_no_doc", "Num_hosp", "Num_dia_hosp", "medicine", "prescrip",
  "no_prescrip", "Num_dias_inc")])

## Hipótesis a probar:
# El número de días de incapacidad se puede explicar a través de las variables en la
# base de datos? (Regresión Poisson o NB)

# Primero quiero ver cómo se comporta la disperción de los residuales usando glm poi

modelo1.1 <- glm(Num_dias_inc ~ Edad + Num_dia_hosp + Sexo + Num_enf + prescrip,
  family = "poisson")
summary(modelo1.1)

# Verificación sobredispersión
r.pearson1.1 <- residuals(modelo1.1, type = "pearson")
hist(r.pearson1.1)
plot(fitted(modelo1.1), r.pearson1.1)
abline(h = 0, col = "red", lwd = 2)

dispersiontest(modelo1.1) 
dispersiontest(modelo1.1, trafo = 2)

modelo1.2 <- glm.nb(Num_dias_inc ~ Edad + Num_dia_hosp + Sexo + Num_enf + prescrip)
summary(modelo1.2)

r.pearson1.2 <- residuals(modelo1.2, type = "pearson")
hist(r.pearson1.2)
plot(fitted(modelo1.2), r.pearson1.2)
abline(h = 0, col = "red", lwd = 2) # No estoy seguro de que muestre que esté cero inflado

# Modelos ZI
modelo2.1 <- zeroinfl(Num_dias_inc ~ Edad + Num_dia_hosp + Sexo + Num_enf + prescrip|
  Ing_JH + Num_enf + prescrip,
  data = Cons_med,
  dist = "poisson")
summary(modelo2.1)

# Ver sobredispersión
r.pearson2.1 <- residuals(modelo2.1, type = "pearson") 
plot(r.pearson2.1)
plot(fitted(modelo2.1), r.pearson2.1)
abline(h = 0, col = "red", lwd = 2)
# Parece haber sobredispersión

modelo2.2 <- zeroinfl(Num_dias_inc ~ Edad + Num_dia_hosp + Sexo + Num_enf + prescrip|
  Ing_JH + Num_enf + prescrip,
  data = Cons_med,
  dist = "negbin")
summary(modelo2.2) # Como generó NaN, voy a eliminar la variable Ing_JH

modelo2.3 <- zeroinfl(Num_dias_inc ~ Edad + Num_dia_hosp + Sexo + Num_enf + prescrip|
  Num_enf + prescrip,
  data = Cons_med,
  dist = "negbin")
summary(modelo2.3) 

r.pearson2.3 <- residuals(modelo2.3, type = "pearson")
hist(r.pearson2.3)
plot(fitted(modelo2.3), r.pearson2.3)
abline(h = 0, col = "red", lwd = 2)

## Prueba chisq
# Miraré todos a los que le saqué residuales de pearson por si acaso.
# En las restas queremos números grandes, pues queremos la estadística de prueba 
# "sum(residuales^2)" pequeña.

qchisq(p = 0.95, df = nrow(Cons_med) - 6) - sum(r.pearson1.1^2)
qchisq(p = 0.95, df = nrow(Cons_med) - 6) - sum(r.pearson1.2^2)
qchisq(p = 0.95, df = nrow(Cons_med) - 10) - sum(r.pearson2.1^2)
qchisq(p = 0.95, df = nrow(Cons_med) - 10) - sum(r.pearson2.3^2)

# Los modelos 1.1 y 2.1 a través de la prueba son claramente malos, luego los eliminamos.
# Entre los modelos 1.2 y 2.3, el "mejor" es 1.2

modelo1.3 <- update(modelo1.2, ~ . + tcond2 + Med_prep + no_prescrip + Percep)
summary(modelo1.3) 
# Voy a usar la función step para buscar el "mejor" modelo desde los dos modelos sobrevivientes

modelo.nb.manual <- step(modelo1.3)
summary(modelo.nb.manual)

r.pearson.nb.manual <- residuals(modelo.nb.manual, type = "pearson")
plot(r.pearson.nb.manual)
plot(fitted(modelo.nb.manual), r.pearson.nb.manual)
abline(h = 0, col = "red", lwd = 2)

modelo2.4 <- zeroinfl(Num_dias_inc ~ Edad + Num_dia_hosp + Sexo + Num_enf + prescrip + 
  tcond2 + Med_prep + no_prescrip + Percep|Num_enf + prescrip,
  data = Cons_med,
  dist = "negbin")
summary(modelo2.4)

modelo.zinb.manual <- step(modelo2.4)
summary(modelo.zinb.manual)

r.pearson.zinb.manual <- residuals(modelo.zinb.manual, type = "pearson")
plot(r.pearson.zinb.manual)
plot(fitted(modelo.zinb.manual), r.pearson.zinb.manual)
abline(h = 0, col = "red", lwd = 2)

## Prueba chisq

qchisq(p = 0.95, df = nrow(Cons_med) - 6) - sum(r.pearson.nb.manual^2)
qchisq(p = 0.95, df = nrow(Cons_med) - 19) - sum(r.pearson.zinb.manual^2)

# Ambos modelos son útiles, pero el modelo.nb.manual es mejor
# Ahora probaré con un modelo inicial más grande

modelo.nb.full <- glm.nb(Num_dias_inc ~ (Num_dia_hosp + prescrip + tcond2 + no_prescrip + 
  Percep + Med_prep + Ing_JH + Num_enf + num_con_doc)^2)
summary(modelo.nb.full)

qchisq(p = 0.95, df = attr(logLik(modelo.zinb.manual), "df")) - 
  sum((residuals(modelo.nb.full, type = "pearson"))^2)
# Por chi es malo, hagamos step

modelo.nb.optimizado <- step(modelo.nb.full)
summary(modelo.nb.optimizado)

qchisq(p = 0.95, df = attr(logLik(modelo.nb.optimizado), "df")) - 
  sum((residuals(modelo.nb.optimizado, type = "pearson"))^2)
# Por chi es malo, lo eliminamos

modelo.zinb.full <- zeroinfl(Num_dias_inc ~ (Edad + Num_dia_hosp + Sexo + Num_enf + prescrip + 
  tcond2 + Med_prep + no_prescrip + Percep)^2|1,
  data = Cons_med,
  dist = "negbin")
summary(modelo.zinb.full)

modelo.zip.full <- zeroinfl(Num_dias_inc ~ (Edad + Num_dia_hosp + Sexo + Num_enf + prescrip + 
  tcond2 + Med_prep + no_prescrip + Percep)^2,
  data = Cons_med,
  dist = "poisson")
summary(modelo.zip.full)

modelo.zip.optimizado <- step(modelo.zip.full)
summary(modelo.zip.optimizado)


