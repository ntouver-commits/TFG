#Ahora emplearemos el método de kNN

install.packages("caTools")
install.packages("class")
library(caTools)
library(class)
library(patchwork)
library(tidyverse)
library(ggplot2)
library(dplyr)
help(knn)


data_pi0 <- read.csv("C:/Users/ntouv/OneDrive/Escritorio/6DGFYM/TFG/data_pi0.csv")

data_pi0 <- data_pi0 %>% mutate(clase = factor(ifelse(nPi0 == 1, "Señal (nPi0 = 1)", "Background"),
                                               levels = c("Background", "Señal (nPi0 = 1)")))

data_min_trackScore <- data_pi0 %>% 
  filter(!is.na(trackScore)) %>% filter(trackScore>0) %>% group_by (eventID) %>%
  slice_min (trackScore, n=1, with_ties = FALSE) %>% ungroup()

data_entrenamiento <- data_min_trackScore %>% filter((data_min_trackScore$eventID)%%10 < 7) %>% filter(trackScore > 0) %>% filter(pScore > 0)
data_test <- data_min_trackScore %>% filter((data_min_trackScore$eventID)%%10 > 6) %>% filter(trackScore > 0) %>% filter(pScore > 0)

vars <- c("trackScore","elScore","phoScore","pScore","showerOpAngle","showerdEdx") 

var_entrenamiento <- scale(data_entrenamiento[, vars])
var_test <- scale(data_test[, vars])
cl <- data_entrenamiento$clase
real <- data_test$clase

acierto <- function(v, k = 50) {
  p <- knn(var_entrenamiento[, v, drop=FALSE], var_test[, v, drop=FALSE], cl, k = k, use.all = FALSE)
  tab  <- table(Predicho = p, Real = real)
  acc <- mean(p == data_test$clase)
  eficiencia <- tab["Señal (nPi0 = 1)", "Señal (nPi0 = 1)"] / sum(tab["Señal (nPi0 = 1)", ]) # señal bien clasificada
  pureza     <- tab["Señal (nPi0 = 1)", "Señal (nPi0 = 1)"] / sum(tab[, "Señal (nPi0 = 1)"]) # de lo predicho señal, cuánto lo es
  prod <- eficiencia*pureza
  c(accuracy = acc, eficiencia = eficiencia, pureza = pureza, producto=prod)
}

acierto(vars)


