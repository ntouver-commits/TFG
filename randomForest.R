#Método Random Forest

install.packages("randomForest")

library(randomForest)
library(caTools)
library(class)
library(patchwork)
library(tidyverse)
library(writexl)


data_pi0 <- read.csv("C:/Users/ntouv/OneDrive/Escritorio/6DGFYM/TFG/data_pi0.csv")

data_pi0 <- data_pi0 %>%
  mutate(clase = factor(ifelse(nPi0 == 1, "Señal (nPi0 = 1)", "Background"),
                        levels = c("Background", "Señal (nPi0 = 1)")))

data_min_trackScore <- data_pi0 %>%
  filter(!is.na(trackScore), trackScore > 0) %>%
  group_by(eventID) %>%
  slice_min(trackScore, n = 1, with_ties = FALSE) %>%
  ungroup()

data_entrenamiento <- data_min_trackScore %>%
  filter(eventID %% 10 < 7, trackScore > 0, pScore > 0)
data_test <- data_min_trackScore %>%
  filter(eventID %% 10 > 6, trackScore > 0, pScore > 0)


rf <- randomForest(clase ~ trackScore + elScore + phoScore + pScore +
                     showerOpAngle + showerdEdx,
                   data = data_entrenamiento, ntree = 500, importance = TRUE)

print(rf)


#Hacemos un barrido para el corte que nos dice si es señal o background

votos <- rf$votes[, S]               # fracción de votos señal
#Nos indica el porcentaje de árboles que han votado que el evento sea señal o background
#OJO: para cada evento se usan solo los árboles que NO lo usaron para entrenar

real_tr <- data_entrenamiento$clase

barrido_corte <- bind_rows(lapply(seq(0.01, 0.99, by = 0.01), function(c) {
  p  <- ifelse(votos > c, S, "Background")
  ef <- sum(p == S & real_tr == S) / sum(real_tr == S)
  pu <- sum(p == S & real_tr == S) / sum(p == S)
  data.frame(corte = c, eficiencia = ef, pureza = pu, producto = ef * pu)
}))

corte_opt <- barrido_corte$corte[which.max(barrido_corte$producto)]
corte_opt

#Ahora hacemos el test

prob_test <- predict(rf, newdata = data_test, type = "prob")[, S]

p_test <- factor(ifelse(prob_test > corte_opt, S, "Background"),
                 levels = levels(data_test$clase))
tab <- table(Predicho = p_test, Real = data_test$clase)
ef <- tab[S, S] / sum(tab[, S])
pu <- tab[S, S] / sum(tab[S, ])
c(eficiencia = ef, pureza = pu, producto = ef * pu)

