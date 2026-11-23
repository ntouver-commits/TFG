#Código de naive Bayes classifier

library(patchwork)
library(tidyverse)
library(ggplot2)
library(dplyr)

data_pi0 <- read.csv("C:/Users/ntouv/OneDrive/Escritorio/6DGFYM/TFG/data_pi0.csv")

data_pi0 <- data_pi0 %>% mutate(clase = factor(ifelse(nPi0 == 1, "Señal (nPi0 = 1)", "Background"),
                                               levels = c("Background", "Señal (nPi0 = 1)")))

data_min_trackScore <- data_pi0 %>% 
  filter(!is.na(trackScore)) %>% filter(trackScore>0) %>% group_by (eventID) %>%
  slice_min (trackScore, n=1, with_ties = FALSE) %>% ungroup()


#Lo primero que hacemos es dividir el dataset en entrenamiento (70%) y test (30%).
#Para la selección lo que haremos es eventID/10, y si el resto es menor o igual que 6 -> entrenamiento
#y si es > 6, test.

data_entrenamiento <- data_min_trackScore %>% filter((data_min_trackScore$eventID)%%10 < 7) %>% filter(trackScore > 0) %>% filter(pScore > 0)
data_test <- data_min_trackScore %>% filter((data_min_trackScore$eventID)%%10 > 6) %>% filter(trackScore > 0) %>% filter(pScore > 0)

sig <- data_entrenamiento %>% filter(data_entrenamiento$nPi0==1)
bkg <- data_entrenamiento %>% filter(data_entrenamiento$nPi0!=1)

p_S <- mean(data_entrenamiento$nPi0==1)
p_B <- mean(data_entrenamiento$nPi0!=1)



# Mismos bins para todo: 20 intervalos en [0, 1]
bins <- seq(0, 1, length.out = 21)

# Histogramas sin dibujar, para usarlos como probabilidades
h_track_S <- hist(sig$trackScore, breaks = bins, plot = FALSE)
h_track_B <- hist(bkg$trackScore, breaks = bins, plot = FALSE)
h_p_S     <- hist(sig$pScore,     breaks = bins, plot = FALSE)
h_p_B     <- hist(bkg$pScore,     breaks = bins, plot = FALSE)

# Normalizados para que sumen 1
prob_track_S <- h_track_S$counts / sum(h_track_S$counts) #cómo se reparte trackScore en la señal.
prob_track_B <- h_track_B$counts / sum(h_track_B$counts) #cómo se reparte trackScore en el bkg
prob_p_S     <- h_p_S$counts     / sum(h_p_S$counts) #cómo se reparte pScore en la señal
prob_p_B     <- h_p_B$counts     / sum(h_p_B$counts) #cómo se reparte pScore en el bkg

# Dibujo: señal y background superpuestos para cada variable
centros <- h_track_S$mids
par(mfrow = c(1, 2))

plot(centros, prob_track_S, type = "s", col = "blue",
     ylim = c(0, max(prob_track_S, prob_track_B)),
     xlab = "trackScore", ylab = "Probabilidad", main = "trackScore")
lines(centros, prob_track_B, type = "s", col = "red")
legend("topright", c("Señal", "Background"), col = c("blue", "red"), lty = 1)

plot(centros, prob_p_S, type = "s", col = "blue",
     ylim = c(0, max(prob_p_S, prob_p_B)),
     xlab = "pScore", ylab = "Probabilidad", main = "pScore")
lines(centros, prob_p_B, type = "s", col = "red")
legend("topright", c("Señal", "Background"), col = c("blue", "red"), lty = 1)


#Ahora ya podemos pasar a trabajar con el test

# Bin de cada evento del test: para cada uno de nuestros datos del test, vemos en qué bin caen
i_track <- findInterval(data_test$trackScore, bins, all.inside = TRUE)
i_p     <- findInterval(data_test$pScore,     bins, all.inside = TRUE)

# Numeradores de Bayes: P(clase) * P(trackScore|clase) * P(pScore|clase)
num_S <- p_S * prob_track_S[i_track] * prob_p_S[i_p] #calcula la probabilidad posterior para señal para cada dato
num_B <- p_B * prob_track_B[i_track] * prob_p_B[i_p] #calcula la probabilidad posterior para bkg para cada dato

data_test <- data_test %>%
  mutate(P_S_post = num_S / (num_S + num_B),   # P(S | trackScore, pScore)
         P_B_post = num_B / (num_S + num_B),   # P(B | trackScore, pScore)
         pred = ifelse(P_S_post > P_B_post, "Señal", "Background"),
         real = ifelse(nPi0 == 1, "Señal", "Background"))

# Resultados
conf <- table(Real = data_test$real, Pred = data_test$pred)
conf
accuracy   <- mean(data_test$pred == data_test$real)
eficiencia <- conf["Señal", "Señal"] / sum(conf["Señal", ]) # señal bien clasificada
pureza     <- conf["Señal", "Señal"] / sum(conf[, "Señal"]) # de lo predicho señal, cuánto lo es
prod <- eficiencia*pureza
c(accuracy = accuracy, eficiencia = eficiencia, pureza = pureza, producto=prod)


