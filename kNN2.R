# Ahora emplearemos el método de kNN

# install.packages("caTools")
# install.packages("class")
# instal.packages("writexl")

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

vars <- c("trackScore", "elScore", "phoScore", "pScore",
          "showerOpAngle", "showerdEdx")

# Escalado: el test se escala con la media y sd del entrenamiento
var_entrenamiento <- scale(data_entrenamiento[, vars])
var_test <- scale(data_test[, vars],
                  center = attr(var_entrenamiento, "scaled:center"),
                  scale  = attr(var_entrenamiento, "scaled:scale"))

cl   <- data_entrenamiento$clase
real <- data_test$clase
S    <- "Señal (nPi0 = 1)"

acierto <- function(v, k = 50) {
  p   <- class::knn(var_entrenamiento[, v, drop = FALSE],
             var_test[, v, drop = FALSE], cl, k = k, use.all = TRUE)
  tab <- table(Predicho = p, Real = real)
  acc <- mean(p == real)
  eficiencia <- tab[S, S] / sum(tab[, S])  # señal real bien clasificada
  pureza     <- tab[S, S] / sum(tab[S, ])  # de lo predicho señal, cuánto lo es
  c(accuracy = acc, eficiencia = eficiencia, pureza = pureza,
    producto = eficiencia * pureza)
}

# Todas las combinaciones de variables (63)
combos <- unlist(lapply(1:length(vars),
                        function(m) combn(vars, m, simplify = FALSE)),
                 recursive = FALSE)

resultados <- do.call(rbind, lapply(combos, function(v) {
  r <- tryCatch(acierto(v),
                error = function(e) c(accuracy = NA, eficiencia = NA,
                                      pureza = NA, producto = NA))
  data.frame(variables = paste(v, collapse = " + "),
             n_vars = length(v), t(r))
}))

resultados <- resultados %>% arrange(desc(producto))
head(resultados, 10)

write_xlsx(resultados,
           "C:/Users/ntouv/OneDrive/Escritorio/6DGFYM/TFG/resultados_combos.xlsx")

# Escojo de entre las mejores combinaciones trackScore + elScore + phoScore + pScore
# Ahora procedemos a hacer el barrido para saber cuál es nuestra k óptima

k <- seq(1, 3*sqrt(nrow(data_entrenamiento)), by=2)

vars_escogidas <- c("trackScore", "elScore", "phoScore", "pScore")

acierto2 <- function(k) {
  p   <- knn(var_entrenamiento[, vars_escogidas, drop = FALSE],
             var_test[, vars_escogidas, drop = FALSE], cl, k = k, use.all = TRUE)
  tab <- table(Predicho = p, Real = real)
  acc <- mean(p == real)
  eficiencia <- tab[S, S] / sum(tab[, S])  # señal real bien clasificada
  pureza     <- tab[S, S] / sum(tab[S, ])  # de lo predicho señal, cuánto lo es
  data.frame(k = k, accuracy = acc, eficiencia = eficiencia,
             pureza = pureza, producto = eficiencia * pureza)
}

res_k <- bind_rows(lapply(k, acierto2))

res_k[which.max(res_k$producto), ]          # fila completa del mejor k

k_optimo <- res_k$k[which.max(res_k$producto)]   # solo el número


#Me sale error porque hay muchos empates, hay que usar otro paquete para hacer el barrido

install.packages("FNN")
library(FNN)

X_tr <- var_entrenamiento[, vars_escogidas]
X_te <- var_test[, vars_escogidas]
k_max <- max(k)

# Una sola búsqueda de vecinos (rápida, usa un árbol kd)
vecinos <- get.knnx(X_tr, X_te, k = k_max)$nn.index
es_senal <- matrix(cl[vecinos] == S, nrow = nrow(vecinos))  # TRUE si el vecino es señal

acierto_rapido <- function(kk) {
  frac <- rowMeans(es_senal[, 1:kk, drop = FALSE]) #mira solo las primeras kk columnas y calcula qué fracción son señal
  p <- factor(ifelse(frac > 0.5, S, "Background"), levels = levels(cl)) #si es más de 0,5, ese evento se predice como señal
  tab <- table(Predicho = p, Real = real)
  ef <- tab[S, S] / sum(tab[, S])
  pu <- tab[S, S] / sum(tab[S, ])
  data.frame(k = kk, accuracy = mean(p == real),
             eficiencia = ef, pureza = pu, producto = ef * pu)
}

res_k <- bind_rows(lapply(k, acierto_rapido))
k_optimo <- res_k$k[which.max(res_k$producto)]

write_xlsx(list(combinaciones = resultados, barrido_k = res_k),
           "C:/Users/ntouv/OneDrive/Escritorio/6DGFYM/TFG/resultados_knn.xlsx")

