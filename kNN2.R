# Ahora emplearemos el método de kNN

# install.packages("caTools")
# install.packages("class")
library(caTools)
library(class)
library(patchwork)
library(tidyverse)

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
  p   <- knn(var_entrenamiento[, v, drop = FALSE],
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

# Mejor combinación para cada número de variables
resultados %>% group_by(n_vars) %>% slice_max(producto, n = 1)