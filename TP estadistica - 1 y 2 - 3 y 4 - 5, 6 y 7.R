#Limpio entorno
rm(list= ls()) 


#Ejercicios 1 y 2
if (!require(readxl)) install.packages("readxl")


library(readxl)
archivo <- file.choose()
datos <- read_excel(archivo)
horas <- datos$"TIEMPO SEMANAL en HS. DEDIC. EST."
n <- length(horas) #Para calcular Sturges
k <- ceiling(1 + 3.322 * log10(n))
rango <- range(horas)
amplitud <- ceiling((rango[2] - rango[1]) / k)
breaks <- seq(floor(rango[1]), ceiling(rango[2]) + amplitud, by = amplitud) 
clases <- cut(horas, breaks = breaks, right = FALSE)


frec_abs  <- as.vector(table(clases))
frec_abs_ac <- cumsum(frec_abs)
frec_rel  <- round(as.vector(prop.table(table(clases))), 4)
frec_rel_ac <- round(cumsum(frec_rel), 4)


 tabla_estudio <- data.frame(
  Intervalo = levels(clases),
  Frec_Abs = frec_abs,
  Frec_Abs_Ac = frec_abs_ac,
  Frec_Rel = frec_rel,
  Frec_Rel_Ac = frec_rel_ac
)


tabla_estudio


satisf <- datos$"SATISFACCIÓN CON LA CARRERA"


satisf <- factor(
  satisf,
  levels = c(1, 2, 3, 4),
  labels = c("Muy satisfecho", "Satisfecho", "Insatisfecho", "Muy insatisfecho")
)


frec_abs    <- as.vector(table(satisf))
frec_abs_ac <- cumsum(frec_abs)
frec_rel    <- round(as.vector(prop.table(table(satisf))), 4)
frec_rel_ac <- round(cumsum(frec_rel), 4)


tabla_satisfaccion <- data.frame(
  Categoria   = names(table(satisf)),
  Frec_Abs    = frec_abs,
  Frec_Abs_Ac = frec_abs_ac,
  Frec_Rel    = frec_rel,
  Frec_Rel_Ac = frec_rel_ac
)


tabla_satisfaccion


#Ejercicios 3 y 4




if (!require(ggplot2)) install.packages("ggplot2")
library(ggplot2)


media_horas <- round(mean(horas, na.rm = TRUE), 4)
mediana_horas <- round(median(horas, na.rm = TRUE), 4)
var_horas <- round(var(horas, na.rm = TRUE), 4)
sd_horas <- round(sd(horas, na.rm = TRUE), 4) #
rango_horas <- round(diff(range(horas, na.rm = TRUE)), 4)
cv_horas <- round(sd_horas / media_horas, 4)
cuartiles_horas <- round(quantile(horas, probs = c(0.25, 0.5, 0.75), na.rm = TRUE), 4)


frec_clases <- as.vector(table(clases))
idx_modal <- which.max(frec_clases)
fi <- frec_clases[idx_modal]
fi_prev <- ifelse(idx_modal > 1, frec_clases[idx_modal - 1], 0)
fi_next <- ifelse(idx_modal < length(frec_clases), frec_clases[idx_modal + 1], 0)
Li <- breaks[idx_modal]
moda_horas_agrupada <- round(Li + ((fi - fi_prev) / ((fi - fi_prev) + (fi - fi_next))) * amplitud, 4)


satisf_ord <- factor(satisf,
  levels = c("Muy satisfecho","Satisfecho","Insatisfecho","Muy insatisfecho"),
  ordered = TRUE
)
tab_satisf <- table(satisf_ord)
n_satisf <- sum(tab_satisf)
acum_satisf <- cumsum(tab_satisf)
cats <- names(tab_satisf)
moda_satisf <- cats[which.max(tab_satisf)]
mediana_satisf <- cats[which(acum_satisf >= n_satisf * 0.5)[1]]
q1_satisf <- cats[which(acum_satisf >= n_satisf * 0.25)[1]]
q3_satisf <- cats[which(acum_satisf >= n_satisf * 0.75)[1]]


p_hist <- ggplot(data.frame(horas = horas), aes(x = horas)) +
  geom_histogram(breaks = breaks) +
  labs(title = "Histograma de horas de estudio",
       x = "Horas semanales", y = "Frecuencia absoluta") +
  theme_minimal()
print(p_hist)        #Histograma


df_satisf <- as.data.frame(tab_satisf)
colnames(df_satisf) <- c("Categoria","Frecuencia")
df_satisf$Porcentaje <- round(df_satisf$Frecuencia / sum(df_satisf$Frecuencia) * 100, 1)


p_pie <- ggplot(df_satisf, aes(x = "", y = Frecuencia, fill = Categoria)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(Porcentaje, "%")),
            position = position_stack(vjust = 0.5)) +
  labs(title = "Nivel de satisfacción con la carrera") +
  theme_void()
p_pie


cat("\n=== Resultados: Tiempo de estudio (horas) ===\n")
cat(sprintf("Media: %.4f\n",    media_horas))
cat(sprintf("Mediana: %.4f\n",  mediana_horas))
cat(sprintf("Moda (agrupada): %.4f\n", moda_horas_agrupada))
cat(sprintf("Rango: %.4f\n",    rango_horas))
cat(sprintf("Varianza: %.4f\n", var_horas))
cat(sprintf("Desvío estándar: %.4f\n", sd_horas))
cat(sprintf("Coeficiente de variación: %.4f\n", cv_horas))
cat(sprintf("Cuartiles (Q1, Q2, Q3): %.4f, %.4f, %.4f\n",
            cuartiles_horas[1], cuartiles_horas[2], cuartiles_horas[3]))


cat("\n=== Resultados: Satisfacción con la carrera ===\n")
cat(sprintf("Moda: %s\n",    moda_satisf))
cat(sprintf("Mediana: %s\n", mediana_satisf))
cat(sprintf("Q1: %s\n",      q1_satisf))
cat(sprintf("Q3: %s\n",      q3_satisf))


#Ejercicios 5, 6 y 7


#5
get_p <- function(cat) {
  i <- match(cat, tabla_satisfaccion$Categoria)
  if (is.na(i)) stop(sprintf("No encuentro la categoría '%s' en tabla_satisfaccion$Categoria", cat))
  as.numeric(tabla_satisfaccion$Frec_Rel[i])
}


n <- 16
p_muy_satisfecho   <- get_p("Muy satisfecho")
p_satisfecho       <- get_p("Satisfecho")
p_insatisfecho     <- get_p("Insatisfecho")
p_muy_insatisfecho <- get_p("Muy insatisfecho")


#Más de 9 estudiantes estén muy satisfechos con la carrera
prob_5a <- 1 - pbinom(9,  n, p_muy_satisfecho)  


#Entre 4 y 8 estudiantes están satisfechos con la carrera.
prob_5b <-  pbinom(8,  n, p_satisfecho) - pbinom(3, n, p_satisfecho) 


#Menos de 5 estudiantes estén insatisfechos con la carrera
prob_5c <-  pbinom(4,  n, p_insatisfecho) 


 #Exactamente 10 estudiantes están muy insatisfechos con la carrera.
prob_5d <-  dbinom(10, n, p_muy_insatisfecho) 




cat(sprintf("a) P(>9 muy satisfechos)            = %.6f\n", prob_5a))
cat(sprintf("b) P(4..8 satisfechos)               = %.6f\n", prob_5b))
cat(sprintf("c) P(<5 insatisfechos)               = %.6f\n", prob_5c))
cat(sprintf("d) P(=10 muy insatisfechos)          = %.6f\n", prob_5d))




#6


# Dado: 15 consultas en 30 min  => 30 por hora
lambda_hora <- 30
lambda_20m  <- lambda_hora * (20/60)  # = 10
lambda_40m  <- lambda_hora * (40/60)  # = 20
lambda_30m  <- 15


#a. Que lleguen por lo menos 6 consultas en 20 minutos
prob_6a <- 1 - ppois(5, lambda_20m)


#b. Que lleguen a lo sumo 12 consultas en 40 minutos.
prob_6b <- ppois(12, lambda_40m)


#c. Más de 7 y menos de 10 consultas en 30 minutos.
prob_6c <- ppois(9,  lambda_30m) - ppois(7,  lambda_30m) 




cat(sprintf("a) P(>=6 en 20 min, λ=%.0f/3=%.0f)   = %.6f\n", lambda_hora, lambda_20m, prob_6a))
cat(sprintf("b) P(<=12 en 40 min, λ=%.0f*2/3=%.0f)= %.6f\n", lambda_hora, lambda_40m, prob_6b))
cat(sprintf("c) P(7<X<10 en 30 min, λ=15)         = %.6f\n", prob_6c))












#7
col_est <- "ESTATURA CM."




est <- as.numeric(datos[[col_est]])
media_est  <- mean(est, na.rm = TRUE)
sd_est     <- sd(est,   na.rm = TRUE)


#a. Calcular la probabilidad de que un estudiante seleccionado aleatoriamente tenga #una estatura mayor o igual que 179 cm. 
prob_7a <- 1 - pnorm(179, mean = media_est, sd = sd_est) 
#b. Calcular la probabilidad de que un estudiante seleccionado aleatoriamente tenga #una estatura comprendida entre 147 cm. y 172 cm
prob_7b <- pnorm(172, mean = media_est, sd = sd_est) - pnorm(147, mean = media_est, sd = sd_est) # b) [147,172]
#c. Hallar el valor que excede al 97,5% de las estaturas.
valor_7c <- qnorm(0.975, mean = media_est, sd = sd_est)




cat(sprintf("Columna estatura: %s | Media: %.3f | Desvío: %.3f\n", col_est, media_est, sd_est))
cat(sprintf("a) P(X >= 179 cm)                    = %.6f\n", prob_7a))
cat(sprintf("b) P(147 <= X <= 172 cm)             = %.6f\n", prob_7b))
cat(sprintf("c) Valor que excede 97.5%%            = %.3f cm\n", valor_7c))