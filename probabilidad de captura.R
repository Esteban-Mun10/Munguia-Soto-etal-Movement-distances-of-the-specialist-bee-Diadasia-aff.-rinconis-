library(minpack.lm)
library(ggplot2)
library(patchwork)

citation("minpack.lm")
##Rango hogareños 
## 2021
prob <-read.csv ("C:/Users/m_s_m/Desktop/probabilida.csv", heade=TRUE)

distancias <- c(20,40,60,80,100,120,140,160,180,200)  
prob2021 <- c(0.28,0.19,0.10,0.08,0.06,0.08,0.03,0.00,0.00,0.00)

# Ajuste exponencial 
exp_fit <- nlsLM(prob2021 ~ pmax*exp(-lambda*distancias), start = list(pmax = 1, lambda = 0.01))

lambda <- summary(exp_fit)$coefficients["lambda", "Estimate"]
pmax <- summary(exp_fit)$coefficients["pmax", "Estimate"]

# Predicciones  
dist_pred <- seq(0, 500, length=100)
prob_pred <- pmax * exp(-lambda * dist_pred) 

# Dataframe
df <- data.frame(Distancia = distancias, 
                 Probabilidad = prob2021)

pred_df <- data.frame(Distancia = dist_pred, 
                      Probabilidad = prob_pred)

# Gráfico
d<-ggplot() +
  geom_point(data = df, aes(x = Distancia, y = Probabilidad), color="black", size=5) +  
  geom_line(data = pred_df, aes(x = Distancia, y = Probabilidad), color="red", size=2) +
  xlab("Distancia de desplazamiento (m)") + 
  ylab("Probabilidad de captura")+
  coord_cartesian(xlim = c(0, 300))+
  theme_test()+
  theme(axis.text.x = element_text(size = 30),
        axis.title.x = element_text(size = 30),
        axis.title.y = element_text(size = 30),
        axis.text.y = element_text(size = 30),)
d
## 2022
prob22 <-read.csv ("C:/Users/m_s_m/Desktop/probabilida_2022.csv", heade=TRUE)

distancias <- c(20,40,80,100,120,140,160,180,200)  
prob22 <- c(0.29,0.29,0.21,0.03,0.05,0.05,0.05,0.00,0.04)

# Ajuste exponencial 
exp_fit <- nlsLM(prob22 ~ pmax*exp(-lambda*distancias), start = list(pmax = 1, lambda = 0.01))

lambda <- summary(exp_fit)$coefficients["lambda", "Estimate"]
pmax <- summary(exp_fit)$coefficients["pmax", "Estimate"]

# Predicciones  
dist_pred <- seq(0, 500, length=100)
prob_pred <- pmax * exp(-lambda * dist_pred) 

# Dataframe
df <- data.frame(Distancia = distancias, 
                 Probabilidad = prob22)

pred_df <- data.frame(Distancia = dist_pred, 
                      Probabilidad = prob_pred)

# Gráfico
i<-ggplot() +
  geom_point(data = df, aes(x = Distancia, y = Probabilidad), color="black",size=5) +  
  geom_line(data = pred_df, aes(x = Distancia, y = Probabilidad), color="red", size=2) +
  xlab("Distancia de desplazamiento (m)") + 
  ylab("Probabilidad de captura")+
  coord_cartesian(xlim = c(0, 300))+
  theme_test()+
  theme(axis.text.x = element_text(size = 30),
        axis.title.x = element_text(size = 30),
        axis.title.y = element_text(size = 30),
        axis.text.y = element_text(size = 30),)
i

d+i

# Graficar con ggplot2
ggplot(distancias) + 
  aes(x = rango, y = prob) +
  geom_col() +
  xlab("Rango de distancia (m)") +
  ylab("Probabilidad") + 
  ggtitle("Probabilidad de desplazamiento")


library(minpack.lm) 

distancias <- c(10, 50, 100, 200, 400)  
prob <- c(0.9, 0.7, 0.4, 0.05, 0.01)

# Ajuste exponencial 
exp_fit <- nlsLM(prob ~ pmax*exp(-lambda*distancias), start = list(pmax = 1, lambda = 0.01))

lambda <- summary(exp_fit)$coefficients["lambda", "Estimate"]
pmax <- summary(exp_fit)$coefficients["pmax", "Estimate"]

# Predicciones del modelo
dist_pred <- seq(0, 500, length= 100) 
prob_pred <- pmax * exp(-lambda * dist_pred)

# Gráfico
plot(distancias, prob, ylim=c(0,1), pch=16, 
     xlab="Distancia de desplazamiento (m)", ylab="Probabilidad de captura")
lines(dist_pred, prob_pred, col="red")

