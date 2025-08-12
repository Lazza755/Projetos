install.packages("psych")
install.packages("forecast")
install.packages("tseries")
install.packages("vars")
install.packages("ggplot2")
install.packages("gridExtra")
install.packages("readxl")


library(lmtest)
library(forecast)
library(psych)
library(tseries)
library(vars)
library(ggplot2)
library(gridExtra)
library(readxl)

BaseTrab <- read_excel("/Users/heitorsiqueira/Desktop/R/BaseTrab.xlsx")  #copiar o caminho do arquivo no seu dispositivo 


describe(BaseTrab)


ts_DifCamb <- ts(BaseTrab$DifCamb, start = c(1998, 2), frequency = 12)  
ts_IRT <- ts(BaseTrab$IRT, start = c(1998, 2), frequency = 12)


acf_diffcamb <- ggAcf(ts_DifCamb, lag.max = 20, main = "ACF - DifCamb (Lags > 0)")
pacf_diffcamb <- ggPacf(ts_DifCamb, lag.max = 20, main = "PACF - DifCamb (Lags > 0)")
acf_irt <- ggAcf(ts_IRT, lag.max = 20, main = "ACF - Diferença do Juros (Lags > 0)")
pacf_irt <- ggPacf(ts_IRT, lag.max = 20, main = "PACF - Diferença do Juros (Lags > 0)")

grid.arrange(acf_diffcamb, pacf_diffcamb, acf_irt, pacf_irt, ncol = 2)


adf_test_DifCamb <- adf.test(ts_DifCamb, alternative = "stationary")
print(adf_test_DifCamb)


adf_test_IRT <- adf.test(ts_IRT, alternative = "stationary")
print(adf_test_IRT)

BaseTrab$DifIRT <- c(NA, diff(BaseTrab$IRT))

ts_diffIRT <- ts(BaseTrab$DifIRT, start = c(1998, 2), frequency = 12)


ts_diffIRT_clean <- na.omit(ts_diffIRT)


adf_test_ts_diffIRT <- adf.test(ts_diffIRT_clean, alternative = "stationary")
print(adf_test_ts_diffIRT)

aligned_DifCamb <- window(ts_DifCamb, start = time(ts_DifCamb)[2])
aligned_DiffIRT <- ts_diffIRT_clean  # Já está limpa, sem NAs

par(mfrow = c(2, 1))  # Dois gráficos em uma coluna

# Plotar a variação cambial
plot(ts_DifCamb, type = "l", col = "blue", lwd = 2, 
     xlab = "Tempo", ylab = "DifCamb", 
     main = "Variação Cambial ")

# Plotar o diferencial de juros
plot(ts_IRT, type = "l", col = "red", lwd = 2, 
     xlab = "Tempo", ylab = "IRT", 
     main = "Diferencial de Juros doméstico e exterior ")

dados_VAR <- data.frame(
  Diff_DifCamb = as.numeric(aligned_DifCamb),
  Diff_DifJuros = as.numeric(ts_diffIRT_clean)
)



datas <- seq(as.Date("1998-03-01"), length.out = nrow(dados_VAR), by = "month")  # Alinhar datas
dummies_mensais <- model.matrix(~ format(datas, "%m") - 1)
colnames(dummies_mensais) <- paste0("Dummy_", 1:12)

dados_VAR <- cbind(dados_VAR, dummies_mensais)



lag_selection_with_dummies <- VARselect(
  y = dados_VAR[, c("Diff_DifCamb", "Diff_DifJuros")],  # Séries de interesse
  lag.max = 10,  # Máximo de defasagens a testar
  type = "const",  # Inclui constante
  exogen = dados_VAR[, grep("Dummy_", colnames(dados_VAR))]  # Dummies mensais
)

print(lag_selection_with_dummies)



var_model <- VAR(
  y = dados_VAR[, c("Diff_DifCamb", "Diff_DifJuros")],  # Séries de interesse
  p = 3,  # Número de defasagens recomendado
  exogen = dados_VAR[, grep("Dummy_", colnames(dados_VAR))]  # Inclua as dummies mensais
)

summary(var_model)



residuos <- residuals(var_model)



par(mfrow = c(3, 1))



plot(residuos[, "Diff_DifCamb"], type = "l", main = "Resíduos: Diff_DifCamb",
     ylab = "Resíduos", xlab = "Tempo")
abline(h = 0, col = "red", lty = 2)
acf(residuos[, "Diff_DifCamb"], main = "ACF: Diff_DifCamb")
pacf(residuos[, "Diff_DifCamb"], main = "PACF: Diff_DifCamb")


par(mfrow = c(3, 1))


plot(residuos[, "Diff_DifJuros"], type = "l", main = "Resíduos: Diff_DifJuros",
     ylab = "Resíduos", xlab = "Tempo")
abline(h = 0, col = "red", lty = 2) 
acf(residuos[, "Diff_DifJuros"], main = "ACF: Diff_DifJuros")
pacf(residuos[, "Diff_DifJuros"], main = "PACF: Diff_DifJuros")


par(mfrow = c(1, 1))


stability_check <- roots(var_model)


roots_df <- data.frame(
  Real = Re(stability_check), 
  Imaginary = Im(stability_check)
)


circle_df <- data.frame(
  x = cos(seq(0, 2 * pi, length.out = 500)), 
  y = sin(seq(0, 2 * pi, length.out = 500))
)


ggplot() +
  geom_path(data = circle_df, aes(x = x, y = y), color = "blue", size = 1) + #
  geom_point(data = roots_df, aes(x = Real, y = Imaginary), color = "red", size = 3) + 
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray") + 
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray") + 
  labs(
    title = "Estabilidade do Modelo VAR",
    x = "Parte Real",
    y = "Parte Imaginária"
  ) +
  theme_minimal() +
  coord_fixed() 



stability <- stability(var_model)
plot(stability)



serial.test(var_model, lags.pt = 16, type = "PT.asymptotic")


normality.test(var_model)



grangertest(Diff_DifCamb ~ Diff_DifJuros, order = 3, data = dados_VAR)
grangertest(Diff_DifJuros ~ Diff_DifCamb, order = 3, data = dados_VAR)


