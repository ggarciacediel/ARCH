set.seed(123)
n <- 100
v_t <- rnorm(n)
e_t <- numeric(n)
y1 <- numeric(n)
y2 <- numeric(n)

e_t[1] <- v_t[1]
y1[1] <- e_t[1]
y2[1] <- e_t[1]

for (t in 2:n) {
  e_t[t] <- v_t[t] * sqrt(1 + 0.8 * e_t[t - 1]^2)
  y1[t] <- 0.2 * y1[t - 1] + e_t[t]
  y2[t] <- 0.9 * y2[t - 1] + e_t[t]
}

par(mfrow = c(2, 2))

plot(v_t, type = "l", main = "White Noise v_t", col = "gray")
plot(e_t, type = "l", main = "e_t = v_t * sqrt(1 + 0.8 * e_{t-1}^2)", col = "blue")
plot(y1, type = "l", main = "y_t = 0.2 y_{t-1} + e_t", col = "darkgreen")
plot(y2, type = "l", main = "y_t = 0.9 y_{t-1} + e_t", col = "red")

library(rugarch)
library(nortsTest)
install.packages("rugarch")
install.packages("nortsTest")

# 1. Especificar modelo ARCH(1)
spec_arch1 <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 0)),
  mean.model = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "norm"
)

# 2. Simular datos y ajustar
dummy_data <- rnorm(100)
fit_arch1 <- ugarchfit(spec = spec_arch1, data = dummy_data)

# 3. Simular serie ARCH(1)
sim_arch1 <- ugarchsim(fit_arch1, n.sim = 1000, n.start = 1, m.sim = 1, startMethod = "sample")
simulated_series <- fitted(sim_arch1)

# 4. Graficar la serie
plot(simulated_series, type = "l", col = "blue", lwd = 2,
     main = "ARCH(1)", ylab = "Value", xlab = "Time")

# 5. Test de ARCH
arch.test(simulated_series, arch = "Lm", alpha = 0.05, lag.max = 20)

  
  
  
  
  
  
  
  
  
  