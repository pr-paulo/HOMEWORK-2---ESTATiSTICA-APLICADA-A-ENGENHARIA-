# CÓDIGO EM R POR ITEM

# SEMENTE UNICA
set.seed(120826)

# QUESTÃO 1 - ITEM 1 # CARMEN
M <- 582281
p <- 0.05 + (M %% 100) / 200  
p # p = 0.455
n <- 50
k <- 0:n
pmf_values <- dbinom(k, size = n, prob = p)

# A soma deve ser e é igual a 1
sum(pmf_values)

# QUESTÃO 1 - ITEM 2 # PAULO
cdf_values <- pbinom(k, size = n, prob = p)

# Gráfico PMF
plot(k, pmf_values,
     type = "h",
     lwd = 2,
     col = "blue",
     main = "PMF de X ~ Binomial(50, 0.455)",
     xlab = "k",
     ylab = "Probabilidade P(X = k)",
     ylim = c(0, max(pmf_values) * 1.1))
points(k, pmf_values, pch = 16, col = "blue", cex = 0.8)
grid(col = "gray", lty = "dotted")

# Gráfico CDF
cdf_step <- stepfun(k, c(0, cdf_values))
plot(cdf_step,
     verticals = FALSE,
     do.points = TRUE,
     pch = 16,
     cex = 0.7,
     lwd = 2,
     col = "red",
     main = "CDF de X ~ Binomial(50, 0.455)",
     xlab = "k",
     ylab = "Probabilidade Acumulada P(X <= k)",
     xlim = c(0, n))
grid(col = "gray", lty = "dotted")

# QUESTÃO 1 - ITEM 3 # PAULO
valor_esperado <- n * p
variancia <- n * p * (1 - p)
desvio_padrao <- sqrt(variancia)

valor_esperado 
variancia      
desvio_padrao  

# QUESTÃO 1 - ITEM 4 # CARMEN
# ITEM A
sum(dbinom(20:50, size = 50, prob = 0.455)) # 0.821755

# ITEM B
sum(dbinom(31:42, size = 50, prob = 0.455)) # 0.01395051

# ITEM C
dbinom(31,50,0.455) # 0.00746183

# QUESTÃO 1 - ITEM 5 # JEFTER
amostra <- rbinom(n, size = 1, prob = p)   # 50 Bernoullis i.i.d.
k_obs <- sum(amostra)
p_hat <- k_obs / n                         # MLE analitico
minuslogL <- function(prob, x) -sum(dbinom(x, size = 1, prob = prob, log = TRUE))
p_hat_opt <- optimize(minuslogL, interval = c(0, 1), x = amostra)$minimum
ep <- sqrt(p * (1 - p) / n)

graf_q15 <- function() {
  grade <- seq(0.01, 0.99, by = 0.001)
  plot(grade, sapply(grade, function(pp) -minuslogL(pp, amostra)), type = "l", lwd = 2,
       col = "navy", xlab = "p", ylab = "log-verossimilhanca",
       main = "Log-verossimilhanca da amostra de 50 Bernoullis")
  abline(v = p_hat, col = "red", lwd = 2, lty = 2)
  abline(v = p, col = "darkgreen", lwd = 2, lty = 3)
  legend("bottomright", bty = "n", lwd = 2, lty = c(2, 3), col = c("red", "darkgreen"),
         legend = c(sprintf("MLE = %.3f", p_hat), sprintf("p teorico = %.3f", p)))
}
graf_q15()                                 # para exibir
png("loglik_q15.png", width = 1600, height = 1000, res = 200)
graf_q15(); dev.off()                      # para salvar

# QUESTÃO 2 - ITEM 1 # PAULO
m <- valor_esperado  
c <- desvio_padrao   

N <- round(m * 10^6)
p_alerta <- c / N
lambda <- N * p_alerta 

N        
p_alerta 
lambda   

# QUESTÃO 2 - ITEM 2 # PAULO

ey_exata <- N * p_alerta
vary_exata <- N * p_alerta * (1 - p_alerta)

ey_poisson <- lambda
vary_poisson <- lambda

ey_exata
vary_exata
ey_poisson
vary_poisson

# QUESTÃO 2 - ITEM 3 # JEFTER
Y <- rbinom(10000, size = N, prob = p_alerta)   # 10 000 dias, Binomial
ks <- 0:max(Y)
freq <- as.numeric(table(factor(Y, levels = ks))) / 10000
pmf <- dpois(ks, lambda)

graf_q23 <- function() {
  x_b <- barplot(freq, names.arg = ks, col = "lightsteelblue", border = "white",
                 ylim = c(0, 1.15 * max(freq, pmf)), xlab = "Numero diario de alertas (k)",
                 ylab = "Frequencia relativa / P(Y = k)",
                 main = "10 000 dias simulados: Binomial vs. Poisson")
  points(x_b, pmf, pch = 19, col = "red"); lines(x_b, pmf, col = "red", lty = 2)
  legend("topright", bty = "n", legend = c("Binomial simulada", "PMF Poisson"),
         fill = c("lightsteelblue", NA), border = c("white", NA),
         pch = c(NA, 19), col = c(NA, "red"))
}
graf_q23()
png("simulacao_q23.png", width = 1600, height = 1000, res = 200)
graf_q23(); dev.off()

# QUESTÃO 3 - ITEM 1 # PAULO
n_T <- round(100 * m)

gerar_temperaturas <- function(n_T){
  metade <- ceiling(n_T/2)
  
  U1 <- runif(metade, min = 0, max = 1)
  U2 <- runif(metade, min = 0, max = 1)
  
  Z1 <- sqrt(-2 * log(U1)) * cos(2 * pi * U2)
  Z2 <- sqrt(-2 * log(U1)) * sin(2 * pi * U2)
  
  Z <- c(Z1, Z2)[1:n_T]
  
  T_cpu <- 62 + 3.5 * Z
  
  return(T_cpu)
}

# QUESTÃO 3 - ITEM 2 # JEFTER
temp_bm <- gerar_temperaturas(n_T)            # Box-Muller (funcao da Q3.1)
temp_r  <- rnorm(n_T, mean = 62, sd = 3.5)    # gerador nativo do R

# QUESTÃO 3 - ITEM 3 # CARMEN
r <- 1 - pbinom(22, 50, 0.455)
T_crit <- qnorm(1 - r, mean = 62, sd = 3.5)

# Probabilidades teóricas
p_teo_gt_68 <- 1 - pnorm(68, mean = 62, sd = 3.5)
p_teo_60_65 <- pnorm(65, mean = 62, sd = 3.5) - pnorm(60, mean = 62, sd = 3.5)

# Subitens (a) a (e)
analisar_temp <- function(v) {
  c(
    a_media       = mean(v),
    b_desvio_pad  = sd(v),
    c_minimo      = min(v),
    c_maximo      = max(v),
    d_emp_gt_68   = mean(v > 68),
    d_emp_60_65   = mean(v > 60 & v < 65),
    e_emp_gt_crit = mean(v > T_crit)
  )
}

# Exibição dos resultados
cat("T_crit =", T_crit, "\n")
cat("P_teo(T > 68) =", p_teo_gt_68, "\n")
cat("P_teo(60 < T < 65) =", p_teo_60_65, "\n\n")

rbind(
  Box_Muller = analisar_temp(temp_bm),
  R_nativo   = analisar_temp(temp_r)
)

# QUESTÃO 3 - ITEM 4 # PAULO

# Histograma Box-Muller:
hist(temp_bm,
     freq = FALSE,
     col = "lightblue",
     main = "Temperaturas Simuladas (Box-Muller)",
     xlab = "Temperatura da CPU (°C)",
     ylab = "Densidade")

curve(dnorm(x, mean = 62, sd = 3.5), add = TRUE, col = "red", lwd = 2)


# Histograma R Nativo:
hist(temp_r,
     freq = FALSE,
     col = "lightgray",
     main = "Temperaturas Simuladas (rnorm)",
     xlab = "Temperatura da CPU (°C)",
     ylab = "Densidade")

curve(dnorm(x, mean = 62, sd = 3.5), add = TRUE, col = "red", lwd = 2)

# QUESTÃO 4 - ITENS 1, 2 E 3 # JEFTER
X <- rbinom(100, size = n, prob = p)
T <- gerar_temperaturas(100)                  # padronizamos TRUE por extenso no resto do script
r_xt <- cor(X, T)
modelo <- lm(T ~ X)

graf_disp <- function() {
  plot(X, T, pch = 19, col = rgb(0, 0, 0.6, 0.6), xlab = "X (requisicoes)",
       ylab = "T (graus C)", main = "Dispersao de T em funcao de X (n = 100)")
}
graf_reg <- function() {
  plot(X, T, pch = 19, col = rgb(0, 0, 0.6, 0.6), xlab = "X (requisicoes)",
       ylab = "T (graus C)", main = "Reta de regressao (OLS)")
  abline(modelo, col = "red", lwd = 2)
}
graf_disp()
png("dispersao_q4.png", width = 1600, height = 1000, res = 200)
graf_disp(); dev.off()
graf_reg()
png("regressao_q4.png", width = 1600, height = 1000, res = 200)
graf_reg(); dev.off()                       # caso esse grafico nao seja impresso no terminal, o motivo pode ser o limite de graficos gerados pelo compilador


# QUESTÃO 4 - ITEM 4 # CARMEN

cat("Correlacao r_XT =", r_xt, "\n")
cat("Coeficientes (beta_0 e beta_1):\n")
print(coef(modelo))
cat("\nResumo completo da regressao:\n")
print(summary(modelo))
cat("\nIntervalo de confianca (95%) dos coeficientes:\n")
print(confint(modelo))
