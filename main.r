# CÓDIGO EM R POR ITEM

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

# QUESTÃO 4 - ITEM 1 # PAULO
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
