# CÓDIGO EM R POR ITEM

# QUESTÃO 1 - ITEM 1 # CARMEN
M <- 582281
p <- 0.05 + (M %% 100) / 200  
p # p = 0.455
n <- 50
k <- 0:n
pmf_values <- dbinom(k, size = n, prob = p)

# A soma deve ser e é igual a 1)
sum(pmf_values)

# QUESTÃO 1 - ITEM 4 # CARMEN
# ITEM A
sum(dbinom(20:50, size = 50, prob = 0.455)) # 0.821755

# ITEM B
sum(dbinom(31:42, size = 50, prob = 0.455)) # 0.01395051

# ITEM C
dbinom(31,50,0.455) # 0.00746183
