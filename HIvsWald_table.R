# Exact disagreement probabilities under H0: p = p0
alpha <- 0.05
n_values <- c(100, 500, 1000, 2000)
p0_values <- c(0.05, 0.10, 0.20, 0.30, 0.50)

disagreement_prob <- function(n, p0, alpha) {
  z <- qnorm(1 - alpha/2)
  k <- 0:n
  phat <- k/n
  
  hi_rejects <- abs(phat-p0) >
    z * sqrt(p0*(1-p0)/n)
  
  wald_rejects <- abs(phat-p0) >
    z * sqrt(phat*(1-phat)/n)
  
  sum(dbinom(k, size = n, prob = p0)[hi_rejects != wald_rejects])
}

# Report disagreement probabilities
results <- sapply(p0_values, function(p0) {
  sapply(n_values, function(n) {
    disagreement_prob(n, p0, alpha)
  })
})

colnames(results) <- sprintf("p0 = %.2f", p0_values)

print(
  data.frame(n = n_values, round(results, 4), check.names = FALSE),
  row.names = FALSE
)