# Auxiliary check at the omitted full-fit Student cell. Only the exact
# normal-face derivative is evaluated, without a Student fit.
out <- commandArgs(TRUE)[1]
n <- 6400L
B <- 50000L
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
set.seed(6266400)
count <- sum(replicate(B, {
  y <- rnorm(n)
  residual <- y - mean(y)
  squared <- residual^2
  mean(squared^2) <= 3 * mean(squared)^2
}))
p <- count / B
write.csv(data.frame(n, B, count, fraction = p, mcse = sqrt(p * (1 - p) / B),
                     edgeworth = .5 + dnorm(0) * 3 * sqrt(6) / (2 * sqrt(n))),
          out, row.names = FALSE)
