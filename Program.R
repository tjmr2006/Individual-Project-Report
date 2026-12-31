## Section 1: Is it normally distributed?
data <- read.csv("FamaFrench 3 Factors [Daily].csv", skip = 4)
x <- data[data$X >= 20000101 & data$X <= 20261030, c("X", "Mkt.RF", "RF")]
x$R_M <- x$Mkt.RF + x$RF

hist(x$R_M,
     breaks = 100,
     probability = TRUE,
     main = "Daily Market Returns (03/01/2000 to 30/10/2026)",
     xlab = "Market return (%)",
     col = "steelblue")
curve(dnorm(x, mu, sigma),
      add = TRUE, col = "red", lwd = 4)

boxplot(x$R_M,
        main = "Daily Market Returns (0101/2000 to 30/10/2026)",
        ylab = "Market return (%)",
        col = "pink",
        outpch = 1)

mu <- mean(x$R_M)
sigma <- sd(x$R_M)
c <- 30
n <- length(x$R_M)
p_0 <- 1/c
E <- n * p_0
chi_squ <- sum((O-E)^2 / E)

# The rest of this section was written with help from AI (look at 'AI Declaration')
breaks <- qnorm(seq(0, 1, length.out = c + 1),
                mean = mu,
                sd = sigma)
O <- table(cut(x$R_M, breaks))


## Section 2: Monte Carlo Simulations
N <- 10000
MC <- matrix(NA, n, N)

for (i in 1:N){
  Rs <- rnorm(n, mu, sigma)
  MC[,i] <- Rs
}

MC_all <- as.vector(MC)

hist(MC_all,
     breaks = 100,
     probability = TRUE,
     main = "Simulated Market Returns",
     xlab = "Market return (%)",
     xlim = c(-10, 10),
     ylim = c(0, 0.5),
     col = "steelblue")
curve(dnorm(x, mu, sigma),
      add = TRUE, col = "red", lwd = 4)

# The rest of this section was written with help from AI (look at 'AI Declaration')
probs <- seq(0.001, 0.999, length.out = 1000)
actual_q <- quantile(x$R_M, probs, na.rm = TRUE)
simulated_q <- quantile(MC_all, probs, na.rm = TRUE)
plot(actual_q, simulated_q,
     main = "QQ Plot: Actual vs Simulated Market Returns",
     xlab = "Actual market return (%)",
     ylab = "Simulated market return (%)",
     pch = 10,
     ylim = c(-7,7),
     cex = 0.6)
abline(0, 1, col = "red", lwd = 4)
par(mfrow = c(1, 2))
