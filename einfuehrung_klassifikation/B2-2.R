###############################################################################
## CAS SDS 2022-2023, IMSV, Universitaet Bern
## Modul "Einfuehrung in die Klassifikation"
## 
###############################################################################

## Bsp. 2.2 ###################################################################
# Simulate data
library(ggplot2)
set.seed(9578)

sim <- function(){
N <- 1000
p.1 <- 2/5
p.2 <- 3/5
n.1 <- N * p.1
n.2 <- N * p.2

df <- data.frame(y = rep(c(1,2), times = c(n.1, n.2)),
                 x = c(rgamma(n.1, 3, 1),
                       rgamma(n.2, 6, 1))
                 )

# Plot the data
ggplot(df, aes(x=x, col=y, fill = y, group=y))+
  geom_density(alpha=.1)

# Find cutoff tau such that the classifier
#
# Y(x) = 1 if x < tau and Y(x) = 2 if x > tau 
#
# is as accurate as possible

pct.correct <- function(x, y, tau){
  N <- length(x)
  (sum(x[y==1] < tau) + sum(x[y==2] > tau))/ N
}

res <- data.frame(tau=seq(0, 10, 0.1),
                  acc=0)

for(i in 1:length(res$tau)){
  res$acc[i] <- pct.correct(df$x, df$y, res$tau[i])
}

ggplot(res, aes(x=tau, y=acc)) +
  geom_line() +
  geom_vline(xintercept = 40^(1/3))  # Bayes optimal classifier


tau.opt <- min(res$tau[which.max(res$acc)])
tau.opt

acc.1 <- (sum(df$x[df$y==1] < tau.opt)) / n.1
acc.2 <- (sum(df$x[df$y==2] > tau.opt)) / n.2
acc.1  # Bayes classifier: 0.6641
acc.2  # Bayes classifier: 0.8680
c(acc.1=acc.1, acc.2=acc.2)
}


sim()




