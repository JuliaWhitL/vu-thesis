n <- 100
x <- runif(n, 0, 1)
y <- rbinom(n, 1, exp(-1 + x)/(1+exp(-1 + x)))
X <- matrix(cbind(1,x), ncol = 2)

zz <- glm.fit(X, y, family = binomial(link = "logit"))
zz$coefficients
zzfitted <- zz$fitted.values
V <- diag(zzfitted * (1 - zzfitted))
A <- t(X) %*% V %*% X
B <- t(X) %*% diag(c(y - zzfitted)^2) %*% X
SEhat.model <- sqrt(diag(solve(A)))[2]
SEhat.sandwich <- sqrt(diag(solve(A) %*% B %*% solve(A)))[2]
phi.hat <- sum((c(y - zzfitted)^2)/c(zzfitted * (1 - zzfitted)))/(n - 2)
SEhat.quasi <- sqrt(diag(phi.hat * solve(A)))[2]

## Just simple confirmation that everything above worked
zz2 <- glm(y ~ x, family = binomial)
sandwich(zz2)
summary(glm(y ~ x, family = binomial))
zz3 <- glm(y ~ x, family = quasibinomial)

## V is diagonal matrix
## A is 2x2
## B is 2x2
## SE is single value