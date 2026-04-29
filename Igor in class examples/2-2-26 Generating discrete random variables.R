# We will generate 10 Bernoulli(0.6) variables
n <- 10
p <- 0.6
u <- runif(n)
u
# A vector of logical variables
u > 0.4
sum(u>0.4)
# We may need to convert u to proper integers
x <- as.integer(u>0.4)
x
# Another way
x <- 0*(u<=0.4) + 1*(u>0.4)
x
is.integer(x)
is.double(x)
x <- as.integer(0*(u<=0.4) + 1*(u>0.4))
is.integer(x)