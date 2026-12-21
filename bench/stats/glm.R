args <- as.integer(commandArgs(TRUE))
i <- 0:(args[1]-1)
a <- ((7919*i+53) %% 65521)/32768-1
b <- ((24593*i+73) %% 131071)/65536-1
u <- ((10711*i+99) %% 32749)/16384-1
t <- .3*a-.2*b
x <- cbind(1, a, b)
for (task in 1:3) {
    family <- list(gaussian(), binomial(), poisson())[[task]]
    y <- list(1+t+u, as.numeric(u<t), floor(3+2*u+t))[[task]]
    for (j in seq_len(args[2])) {
        begin <- Sys.time()
        g <- glm.fit(x, y, family=family, control=glm.control(epsilon=1e-14))
        class(g) <- c("glm","lm")
        se <- summary(g)$coefficients[,2]
        ns <- as.numeric(difftime(Sys.time(), begin, units="secs"))*1e9
        stopifnot(g$converged)
        cat(sprintf("%.17g\n",c(ns,g$iter,g$deviance,g$coefficients,se)),sep="")
    }
}
