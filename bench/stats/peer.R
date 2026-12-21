args <- as.integer(commandArgs(trailingOnly=TRUE))
n <- args[1]
rounds <- args[2]
i <- as.double(seq_len(n)-1L)
x <- ((i*7919+73) %% 65521)/8192-4
y <- .375*x+((i*24593+53) %% 131071)/16384-4
breaks <- seq(-4,4,by=1/8)
plot_n <- min(n,4096L)
px <- x[seq_len(plot_n)]
py <- y[seq_len(plot_n)]
plot_svg <- function() {
    svg("r.svg",width=840/72,height=480/72)
    plot(px,py,xlab="x",ylab="y",main="Sample",pch=16,col="#137d83")
    dev.off()
}
measure <- function(k) {
    start <- as.numeric(Sys.time())
    z <- switch(k+1L,
        c(mean(x),var(x)),
        cor(x,y),
        { b <- cov(x,y)/var(x); c(mean(y)-b*mean(x),b) },
        dnorm(x),pnorm(x),
        hist(x, breaks, plot=FALSE, fuzz=0)$counts,
        median(x),plot_svg())
    elapsed <- (as.numeric(Sys.time())-start)*1e9
    value <- if (k==7L) file.size("r.svg") else if (k==5L) sum(z*seq_along(z)) else sum(z)
    cat(sprintf("%d %.0f %.17g\n", k, elapsed, value))
}
for (k in 0:7) for (r in seq_len(rounds)) measure(k)
