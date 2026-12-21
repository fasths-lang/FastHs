dll <- dyn.load(commandArgs(trailingOnly=TRUE)[[1]])
symbol <- getNativeSymbolInfo("visit_r", dll)
visit <- function(x, f) .Call(symbol, x, f)
source <- c(-2147483647L, 0L, 2147483647L)
seen <- numeric()
capture <- function(x) {
    seen <<- c(seen, x)
    0L
}
stopifnot(visit(integer(), capture) == 0L, visit(source, capture) == 0L,
          identical(seen, 3*as.double(source)+1))
stopifnot(visit(source, function(x) 25L) == 25L,
          visit(source, function(x) stop("callback")) == 42L,
          visit(source, function(x) NA_integer_) == 42L,
          visit(source, function(x) 0) == 42L)
for (bad in list(c(2L, NA_integer_), 2.1)) {
    stopifnot(inherits(try(visit(bad, capture), silent=TRUE), "try-error"), length(seen) == 3L)
}
stopifnot(visit(source, function(x) visit(7L, function(y) if (y == 22) 0L else 13L)) == 0L)
dyn.unload(dll[["path"]])
cat("R synchronous callbacks OK\n")
