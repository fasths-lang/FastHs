args <- commandArgs(trailingOnly=TRUE)
dll <- dyn.load(args[[1L]])
entry <- getNativeSymbolInfo("fhs_r_map", dll)
checked <- function(x) {
    before <- x
    y <- .C(entry, x, as.integer(length(x)), result=rep.int(17L, length(x)),
            status=0L, NAOK=TRUE)
    stopifnot(identical(before, x), identical(before, y[[1L]]))
    y
}
empty <- checked(integer())
stopifnot(empty$status == 0L, length(empty$result) == 0L)
valid <- checked(c(-7L, 0L, 99L, 715827882L))
stopifnot(valid$status == 0L, identical(valid$result, c(-20L, 1L, 298L, 2147483647L)))
for (bad in c(715827883L, -715827883L, NA_integer_)) {
    failed <- checked(c(7L, bad, 8L))
    stopifnot(failed$status == 1L, identical(failed$result, rep.int(17L, 3L)))
}
dyn.unload(args[[1L]])
cat("R vectors OK\n")
