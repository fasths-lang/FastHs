# One trusted R process per FastHs program. Values that should keep their
# class, attributes, environments or missing values stay in this registry.
.libPaths(c(Sys.getenv("FASTHS_CRAN_LIB"), .Library), include.site = FALSE)
if (!requireNamespace("jsonlite", quietly = TRUE)) stop("jsonlite is required")
if (!l10n_info()[["UTF-8"]]) {
    locale <- if (.Platform$OS.type == "windows") ".UTF-8" else "C.UTF-8"
    if (!nzchar(Sys.setlocale("LC_CTYPE", locale))) stop("A UTF-8 locale is required")
}
handles <- new.env(parent = emptyenv())
counter <- 0
input <- file("stdin", open = "r", encoding = "UTF-8")
prefix <- "@FastHsCRAN/1 "

convert <- function(value) {
    if (!is.list(value)) return(value)
    items <- lapply(value, convert)
    if (is.null(names(items)) && length(items) &&
        all(vapply(items, function(x) is.atomic(x) && length(x) == 1L, logical(1))) &&
        (all(vapply(items, is.numeric, logical(1))) ||
         length(unique(vapply(items, typeof, character(1)))) == 1L))
        return(unlist(items, use.names = FALSE))
    items
}
lookup <- function(key) {
    if (!exists(key, envir = handles, inherits = FALSE)) stop("Unknown or released R handle")
    get(key, envir = handles, inherits = FALSE)
}
dispatch <- function(request) {
    op <- request[[1]]
    if (op == "release") {
        lookup(request[[2]])
        rm(list = request[[2]], envir = handles)
        return(NULL)
    }
    if (!(op %in% c("call", "keep"))) stop("Invalid operation")
    if (op == "keep" && counter >= 2^53) stop("R handle counter exhausted")
    fun <- getExportedValue(request[[2]], request[[3]])
    if (!is.function(fun)) stop("Export is not a function")
    args <- lapply(request[[4]], function(a) {
        if (isTRUE(a[[2]])) lookup(a[[3]]) else convert(a[[3]])
    })
    names(args) <- vapply(request[[4]], function(a) a[[1]], character(1))
    value <- do.call(fun, args, quote = TRUE)
    if (op == "call") return(value)
    counter <<- counter + 1
    key <- sprintf("r%.0f", counter)
    assign(key, value, envir = handles)
    key
}
respond <- function(line) {
    sink(stderr())
    on.exit(sink())
    encode <- function(ok, value)
        jsonlite::toJSON(list(ok, value), auto_unbox = TRUE, digits = NA,
                         null = "null", na = "null", dataframe = "columns")
    tryCatch({
        req <- jsonlite::parse_json(line, simplifyVector = FALSE)
        value <- dispatch(req)
        encode(TRUE, value)
    }, error = function(e) encode(FALSE, conditionMessage(e)))
}
cat(prefix, "ready\n", sep = "")
flush(stdout())
repeat {
    line <- readLines(input, n = 1L, warn = FALSE)
    if (!length(line)) break
    reply <- respond(line)
    cat(prefix, enc2utf8(reply), "\n", sep = "")
    flush(stdout())
}
close(input)
