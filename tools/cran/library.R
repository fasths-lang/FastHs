# Use R's resolver for platform availability, package dependencies and installs.
args <- commandArgs(TRUE)
lib <- normalizePath(args[1], mustWork = TRUE)
repo <- args[2]
kind <- if (args[3] == "default") getOption("pkgType") else args[3]
op <- args[4]
params <- args[-(1:4)]
.libPaths(c(lib, .Library), include.site = FALSE)
options(repos = c(CRAN = repo), timeout = max(getOption("timeout"), 180))

available <- function(type = kind) {
    if (type == "both") type <- "source"
    db <- available.packages(repos = repo, type = type)
    if (!nrow(db)) stop("No available packages from ", repo)
    db
}
snapshot <- function(path = lib) {
    db <- installed.packages(lib.loc = path, noCache = TRUE)
    data.frame(Package = db[, "Package"], Version = db[, "Version"], row.names = NULL)
}
emit <- function(db, file = "") {
    write.table(db, file, sep = "\t", quote = FALSE, row.names = FALSE)
}
checkNames <- function(names) {
    if (!length(names) || any(!grepl("^[A-Za-z][A-Za-z0-9.]*$", names)) ||
        anyDuplicated(names)) stop("Expected distinct package names")
}
install <- function(names) {
    checkNames(names)
    # install.packages can merely warn about individual failures.
    install.packages(names, lib = lib, repos = repo, type = kind, dependencies = NA)
    after <- snapshot()
    missing <- setdiff(names, after$Package)
    if (length(missing)) stop("Installation failed for ", paste(missing, collapse = ", "))
    for (pkg in names) {
        if (!requireNamespace(pkg, quietly = TRUE)) stop("Cannot load ", pkg)
    }
    invisible(after)
}
compare <- function(lock) {
    db <- snapshot()
    mismatch <- setdiff(union(lock$Package, db$Package), intersect(lock$Package, db$Package))
    for (name in intersect(lock$Package, db$Package)) {
        if (lock$Version[lock$Package == name] != db$Version[db$Package == name])
            mismatch <- c(mismatch, name)
    }
    if (length(mismatch)) stop("Library differs from lock for ", paste(mismatch, collapse = ", "))
    cat("Verified", nrow(db), "package versions\n")
}
requireVersions <- function(packages, db) {
    rows <- match(packages$Package, rownames(db))
    bad <- is.na(rows) | db[rows, "Version"] != packages$Version
    if (any(bad)) stop("Locked versions unavailable. Use a matching --repo snapshot for ",
                       paste(packages$Package[bad], collapse = ", "))
}
saveRepo <- function(dir) {
    type <- if (kind %in% c("binary", "both")) .Platform$pkgType else kind
    lock <- snapshot()
    if (!nrow(lock)) stop("Library is empty")
    db <- available(type)
    requireVersions(lock, db)
    if (file.exists(dir)) stop("Choose a new directory for the snapshot")
    dest <- contrib.url(dir, type)
    if (!dir.create(dest, recursive = TRUE)) stop("Cannot create ", dest)
    packages <- download.packages(lock$Package, tempdir(), available = db, repos = repo, type = type)
    if (nrow(packages) != nrow(lock) || !all(file.copy(packages[, 2], dest)))
        stop("Incomplete package download")
    indexType <- if (startsWith(type, "mac.binary")) "mac.binary" else type
    tools::write_PACKAGES(dest, type = indexType)
    local <- read.dcf(file.path(dest, "PACKAGES"))
    rownames(local) <- local[, "Package"]
    requireVersions(lock, local)
    emit(lock[order(lock$Package, method = "radix"), , drop = FALSE], file.path(dir, "packages.lock"))
}

if (op == "search") {
    db <- available()
    hit <- grepl(tolower(params[1]), tolower(db[, "Package"]), fixed = TRUE)
    emit(db[hit, c("Package", "Version"), drop = FALSE])
} else if (op == "deps") {
    checkNames(params)
    db <- available()
    if (!all(params %in% rownames(db))) stop("Package unavailable in this repository")
    deps <- tools::package_dependencies(params, db = db, which = "strong", recursive = TRUE)
    for (pkg in params) cat(pkg, paste(sort(deps[[pkg]]), collapse = " "), sep = "\t", fill = FALSE, "\n")
} else if (op == "snapshot") {
    saveRepo(params[1])
} else if (op == "installed") {
    emit(snapshot())
} else if (op == "install") {
    install(params)
} else if (op == "update") {
    old <- old.packages(lib.loc = lib, repos = repo, type = kind)
    if (!is.null(old) && nrow(old) > 0L) {
        install(old[, "Package"])
        db <- snapshot()
        for (pkg in rownames(old)) {
            if (compareVersion(db$Version[db$Package == pkg], old[pkg, "ReposVer"]) < 0)
                stop("Could not update ", pkg)
        }
    }
} else if (op == "lock") {
    db <- snapshot()
    emit(db[order(db$Package, method = "radix"), , drop = FALSE], params[1])
} else if (op %in% c("restore", "check")) {
    lock <- read.delim(params[1], colClasses = "character", quote = "", na.strings = NULL)
    if (!identical(names(lock), c("Package", "Version"))) stop("Invalid lock header")
    if (nrow(lock)) checkNames(lock$Package)
    if (op == "restore") {
        db <- snapshot()
        names <- lock$Package[!paste(lock$Package, lock$Version) %in% paste(db$Package, db$Version)]
        if (length(names)) {
            requireVersions(lock[lock$Package %in% names, , drop = FALSE], available())
            install(names)
        }
    }
    compare(lock)
} else stop("Unknown library operation")
