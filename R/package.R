# Package code continues to resolve names and native routines in the original
# namespace. Never attach the package, unlock a binding or load a second DLL.
package_namespace <- function(package) {
    check_string(package, "package")
    loadNamespace(package)
}

compile_package <- function(package, functions, internal = FALSE,
                            mode = c("auto", "native", "runtime")) {
    ns <- package_namespace(package)
    mode <- match.arg(mode)
    check_flag(internal, "internal")
    if (!is.character(functions) || !length(functions) || anyNA(functions) ||
        any(!nzchar(functions)) || anyDuplicated(functions)) {
        stop("'functions' must be a non-empty vector of distinct function names.",
             call. = FALSE)
    }
    sources <- lapply(functions, function(name) {
        f <- if (internal) {
            get(name, envir = ns, inherits = FALSE)
        } else {
            getExportedValue(package, name)
        }
        if (!is.function(f)) {
            stop(sQuote(name), " is not a function in ", sQuote(package), ".",
                 call. = FALSE)
        }
        f
    })
    names(sources) <- functions
    lapply(sources, compile_r, mode = mode)
}

# getDLLRegisteredRoutines also works for packages for which symbol lookup by
# name is disabled. A package can own several DLLs or none at all.
namespace_dlls <- function(package) {
    ns <- package_namespace(package)
    if (identical(ns, asNamespace("base"))) {
        list(getLoadedDLLs()[["base"]])
    } else {
        # A namespace with no useDynLib directive may lack the DLLs field.
        tryCatch(getNamespaceInfo(ns, "DLLs"), error = function(e) list())
    }
}

package_dlls <- function(package) {
    dlls <- namespace_dlls(package)
    column <- function(key, prototype = "") {
        vapply(dlls, function(lib) lib[[key]], prototype, USE.NAMES = FALSE)
    }
    count <- function(lib) sum(lengths(getDLLRegisteredRoutines(lib)))
    data.frame(dll = column("name"), path = column("path"),
               dynamic_lookup = column("dynamicLookup", FALSE),
               registered = vapply(dlls, count, 0L, USE.NAMES = FALSE),
               stringsAsFactors = FALSE)
}

routine_records <- function(package) {
    libs <- namespace_dlls(package)
    entries <- list()
    for (lib in libs) {
        methods <- getDLLRegisteredRoutines(lib)
        for (kind in names(methods)) {
            for (info in methods[[kind]]) {
                count <- info[["numParameters"]]
                if (is.null(count) || count < 0L) count <- NA_integer_
                entries[[length(entries) + 1L]] <- list(
                    dll = lib[["name"]], path = lib[["path"]],
                    interface = kind, name = info[["name"]],
                    arity = as.integer(count), symbol = info
                )
            }
        }
    }
    entries
}

package_routines <- function(package) {
    entries <- routine_records(package)
    column <- function(key, prototype = "") {
        vapply(entries, function(x) x[[key]], prototype, USE.NAMES = FALSE)
    }
    data.frame(dll = column("dll"), interface = column("interface"),
               name = column("name"), arity = column("arity", 0L),
               path = column("path"), stringsAsFactors = FALSE)
}

native_symbol <- function(package, name, interface = ".Call", dll = NULL) {
    check_string(name, "name")
    if (!is.null(dll)) check_string(dll, "dll")
    interfaces <- c(".Call", ".C", ".Fortran", ".External")
    check_string(interface, "interface")
    if (!interface %in% interfaces) {
        stop("'interface' must be one of ", paste(interfaces, collapse = ", "),
             ".", call. = FALSE)
    }
    entries <- routine_records(package)
    matches <- Filter(function(x) {
        identical(x$name, name) && identical(x$interface, interface) &&
            (is.null(dll) || identical(x$dll, dll))
    }, entries)
    if (!length(matches)) {
        stop("No registered ", interface, " routine ", sQuote(name),
             " found in ", sQuote(package), ". See package_routines().",
             call. = FALSE)
    }
    if (length(matches) > 1L) {
        stop("Multiple matching routines. Specify 'dll' from package_routines().",
             call. = FALSE)
    }
    matches[[1L]]$symbol
}
