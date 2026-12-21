# R evaluates a default argument in the current call frame on its first use.
# A default can therefore observe a loop index or change a binding for the
# next operand. This matters when a kernel keeps either one in a C local.
default_writes <- function(expr) {
    if (!is.call(expr) || length(expr) < 2L) return(character())
    assigned <- character()
    if (head_name(expr) %in% c("<-", "=", "<<-", "for")) {
        lhs <- expr[[2L]]
        while (is.call(lhs) && length(lhs) > 1L) lhs <- lhs[[2L]]
        if (variable(lhs)) assigned <- as.character(lhs)
    }
    for (i in seq_along(expr)) {
        if (is.call(expr[[i]])) assigned <- union(assigned, default_writes(expr[[i]]))
    }
    assigned
}

sensitive_defaults <- function(fun, private) {
    args <- formals(fun)
    if (!length(args)) return(character())
    used <- all.names(body(fun), unique = TRUE)
    setters <- c("<-", "=", "<<-", "for")
    dynamic <- c("assign", "rm", "remove", "makeActiveBinding", "delayedAssign",
                 "eval", "evalq", "sys.frame", "parent.frame", "environment",
                 "lockBinding", "lockEnvironment", "on.exit")
    monitor <- vapply(seq_along(args), function(i) {
        # Inspect the language object without evaluating a default or a
        # missing argument. A later default may depend on an earlier one.
        refs <- all.names(args[[i]], unique = TRUE)
        if (!length(refs)) return(FALSE)
        if (any(refs %in% c(dynamic, private))) return(TRUE)
        if (!any(refs %in% setters)) return(FALSE)
        any(default_writes(args[[i]]) %in% used)
    }, TRUE)
    names(args)[monitor]
}

protect_defaults <- function(b, fun, code) {
    sensitive <- sensitive_defaults(fun, b$private)
    if (!length(sensitive)) return(code)
    # Use the actual primitive in the original call frame. This tests whether
    # a default was selected without forcing any argument, including an unused
    # default that would fail. Calls with explicit arguments stay eligible.
    probes <- lapply(sensitive, function(arg) as.call(list(base::missing, as.name(arg))))
    b$notes <- c(list(c(kind = "default", expression = paste(sensitive, collapse = ", "),
                        detail = "guard for a frame-dependent default")), b$notes)
    rejected <- if (b$mode == "native") {
        'Rf_error("A frame-dependent default needs R evaluation.");'
    } else if (length(b$tails)) dispatch_tail(b, body(fun)) else {
        runtime_code(b, body(fun), TRUE)
    }
    c("/* Defaults may inspect private loop state or change a cached binding. */",
      sprintf("if (r2c_uses_default(rho, %s)) {", slot_ref(b, probes)),
      "    ++r2c_misses;", indent(rejected), "}", "", code)
}
