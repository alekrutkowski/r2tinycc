check_string <- function(x, arg) {
    if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
        stop("'", arg, "' must be a non-empty string.", call. = FALSE)
    }
}

check_flag <- function(x, arg) {
    if (!is.logical(x) || length(x) != 1L || is.na(x)) {
        stop("'", arg, "' must be TRUE or FALSE.", call. = FALSE)
    }
}

r_precision <- function() {
    digits <- .Machine$longdouble.digits
    if (is.null(digits)) .Machine$double.digits else digits
}

# Probe a scalar opcode, distinct from R's vector math implementation.
scalar_sin <- compiler::cmpfun(function(x) sin(x))

r_math_zero <- function() {
    # R releases differ in whether the real math group preserves -0.
    x <- -1 / Inf
    # A vector requests the same math implementation in the byte-code
    # VM and the interpreter. The VM has a separate scalar fast path.
    c(sin(c(x, x))[[1L]], scalar_sin(x))
}

program_of <- function(x) {
    if (inherits(x, "r2c_program")) return(x)
    state <- attr(x, "r2c_state", exact = TRUE)
    if (is.environment(state)) {
        p <- state$program
        # A template can instantiate several closures with distinct captures.
        if (is.function(x) && !is.null(p$fun) &&
            !identical(environment(x), environment(p$fun))) {
            environment(p$fun) <- environment(x)
            if (typeof(p$input) == "closure") p$input <- p$fun
        }
        return(p)
    }
    transpile(x)
}

transpile <- function(x, mode = c("auto", "native", "runtime"), nested = NULL) {
    default_mode <- missing(mode)
    mode <- match.arg(mode)
    if (!is.null(nested)) check_flag(nested, "nested")
    if (inherits(x, "r2c_program") || is.environment(attr(x, "r2c_state", exact = TRUE))) {
        old <- program_of(x)
        if (default_mode) mode <- old$mode
        if (is.null(nested)) nested <- old$nested
        if (identical(mode, old$mode) && identical(nested, old$nested)) return(old)
        x <- old$input
    }
    input <- x
    fun <- NULL
    if (is.function(x)) {
        if (typeof(x) == "special") {
            stop("Pass a quoted call to a special form, for example quote(if (a) b).",
                 call. = FALSE)
        }
        if (is.primitive(x)) {
            fun <- function(...) NULL
            environment(fun) <- baseenv()
            body(fun) <- as.call(list(x, as.name("...")))
        } else {
            fun <- x
        }
        exprs <- list(body(fun))
    } else {
        if (is.character(x)) {
            if (anyNA(x)) stop("Source text cannot contain NA.", call. = FALSE)
            x <- parse(text = x, keep.source = FALSE)
        }
        if (is.expression(x)) {
            exprs <- as.list(x)
        } else if (is.call(x) || is.name(x) || is.atomic(x) || is.null(x)) {
            exprs <- list(x)
        } else {
            stop("Expected an R function, expression, call, symbol or source text.",
                 call. = FALSE)
        }
    }

    if (is.null(nested)) nested <- is.null(fun)
    built <- generate_program(exprs, mode, fun, nested)
    structure(c(list(input = input, fun = fun, mode = mode, nested = nested), built),
              class = "r2c_program")
}

transpile_file <- function(file, mode = c("auto", "native", "runtime"),
                           encoding = "UTF-8", nested = TRUE) {
    check_string(file, "file")
    check_string(encoding, "encoding")
    con <- base::file(file, open = "rt", encoding = encoding)
    on.exit(close(con))
    text <- readLines(con, warn = FALSE)
    if (length(text)) text[1L] <- sub("^\ufeff", "", text[1L])
    transpile(text, mode = match.arg(mode), nested = nested)
}

c_source <- function(x, file = NULL, kernel = NULL) {
    source <- program_of(x)$source
    if (!is.null(kernel)) {
        lines <- strsplit(source, "\n", fixed = TRUE)[[1L]]
        starts <- grep("^/\\* Kernel [0-9]+\\.", lines)
        if (!is.numeric(kernel) || length(kernel) != 1L || !is.finite(kernel) ||
            kernel != floor(kernel) || kernel < 1L || kernel > length(starts)) {
            stop("Unknown kernel. Use explain() to find kernel numbers.", call. = FALSE)
        }
        first <- starts[kernel]
        ends <- which(lines == "}")
        source <- paste(lines[seq.int(first, min(ends[ends > first]))], collapse = "\n")
    }
    if (is.null(file)) return(source)
    check_string(file, "file")
    writeLines(source, con = file, useBytes = TRUE)
    invisible(source)
}

explain <- function(x) {
    program_of(x)$plan
}

print.r2c_program <- function(x, ...) {
    cat("<r2tinycc ", if (is.null(x$fun)) "script" else "function",
        ", ", x$mode, ">\n", sep = "")
    print(x$plan, row.names = FALSE, right = FALSE)
    invisible(x)
}

# Keep the original argument list and lexical parent. The operands are objects
# embedded in the body, so user bindings called ".Call", "environment" or
# "state" cannot intercept them. Resolving the pointer finishes before the
# generated code starts to run.
compile_r <- function(x, mode = c("auto", "native", "runtime"), nested = NULL) {
    program <- if (missing(mode)) transpile(x, nested = nested) else {
        transpile(x, match.arg(mode), nested)
    }
    state <- new.env(parent = emptyenv())
    state$program <- program
    state$ptr <- link_program(program)
    state$pool <- program$pool
    state$pool[[5L]] <- r_precision()
    state$pool[[6L]] <- r_math_zero()
    # Link declared functions once. Generated C will bind their bodies to the
    # frame in which each function expression is actually encountered.
    for (i in seq_along(program$children)) {
        child <- compile_r(program$children[[i]])
        slot <- program$child_slots[i]
        state$pool[[slot]] <- list(formals(child), body(child),
                                   attr(child, "r2c_state", exact = TRUE))
    }
    f <- program$fun
    if (is.null(f)) {
        f <- function(envir = parent.frame()) NULL
        environment(f) <- baseenv()
        rho <- as.name("envir")
    } else {
        rho <- as.call(list(base::environment))
    }
    entry <- as.call(list(base::.Call, as.call(list(resolve_entry, state)),
                          rho, as.call(list(base::'[[', state, "pool")), 0L))
    attrs <- attributes(f)
    formal_object <- isS4(f)
    body(f) <- if (length(program$tails)) {
        as.call(c(list(base::'switch', entry), program$tails))
    } else {
        as.call(list(unpack_result, entry))
    }
    attributes(f) <- attrs
    if (formal_object) f <- asS4(f)
    attr(f, "srcref") <- NULL
    attr(f, "r2c_state") <- state
    f
}

unpack_result <- function(pair) {
    if (pair[[2L]]) pair[[1L]] else invisible(pair[[1L]])
}

run_r <- function(x, envir = parent.frame(), mode = c("auto", "native", "runtime"),
                  nested = NULL) {
    if (!is.environment(envir)) stop("'envir' must be an environment.", call. = FALSE)
    program <- if (missing(mode)) transpile(x, nested = nested) else {
        transpile(x, match.arg(mode), nested)
    }
    if (!is.null(program$fun)) {
        stop("Use compile_r() to create a callable function.", call. = FALSE)
    }
    runner <- if (is.function(x) && missing(mode) && is.null(nested)) x else compile_r(program)
    runner(envir)
}

execution_stats <- function(x, reset = FALSE) {
    check_flag(reset, "reset")
    state <- attr(x, "r2c_state", exact = TRUE)
    if (!is.environment(state)) {
        stop("Expected a function returned by compile_r().", call. = FALSE)
    }
    # Each linked program has its own entry address. Resolve it before
    # constructing the call, including after a session change.
    address <- resolve_entry(state)
    args <- list(address, emptyenv(), state$pool, if (reset) 2L else 1L)
    counts <- do.call(base::.Call, args)
    names(counts) <- c("calls", "kernels", "fallbacks", "evaluations",
                       "specialized", "reused", "fused", "list_writes", "list_copies")
    counts
}
