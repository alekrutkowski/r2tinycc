# R syntax -> statements + numerical regions -> a single C translation unit.
# R bindings travel in a side table. The first six
# entries have fixed offsets shared with inst/compiler/runtime.h.
new_builder <- function(mode, closure) {
    b <- new.env(parent = emptyenv())
    b$pool <- list(baseenv(), asNamespace("base"), emptyenv(), NULL,
                   r_precision(), r_math_zero())
    b$mode <- mode
    b$closure <- closure
    b$kernels <- list()
    b$notes <- list()
    b$private <- character()
    b
}

slot_ref <- function(b, value) {
    n <- length(b$pool)
    b$pool[n + 1L] <- list(value)
    sprintf("SLOT(%d)", n)
}

head_name <- function(x) {
    if (is.call(x) && length(x) && is.name(x[[1L]])) {
        as.character(x[[1L]])
    } else ""
}

variable <- function(x) {
    is.name(x) && nzchar(as.character(x)) &&
        !grepl("^(\\.\\.\\.|\\.\\.[0-9]+)$", as.character(x))
}

plain_args <- function(x) {
    if (!is.null(names(x)) && any(nzchar(names(x)))) return(FALSE)
    for (i in seq_along(x)[-1L]) {
        if (identical(x[[i]], quote(expr = ))) return(FALSE)
    }
    TRUE
}

indent <- function(lines) {
    if (length(lines)) paste0("    ", lines) else character()
}

preview <- function(x) {
    first <- deparse(x, width.cutoff = 70L, nlines = 1L, control = "keepInteger")
    if (!length(first)) return("")
    substr(first[1L], 1L, 80L)
}

note <- function(b, x, kind, detail) {
    b$notes[[length(b$notes) + 1L]] <- c(kind = kind, expression = preview(x),
                                         detail = detail)
}

base_test <- function(b, operators) {
    op <- slot_ref(b, lapply(unique(operators), as.name))
    sprintf("r2c_base(rho, pool, %s)", op)
}

# A source closure can become byte-compiled after translation, including
# through R's JIT. Ask R at execution time for expressions where its vector
# math routines and scalar VM opcodes can give different zero signs.
bytecode_test <- function(b) {
    if (!b$closure) return("0")
    if (is.null(b$original_slot)) b$original_slot <- slot_ref(b, b$original)
    sprintf("TYPEOF(R_ClosureBody(%s)) == BCODESXP", b$original_slot)
}

unsupported <- function(x) {
    stop("No native translation for ", sQuote(preview(x)),
         ". Use mode = \"auto\" to keep its R semantics.", call. = FALSE)
}

runtime_code <- function(b, x, last, guarded = FALSE) {
    if (b$mode == "native") {
        if (!guarded) unsupported(x)
        return('Rf_error("A native guard failed (masked operator or binding).");')
    }
    if (last) x <- as.call(list(base::withVisible, x))
    sprintf("%sr2c_eval(rho, %s);", if (last) "return " else "", slot_ref(b, x))
}

guard_block <- function(b, x, last, test, lines) {
    c(sprintf("if (%s) {", test), indent(lines), "} else {",
      indent(c("++r2c_misses;", runtime_code(b, x, last, TRUE))), "}")
}

finish_code <- function(value, last, visible = TRUE) {
    if (last) {
        sprintf("return r2c_result(%s, %d);", value, as.integer(visible))
    } else {
        sprintf("(void)%s;", value)
    }
}

# Preserve the behavior of R's arithmetic opcodes on a miss. In particular
# the VM can differ from the interpreter in NA/NaN propagation and the sign
# of a scalar zero. Active bindings and shadowed operators stay in source
# form so a speculative binding cache cannot affect their evaluation.
arithmetic_retry <- function(b, expr, last, operators, vars) {
    original <- if (last) as.call(list(base::withVisible, expr)) else expr
    bc <- tryCatch(
        compiler::compile(original, env = new.env(parent = baseenv()),
                          options = list(suppressAll = TRUE)),
        error = function(e) original
    )
    fallback <- sprintf("%sr2c_eval(rho, %s);", if (last) "return " else "",
                        slot_ref(b, bc))
    keys <- slot_ref(b, lapply(vars, as.name))
    tests <- c(if (any(operators %in% signed_math)) bytecode_test(b),
               base_test(b, operators), sprintf("r2c_inactive(rho, pool, %s)", keys))
    c(sprintf("if (%s) {", paste(tests, collapse = " && ")),
      indent(fallback), "} else {", indent(runtime_code(b, expr, last)), "}")
}

# Some numerical expressions contain literals, such as Inf, for which a
# finite C kernel is inappropriate. Use the same scalar math rules as on
# a run-time miss without compiling arbitrary R calls or quoted syntax.
plain_math <- function(x) {
    if (!is.call(x)) return(variable(x) || is.atomic(x))
    if (!plain_args(x) || !head_name(x) %in%
        c(names(unary_math), "atan2", "+", "-", "*", "/", "^", "%%", "%/%",
          "(", "[", "[[", "==", "!=", "<", ">", "<=", ">=", "!", "&", "|")) {
        return(FALSE)
    }
    all(vapply(as.list(x)[-1L], plain_math, TRUE))
}

# Generate a small C function for each independently guarded region. A failed
# region has not committed any writes. Only its own R expression may run.
emit_kernel <- function(b, k, expr, last, lhs = NULL, assign_op = NULL,
                        reserve = FALSE) {
    k$expression <- expr
    id <- length(b$kernels) + 1L
    if (!is.null(lhs)) {
        k$operators <- c(k$operators, assign_op)
        k$target <- slot_ref(b, lhs)
    }
    b$kernels[[id]] <- kernel_source(b, k, id)
    if (k$loop) b$private <- union(b$private, k$vars[k$writes])
    if (k$kind == "fusion") b$private <- union(b$private, names(k$locals))
    if (k$kind == "list_loop") b$private <- union(b$private, k$vars[1:2])
    if (k$kind %in% c("list_update", "list_loop") || isTRUE(k$list_value)) b$lists <- TRUE
    detail <- paste("kernel", id)
    if (k$kind == "fusion") {
        detail <- paste(detail, "fusing", length(k$pipeline$steps), "assignment(s)")
    }
    if (k$kind == "list_update") {
        detail <- paste(detail, "with", k$edits, if (k$edits == 1L) "edit" else "edits",
                        if (isTRUE(k$track)) "and at most" else "and", k$copies,
                        if (k$copies == 1L) "shallow copy" else "shallow copies")
    }
    if (k$kind == "list_loop") detail <- paste(detail, "with one private list path")
    if (k$specialized) detail <- paste(detail, "with double specialization")
    if (k$reuse) detail <- paste(detail, "and guarded buffer reuse")
    shown <- switch(k$kind, fusion = k$pipeline$final, list_update = k$changes[[1L]], expr)
    note(b, shown, k$kind, detail)
    value <- if (is.null(lhs)) "answer" else {
        sprintf("r2c_assign(rho, %s, answer)", k$target)
    }
    visible <- is.null(lhs) && !k$loop && !k$kind %in% c("list_update", "list_loop")
    # A double-bracket write can update a numeric vector or a list. A
    # successful alternate path counts as one completed kernel, with no
    # fallback to R. Both paths use the same return convention for a loop.
    retry <- if (!is.null(k$alternate)) {
        b$lists <- TRUE
        b$kernels[[id + 1L]] <- kernel_source(b, k$alternate, id + 1L)
        note(b, expr, "list_loop", paste("kernel", id + 1L, "for list destinations"))
        c("    /* The same syntax can also write list elements. */",
          sprintf("    if (!answer) answer = %s(rho, pool, &reason);",
                  kernel_name(k$alternate, id + 1L)))
    }
    failure <- if (b$mode == "native") {
        sprintf('Rf_error("Native kernel %d declined input (%%s).", reason);', id)
    } else if (k$kind == "list_loop" || isTRUE(k$list_value)) {
        runtime_code(b, expr, last)
    } else if (k$kind == "list_update") {
        vapply(seq_along(k$changes), function(i) {
            runtime_code(b, k$changes[[i]], last && i == length(k$changes))
        }, "")
    } else {
        arithmetic_retry(b, expr, last, k$operators, k$vars)
    }
    c("{", '    const char *reason = "guard";',
      sprintf("    SEXP answer = %s(rho, pool, &reason%s);", kernel_name(k, id),
              if (k$reuse) ", fresh" else ""),
      retry,
      if (k$reuse) "    UNPROTECT(1); /* The preceding allocation's extra root. */",
      "    if (answer != NULL) {", "        ++r2c_hits;",
      indent(indent(finish_code(value, last, visible))),
      if (reserve) "        fresh = answer;",
      "    } else {", "        ++r2c_misses;", indent(indent(failure)),
      "    }", "}")
}

# A reuse opportunity is local to two adjacent statements. Only a successful
# generated allocator can supply the fresh object. An R fallback supplies
# no provenance, even if it happens to return a double vector of the same size.
allocation_pair <- function(b, first, second, last) {
    if (!head_name(first) %in% c("<-", "=") || length(first) != 3L ||
        !variable(first[[2L]]) || !plain_args(first) ||
        !head_name(first[[3L]]) %in% c("numeric", "double", "integer", "logical", "vector") ||
        head_name(second) != "for") return(NULL)
    lhs <- first[[2L]]
    allocation <- try_kernel(first[[3L]])
    if (is.null(allocation) || !isTRUE(allocation$zero_numeric)) return(NULL)
    loop <- try_kernel(second, reuse_name = as.character(lhs))
    if (is.null(loop) || !loop$reuse) return(NULL)
    init <- emit_kernel(b, allocation, first, FALSE, lhs, head_name(first), reserve = TRUE)
    update <- emit_kernel(b, loop, second, last)
    c("{", "    /* Pass only this block's freshly allocated buffer to the loop. */",
      "    SEXP fresh = R2C_NIL;", indent(r_comment(first)), indent(init),
      "    PROTECT(fresh);", indent(r_comment(second)), indent(update), "}")
}

emit_sequence <- function(b, xs, last) {
    if (!length(xs)) return(finish_code("R2C_NIL", last))
    n <- length(xs)
    lines <- vector("list", n)
    i <- 1L
    while (i <= n) {
        if (b$mode != "runtime") {
            edits <- list_changes(xs, i)
            if (length(edits)) {
                end <- i + length(edits) - 1L
                lines[[i]] <- emit_changes(b, edits, last && end == n)
                i <- end + 1L
                next
            }
        }
        pair <- if (i < n && b$mode != "runtime") {
            allocation_pair(b, xs[[i]], xs[[i + 1L]], last && i + 1L == n)
        }
        if (length(pair)) {
            lines[[i]] <- pair
            i <- i + 2L
        } else {
            lines[[i]] <- emit_statement(b, xs[[i]], last && i == n)
            i <- i + 1L
        }
    }
    unlist(lines, use.names = FALSE)
}

emit_if <- function(b, x, last) {
    test <- x[[2L]]
    # Delegate coercion for dynamic tests to the original R primitive. For
    # pure numerical tests we can branch on a single finite result in C.
    condition <- as.call(list(base::'if', test, TRUE, FALSE))
    k <- predicate_kernel(b, test)
    if (is.null(k)) k <- try_kernel(test, condition = TRUE)
    if (is.null(k) || k$loop || k$kind %in% c("allocation", "access", "component") ||
        head_name(test) == "typeof") {
        if (b$mode == "native") unsupported(test)
        note(b, x, "branch", "C branch with R condition")
        prepare <- sprintf("int truth = Rf_asLogical(r2c_eval(rho, %s));",
                           slot_ref(b, condition))
    } else {
        id <- length(b$kernels) + 1L
        b$kernels[[id]] <- kernel_source(b, k, id)
        note(b, x, "branch", paste("condition kernel", id))
        fail <- if (b$mode == "native") {
            'Rf_error("Expected a finite scalar condition (%s).", reason);'
        } else {
            sprintf("truth = Rf_asLogical(r2c_eval(rho, %s));", slot_ref(b, condition))
        }
        prepare <- c('const char *reason = "length";',
                     sprintf("SEXP test = %s(rho, pool, &reason);", kernel_name(k, id)),
                     "int truth;",
                     "if (test && XLENGTH(test) == 1) {",
                     "    ++r2c_hits;", "    truth = Rf_asLogical(test);",
                     "} else {", "    ++r2c_misses;", indent(fail), "}")
    }
    yes <- emit_statement(b, x[[3L]], last)
    no <- if (length(x) == 4L) emit_statement(b, x[[4L]], last) else {
        finish_code("R2C_NIL", last, FALSE)
    }
    branch <- c(prepare, "if (truth) {", indent(yes), "} else {", indent(no), "}")
    guard_block(b, x, last, base_test(b, "if"), branch)
}

emit_statement <- function(b, x, last) {
    prefix <- if (head_name(x) != "{" || b$mode == "runtime") r_comment(x)
    c(prefix, lower_statement(b, x, last))
}

# A function literal at a statement boundary is unambiguous. Never walk into
# a call's arguments, which may be quoted, delayed or captured as syntax.
emit_closure <- function(b, x, rhs, lhs, last) {
    template <- as.function(c(as.list(rhs[[2L]]), list(rhs[[3L]])), envir = baseenv())
    child <- transpile(template, mode = b$mode, nested = TRUE)
    id <- length(b$children) + 1L
    b$children[[id]] <- child
    note(b, x, "closure", paste("child program", id))
    slot <- slot_ref(b, paste("linked template for child", id))
    b$child_slots[id] <- length(b$pool)
    value <- sprintf("r2c_closure(rho, %s)", slot)
    ops <- "function"
    if (!is.null(lhs)) {
        ops <- c(head_name(x), ops)
        target <- slot_ref(b, lhs)
        value <- sprintf("r2c_assign(rho, %s, %s)", target, value)
    }
    test <- base_test(b, ops)
    if (!is.null(lhs)) test <- sprintf("%s && r2c_writable(rho, %s)", test, target)
    guard_block(b, x, last, test, finish_code(value, last, is.null(lhs)))
}

lower_statement <- function(b, x, last) {
    op <- head_name(x)
    if (b$mode == "runtime") {
        note(b, x, "runtime", "whole expression")
        return(runtime_code(b, x, last))
    }

    if (op == "{") {
        children <- emit_sequence(b, as.list(x)[-1L], last)
        return(guard_block(b, x, last, base_test(b, "{"), children))
    }
    if (op == "if" && length(x) %in% 3:4 && plain_args(x)) {
        return(emit_if(b, x, last))
    }
    if (op == "return" && b$closure && length(x) <= 2L && plain_args(x)) {
        arg <- if (length(x) == 2L) x[[2L]] else NULL
        return(guard_block(b, x, last, base_test(b, op), emit_statement(b, arg, TRUE)))
    }

    # A branch may contain a single replacement without surrounding braces.
    edit <- list_change(x)
    if (!is.null(edit)) return(emit_changes(b, list(edit), last))

    assign <- op %in% c("<-", "=") && length(x) == 3L && variable(x[[2L]]) &&
        plain_args(x)
    rhs <- if (assign) x[[3L]] else x
    lhs <- if (assign) x[[2L]] else NULL
    if (b$nested && head_name(rhs) == "function" && length(rhs) %in% 3:4 &&
        is.pairlist(rhs[[2L]])) {
        return(emit_closure(b, x, rhs, lhs, last))
    }
    k <- if (head_name(rhs) %in% c("list", "$", "[[")) list_value_kernel(b, rhs)
    if (head_name(rhs) %in% c("lapply", "vapply")) k <- list_map_kernel(b, rhs)
    if (is.null(k)) k <- predicate_kernel(b, rhs)
    if (is.null(k)) k <- try_kernel(rhs, strict = b$mode == "native")
    if (op == "for") {
        info <- list_loop_spec(x)
        if (!is.null(info)) {
            alt <- list_loop_kernel(b, info)
            if (is.null(k)) k <- alt else k$alternate <- alt
        }
    }
    if (!is.null(k) && (!assign || !k$loop)) {
        return(emit_kernel(b, k, x, last, lhs, if (assign) op))
    }

    # Literals and ordinary reads need no numerical kernel. Preserve binding
    # semantics for missing arguments and non-syntactic names.
    if (variable(rhs) || is.atomic(rhs) || is.null(rhs)) {
        ref <- slot_ref(b, rhs)
        value <- if (is.name(rhs)) sprintf("R_getVar(%s, rho, 1)", ref) else ref
        if (assign) {
            target <- slot_ref(b, lhs)
            note(b, x, "binding", "local assignment")
            test <- sprintf("%s && r2c_writable(rho, %s)", base_test(b, op), target)
            value <- sprintf("r2c_assign(rho, %s, %s)", target, value)
            return(guard_block(b, x, last, test, finish_code(value, last, FALSE)))
        }
        note(b, x, if (is.name(rhs)) "read" else "constant", "R object")
        return(finish_code(value, last))
    }
    kind <- if (head_name(rhs) %in% c(".Call", ".C", ".External", ".External2",
                                      ".Fortran")) "foreign" else "runtime"
    note(b, x, kind, if (kind == "foreign") "R native interface" else "R evaluation")
    if (b$closure && b$mode == "auto" && head_name(rhs) %in% signed_math &&
        plain_math(rhs)) {
        vars <- all.vars(x)
        ops <- union(head_name(rhs), setdiff(all.names(x), vars))
        return(arithmetic_retry(b, x, last, ops, vars))
    }
    runtime_code(b, x, last)
}

compiler_header <- function(name) {
    file <- system.file("compiler", name, package = "r2tinycc", mustWork = TRUE)
    readLines(file, warn = FALSE)
}

# Method dispatch looks for the generic's own function context. A .Call
# context between the generic and UseMethod/standardGeneric breaks dispatch.
# End the C prefix with a continuation index. The primitive switch in the
# original closure evaluates the selected tail without introducing a frame.
# This also lets explicit stack queries in nested callbacks count the
# original frames instead of a suspended .Call and visibility wrapper.
dispatch_forms <- c("UseMethod", "NextMethod", "standardGeneric",
                    "callNextMethod", "callGeneric", "sys.call", "sys.calls",
                    "sys.frame", "sys.frames", "sys.function", "sys.nframe",
                    "sys.parent", "sys.parents", "parent.frame", "eval.parent")

needs_context <- function(x) any(all.names(x) %in% dispatch_forms)

dispatch_tail <- function(b, x) {
    b$tails[length(b$tails) + 1L] <- list(x)
    c("++r2c_evals;", sprintf("return Rf_ScalarInteger(%d);", length(b$tails)))
}

emit_dispatch <- function(b, x) {
    if (b$mode == "native") unsupported(x)
    op <- head_name(x)
    if (b$mode == "auto" && op == "{" && length(x) > 2L) {
        xs <- as.list(x)[-1L]
        prefix <- xs[-length(xs)]
        if (!any(vapply(prefix, function(y) {
            needs_context(y) || "return" %in% all.names(y)
        }, logical(1)))) {
            return(c(sprintf("if (!%s) {", base_test(b, "{")),
                     indent(dispatch_tail(b, x)), "}",
                     emit_sequence(b, prefix, FALSE),
                     emit_dispatch(b, xs[[length(xs)]])))
        }
    }
    if (b$mode == "auto" && op == "if" && length(x) == 4L &&
        !needs_context(x[[2L]]) && plain_args(x)) {
        condition <- as.call(list(base::'if', x[[2L]], TRUE, FALSE))
        note(b, x, "branch", "dispatch selection")
        return(c(sprintf("if (!%s) {", base_test(b, "if")),
                 indent(dispatch_tail(b, x)), "}",
                 sprintf("if (Rf_asLogical(r2c_eval(rho, %s))) {", slot_ref(b, condition)),
                 indent(emit_dispatch(b, x[[3L]])), "} else {",
                 indent(emit_dispatch(b, x[[4L]])), "}"))
    }
    note(b, x, "dispatch", "original R call context")
    dispatch_tail(b, x)
}

generate_program <- function(exprs, mode, fun, nested) {
    closure <- !is.null(fun)
    b <- new_builder(mode, closure)
    b$original <- fun
    b$nested <- nested
    b$children <- list()
    b$child_slots <- integer()
    b$tails <- list()
    fusion <- if (closure && mode != "runtime") try_fusion(exprs[[1L]], mode == "native")
    code <- if (closure && needs_context(exprs[[1L]])) {
        emit_dispatch(b, exprs[[1L]])
    } else if (!is.null(fusion)) {
        emit_kernel(b, fusion, exprs[[1L]], TRUE)
    } else {
        emit_sequence(b, exprs, TRUE)
    }
    if (closure && mode != "runtime" && length(b$kernels)) {
        code <- protect_defaults(b, fun, code)
    }
    entry <- c(
        "/* Entry point. rho is the original function frame or script environment.",
        " * Command 0 runs the program. Commands 1 and 2 read or read-and-reset",
        " * the counters without touching user expressions.",
        if (length(b$tails)) " * Return the index of the R tail to run in the calling closure." else
            " * Return a pair containing the value and its visibility flag.",
        " */",
        "SEXP r2c_run(SEXP rho, SEXP pool, SEXP command) {",
        "    int cmd = Rf_asInteger(command);",
        "    if (cmd) return r2c_stats(cmd == 2);",
        '    if (TYPEOF(rho) != ENVSXP) Rf_error("Expected an environment.");',
        sprintf("    if (TYPEOF(pool) != VECSXP || XLENGTH(pool) != %d)", length(b$pool)),
        '        Rf_error("Invalid constant pool.");',
        "    ++r2c_calls;", "",
        "    /* Program statements, in R evaluation order. */",
        indent(code),
        "    /* All normal paths above have returned a result. */",
        '    Rf_error("Missing r2tinycc program result.");',
        "    return R2C_NIL;", "}"
    )
    lines <- c(
        sprintf("/* r2tinycc | %s | mode = %s */", if (closure) "function" else "script", mode),
        "/* Start at r2c_run. Comments marked R | show the source expressions.",
        " * The pool legend and runtime helpers follow the program.",
        if (length(b$children)) " * Nested functions each have their own translation unit.",
        " */", "", c_layout(b, entry)
    )
    plan <- if (length(b$notes)) {
        as.data.frame(do.call(rbind, b$notes), stringsAsFactors = FALSE)
    } else {
        data.frame(kind = character(), expression = character(), detail = character())
    }
    list(source = paste(format_c(lines), collapse = "\n"), pool = b$pool, plan = plan,
         tails = b$tails, children = b$children, child_slots = b$child_slots)
}
