# Numerical regions are speculative. A rejected syntax tree becomes a normal
# R node. A run-time guard may reject an individual invocation of a region.
decline <- function() {
    stop(errorCondition("Unsupported numerical syntax.", class = "r2c_decline"))
}

new_kernel <- function(x, reuse_name = NULL, pipeline = NULL, strict = FALSE) {
    k <- new.env(parent = emptyenv())
    k$expression <- x
    k$loop <- head_name(x) %in% c("for", "while", "repeat")
    k$kind <- if (k$loop) "loop" else "vector"
    k$vars <- k$roles <- k$operators <- k$lines <- character()
    k$writes <- k$reads <- integer()
    k$known <- integer()
    k$indices <- integer()
    k$elements <- list()
    k$serial <- k$depth <- 0L
    k$target <- NULL
    k$specialized <- FALSE
    k$reuse_name <- reuse_name
    k$reuse <- FALSE
    k$pipeline <- pipeline
    k$strict <- strict
    k$cache <- list()
    k
}

try_kernel <- function(x, condition = FALSE, reuse_name = NULL, pipeline = NULL,
                       strict = FALSE) {
    if (is.call(x)) {
        if (!plain_args(x)) return(NULL)
    } else if (!condition) return(NULL)
    k <- new_kernel(x, reuse_name, pipeline, strict || condition)
    tryCatch({
        if (!is.null(pipeline)) {
            compile_pipeline(k)
        } else if (k$loop) {
            k$plain_fill <- plain_fill(x, reuse_name)
            loop_statement(k, x)
            if (isTRUE(k$plain_fill)) line(k, "if (reused_length) ++r2c_reused;")
            fast <- tryCatch(double_loop(k, x), r2c_decline = function(e) NULL)
            if (length(fast)) {
                k$lines <- c(fast, "{", indent(k$lines), "}")
            }
        } else {
            vector_expression(k, x)
        }
        if (length(k$vars) > 128L || length(k$lines) > 4000L) decline()
        k
    }, r2c_decline = function(e) NULL)
}

# All names emitted into C are generated from counters.
fresh <- function(k, prefix) {
    k$serial <- k$serial + 1L
    paste0(prefix, k$serial)
}

line <- function(k, fmt, ...) {
    text <- if (nargs() > 2L) sprintf(fmt, ...) else fmt
    k$lines <- c(k$lines, paste0(strrep("    ", k$depth), text))
}

operator <- function(k, op) {
    k$operators <- union(k$operators, op)
}

var_id <- function(k, x, role) {
    if (!variable(x)) decline()
    name <- as.character(x)
    i <- match(name, k$vars)
    if (is.na(i)) {
        k$vars <- c(k$vars, name)
        k$roles <- c(k$roles, role)
        i <- length(k$vars)
    } else if (role != k$roles[i]) {
        decline()
    }
    i
}

declare_var <- function(b, k, i) {
    ref <- slot_ref(b, as.name(k$vars[i]))
    c(sprintf("SEXP key%d = %s;", i, ref),
      if (i %in% k$reads) sprintf("SEXP obj%d = R2C_NIL;", i),
      if (i %in% k$reads && k$roles[i] != "object") sprintf("r2c_view a%d;", i),
      if (k$loop && i %in% k$reads) sprintf("int loaded%d = 0;", i),
      if (i %in% k$writes) sprintf("int dirty%d = 0;", i),
      if (k$roles[i] == "scalar") {
          c(sprintf("double s%d = 0.0;", i), sprintf("int t%d = R2C_BOOL;", i))
      },
      if (k$roles[i] != "scalar" && i %in% k$writes) {
          c(sprintf("double *write%d = NULL;", i), sprintf("int *cells%d = NULL;", i))
      })
}

load_var <- function(k, i) {
    if (k$loop) {
        if (i %in% k$known) return(invisible(NULL))
        k$known <- union(k$known, i)
        if (!isTRUE(k$initial)) {
            line(k, "if (!loaded%d) {", i)
            k$depth <- k$depth + 1L
        }
    }
    k$reads <- union(k$reads, i)
    line(k, 'if (!r2c_readable(rho, pool, key%d)) DEOPT("missing or active binding");', i)
    line(k, "obj%d = KEEP(R_getVar(key%d, rho, 1));", i, i)
    if (k$roles[i] == "object") return(invisible(NULL))
    shape <- if (k$roles[i] == "matrix") "R2C_MATRIX" else if (isTRUE(k$copy_shape)) {
        "R2C_SHAPED"
    } else "R2C_PLAIN"
    line(k, 'if (!r2c_view_of(&a%d, obj%d, %s)) DEOPT("type or attributes");',
         i, i, shape)
    if (k$roles[i] == "scalar") {
        line(k, 'if (a%d.n != 1) DEOPT("expected a scalar");', i)
        line(k, "s%d = READ_AT(a%d, 0);", i, i)
        line(k, "t%d = a%d.type;", i, i)
        line(k, 'if (!VALID_NUM(s%d, t%d)) DEOPT("non-finite operand");', i, i)
    }
    if (k$loop) {
        line(k, "loaded%d = 1;", i)
        if (!isTRUE(k$initial)) {
            k$depth <- k$depth - 1L
            line(k, "}")
        }
    }
}

# Mutable scalar bindings and modified array copies are private until the
# entire loop has completed. dirty == 2 is the empty-for-loop NULL binding.
commit_var <- function(k, i) {
    value <- if (i %in% k$indices) {
        sprintf("dirty%d == 2 ? R2C_NIL : r2c_box(s%d, t%d)", i, i, i)
    } else if (k$roles[i] == "scalar") {
        sprintf("r2c_box(s%d, t%d)", i, i)
    } else sprintf("obj%d", i)
    sprintf("if (dirty%d) r2c_assign(rho, key%d, %s);", i, i, value)
}

kernel_name <- function(k, id) sprintf("r2c_%s_%d", k$kind, id)

kernel_source <- function(b, k, id) {
    # A variable assigned before every read needs neither an input object
    # nor a flag recording whether that object has been fetched.
    locals <- setdiff(k$writes, k$reads)
    if (length(locals)) {
        marker <- sprintf("^(\\s*)loaded(%s) = ", paste(locals, collapse = "|"))
        drop <- grepl(paste0(marker, "1;$"), k$lines)
        k$lines <- sub(marker, "\\1", k$lines[!drop])
    }
    guard <- base_test(b, k$operators)
    declarations <- unlist(lapply(seq_along(k$vars), function(i) {
        c("", declare_var(b, k, i))
    }), use.names = FALSE)
    writable <- c(if (!is.null(k$target)) k$target,
                  if (length(k$locals)) vapply(names(k$locals), function(nm) {
                      slot_ref(b, as.name(nm))
                  }, ""),
                  if (length(k$writes)) paste0("key", k$writes))
    checks <- if (length(writable)) {
        sprintf('if (!r2c_writable(rho, %s)) DEOPT("read-only or active target");',
                writable)
    }
    commit <- if (k$loop) vapply(k$writes, function(i) commit_var(k, i), "")
    heading <- switch(k$kind,
        loop = "Run a loop with private scalar state and copy-on-write arrays.",
        vector = "Fuse arithmetic into one traversal, with scalar expansion.",
        fusion = "Keep intermediate vectors as local scalars within each iteration.",
        shape = "Read the size of an unclassed vector or array.",
        query = "Inspect the storage type or shape of an R object.",
        predicate = "Test missingness or finiteness before arithmetic conversion.",
        access = "Extract one element with a checked one-based subscript.",
        list_read = "Read an exact name or index at each step of a path.",
        list_create = "Build an R list that retains its children's storage types.",
        list_map = "Read a field or length from each list element in one pass.",
        list_update = "Copy the edited list path and share all untouched branches.",
        list_loop = "Apply multiple replacements to one private list path.",
        component = "Read complex components using R's native vector layout.",
        allocation = "Allocate and initialize a new R vector.",
        reduction = "Accumulate a scalar without allocating intermediate vectors."
    )
    body <- c(
          "int protected_count = 0;",
          "SEXP result = R2C_NIL;",
          if (k$reuse) "R_xlen_t reused_length = 0;",
          if (any(k$operators %in% signed_math)) {
              c("/* Adding -0 preserves either sign. Adding +0 normalizes -0.",
                " * R can use different math routines for vectors and scalar loop opcodes. */",
                sprintf("double math_zero = REAL_ELT(SLOT(5), (%s));", bytecode_test(b)))
          },
          if (k$loop) "unsigned long ticks = 0;",
          declarations, "",
          "/* Reject shadowed operators before forcing any arguments. */",
          sprintf('if (!%s) DEOPT("masked operator");', guard),
          checks, "", k$lines, "",
          if (k$specialized) "commit:",
          if (isTRUE(k$copy_shape)) {
              c("/* Arithmetic has preserved the length and indexing of this one input. */",
                "if (ANY_ATTRIB(obj1)) r2c_copy_shape(obj1, result);")
          },
          if (k$kind == "fusion") "++r2c_fused;",
          if (length(commit)) "/* Publish writes only after the whole loop succeeds. */",
          commit,
          "UNPROTECT(protected_count);", "return result;"
    )
    body <- name_kernel(body, k)
    body <- ifelse(body %in% c("commit:", "general:", ""), body, indent(body))
    c("", sprintf("/* Kernel %d. %s */", id, heading), r_comment(k$expression, 16L),
      sprintf("static SEXP %s(SEXP rho, SEXP pool, const char **reason%s) {",
              kernel_name(k, id), if (k$reuse) ", SEXP fresh" else ""), body, "",
      "slow:", "    /* Discard private state. The caller chooses R evaluation or an error. */",
      if (k$reuse) c("    /* Restore the constructor's zeros before R can retry the loop. */",
                     "    if (reused_length) r2c_restore(fresh, reused_length);"),
      "    UNPROTECT(protected_count);", "    return NULL;", "}")
}
