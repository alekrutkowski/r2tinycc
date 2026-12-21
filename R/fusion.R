# Join a straight-line calculation inside one function. A private vector such as
# "squared" becomes one scalar temporary per element. No assignment is lost
# from a script or from a function that exposes its frame or calls other code.
try_fusion <- function(x, strict) {
    if (head_name(x) != "{" || length(x) < 3L || !plain_args(x)) return(NULL)
    xs <- as.list(x)[-1L]
    last <- xs[[length(xs)]]
    returned <- head_name(last) == "return"
    if (returned) {
        if (length(last) != 2L || !plain_args(last)) return(NULL)
        last <- last[[2L]]
    }
    # The terminal read alone does not save an allocation after a single
    # assignment. Keep the simpler individual kernel in that case.
    statements <- xs[-length(xs)]
    if (length(statements) == 1L && variable(last)) return(NULL)
    if (!is.call(last) && !variable(last)) return(NULL)
    if (is.call(last) && !plain_args(last)) return(NULL)
    previous <- NULL
    steps <- vector("list", length(statements))
    for (i in seq_along(statements)) {
        stmt <- statements[[i]]
        if (!head_name(stmt) %in% c("<-", "=") || length(stmt) != 3L ||
            !variable(stmt[[2L]]) || !plain_args(stmt)) return(NULL)
        rhs <- stmt[[3L]]
        if (!is.call(rhs)) return(NULL)
        previous <- as.character(stmt[[2L]])
        steps[[i]] <- list(name = previous, expression = stmt, rhs = rhs)
    }
    if (!previous %in% all.vars(last)) return(NULL)
    # Independent stages can use the same inputs before their results
    # meet in a later expression. Check every use during lowering. Inputs
    # first referenced after a write could be promises depending on it.
    try_kernel(x, pipeline = list(steps = steps, final = last, returned = returned),
               strict = strict)
}

compile_pipeline <- function(k) {
    operator(k, "{")
    if (k$pipeline$returned) operator(k, "return")
    k$locals <- list()
    k$producer <- list()
    k$uses <- integer(length(k$pipeline$steps))
    for (i in seq_along(k$pipeline$steps)) {
        step <- k$pipeline$steps[[i]]
        operator(k, head_name(step$expression))
        line(k, r_comment(step$expression))
        k$locals[[step$name]] <- compile_value(k, step$rhs)
        k$producer[[step$name]] <- i
        if (i == 1L) inputs <- k$vars
        if (!length(inputs) || !identical(k$vars, inputs)) decline()
    }
    last <- k$pipeline$final
    line(k, r_comment(last))
    vector_expression(k, last)
    # Every definition must feed the terminal result, even if a later
    # statement reuses its name. No dead stage and no dropped warnings.
    if (any(k$uses == 0L) || !identical(k$vars, inputs) ||
        !k$kind %in% c("vector", "reduction") ||
        any(names(k$locals) %in% k$operators)) decline()
    k$kind <- "fusion"
}

# Inline a short expression at a single use. Repeated references read one
# named scalar. Recording uses by producer, instead of by name, distinguishes
# several definitions of the same R variable.
double_pipeline <- function(k, x) {
    stages <- list()
    read <- function(y) {
        if (!variable(y)) decline()
        name <- as.character(y)
        if (!is.null(stages[[name]])) return(stages[[name]])
        id <- match(name, k$vars)
        if (is.na(id)) decline()
        if (length(k$vars) == 1L) sprintf("p%d[j]", id) else {
            sprintf("p%d[j * stride%d]", id, id)
        }
    }
    inner <- character()
    steps <- k$pipeline$steps
    for (i in seq_along(steps)) {
        step <- steps[[i]]
        expression <- double_expr(step$rhs, read)
        if (k$uses[i] == 1L && nchar(expression) <= 95L &&
            !any(k$operators %in% c("^", names(unary_math)))) {
            stages[[step$name]] <- expression
        } else {
            name <- sprintf("stage_%d_%s", i, binding_names(step$name))
            inner <- c(inner, r_comment(step$expression),
                       sprintf("const double %s = %s;", name, expression))
            stages[[step$name]] <- name
        }
    }
    list(lines = inner, value = double_expr(x, read))
}
