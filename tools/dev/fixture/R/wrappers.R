twice <- function(x) .Call(C_double_it, as.double(x))

add_one <- function(x) .C(C_increment, x = as.double(x), as.integer(length(x)))$x

triple <- function(x) .Fortran(C_triple_it, x = as.double(x), as.integer(length(x)))$x

external_identity <- function(x) .External(C_echo, x)

private_offset <- 0.5

running_twice <- function(x) {
    y <- .Call(C_double_it, as.double(x))
    out <- numeric(length(y))
    subtotal <- private_offset
    for (i in seq_along(y)) {
        subtotal <- subtotal + y[i]
        out[i] <- subtotal
    }
    out
}
