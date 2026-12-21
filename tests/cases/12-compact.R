# R can store long arithmetic sequences in compact form. Length queries and
# isolated subscripts should work without requiring an ordinary data array.
sequences <- lapply(list(seq_len(1000), 1000:1, as.double(1:1000),
                         as.double(1000:1), as.numeric(0:100), as.integer(10:1)), list)
for (f in list(function(x) length(x), function(x) x[3L], function(x) x[[3L]],
               function(x) min(x), function(x) max(x), function(x) sum(x),
               function(x) x * 2 + 1, function(x) { y <- x * x; z <- y + 1; z },
               function(x) {
                   s <- 0
                   for (i in seq_along(x)) s <- s + x[i]
                   s
               }, function(x) {
                   s <- 0
                   for (v in x) s <- s + v
                   s
               }, function(x) {
                   out <- numeric(length(x))
                   for (i in seq_along(x)) out[i] <- x[i] + 1
                   out
               })) {
    compare(f, sequences)
}
# A sparse read near the end of a much larger sequence.
stopifnot(identical(compile_r(function(x, n) x[[n]])(1:1000000, 1000000), 1000000L))
