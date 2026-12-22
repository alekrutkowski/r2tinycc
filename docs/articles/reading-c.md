# Reading the generated C

[r2tinycc](../../README.md) · [Tutorial source](../../vignettes/reading-c.Rmd)

Start with a question you can answer from a few lines of C. Where does
the multiplication happen, and what if one of the inputs is missing?
Every excerpt below comes from the source passed to TinyCC.

## Find the calculation

``` r
library(r2tinycc)

energy <- function(samples) {
    total <- 0
    for (i in seq_along(samples)) total <- total + samples[i] * samples[i]
    total
}

program <- transpile(energy)
explain(program)[c("kind", "detail")]
#>      kind                              detail
#> 1 binding                    local assignment
#> 2    loop kernel 1 with double specialization
#> 3    read                            R object
```

Read the kernel number in `detail`. The loop is the second row in the
plan but the first generated routine. Ask for kernel 1.

``` r
source_text <- c_source(program)
kernel <- c_source(program, kernel = 1)
lines <- strsplit(kernel, "\n", fixed = TRUE)[[1]]
cat(lines[1:3], sep = "\n")
#> /* Kernel 1. Run a loop with private scalar state and copy-on-write arrays. */
#> /* R | for (i in seq_along(samples)) total <- total + samples[i] * samples[i] */
#> static SEXP r2c_loop_1(SEXP rho, SEXP pool, const char **reason) {
```

| Argument | What it supplies |
|:--|:--|
| `rho` | The function's call environment, including `samples` and `total` |
| `pool` | R objects that the program needs, including symbols, constants and expressions |
| `reason` | A place to record why an input failed a check |

### Find the multiplication

Search for the array access, then read the lines around it.

``` r
i <- grep("data_samples[j]", lines, fixed = TRUE)[1]
cat(lines[(i - 2):(i + 1)], sep = "\n")
#>         for (R_xlen_t j = 0; j < n; ++j) {
#>             POLL(j);
#>             value_total = (value_total + (data_samples[j] * data_samples[j]));
#>         }
```

The C index `j` starts at zero. R's `i` starts at one. Once the code has
checked that `samples` contains plain doubles and `total` is a scalar
double, it can read the array directly. `POLL` checks periodically for
a user interrupt.

In the rest of the listing, `sym_` marks an R symbol and `obj_` its
value. A `view_` holds type, length, dimensions and access to the data.
`value_` holds a scalar and `type_` distinguishes integers, logicals and
doubles.

## Change the input, keep the same code

``` r
energy_c <- compile_r(program)
observe <- function(x) {
    invisible(execution_stats(energy_c, reset = TRUE))
    stopifnot(identical(energy_c(x), energy(x)))
    execution_stats(energy_c)[c("kernels", "specialized", "fallbacks")]
}

rbind(doubles = observe(c(1, 2, 3)),
      integers = observe(1:3),
      named = observe(c(a = 1, b = 2)),
      missing = observe(c(1, 2, NA_real_)))
#>          kernels specialized fallbacks
#> doubles        1           1         0
#> integers       1           0         0
#> named          0           0         1
#> missing        0           0         1
```

* **Doubles** take the direct path we just read.
* **Integers** use the `general` path. It checks indices and keeps a
  type tag so the result can have the R type the expression requires.
* **Names and missing values** make this particular loop fall back to R.
  Other kernels, such as a calculation on a single named vector, can
  keep labels in C.

### Why is it safe to restart the loop?

``` r
start <- match("commit:", lines)
cat(lines[start:length(lines)], sep = "\n")
#> commit:
#>     /* Publish writes only after the whole loop succeeds. */
#>     if (dirty_i) r2c_assign(rho, sym_i, dirty_i == 2 ? R2C_NIL : r2c_box(value_i, type_i));
#>     if (dirty_total) r2c_assign(rho, sym_total, r2c_box(value_total, type_total));
#>     UNPROTECT(protected_count);
#>     return result;
#>
#> slow:
#>     /* Discard private state. The caller chooses R evaluation or an error. */
#>     UNPROTECT(protected_count);
#>     return NULL;
#> }
```

`commit` makes the final values of `total` and `i` visible to later
R statements. Until then, changes stay private. A failed check sends
control to `slow`, which releases garbage-collector protections and
returns a C null pointer. The caller treats that pointer as a failure
signal. The R object `NULL` has a real address and is a valid result.

### Follow the caller

``` r
whole <- strsplit(source_text, "\n", fixed = TRUE)[[1]]
call <- grep("SEXP answer = r2c_loop_1", whole, fixed = TRUE)[1]
cat(whole[call:(call + 5)], sep = "\n")
#>             SEXP answer = r2c_loop_1(rho, pool, &reason);
#>             if (answer != NULL) {
#>                 ++r2c_hits;
#>                 (void)answer;
#>             } else {
#>                 ++r2c_misses;
```

On success the caller records a hit. On a miss, automatic mode lets R
evaluate the original loop, using byte code when the bindings and
operators allow it. Strict mode reports an error.

Where does R find the original expression? Look up the `SLOT` entries
in the object pool legend.

``` r
grep("symbol total", whole, fixed = TRUE, value = TRUE)
#> [1] " *    7    symbol total" " *   13    symbol total"
#> [3] " *   18    symbol total"
```

The table describes objects kept alive by the compiled function. A saved
C file needs the matching pool and the R runtime. Closures and library
addresses cannot be recovered from the printed legend.

## Keep the listing and the program

``` r
listing <- tempfile(fileext = ".c")
program_file <- tempfile(fileext = ".rds")
c_source(program, file = listing)
identical(paste(readLines(listing), collapse = "\n"), source_text)
#> [1] TRUE
saveRDS(program, program_file)

restored <- compile_r(readRDS(program_file))
restored(c(3, 4))
#> [1] 25
```

Keep the original R source and package versions too. Only load programs
you trust. A nested function has its own translation unit. When a plan
has a child, inspect it with `c_source(program$children[[1]])`.

## Try returning the index

What value does `i` have when the input is empty?

``` r
with_index <- compile_r(function(samples) {
    total <- 0
    for (i in seq_along(samples)) total <- total + samples[i] * samples[i]
    list(sum = total, index = i)
})
with_index(numeric())
#> $sum
#> [1] 0
#>
#> $index
#> NULL
with_index(c(1, 2))
#> $sum
#> [1] 5
#>
#> $index
#> [1] 2
```

An empty sequence leaves `i` bound to R's `NULL`. Otherwise it holds
the last index. The first kernel publishes those bindings. The next
one makes the named list.

## Optional walk through the TinyCC interface

Read the complete installed example in R.

``` r
path <- system.file("examples", "direct-tinycc.R", package = "r2tinycc")
cat(readLines(path), sep = "\n")
```

The example compiles a short script and calls its entry point twice.
Look at the three arguments to `.Call()`. The environment supplies `x`
and receives `adjusted`. The pool supplies the exact objects in the
listing. The command `0L` requests execution. Keep the compiler state
and symbol alive. For child functions or method dispatch, use
`compile_r()` to handle linking and restore the R call context.
