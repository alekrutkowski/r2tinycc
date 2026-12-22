# Reading the generated C

[r2tinycc](../../README.md) · [Tutorial source](../../vignettes/reading-c.Rmd)

The output below is from a local run. Timings and library names can vary.

This tutorial traces one R loop from source to machine code. All excerpts
below come from the same C text that is passed to TinyCC. You can reproduce
them without a separate C compiler or a code formatter.

``` r
library(r2tinycc)
energy <- function(samples) {
    total <- 0
    for (i in seq_along(samples)) total <- total + samples[i] * samples[i]
    total
}
p <- transpile(energy)
explain(p)
#>      kind
#> 1 binding
#> 2    loop
#> 3    read
#>                                                               expression
#> 1                                                             total <- 0
#> 2 for (i in seq_along(samples)) total <- total + samples[i] * samples[i]
#> 3                                                                  total
#>                                detail
#> 1                    local assignment
#> 2 kernel 1 with double specialization
#> 3                            R object
```

## Obtain a listing

``` r
source_text <- c_source(p)
kernel <- c_source(p, kernel = 1)
stopifnot(grepl(kernel, source_text, fixed = TRUE))
lines <- strsplit(kernel, "\n", fixed = TRUE)[[1]]
cat(lines[1:12], sep = "\n")
#> /* Kernel 1. Run a loop with private scalar state and copy-on-write arrays. */
#> /* R | for (i in seq_along(samples)) total <- total + samples[i] * samples[i] */
#> static SEXP r2c_loop_1(SEXP rho, SEXP pool, const char **reason) {
#>     int protected_count = 0;
#>     SEXP result = R2C_NIL;
#>     unsigned long ticks = 0;
#>
#>     SEXP sym_i = SLOT(11);
#>     int dirty_i = 0;
#>     double value_i = 0.0;
#>     int type_i = R2C_BOOL;
```

The number in `kernel = 1` is the kernel number in the detail column of
the plan. It is independent of the row number. The kernel signature has
three arguments.

* `rho` is the function frame containing the R bindings.
* `pool` keeps symbols, constants and executable R objects alive.
* `reason` receives the explanation for a failed guard.

The `sym_` prefix identifies an R symbol. An `obj_` variable holds the R
value itself. A `view_` describes type, length, dimensions and read-only
storage. A `value_` variable holds a scalar in a C register or stack slot.
The `type_` tag distinguishes integers and logicals from doubles.

## Read the fast path first

The following helper finds a short excerpt using two landmarks. It also
serves as a check that each explanation still matches the generated program.

``` r
excerpt <- function(lines, begin, end) {
    i <- grep(begin, lines, fixed = TRUE)[1L]
    j <- grep(end, lines, fixed = TRUE)
    j <- j[j >= i][1L]
    stopifnot(!is.na(i), !is.na(j))
    cat(lines[i:j], sep = "\n")
}
excerpt(lines, "Full double traversal", "goto commit")
#>     /* Full double traversal with invariant guards outside the loop. */
#>     {
#>         if (!r2c_readable(rho, pool, sym_samples)) DEOPT("missing or active binding");
#>         obj_samples = KEEP(R_getVar(sym_samples, rho, 1));
#>         if (!r2c_view_of(&view_samples, obj_samples, R2C_PLAIN)) DEOPT("type or attributes");
#>         loaded_samples = 1;
#>         R_xlen_t n = view_samples.n;
#>         if (!n || n > INT_MAX) goto general;
#>         if (view_samples.d == NULL) goto general;
#>         const double *data_samples = view_samples.d;
#>         if (!r2c_readable(rho, pool, sym_total)) DEOPT("missing or active binding");
#>         obj_total = KEEP(R_getVar(sym_total, rho, 1));
#>         if (!r2c_view_of(&view_total, obj_total, R2C_PLAIN)) DEOPT("type or attributes");
#>         if (view_total.n != 1) DEOPT("expected a scalar");
#>         value_total = READ_AT(view_total, 0);
#>         type_total = view_total.type;
#>         if (!VALID_NUM(value_total, type_total)) DEOPT("non-finite operand");
#>         loaded_total = 1;
#>         if (type_total != R2C_REAL) goto general;
#>         for (R_xlen_t j = 0; j < n; ++j) {
#>             POLL(j);
#>             value_total = (value_total + (data_samples[j] * data_samples[j]));
#>         }
#>         value_i = (double)n;
#>         type_i = R2C_INT;
#>         dirty_i = 1;
#>         if (!FINITE_NUM(value_total)) DEOPT("non-finite state");
#>         type_total = R2C_REAL;
#>         dirty_total = 1;
#>         ++r2c_specialized;
#>         goto commit;
```

The prologue checks that the vector contains plain doubles and that the
running state is a scalar double. It obtains a read-only pointer. The C
index `j` starts at zero while R's `i` starts at one. Once the bounds
are established, the inner loop can use `data_samples[j]` directly.
`POLL` periodically checks whether the user has interrupted a long
calculation.

The result of the loop includes its final index. For a nonempty
`seq_along(samples)` this is the length of the vector. The generated
function records that value because later R statements might inspect `i`.

## Inspect the general path

``` r
excerpt(lines, "general:", "An empty sequence")
#> general:
#>     /* Handle other numeric types and lengths with checked, tagged arithmetic. */
#>     {
#>         if (!loaded_samples) {
#>             if (!r2c_readable(rho, pool, sym_samples)) DEOPT("missing or active binding");
#>             obj_samples = KEEP(R_getVar(sym_samples, rho, 1));
#>             if (!r2c_view_of(&view_samples, obj_samples,
#>                 R2C_PLAIN)) DEOPT("type or attributes");
#>             loaded_samples = 1;
#>         }
#>         R_xlen_t n2 = view_samples.n;
#>         if (n2 > INT_MAX) DEOPT("long sequence");
#>         /* An empty sequence leaves the R loop variable bound to NULL. */
```

Integer inputs take a second C path. The code checks types while doing
arithmetic and validates the index before looking up a value. A type tag
lets the generated code return an R integer where the R expression requires
one. The special empty-loop case records a binding to R's `NULL`.

An unsupported case can arise in the middle of a traversal, even after
thousands of successful updates. Look at the two exits.

``` r
excerpt(lines, "commit:", "return NULL;")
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
```

The `commit` section publishes modified bindings. A failed operation
jumps to `slow`, releases its garbage-collector protections and returns
a C null pointer. A C null pointer is a private failure signal. The R
object `NULL` has a real, non-null pointer and is a valid result.

## Follow control back to the caller

``` r
whole <- strsplit(source_text, "\n", fixed = TRUE)[[1L]]
excerpt(whole, "SEXP answer = r2c_loop_1", "/* R | total */")
#>             SEXP answer = r2c_loop_1(rho, pool, &reason);
#>             if (answer != NULL) {
#>                 ++r2c_hits;
#>                 (void)answer;
#>             } else {
#>                 ++r2c_misses;
#>                 if (r2c_base(rho, pool, SLOT(16)) && r2c_inactive(rho, pool, SLOT(15))) {
#>                     r2c_eval(rho, SLOT(14));
#>                 } else {
#>                     r2c_eval(rho, SLOT(17));
#>                 }
#>             }
#>         }
#>         /* R | total */
```

The caller increments a success or failure counter. In automatic mode
a failed guard lets R evaluate the original region. The caller can use
byte code for a numerical fallback when operators and bindings permit it.
The object pool legend gives each `SLOT` a human-readable description.

``` r
excerpt(whole, "R object pool, indexed", " */")
#> /* R object pool, indexed from zero. SLOT(i) retrieves entry i.
#>  *    0    base environment
#>  *    1    base namespace
#>  *    2    empty environment
#>  *    3    R NULL
#>  *    4    significant bits in the running R's accumulator
#>  *    5    signed zeros for this R version's vector and scalar math functions
#>  *    6    0
#>  *    7    symbol total
#>  *    8    bindings | <-
#>  *    9    expression | total <- 0
#>  *   10    bindings | for, seq_along, <-, +, *, [
#>  *   11    symbol i
#>  *   12    symbol samples
#>  *   13    symbol total
#>  *   14    R byte code for a numerical fallback
#>  *   15    bindings | i, samples, total
#>  *   16    bindings | for, seq_along, <-, +, *, [
#>  *   17    expression | for (i in seq_along(samples)) total <- total + samples[i]  ...
#>  *   18    symbol total
#>  *   19    bindings | {
#>  *   20    with visibility | {
#>  */
```

This table is a guide to the objects supplied at execution. It does not
serialize arbitrary R values, closures or DLL addresses into C string
literals. A saved C file depends on the R runtime and the matching pool.

## Confirm the paths with observations

``` r
g <- compile_r(p)
observe_path <- function(x) {
    invisible(execution_stats(g, reset = TRUE))
    stopifnot(identical(g(x), energy(x)))
    execution_stats(g)
}
rbind(doubles = observe_path(c(1, 2, 3)),
      integers = observe_path(1:3),
      named = observe_path(c(a = 1, b = 2)),
      missing = observe_path(c(1, 2, NA_real_)))
#>          calls kernels fallbacks evaluations specialized reused fused
#> doubles      1       1         0           0           1      0     0
#> integers     1       1         0           0           0      0     0
#> named        1       0         1           1           0      0     0
#> missing      1       0         1           1           0      0     0
#>          list_writes list_copies
#> doubles            0           0
#> integers           0           0
#> named              0           0
#> missing            0           0
```

The generated listing is stable across these four calls. The inputs decide
which blocks are executed.

## Save both the text and the program

``` r
listing <- tempfile(fileext = ".c")
program_file <- tempfile(fileext = ".rds")
c_source(p, file = listing)
saveRDS(p, program_file)
stopifnot(identical(paste(readLines(listing), collapse = "\n"), source_text))
restored <- compile_r(readRDS(program_file))
stopifnot(identical(restored(1:3), energy(1:3)))
unlink(c(listing, program_file))
```

For long-term reproducibility keep the original R source and package
versions too. Treat a saved program as executable code. A nested program
has a separate unit that you can inspect with `c_source(p$children[[1]])`
when the plan shows a child.

### Optional exercise with Rtinycc

The package includes an example of running the C directly through the
low-level Rtinycc API. It compiles a short script, links it with R and
calls the resulting address twice. You can read the entire example in R.

``` r
example_file <- system.file("examples", "direct-tinycc.R", package = "r2tinycc")
cat(readLines(example_file), sep = "\n")
#> # Advanced example. Normally compile_r() handles this whole procedure.
#> # Here we pass the exact generated C text to Rtinycc by hand. This small
#> # script has no child functions or dispatch continuations to link.
#> library(r2tinycc)
#> program <- transpile("adjusted <- x * 2 + 1; adjusted", mode = "native")
#> code <- c_source(program)
#> work <- new.env(parent = baseenv())
#> work$x <- c(2, 4, 6)
#>
#> # R's shared library can live under lib or under an architecture-specific
#> # bin directory. Let R and Rtinycc tell us where to look on this machine.
#> paths <- c(R.home("lib"), R.home("bin"),
#>            file.path(R.home(), "bin", .Platform$r_arch))
#> paths <- unique(normalizePath(paths[dir.exists(paths)], winslash = "/"))
#> includes <- c(Rtinycc::tcc_include_paths(), R.home("include"))
#> if (startsWith(R.version$os, "darwin")) {
#>     # The binary compiler may have been built with another macOS SDK.
#>     sdk <- Sys.getenv("SDKROOT")
#>     if (!nzchar(sdk) || !file.exists(file.path(sdk, "usr", "include", "math.h"))) {
#>         sdk <- system2("xcrun", c("--sdk", "macosx", "--show-sdk-path"), stdout = TRUE)
#>     }
#>     includes <- c(includes, file.path(sdk, "usr", "include"))
#> }
#> cc <- Rtinycc::tcc_state(
#>     output = "memory",
#>     include_path = includes,
#>     lib_path = c(Rtinycc::tcc_lib_paths(), paths)
#> )
#> stopifnot(Rtinycc::tcc_add_library(cc, "R") == 0L)
#> stopifnot(Rtinycc::tcc_compile_string(cc, code) == 0L)
#> stopifnot(Rtinycc::tcc_relocate(cc) == 0L)
#> entry <- Rtinycc::tcc_get_symbol(cc, "r2c_run")
#> stopifnot(Rtinycc::tcc_symbol_is_valid(entry))
#>
#> # The source and its matching pool belong together. Command 0 runs the
#> # program. The result holds the value in slot 1 and visibility in slot 2.
#> answer <- .Call(entry, work, program$pool, 0L)
#> stopifnot(identical(answer[[1L]], c(5, 9, 13)), isTRUE(answer[[2L]]),
#>           identical(work$adjusted, answer[[1L]]))
#>
#> # No compilation on the second call. Keep the state and symbol alive.
#> work$x <- c(-2, 0, 3.5)
#> again <- .Call(entry, work, program$pool, 0L)
#> stopifnot(identical(again[[1L]], c(-3, 1, 8)))
```

The entry point has three arguments. The environment supplies `x` and
receives the assignment to `adjusted`. The pool supplies the exact objects
referred to in the source. The integer `0L` selects ordinary execution.
Keep the symbol and compiler state alive during use. For programs with
child functions or method dispatch, use `compile_r()` to handle linking and
the R call context.

## Exercise

Change the source so that the loop returns both the final sum and its
index. What value does the index have for an empty input?

``` r
with_index <- compile_r(function(samples) {
    total <- 0
    for (i in seq_along(samples)) total <- total + samples[i] * samples[i]
    list(sum = total, index = i)
})
stopifnot(identical(with_index(numeric()), list(sum = 0, index = NULL)),
          identical(with_index(c(1, 2)), list(sum = 5, index = 2L)))
explain(with_index)
#>          kind
#> 1     binding
#> 2        loop
#> 3 list_create
#>                                                               expression
#> 1                                                             total <- 0
#> 2 for (i in seq_along(samples)) total <- total + samples[i] * samples[i]
#> 3                                           list(sum = total, index = i)
#>                                detail
#> 1                    local assignment
#> 2 kernel 1 with double specialization
#> 3                            kernel 2
```

The first kernel publishes the final bindings, including the loop index.
The second kernel creates an ordinary named R list from those bindings.
