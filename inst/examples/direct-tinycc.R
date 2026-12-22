# Advanced example. Normally compile_r() handles this whole procedure.
# Here we pass the exact generated C text to Rtinycc by hand. This small
# script has no child functions or dispatch continuations to link.
library(r2tinycc)
program <- transpile("adjusted <- x * 2 + 1; adjusted", mode = "native")
code <- c_source(program)
work <- new.env(parent = baseenv())
work$x <- c(2, 4, 6)

# R's shared library can live under lib or under an architecture-specific
# bin directory. Let R and Rtinycc tell us where to look on this machine.
paths <- c(R.home("lib"), R.home("bin"),
           file.path(R.home(), "bin", .Platform$r_arch))
paths <- unique(normalizePath(paths[dir.exists(paths)], winslash = "/"))
includes <- c(Rtinycc::tcc_include_paths(), R.home("include"))
if (startsWith(R.version$os, "darwin")) {
    # The binary compiler may have been built with another macOS SDK.
    sdk <- Sys.getenv("SDKROOT")
    if (!nzchar(sdk) || !file.exists(file.path(sdk, "usr", "include", "math.h"))) {
        sdk <- system2("xcrun", c("--sdk", "macosx", "--show-sdk-path"), stdout = TRUE)
    }
    includes <- c(includes, file.path(sdk, "usr", "include"))
}
cc <- Rtinycc::tcc_state(
    output = "memory",
    include_path = includes,
    lib_path = c(Rtinycc::tcc_lib_paths(), paths)
)
stopifnot(Rtinycc::tcc_add_library(cc, "R") == 0L)
stopifnot(Rtinycc::tcc_compile_string(cc, code) == 0L)
stopifnot(Rtinycc::tcc_relocate(cc) == 0L)
entry <- Rtinycc::tcc_get_symbol(cc, "r2c_run")
stopifnot(Rtinycc::tcc_symbol_is_valid(entry))

# The source and its matching pool belong together. Command 0 runs the
# program. The result holds the value in slot 1 and visibility in slot 2.
answer <- .Call(entry, work, program$pool, 0L)
stopifnot(identical(answer[[1L]], c(5, 9, 13)), isTRUE(answer[[2L]]),
          identical(work$adjusted, answer[[1L]]))

# No compilation on the second call. Keep the state and symbol alive.
work$x <- c(-2, 0, 3.5)
again <- .Call(entry, work, program$pool, 0L)
stopifnot(identical(again[[1L]], c(-3, 1, 8)))
