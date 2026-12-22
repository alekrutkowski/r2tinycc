# Advanced example. These are the steps that compile_r() normally handles.
library(r2tinycc)

# 1. Translate a script with no child functions or method dispatch.
program <- transpile(c("adjusted <- x * 2 + 1", "adjusted"), mode = "native")
code <- c_source(program)
work <- new.env(parent = baseenv())
work$x <- c(2, 4, 6)

# 2. Ask R and Rtinycc where to find the shared library and headers.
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

# 3. Compile the exact C listing in memory and find its entry point.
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

# 4. Supply the matching pool and command 0 to run the script.
answer <- .Call(entry, work, program$pool, 0L)
print(answer[[1L]])  # The value. Slot 2 records whether it is visible.
stopifnot(identical(answer[[1L]], c(5, 9, 13)), isTRUE(answer[[2L]]),
          identical(work$adjusted, answer[[1L]]))

# 5. Reuse the same compiler state and symbol with new data.
work$x <- c(-2, 0, 3.5)
again <- .Call(entry, work, program$pool, 0L)
print(again[[1L]])
stopifnot(identical(again[[1L]], c(-3, 1, 8)))
