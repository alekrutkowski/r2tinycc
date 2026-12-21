# The public low-level API returns a native symbol which owns its TCC state.
# Calling that symbol directly avoids an extra R closure around user code.
link_program <- function(program) {
    check <- function(status, step) {
        if (length(status) != 1L || is.na(status) || status != 0L) {
            stop("Rtinycc failed to ", step, ". Inspect c_source() and the ",
                 "compiler diagnostics.", call. = FALSE)
        }
    }
    paths <- c(R.home("lib"), R.home("bin"),
               file.path(R.home(), "bin", .Platform$r_arch))
    paths <- unique(normalizePath(paths[dir.exists(paths)], winslash = "/"))
    state <- Rtinycc::tcc_state(
        output = "memory",
        include_path = c(Rtinycc::tcc_include_paths(),
                         normalizePath(R.home("include"), winslash = "/")),
        lib_path = c(Rtinycc::tcc_lib_paths(), paths)
    )
    check(Rtinycc::tcc_set_options(state, "-Werror"), "enable compiler diagnostics")
    check(Rtinycc::tcc_add_library(state, "R"), "link the running R library")
    check(Rtinycc::tcc_compile_string(state, program$source), "compile C")
    check(Rtinycc::tcc_relocate(state), "relocate C")
    symbol <- Rtinycc::tcc_get_symbol(state, "r2c_run")
    if (!Rtinycc::tcc_symbol_is_valid(symbol)) {
        stop("The generated entry point could not be resolved.", call. = FALSE)
    }
    symbol
}

resolve_entry <- function(state) {
    if (!Rtinycc::tcc_symbol_is_valid(state$ptr)) {
        state$ptr <- link_program(state$program)
        # A serialized function can be restored on a different architecture.
        state$pool[[5L]] <- r_precision()
        state$pool[[6L]] <- r_math_zero()
    }
    state$ptr
}
