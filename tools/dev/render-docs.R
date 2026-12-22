# Regenerate the C listing and GitHub-readable tutorials with an installed
# copy of the current package. Run from the repository root.
library(r2tinycc)
stopifnot(requireNamespace("knitr", quietly = TRUE))
root <- normalizePath(".", winslash = "/")
source_lines <- readLines("inst/examples/energy.R")
example <- parse(text = source_lines, keep.source = FALSE)[[2L]]
stopifnot(identical(example[[2L]], quote(energy)))
energy <- eval(example[[3L]])
c_source(energy, "docs/energy.c")
stopifnot(identical(compile_r(energy)(c(3, 4)), 25))

dir.create("docs/articles", recursive = TRUE, showWarnings = FALSE)
for (path in list.files("vignettes", pattern = "\\.Rmd$", full.names = TRUE)) {
    name <- tools::file_path_sans_ext(basename(path))
    target <- file.path("docs/articles", paste0(name, ".md"))
    contents <- readLines(path, encoding = "UTF-8")
    front <- grep("^---$", contents)
    heading <- sub('^title: "(.*)"$', "\\1", contents[grep("^title: ", contents)])
    body <- contents[-seq_len(front[2L])]
    knitr::opts_chunk$set(dev = "pdf", comment = "#>", collapse = TRUE,
                          error = FALSE, warning = TRUE)
    knitr::render_markdown()
    md <- knitr::knit(text = body, quiet = TRUE, envir = new.env(parent = globalenv()))
    intro <- c(paste0("# ", heading), "",
               paste0("[r2tinycc](../../README.md) · [Tutorial source](../../", path, ")"), "",
               switch(name,
                      performance = c("Timings and choices in this run reflect one machine.", ""),
                      packages = c("Library names and registered routines can vary by installation.", "")))
    text <- c(intro, strsplit(md, "\n", fixed = TRUE)[[1L]])
    text <- gsub("[[:blank:]]+$", "", text)
    text <- text[seq_len(max(which(nzchar(text))))]
    blank <- !nzchar(text)
    text <- text[!(blank & c(FALSE, blank[-length(blank)]))]
    writeLines(enc2utf8(text), target, useBytes = TRUE)
    cat("Rendered", name, "\n")
}
