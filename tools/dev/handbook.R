# Make one offline HTML document. Regenerate docs/articles before running.
# Usage: Rscript --vanilla tools/dev/handbook.R [output.html]
stopifnot(requireNamespace("rmarkdown", quietly = TRUE))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) <= 1L)
output <- if (length(args)) args[1L] else ".build/release/r2tinycc-handbook.html"
dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
root <- normalizePath(".", winslash = "/")
pages <- c(
    start = "README.md",
    filter = "docs/articles/getting-started.md",
    programs = "docs/articles/programs.md",
    memory = "docs/articles/memory.md",
    performance = "docs/articles/performance.md",
    packages = "docs/articles/packages.md",
    reading = "docs/articles/reading-c.md",
    examples = "inst/examples",
    benchmarks = "benchmarks/README.md",
    validation = "docs/validation.md",
    listing = "docs/energy.c"
)
titles <- c("Start here", "First steps with sensor readings", "Records and scripts",
            "Using less memory", "Choosing the faster function",
            "Installed packages", "Reading the generated C",
            "Five runnable examples", "Benchmarks", "Validation", "Complete C listing")
src <- normalizePath(pages, winslash = "/", mustWork = TRUE)
ids <- names(pages)
examples <- c(lists = "Read scores and update a report",
              climate = "Calibrate readings with a script",
              energy = "Check and time a running total",
              packages = "Use a library and an R callback",
              "direct-tinycc" = "Call TinyCC directly")
scripts <- normalizePath(file.path(pages["examples"], paste0(names(examples), ".R")),
                         winslash = "/", mustWork = TRUE)
anchors <- paste0("example-", names(examples))
# Links in the original articles use paths relative to their own files.
# Internal destinations become anchors. Source-only items stay as text.
relink <- function(lines, file) {
    fenced <- grepl("^```", lines)
    prose <- !fenced & cumsum(fenced) %% 2L == 0L
    selected <- lines[prose]
    pos <- gregexpr("(?<!!)\\[([^][\n]+)\\]\\(([^)\n]+)\\)", selected, perl = TRUE)
    convert <- function(token) {
        label <- sub("^\\[([^][]+)\\].*$", "\\1", token)
        path <- sub("^.*\\]\\(([^)]+)\\)$", "\\1", token)
        if (grepl("^(https?://|#|mailto:)", path)) return(token)
        path <- normalizePath(file.path(dirname(file), path), winslash = "/", mustWork = FALSE)
        j <- match(path, scripts)
        if (!is.na(j)) return(paste0("[", label, "](#", anchors[j], ")"))
        i <- match(path, src)
        if (is.na(i)) return(label)
        paste0("[", label, "](#", ids[i], ")")
    }
    tokens <- regmatches(selected, pos)
    regmatches(selected, pos) <- lapply(tokens, function(v) vapply(v, convert, "", USE.NAMES = FALSE))
    lines[prose] <- selected
    lines
}

page <- function(i) {
    heading <- paste0("# ", titles[i], " {#", ids[i], "}")
    if (ids[i] == "examples") {
        blocks <- lapply(seq_along(scripts), function(j) {
            subheading <- paste0("## ", examples[j], " {#", anchors[j], "}")
            c(subheading, "", "```r", readLines(scripts[j], encoding = "UTF-8"), "```", "")
        })
        return(c(heading, "", "After installation, run any block in a fresh R session.",
                 "Each example checks the result before continuing. The last one shows",
                 "the lower-level interface that the compiler uses.", "",
                 unlist(blocks), "[Back to the beginning](#start)", ""))
    }
    lines <- readLines(src[i], encoding = "UTF-8")
    if (ids[i] == "listing") {
        return(c(heading, "", "The complete translation of the energy example appears below.",
                 "It requires its matching object pool and R session to run.",
                 "See [Reading the generated C](#reading) for a guided tour.", "",
                 "```c", lines, "```", ""))
    }
    stopifnot(startsWith(lines[1L], "# "))
    lines <- lines[-1L]
    lines <- lines[!startsWith(lines, "[r2tinycc](../../README.md)")]
    lines <- relink(lines, src[i])
    c(heading, "", lines, "", "[Back to the beginning](#start)", "")
}
contents <- unlist(lapply(seq_along(src), page), use.names = FALSE)
input <- tempfile(fileext = ".md")
writeLines(enc2utf8(contents), input, useBytes = TRUE)
version <- read.dcf("DESCRIPTION")[1L, "Version"]
opt <- c("--standalone", "--toc", "--toc-depth=1", "--section-divs",
         "--template=tools/dev/handbook.html", paste0("--variable=release:", version),
         "--metadata=pagetitle:r2tinycc", "--wrap=none",
         if (rmarkdown::pandoc_available("2.19")) "--embed-resources" else "--self-contained")
rmarkdown::pandoc_convert(input, from = "markdown-smart-implicit_figures",
                          to = "html5", output = output, options = opt, wd = root)
unlink(input)
html <- readLines(output, encoding = "UTF-8")
stopifnot(all(vapply(ids, function(id) any(grepl(paste0('id="', id, '"'), html,
                                                fixed = TRUE)), logical(1))),
          any(grepl("data:image/", html, fixed = TRUE)),
          !any(grepl('<(img|script)[^>]+src="(https?:|docs/)', html)))
if (requireNamespace("xml2", quietly = TRUE)) {
    doc <- xml2::read_html(output)
    elements <- xml2::xml_find_all(doc, "//*[@id]")
    targets <- xml2::xml_attr(elements, "id")
    links <- xml2::xml_attr(xml2::xml_find_all(doc, "//a[@href]"), "href")
    fragments <- substring(links[startsWith(links, "#")], 2L)
    stopifnot(!anyDuplicated(targets), all(fragments %in% targets),
              all(grepl("^(#|https?://|mailto:)", links)),
              length(xml2::xml_find_all(doc, "//nav//a")) == length(ids))
}
cat("Wrote", output, "with", length(pages), "chapters.\n")
