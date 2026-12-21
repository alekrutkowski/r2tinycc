# Check the repository's internal Markdown destinations, including README
# section links. This test is intentionally offline.
files <- c(list.files(pattern = "\\.md$"),
           list.files(c("docs", "benchmarks"), pattern = "\\.md$",
                      full.names = TRUE, recursive = TRUE))
links <- external <- 0L
for (file in files) {
    lines <- readLines(file, encoding = "UTF-8")
    fenced <- grepl("^```", lines)
    stopifnot(sum(fenced) %% 2L == 0L)
    lines <- lines[!fenced & cumsum(fenced) %% 2L == 0L]
    headers <- sub("^#+ +", "", grep("^#+ ", lines, value = TRUE))
    anchors <- gsub(" ", "-", tolower(gsub("[^[:alnum:] _-]", "", headers)))
    refs <- unlist(regmatches(lines, gregexpr("\\]\\([^)]+\\)|src=\"[^\"]+\"", lines)))
    for (ref in refs) {
        link <- sub("[)\"]$", "", sub('^(\\]\\(|src=")', "", ref))
        if (grepl("^(https?://|mailto:)", link)) {
            external <- external + 1L
            next
        }
        local <- file.path(dirname(file), sub("#.*$", "", link))
        valid <- if (startsWith(link, "#")) substring(link, 2L) %in% anchors else file.exists(local)
        if (!valid) stop("Unresolved destination in ", file, " -> ", link)
        links <- links + 1L
    }
}
cat(length(files), "Markdown files,", links, "local destinations verified,",
    external, "external links left offline.\n")
