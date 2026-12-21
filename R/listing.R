# C presentation is part of the compilation pipeline. The same text is used
# by c_source() and Rtinycc. Do not rely on an external pretty-printer.
#
# Deparsed R code is untrusted comment text. Neutralize comment delimiters,
# preprocessing directives, trigraphs and physical line breaks. Escape non-ASCII
# characters so the generated translation unit is independent of the C locale.
comment_text <- function(text) {
    text <- enc2utf8(text)
    text <- gsub("[\r\n\t]", " ", text)
    text <- gsub("/*", "/ *", text, fixed = TRUE)
    text <- gsub("*/", "* /", text, fixed = TRUE)
    text <- gsub("#", "<hash>", text, fixed = TRUE)
    text <- gsub("?", "<question>", text, fixed = TRUE)
    unusual <- grepl("[^ -~]", text)
    text[unusual] <- vapply(text[unusual], function(s) {
        codes <- utf8ToInt(s)
        if (anyNA(codes)) return("<invalid encoding>")
        chars <- intToUtf8(codes, multiple = TRUE)
        keep <- codes >= 32L & codes <= 126L
        chars[!keep] <- sprintf("<U+%04X>", codes[!keep])
        paste0(chars, collapse = "")
    }, "", USE.NAMES = FALSE)
    text
}

r_comment <- function(x, limit = 1L) {
    code <- deparse(x, width.cutoff = 66L, nlines = limit + 1L, control = "keepInteger")
    if (length(code) > limit) {
        code <- code[seq_len(limit)]
        code[limit] <- paste0(code[limit], " ...")
    }
    code <- comment_text(code)
    code[nchar(code) > 85L] <- paste0(substr(code[nchar(code) > 85L], 1L, 81L), " ...")
    paste0("/* R | ", code, " */")
}

# A short legend maps opaque pool indices to R objects. No serialization or
# lookup of native addresses is needed to read the C file.
pool_description <- function(x) {
    if (is.name(x)) return(paste("symbol", as.character(x)))
    if (is.function(x)) return("original function (R byte-code state)")
    if (typeof(x) == "bytecode") return("R byte code for a numerical fallback")
    if (is.call(x)) {
        if (identical(x[[1L]], base::withVisible)) {
            return(paste("with visibility |", preview(x[[2L]])))
        }
        if (identical(x[[1L]], base::'if')) {
            return(paste("condition |", preview(x[[2L]])))
        }
        return(paste("expression |", preview(x)))
    }
    if (is.list(x) && all(vapply(x, is.name, logical(1)))) {
        return(paste("bindings |", paste(vapply(x, as.character, ""), collapse = ", ")))
    }
    if (is.atomic(x) && length(x) <= 1L) return(preview(x))
    paste("object of type", typeof(x))
}

pool_legend <- function(b) {
    desc <- c("base environment", "base namespace", "empty environment", "R NULL",
              "significant bits in the running R's accumulator",
              "signed zeros for this R version's vector and scalar math functions",
              vapply(b$pool[-(1:6)], pool_description, ""))
    desc <- comment_text(desc)
    long <- nchar(desc) > 75L
    desc[long] <- paste0(substr(desc[long], 1L, 71L), " ...")
    c("/* R object pool, indexed from zero. SLOT(i) retrieves entry i.",
      sprintf(" * %4d    %s", seq_along(desc) - 1L, desc), " */")
}

# Map generated tokens, never user text. The prefix makes even names such as
# "int" or "NULL" safe. Resolve collisions after shortening and sanitizing.
binding_names <- function(vars) {
    names <- gsub("[^A-Za-z0-9_]+", "_", vars, perl = TRUE)
    names <- gsub("^_+|_+$", "", names)
    names[!nzchar(names)] <- "binding"
    make.unique(substr(names, 1L, 28L), sep = "_")
}

name_kernel <- function(lines, k) {
    prefixes <- c(key = "sym", obj = "obj", a = "view", s = "value",
                  t = "type", loaded = "loaded", dirty = "dirty",
                  write = "dest", cells = "cells", out = "out", p = "data",
                  stride = "stride")
    vars <- binding_names(k$vars)
    if (!length(vars)) return(lines)
    map <- unlist(lapply(names(prefixes), function(p) {
        tokens <- paste0(prefixes[[p]], "_", vars)
        names(tokens) <- paste0(p, seq_along(vars))
        tokens
    }))
    pattern <- paste0("\\b(", paste(names(prefixes), collapse = "|"), ")[0-9]+\\b")
    code <- !grepl("^\\s*/\\*", lines)
    body <- lines[code]
    pos <- gregexpr(pattern, body, perl = TRUE)
    tokens <- regmatches(body, pos)
    regmatches(body, pos) <- lapply(tokens, function(token) unname(map[token]))
    lines[code] <- body
    lines
}

# Break only at known C delimiters. A quoted diagnostic is always left intact.
wrap_c_line <- function(x, width = 96L) {
    if (nchar(x) <= width || grepl("^\\s*(/\\*|\\*|#)", x)) return(x)
    pad <- paste0(sub("^(\\s*).*", "\\1", x), "    ")
    lines <- character()
    while (nchar(x) > width) {
        prefix <- substr(x, 1L, width)
        prefix <- sub('".*', "", prefix)
        split <- gregexpr("(?:\\|\\||&&|,|\\+|-|\\*|/| =|\\?) ", prefix, perl = TRUE)[[1L]]
        if (split[1L] < 0L) break
        end <- max(split + attr(split, "match.length") - 1L)
        if (end <= nchar(pad) + 10L) break
        lines <- c(lines, substr(x, 1L, end - 1L))
        x <- paste0(pad, substring(x, end + 1L))
    }
    c(lines, x)
}

format_c <- function(lines) {
    lines[!nzchar(trimws(lines))] <- ""
    blank <- lines == ""
    lines <- lines[!(blank & c(FALSE, blank[-length(blank)]))]
    long <- which(nchar(lines) > 96L)
    if (!length(long)) return(lines)
    lines[long] <- vapply(lines[long], function(x) {
        if (endsWith(x, " \\")) {
            plain <- substr(x, 1L, nchar(x) - 2L)
            return(paste0(wrap_c_line(plain, 92L), " \\", collapse = "\n"))
        }
        paste(wrap_c_line(x), collapse = "\n")
    }, "")
    lines
}

# Put the program and the computational loops ahead of helper bodies. Derive
# prototypes from the definitions so a signature cannot drift in two places.
# Include only helpers reachable from the generated program.
c_layout <- function(b, entry) {
    headers <- c(compiler_header("runtime.h"),
                 if (length(b$kernels)) compiler_header("numeric.h"),
                 if (isTRUE(b$lists)) compiler_header("list.h"),
                 if (length(b$children)) compiler_header("closure.h"))
    starts <- which(headers == "/* R2C_HELPER */")
    ends <- which(headers == "}")
    ends <- vapply(starts, function(i) min(ends[ends > i]), 1L)
    helpers <- Map(function(i, j) headers[seq.int(i + 1L, j)], starts, ends)
    public <- headers[-unlist(Map(seq.int, starts, ends), use.names = FALSE)]
    signature <- "^static (int|SEXP|void|R_xlen_t) (r2c_[A-Za-z0-9_]+)\\("
    definitions <- function(x) grep(signature, x, value = TRUE)
    names(helpers) <- sub(paste0(signature, ".*$"), "\\2",
                          vapply(helpers, definitions, ""))
    references <- function(x) {
        code <- x[!grepl("^\\s*(/\\*|\\*)", x)]
        pos <- gregexpr("\\br2c_[A-Za-z0-9_]+(?=\\()", code, perl = TRUE)
        unique(unlist(regmatches(code, pos), use.names = FALSE))
    }
    kernels <- unlist(b$kernels, use.names = FALSE)
    need <- references(c(entry, kernels))
    repeat {
        keep <- helpers[names(helpers) %in% need]
        next_need <- union(need, references(unlist(keep, use.names = FALSE)))
        if (length(next_need) == length(need)) break
        need <- next_need
    }
    prototypes <- c(definitions(kernels), vapply(keep, definitions, ""))
    support <- unlist(lapply(keep, function(x) c("", x)), use.names = FALSE)
    c(public, "/* Declarations for the program below. */",
      sub(" \\{$", ";", prototypes), "", entry, kernels, "",
      pool_legend(b), "", "/* Runtime support used by this program. */", support)
}
