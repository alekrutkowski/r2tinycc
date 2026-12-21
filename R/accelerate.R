# Selection is deliberately separate from compilation. A call to a selected
# function has no timing, checking, dispatch or memoization overhead.
accelerate <- function(f, cases, min_speedup = 1.10, rounds = 5L,
                       batch_time = 0.02, report = FALSE) {
    check_flag(report, "report")
    if (!is.function(f) || !is.null(attr(f, "r2c_state", exact = TRUE))) {
        stop("'f' must be an original R function.", call. = FALSE)
    }
    arglist <- function(x) is.list(x) && !is.object(x) && is.null(dim(x))
    if (!arglist(cases) || !length(cases) || !all(vapply(cases, arglist, TRUE))) {
        stop("'cases' must be a non-empty list of argument lists.", call. = FALSE)
    }
    number <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)
    if (!number(min_speedup) || min_speedup < 1) {
        stop("'min_speedup' must be at least one.", call. = FALSE)
    }
    if (!number(rounds) || rounds < 3 || rounds > .Machine$integer.max ||
        rounds != floor(rounds)) {
        stop("'rounds' must be a whole number of at least three.", call. = FALSE)
    }
    if (!number(batch_time) || batch_time <= 0) {
        stop("'batch_time' must be a positive number of seconds.", call. = FALSE)
    }

    result <- function(fun, choice, reason, timings = data.frame(), trials = list()) {
        if (!report) return(fun)
        list(fun = fun, choice = choice, reason = reason, timings = timings, trials = trials)
    }

    # Only explicit benchmark requests execute a function more than once.
    # Test every supplied case before timing any of them.
    label <- names(cases)
    if (is.null(label)) label <- rep("", length(cases))
    empty <- !nzchar(label) | is.na(label)
    label[empty] <- as.character(which(empty))
    label <- make.unique(label)
    task <- "compilation"
    tryCatch({
        candidate <- compile_r(f)
        pairs <- vector("list", length(cases))
        for (i in seq_along(cases)) {
            task <- paste("checking case", label[i])
            pair <- list(R = trial_runner(f, cases[[i]]),
                         C = trial_runner(candidate, cases[[i]]))
            # Detect changing results as well as differing values or visibility.
            reference <- withVisible(pair$R$once())
            for (j in 1:3) {
                for (run in pair) {
                    observed <- withVisible(run$once())
                    if (!identical(reference, observed, num.eq = FALSE)) {
                        return(result(f, "R", paste("Results differed while", task)))
                    }
                }
            }
            pairs[[i]] <- pair
        }

        trials <- vector("list", length(pairs))
        names(trials) <- label
        for (i in seq_along(pairs)) {
            task <- paste("timing case", label[i])
            trials[[i]] <- time_pair(pairs[[i]], rounds, batch_time)
        }
        timings <- selection_table(trials, min_speedup)
        if (all(timings$eligible)) {
            result(candidate, "C", "All cases cleared the speed threshold.", timings, trials)
        } else {
            result(f, "R", "At least one case missed the speed threshold.", timings, trials)
        }
    }, error = function(e) {
        result(f, "R", paste("Stopped during", task, "-", conditionMessage(e)))
    }, warning = function(e) {
        result(f, "R", paste("Warning during", task, "-", conditionMessage(e)))
    }, message = function(e) {
        result(f, "R", paste("Message during", task, "-", conditionMessage(e)))
    })
}

# Build direct calls once. Argument values live in an environment so a
# language object such as quote(stop()) remains data. The timed loop contains
# no do.call(), compiler, correctness test or per-call timer.
trial_runner <- function(fun, args) {
    scope <- new.env(parent = baseenv())
    scope$target <- fun
    keys <- sprintf("input_%d", seq_along(args))
    for (i in seq_along(args)) assign(keys[i], args[[i]], envir = scope)
    symbols <- lapply(keys, as.name)
    names(symbols) <- names(args)
    invocation <- as.call(c(list(quote(target)), symbols))
    once <- function() NULL
    body(once) <- invocation
    environment(once) <- scope
    many <- function(n) NULL
    body(many) <- substitute({
        for (i in seq_len(n)) CALL
        invisible(NULL)
    }, list(CALL = invocation))
    environment(many) <- scope
    list(once = once, many = compiler::cmpfun(many))
}

elapsed_batch <- function(runner, n) {
    # proc.time() can have 10 ms ticks on Windows. Use high-resolution
    # wall time and reject measurements below the clock resolution.
    start <- as.numeric(Sys.time())
    runner(n)
    as.numeric(Sys.time()) - start
}

calibrate_batch <- function(runner, seconds) {
    n <- 1L
    repeat {
        elapsed <- elapsed_batch(runner, n)
        if (elapsed >= seconds || n >= 1000000L) return(n)
        factor <- if (elapsed > 0) min(50, max(2, seconds / elapsed)) else 20
        n <- as.integer(min(1000000, ceiling(n * factor)))
    }
}

time_pair <- function(pair, rounds, batch_time) {
    batches <- vapply(pair, function(x) calibrate_batch(x$many, batch_time), 1L)
    times <- matrix(0, nrow = rounds, ncol = 2L, dimnames = list(NULL, c("R", "C")))
    for (j in seq_len(rounds)) {
        order <- if (j %% 2L) 1:2 else 2:1
        for (k in order) {
            times[j, k] <- elapsed_batch(pair[[k]]$many, batches[k]) / batches[k]
        }
    }
    data.frame(round = seq_len(rounds), r_seconds = times[, 1L],
               c_seconds = times[, 2L], r_batch = unname(batches[1L]),
               c_batch = unname(batches[2L]))
}

selection_table <- function(trials, min_speedup) {
    rows <- lapply(seq_along(trials), function(i) {
        r <- trials[[i]]$r_seconds
        c_time <- trials[[i]]$c_seconds
        mid_r <- stats::median(r)
        mid_c <- stats::median(c_time)
        known <- all(is.finite(c(r, c_time))) && all(r > 0) && all(c_time > 0)
        lower <- if (known) min(r) / max(c_time) else NA_real_
        data.frame(case = names(trials)[i], r_seconds = mid_r, c_seconds = mid_c,
                   speedup = if (known) mid_r / mid_c else NA_real_,
                   worst_speedup = lower, eligible = known && lower > min_speedup,
                   stringsAsFactors = FALSE)
    })
    do.call(rbind, rows)
}
