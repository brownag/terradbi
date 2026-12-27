.with_geopackage_lock <- function(path, expr, timeout = 5, poll = 0.05) {
    if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
        stop("Supply a non-empty character path for the GeoPackage lock.",
            call. = FALSE)
    }
    if (!is.numeric(timeout) || length(timeout) != 1L || is.na(timeout) ||
        !is.finite(timeout) || timeout < 0) {
        stop("Supply a non-negative finite numeric 'timeout' for the GeoPackage lock.",
            call. = FALSE)
    }
    if (!is.numeric(poll) || length(poll) != 1L || is.na(poll) ||
        !is.finite(poll) || poll <= 0) {
        stop("Supply a positive finite numeric 'poll' interval for the GeoPackage lock.",
            call. = FALSE)
    }

    lock_dir <- paste0(path, ".terradbi.lock")
    deadline <- proc.time()[["elapsed"]] + timeout
    acquired <- dir.create(lock_dir, showWarnings = FALSE)
    while (!acquired) {
        remaining <- deadline - proc.time()[["elapsed"]]
        if (remaining <= 0) {
            stop("Timed out waiting for GeoPackage lock: ", lock_dir,
                call. = FALSE)
        }
        Sys.sleep(min(poll, remaining))
        acquired <- dir.create(lock_dir, showWarnings = FALSE)
    }
    on.exit(unlink(lock_dir, recursive = TRUE), add = TRUE)

    expr
}
