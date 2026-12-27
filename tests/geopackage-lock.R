library(terradbi)

local({
    read_error <- function(expr) {
        error <- tryCatch(expr, error = identity)
        stopifnot(inherits(error, "error"))
        conditionMessage(error)
    }

    directory <- tempfile("geopackage-lock-")
    stopifnot(dir.create(directory))
    on.exit(unlink(directory, recursive = TRUE), add = TRUE)

    path <- file.path(directory, "sample.gpkg")
    lock_dir <- paste0(path, ".terradbi.lock")

    # Lock acquisition and release on normal return
    side_effect <- "initial"
    result <- terradbi:::.with_geopackage_lock(path, {
        stopifnot(dir.exists(lock_dir))
        side_effect <- "updated"
        42L
    })
    stopifnot(
        identical(result, 42L),
        identical(side_effect, "updated"),
        !dir.exists(lock_dir)
    )

    reacquired <- terradbi:::.with_geopackage_lock(path, dir.exists(lock_dir))
    stopifnot(isTRUE(reacquired), !dir.exists(lock_dir))

    # Release on error
    err_msg <- read_error(terradbi:::.with_geopackage_lock(path, {
        stopifnot(dir.exists(lock_dir))
        stop("simulated write failure", call. = FALSE)
    }))
    stopifnot(
        identical(err_msg, "simulated write failure"),
        !dir.exists(lock_dir)
    )

    after_err <- terradbi:::.with_geopackage_lock(path, dir.exists(lock_dir))
    stopifnot(isTRUE(after_err), !dir.exists(lock_dir))

    # Contention timeout error (zero timeout and bounded polling)
    stopifnot(dir.create(lock_dir))
    zero_msg <- read_error(terradbi:::.with_geopackage_lock(
        path, "unreachable", timeout = 0, poll = 0.01
    ))
    stopifnot(
        grepl("Timed out waiting for GeoPackage lock", zero_msg, fixed = TRUE),
        dir.exists(lock_dir)
    )

    started <- proc.time()[["elapsed"]]
    poll_msg <- read_error(terradbi:::.with_geopackage_lock(
        path, "unreachable", timeout = 0.12, poll = 0.03
    ))
    elapsed <- proc.time()[["elapsed"]] - started
    stopifnot(
        grepl("Timed out waiting for GeoPackage lock", poll_msg, fixed = TRUE),
        dir.exists(lock_dir),
        elapsed >= 0.08,
        elapsed < 2.0
    )

    unlink(lock_dir, recursive = TRUE)
    stopifnot(!dir.exists(lock_dir))
    cleared <- terradbi:::.with_geopackage_lock(path, dir.exists(lock_dir))
    stopifnot(isTRUE(cleared), !dir.exists(lock_dir))

    # Argument validation
    stopifnot(
        grepl("non-empty character path", read_error(
            terradbi:::.with_geopackage_lock("", TRUE)), fixed = TRUE),
        grepl("non-empty character path", read_error(
            terradbi:::.with_geopackage_lock(NA_character_, TRUE)), fixed = TRUE),
        grepl("non-negative finite numeric 'timeout'", read_error(
            terradbi:::.with_geopackage_lock(path, TRUE, timeout = -1)), fixed = TRUE),
        grepl("positive finite numeric 'poll'", read_error(
            terradbi:::.with_geopackage_lock(path, TRUE, poll = 0)), fixed = TRUE)
    )
})
