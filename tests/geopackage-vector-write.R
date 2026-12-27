library(terradbi)

write_error <- function(expr) {
    error <- tryCatch(expr, error = identity)
    stopifnot(inherits(error, "error"))
    conditionMessage(error)
}

local({
    methods::setClass("TerradbiMockVectorConn", contains = "DBIConnection")
    on.exit(methods::removeClass("TerradbiMockVectorConn"), add = TRUE)
    mock_conn <- methods::new("TerradbiMockVectorConn")
    sample_vec <- terra::vect(c("POINT (1 2)", "POINT (3 4)"),
        crs = "EPSG:4326")
    sample_vec$label <- c("a", "b")

    for (invalid_layer in list("", NA_character_, c("one", "two"), 1L, NULL,
        "with space", "with=equals", "with\"quote", "with-hyphen",
        "cafe\u0301", "\u00e9levation", "new\n", "_leading", "2leading",
        "sqlite_tbl", "SqLiTe_reserved")) {
        stopifnot(grepl("Supply a new table name in 'layer'",
            write_error(terra::writeVector(sample_vec, mock_conn,
                layer = invalid_layer))))
    }
    stopifnot(grepl("Supply a new table name in 'layer'",
        write_error(terra::writeVector(sample_vec, mock_conn))))

    for (invalid_overwrite in list(NA, c(TRUE, FALSE), "TRUE", 1L, NULL)) {
        stopifnot(grepl("Supply TRUE or FALSE for 'overwrite'",
            write_error(terra::writeVector(sample_vec, mock_conn,
                layer = "valid_layer", overwrite = invalid_overwrite))))
    }

    stopifnot(grepl("existing file-backed GeoPackage",
        write_error(terra::writeVector(sample_vec, mock_conn,
            layer = "valid_layer"))))
})

if (requireNamespace("RSQLite", quietly = TRUE)) {
    local({
        directory <- tempfile("geopackage vector write ")
        dir.create(directory)
        on.exit(unlink(directory, recursive = TRUE))
        path <- file.path(directory, "vector layers.gpkg")
        lock_dir <- paste0(path, ".terradbi.lock")

        first <- terra::vect(c("POINT (10 20)", "POINT (30 40)"),
            crs = "EPSG:4326")
        first$label <- c("alpha", "beta")
        first$score <- c(1.5, 2.5)
        terra::writeVector(first, path, filetype = "GPKG", layer = "first",
            options = "SPATIAL_INDEX=NO")

        conn <- DBI::dbConnect(RSQLite::SQLite(), path)
        on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
        DBI::dbExecute(conn, "CREATE TABLE other (id INTEGER)")
        DBI::dbExecute(conn, "INSERT INTO other VALUES (12)")
        DBI::dbExecute(conn, "CREATE VIEW other_view AS SELECT id FROM other")
        DBI::dbExecute(conn, "CREATE TEMP TABLE gpkg_contents (irrelevant INTEGER)")

        stored_layers <- function() {
            DBI::dbGetQuery(conn, paste(
                "SELECT table_name FROM main.gpkg_contents",
                "ORDER BY table_name"))$table_name
        }
        check_vector <- function(actual, reference, key = "label") {
            stopifnot(
                inherits(actual, "SpatVector"),
                nrow(actual) == nrow(reference),
                identical(terra::geomtype(actual), terra::geomtype(reference)),
                terra::same.crs(actual, reference)
            )
            actual_df <- terra::values(actual)
            ref_df <- terra::values(reference)
            order <- match(ref_df[[key]], actual_df[[key]])
            stopifnot(!anyNA(order))
            ordered <- actual[order]
            stopifnot(identical(terra::geom(ordered), terra::geom(reference)))
            for (col in names(ref_df)) {
                stopifnot(identical(actual_df[[col]][order], ref_df[[col]]))
            }
        }

        second <- terra::vect(c("POINT (50 60)", "POINT (70 80)"),
            crs = "EPSG:4326")
        second$label <- c("gamma", "delta")
        second$count <- c(10L, 20L)
        layer <- "Mixed_Case2"
        vis <- withVisible(terra::writeVector(second, conn, layer = layer))
        stopifnot(!vis$visible, !dir.exists(lock_dir))
        check_vector(vis$value, second)
        check_vector(terra::vect(conn, layer = layer), second)
        check_vector(terra::vect(conn, layer = "first"), first)
        stopifnot(
            identical(stored_layers(), c(layer, "first")),
            identical(DBI::dbGetQuery(conn, "SELECT id FROM other")$id, 12L),
            DBI::dbIsValid(conn)
        )

        # Collision rejection when overwrite = FALSE
        before <- unname(tools::md5sum(path))
        for (collision in c("first", "FIRST", layer, "mixed_case2",
            "other", "OTHER", "Other_View")) {
            stopifnot(
                grepl("already exists",
                    write_error(terra::writeVector(second, conn,
                        layer = collision, overwrite = FALSE))),
                !dir.exists(lock_dir)
            )
        }
        stopifnot(
            identical(unname(tools::md5sum(path)), before),
            identical(stored_layers(), c(layer, "first")),
            identical(DBI::dbGetQuery(conn, "SELECT id FROM other")$id, 12L),
            DBI::dbIsValid(conn)
        )

        # Single-layer replacement with overwrite = TRUE preserves other layers
        replacement <- terra::vect(
            c("LINESTRING (0 0, 1 1)", "LINESTRING (2 2, 3 4)"),
            crs = "EPSG:4326"
        )
        replacement$label <- c("line_a", "line_b")
        replacement$weight <- c(3.25, 6.75)
        replaced <- terra::writeVector(replacement, conn, layer = layer,
            overwrite = TRUE)
        stopifnot(!dir.exists(lock_dir))
        check_vector(replaced, replacement)
        check_vector(terra::vect(conn, layer = layer), replacement)
        check_vector(terra::vect(conn, layer = "first"), first)
        stopifnot(
            identical(stored_layers(), c(layer, "first")),
            identical(DBI::dbGetQuery(conn, "SELECT id FROM other")$id, 12L),
            DBI::dbIsValid(conn)
        )

        # Appending a new layer with overwrite = TRUE also works
        third <- terra::vect("POINT (90 10)", crs = "EPSG:4326")
        third$label <- "epsilon"
        written_third <- terra::writeVector(third, conn, layer = "third",
            overwrite = TRUE)
        stopifnot(!dir.exists(lock_dir))
        check_vector(written_third, third)
        check_vector(terra::vect(conn, layer = "first"), first)
        check_vector(terra::vect(conn, layer = layer), replacement)
        stopifnot(identical(stored_layers(), c(layer, "first", "third")))

        # Invalid connections and non-GeoPackage databases
        plain_path <- file.path(directory, "plain.sqlite")
        plain <- DBI::dbConnect(RSQLite::SQLite(), plain_path)
        on.exit(DBI::dbDisconnect(plain), add = TRUE, after = FALSE)
        DBI::dbExecute(plain, "CREATE TABLE dummy (id INTEGER)")
        plain_before <- unname(tools::md5sum(plain_path))

        memory <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        on.exit(DBI::dbDisconnect(memory), add = TRUE, after = FALSE)

        closed <- DBI::dbConnect(RSQLite::SQLite(), path)
        DBI::dbDisconnect(closed)

        bad_appid_path <- file.path(directory, "bad_appid.gpkg")
        stopifnot(file.copy(path, bad_appid_path))
        bad_appid <- DBI::dbConnect(RSQLite::SQLite(), bad_appid_path)
        on.exit(DBI::dbDisconnect(bad_appid), add = TRUE, after = FALSE)
        DBI::dbExecute(bad_appid, "PRAGMA main.application_id = 0")
        bad_appid_before <- unname(tools::md5sum(bad_appid_path))

        missing_cat_path <- file.path(directory, "missing_cat.gpkg")
        missing_cat <- DBI::dbConnect(RSQLite::SQLite(), missing_cat_path)
        on.exit(DBI::dbDisconnect(missing_cat), add = TRUE, after = FALSE)
        DBI::dbExecute(missing_cat, "PRAGMA main.application_id = 1196444487")
        DBI::dbExecute(missing_cat, "CREATE TABLE gpkg_contents (table_name TEXT)")
        missing_cat_before <- unname(tools::md5sum(missing_cat_path))

        deleted_path <- file.path(directory, "deleted.gpkg")
        stopifnot(file.copy(path, deleted_path))
        deleted <- DBI::dbConnect(RSQLite::SQLite(), deleted_path)
        on.exit(DBI::dbDisconnect(deleted), add = TRUE, after = FALSE)
        stopifnot(unlink(deleted_path) == 0L)

        for (invalid_conn in list(plain, memory, closed, bad_appid,
            missing_cat, deleted)) {
            stopifnot(grepl("existing file-backed GeoPackage",
                write_error(terra::writeVector(second, invalid_conn,
                    layer = "rejected"))))
        }
        stopifnot(
            identical(unname(tools::md5sum(plain_path)), plain_before),
            identical(unname(tools::md5sum(bad_appid_path)), bad_appid_before),
            identical(unname(tools::md5sum(missing_cat_path)), missing_cat_before),
            !dir.exists(paste0(plain_path, ".terradbi.lock")),
            !dir.exists(paste0(bad_appid_path, ".terradbi.lock")),
            !dir.exists(paste0(missing_cat_path, ".terradbi.lock"))
        )

        # Path whitespace and colon checks
        ws_path <- file.path(directory, "trailing_space.gpkg ")
        stopifnot(file.copy(path, ws_path))
        ws_before <- unname(tools::md5sum(ws_path))
        ws_conn <- DBI::dbConnect(RSQLite::SQLite(), ws_path)
        on.exit(DBI::dbDisconnect(ws_conn), add = TRUE, after = FALSE)
        stopifnot(
            grepl("cannot contain a colon.*or end in whitespace",
                write_error(terra::writeVector(second, ws_conn, layer = "ws"))),
            identical(unname(tools::md5sum(ws_path)), ws_before),
            !dir.exists(paste0(ws_path, ".terradbi.lock"))
        )

        if (.Platform$OS.type != "windows") {
            colon_path <- file.path(directory, "colon:path.gpkg")
            stopifnot(file.copy(path, colon_path))
            colon_before <- unname(tools::md5sum(colon_path))
            colon_conn <- DBI::dbConnect(RSQLite::SQLite(), colon_path)
            on.exit(DBI::dbDisconnect(colon_conn), add = TRUE, after = FALSE)
            stopifnot(
                grepl("cannot contain a colon",
                    write_error(terra::writeVector(second, colon_conn,
                        layer = "colon_tbl"))),
                identical(unname(tools::md5sum(colon_path)), colon_before),
                !dir.exists(paste0(colon_path, ".terradbi.lock"))
            )
        }
        message("GeoPackage vector write assertions passed.")
    })

    local({
        directory <- tempfile("geopackage-vector-lock-race-")
        dir.create(directory)
        on.exit(unlink(directory, recursive = TRUE))
        path <- file.path(directory, "race.gpkg")
        lock_dir <- paste0(path, ".terradbi.lock")

        seed <- terra::vect(c("POINT (1 1)", "POINT (2 2)"), crs = "EPSG:4326")
        seed$label <- c("s1", "s2")
        terra::writeVector(seed, path, filetype = "GPKG", layer = "seed",
            options = "SPATIAL_INDEX=NO")

        conn <- DBI::dbConnect(RSQLite::SQLite(), path)
        on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)

        # Residual GDAL lock error surfaced cleanly and lock directory cleaned up
        rscript_bin <- file.path(R.home("bin"), "Rscript")
        lib_expr <- paste(deparse(.libPaths()), collapse = "")
        holder_script <- file.path(directory, "holder.R")
        holder_ready <- file.path(directory, "holder_ready")
        holder_stop <- file.path(directory, "holder_stop")
        holder_done <- file.path(directory, "holder_done")
        writeLines(c(
            "args <- commandArgs(trailingOnly = TRUE)",
            paste0(".libPaths(", lib_expr, ")"),
            "holder <- DBI::dbConnect(RSQLite::SQLite(), args[[1L]])",
            "on.exit(DBI::dbDisconnect(holder), add = TRUE)",
            "invisible(DBI::dbExecute(holder, 'BEGIN IMMEDIATE'))",
            "on.exit(try(DBI::dbExecute(holder, 'ROLLBACK'), silent = TRUE), add = TRUE)",
            "writeLines('ready', args[[2L]])",
            "deadline <- proc.time()[['elapsed']] + 10",
            "while (!file.exists(args[[3L]]) && proc.time()[['elapsed']] < deadline) {",
            "    Sys.sleep(0.01)",
            "}",
            "writeLines('done', args[[4L]])"
        ), holder_script)
        on.exit(try(writeLines("stop", holder_stop), silent = TRUE),
            add = TRUE, after = FALSE)
        system2(rscript_bin, c(
            "--vanilla", shQuote(holder_script),
            shQuote(path), shQuote(holder_ready),
            shQuote(holder_stop), shQuote(holder_done)
        ), wait = FALSE)
        holder_deadline <- proc.time()[["elapsed"]] + 10
        while (!file.exists(holder_ready)) {
            if (proc.time()[["elapsed"]] >= holder_deadline) {
                stop("Timed out waiting for SQLite lock holder.", call. = FALSE)
            }
            Sys.sleep(0.01)
        }
        lock_err <- tryCatch(
            suppressWarnings(write_error(
                terra::writeVector(seed, conn, layer = "locked_write")
            )),
            finally = {
                writeLines("stop", holder_stop)
                done_wait <- proc.time()[["elapsed"]] + 5
                while (!file.exists(holder_done) &&
                    proc.time()[["elapsed"]] < done_wait) {
                    Sys.sleep(0.01)
                }
            }
        )
        stopifnot(
            grepl("GeoPackage database is locked", lock_err, fixed = TRUE),
            !dir.exists(lock_dir),
            identical(
                DBI::dbGetQuery(conn,
                    "SELECT table_name FROM main.gpkg_contents ORDER BY table_name")$table_name,
                "seed"
            ),
            DBI::dbIsValid(conn)
        )

        # Synchronized two-process concurrent write race
        worker_script <- file.path(directory, "worker.R")
        go_file <- file.path(directory, "go")
        ready_files <- file.path(directory, c("ready_1", "ready_2"))
        result_files <- file.path(directory, c("result_1.rds", "result_2.rds"))

        writeLines(c(
            "args <- commandArgs(trailingOnly = TRUE)",
            "db_path <- args[[1L]]",
            "ready_path <- args[[2L]]",
            "go_path <- args[[3L]]",
            "out_path <- args[[4L]]",
            "offset <- as.integer(args[[5L]])",
            paste0(".libPaths(", lib_expr, ")"),
            "library(terradbi)",
            "conn <- DBI::dbConnect(RSQLite::SQLite(), db_path)",
            "on.exit(DBI::dbDisconnect(conn), add = TRUE)",
            "x <- terra::vect(c(",
            "    sprintf('POINT (%d %d)', offset + 1L, offset + 2L),",
            "    sprintf('POINT (%d %d)', offset + 3L, offset + 4L)",
            "), crs = 'EPSG:4326')",
            "x$worker_offset <- c(offset, offset)",
            "writeLines('ready', ready_path)",
            "deadline <- proc.time()[['elapsed']] + 10",
            "while (!file.exists(go_path)) {",
            "    if (proc.time()[['elapsed']] >= deadline) {",
            "        stop('Timed out waiting for go signal', call. = FALSE)",
            "    }",
            "    Sys.sleep(0.01)",
            "}",
            "res <- tryCatch({",
            "    v <- terra::writeVector(x, conn, layer = 'raced_layer', overwrite = FALSE)",
            "    list(status = 'ok', offset = offset, values = v$worker_offset,",
            "        crds = terra::crds(v))",
            "}, error = function(e) {",
            "    list(status = 'error', offset = offset, message = conditionMessage(e))",
            "})",
            "tmp_out <- paste0(out_path, '.tmp')",
            "saveRDS(res, tmp_out)",
            "stopifnot(file.rename(tmp_out, out_path))"
        ), worker_script)

        offsets <- c(10L, 100L)
        for (i in seq_along(offsets)) {
            system2(rscript_bin, c(
                "--vanilla", shQuote(worker_script),
                shQuote(path), shQuote(ready_files[[i]]),
                shQuote(go_file), shQuote(result_files[[i]]),
                as.character(offsets[[i]])
            ), wait = FALSE)
        }

        ready_deadline <- proc.time()[["elapsed"]] + 10
        while (!all(file.exists(ready_files))) {
            if (proc.time()[["elapsed"]] >= ready_deadline) {
                stop("Timed out waiting for race workers to become ready.", call. = FALSE)
            }
            Sys.sleep(0.01)
        }

        writeLines("go", go_file)

        done_deadline <- proc.time()[["elapsed"]] + 15
        while (!all(file.exists(result_files))) {
            if (proc.time()[["elapsed"]] >= done_deadline) {
                stop("Timed out waiting for race workers to finish.", call. = FALSE)
            }
            Sys.sleep(0.02)
        }

        outcomes <- lapply(result_files, readRDS)
        statuses <- vapply(outcomes, `[[`, character(1L), "status")
        stopifnot(
            length(statuses) == 2L,
            sum(statuses == "ok") == 1L,
            sum(statuses == "error") == 1L
        )
        winner <- outcomes[[which(statuses == "ok")]]
        loser <- outcomes[[which(statuses == "error")]]
        stopifnot(
            grepl(
                "already exists|Timed out waiting for GeoPackage lock|GeoPackage database is locked",
                loser$message
            ),
            !dir.exists(lock_dir),
            length(list.files(directory, pattern = "\\.terradbi\\.lock$",
                all.files = TRUE)) == 0L
        )

        readback <- terra::vect(conn, layer = "raced_layer")
        stopifnot(
            identical(
                DBI::dbGetQuery(conn,
                    "SELECT table_name FROM main.gpkg_contents ORDER BY table_name")$table_name,
                c("raced_layer", "seed")
            ),
            identical(readback$worker_offset, rep(winner$offset, 2L)),
            identical(terra::crds(readback), winner$crds),
            identical(terra::vect(conn, layer = "seed")$label, seed$label),
            DBI::dbIsValid(conn)
        )
        message("GeoPackage vector concurrent write race assertions passed.")
    })
} else {
    message("Skipping GeoPackage vector write assertions: RSQLite is unavailable.")
}
