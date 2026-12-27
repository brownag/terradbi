library(terradbi)

if (requireNamespace("RSQLite", quietly = TRUE)) {
    local({
        write_error <- function(expr) {
            error <- tryCatch(expr, error = identity)
            stopifnot(inherits(error, "error"))
            conditionMessage(error)
        }

        directory <- tempfile("geopackage write ")
        dir.create(directory)
        on.exit(unlink(directory, recursive = TRUE))
        path <- file.path(directory, "raster tables.gpkg")
        original <- terra::rast(nrows = 4L, ncols = 3L, xmin = 0, xmax = 3,
            ymin = 0, ymax = 4, crs = "EPSG:4326", vals = seq_len(12L))
        terra::writeRaster(original, path, filetype = "GPKG", datatype = "FLT4S",
            gdal = "RASTER_TABLE=first")

        conn <- DBI::dbConnect(RSQLite::SQLite(), path)
        on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
        DBI::dbExecute(conn, "CREATE TABLE other (id INTEGER)")
        DBI::dbExecute(conn, "INSERT INTO other VALUES (12)")
        DBI::dbExecute(conn, "CREATE VIEW other_view AS SELECT id FROM other")
        DBI::dbExecute(conn, "CREATE TEMP TABLE gpkg_contents (irrelevant INTEGER)")

        expected <- terra::rast(original)
        terra::values(expected) <- (21:32) / 2
        layer <- "Mixed_Case2"
        written <- terra::writeRaster(expected, conn, layer = layer)
        stored_layers <- function() {
            DBI::dbGetQuery(conn, paste(
                "SELECT table_name FROM main.gpkg_contents",
                "ORDER BY table_name"))$table_name
        }
        check_raster <- function(actual, reference) {
            stopifnot(inherits(actual, "SpatRaster"), !any(terra::inMemory(actual)),
                identical(as.numeric(terra::values(actual)),
                    as.numeric(terra::values(reference))),
                identical(as.vector(terra::ext(actual)), as.vector(terra::ext(reference))),
                terra::same.crs(actual, reference))
        }
        check_raster(written, expected)
        check_raster(terra::rast(conn, layer = layer), expected)
        check_raster(terra::rast(conn, layer = "first"), original)
        stopifnot(identical(stored_layers(), c(layer, "first")), DBI::dbIsValid(conn))

        before <- tools::md5sum(path)
        for (collision in c("first", "FIRST", layer, "mixed_case2",
            "other", "OTHER", "Other_View")) {
            stopifnot(grepl("already exists",
                write_error(terra::writeRaster(expected, conn, layer = collision))))
        }
        for (invalid in list("", NA_character_, c("one", "two"), 1L, "with space",
            "with=equals", "with\"quote", "with-hyphen", "cafe\u0301", "\u00e9levation",
            "new\n", "_leading", "2leading", "SqLiTe_reserved")) {
            stopifnot(grepl("ASCII letter",
                write_error(terra::writeRaster(expected, conn, layer = invalid))))
        }
        stopifnot(
            grepl("ASCII letter", write_error(terra::writeRaster(expected, conn))),
            grepl("datatype", write_error(terra::writeRaster(expected, conn,
                layer = "third", datatype = "FLT8S"))),
            grepl("unused argument", write_error(terra::writeRaster(expected, conn,
                layer = "third", overwrite = TRUE))),
            grepl("unused argument", write_error(terra::writeRaster(expected, conn,
                layer = "third", gdal = "APPEND_SUBDATASET=NO"))),
            identical(tools::md5sum(path), before),
            identical(stored_layers(), c(layer, "first")),
            identical(DBI::dbGetQuery(conn, "SELECT id FROM other")$id, 12L),
            DBI::dbIsValid(conn))

        plain_path <- file.path(directory, "plain.sqlite")
        plain <- DBI::dbConnect(RSQLite::SQLite(), plain_path)
        on.exit(DBI::dbDisconnect(plain), add = TRUE, after = FALSE)
        plain_before <- unname(tools::md5sum(plain_path))
        memory <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        on.exit(DBI::dbDisconnect(memory), add = TRUE, after = FALSE)
        closed <- DBI::dbConnect(RSQLite::SQLite(), path)
        DBI::dbDisconnect(closed)
        for (invalid in list(plain, memory, closed)) {
            stopifnot(grepl("file-backed GeoPackage",
                write_error(terra::writeRaster(expected, invalid, layer = "third"))))
        }
        stopifnot(
            identical(unname(tools::md5sum(plain_path)), plain_before),
            identical(unname(tools::md5sum(path)), unname(before)),
            !dir.exists(paste0(plain_path, ".terradbi.lock")),
            !dir.exists(paste0(path, ".terradbi.lock")),
            length(list.files(directory, pattern = "\\.terradbi\\.lock$",
                all.files = TRUE)) == 0L
        )

        if (.Platform$OS.type != "windows") {
            colon_path <- file.path(directory, "colon:path.gpkg")
            stopifnot(file.copy(path, colon_path))
            colon <- DBI::dbConnect(RSQLite::SQLite(), colon_path)
            on.exit(DBI::dbDisconnect(colon), add = TRUE, after = FALSE)
            stopifnot(grepl("cannot contain a colon",
                write_error(terra::writeRaster(expected, colon, layer = "third"))),
                identical(unname(tools::md5sum(colon_path)), unname(before)),
                !dir.exists(paste0(colon_path, ".terradbi.lock")),
                length(list.files(directory, pattern = "\\.terradbi\\.lock$",
                    all.files = TRUE)) == 0L)
        }
        message("GeoPackage raster write assertions passed.")
    })

    local({
        directory <- tempfile("geopackage append ")
        dir.create(directory)
        on.exit(unlink(directory, recursive = TRUE))
        path <- file.path(directory, "multiband.gpkg")

        seed <- terra::rast(nrows = 2L, ncols = 3L, xmin = 0, xmax = 3,
            ymin = 0, ymax = 2, crs = "EPSG:4326", vals = seq_len(6L))
        terra::writeRaster(seed, path, filetype = "GPKG", datatype = "FLT4S",
            gdal = "RASTER_TABLE=seed")

        conn <- DBI::dbConnect(RSQLite::SQLite(), path)
        on.exit(DBI::dbDisconnect(conn), add = TRUE)

        make_int1u <- function(bands) {
            x <- terra::rast(nrows = 2L, ncols = 3L, nlyr = bands,
                xmin = 0, xmax = 3, ymin = 0, ymax = 2, crs = "EPSG:4326")
            band <- rep(seq_len(bands), each = 6L)
            cell <- rep(seq_len(6L), times = bands)
            terra::values(x) <- as.numeric(band * 40L + cell)
            x
        }
        write_error <- function(expr) {
            error <- tryCatch(expr, error = identity)
            stopifnot(inherits(error, "error"))
            conditionMessage(error)
        }
        stored_layers <- function() {
            DBI::dbGetQuery(conn, paste(
                "SELECT table_name FROM main.gpkg_contents",
                "ORDER BY table_name"))$table_name
        }
        check_raster <- function(actual, reference) {
            stopifnot(inherits(actual, "SpatRaster"), !any(terra::inMemory(actual)),
                identical(terra::nlyr(actual), terra::nlyr(reference)),
                identical(as.numeric(terra::values(actual)),
                    as.numeric(terra::values(reference))),
                identical(as.vector(terra::ext(actual)), as.vector(terra::ext(reference))),
                terra::same.crs(actual, reference))
        }
        check_seed <- function() {
            check_raster(terra::rast(conn, layer = "seed"), seed)
            stopifnot(identical(terra::nlyr(terra::rast(conn, layer = "seed")), 1))
        }

        before <- unname(tools::md5sum(path))
        check_seed()
        stopifnot(identical(stored_layers(), "seed"), DBI::dbIsValid(conn))

        rejections <- list(
            list(attempt = function() terra::writeRaster(make_int1u(4L), conn,
                    layer = "invaliddefault"),
                expected = "Use a single-band raster for datatype 'FLT4S'; multiple bands require 'INT1U'."),
            list(attempt = function() terra::writeRaster(make_int1u(2L), conn,
                    layer = "invalidint2s", datatype = "INT2S"),
                expected = "Use a single-band raster for datatype 'INT2S'; multiple bands require 'INT1U'."),
            list(attempt = function() terra::writeRaster(make_int1u(2L), conn,
                    layer = "invalidint2u", datatype = "INT2U"),
                expected = "Use a single-band raster for datatype 'INT2U'; multiple bands require 'INT1U'."),
            list(attempt = function() terra::writeRaster(make_int1u(5L), conn,
                    layer = "invalidint1u", datatype = "INT1U"),
                expected = "Use 1 to 4 bands for datatype 'INT1U'.")
        )
        for (rejection in rejections) {
            stopifnot(identical(write_error(rejection$attempt()),
                    rejection$expected),
                identical(unname(tools::md5sum(path)), before),
                identical(stored_layers(), "seed"),
                DBI::dbIsValid(conn))
            check_seed()
        }

        DBI::dbExecute(conn, "CREATE TEMP TABLE gpkg_metadata (irrelevant INTEGER)")
        DBI::dbExecute(conn,
            "CREATE TEMP TABLE gpkg_metadata_reference (irrelevant INTEGER)")

        expected_layers <- "seed"
        for (bands in seq_len(4L)) {
            expected <- make_int1u(bands)
            layer <- if (bands == 4L) "multiband" else paste0("int1u_", bands)
            written <- terra::writeRaster(expected, conn, layer = layer,
                datatype = "INT1U")
            expected_layers <- sort(c(expected_layers, layer))
            layers <- stored_layers()
            stopifnot(identical(layers, expected_layers),
                identical(unname(tools::md5sum(path)) != before, TRUE),
                DBI::dbIsValid(conn))
            check_raster(written, expected)
            readback <- terra::rast(conn, layer = layer)
            stopifnot(identical(terra::nlyr(readback), as.numeric(bands)),
                identical(terra::datatype(readback), rep("INT1U", bands)))
            check_raster(readback, expected)
            for (band in seq_len(bands)) {
                stopifnot(identical(
                    as.numeric(terra::values(readback[[band]])),
                    as.numeric(terra::values(expected[[band]]))))
            }
            check_seed()
        }

        for (dt in c("INT2S", "INT2U")) {
            single <- terra::rast(nrows = 2L, ncols = 3L, xmin = 0, xmax = 3,
                ymin = 0, ymax = 2, crs = "EPSG:4326",
                vals = if (dt == "INT2S") -2L:3L else 1001L:1006L)
            dt_layer <- paste0("single_", tolower(dt))
            written_dt <- terra::writeRaster(single, conn, layer = dt_layer,
                datatype = dt)
            read_dt <- terra::rast(conn, layer = dt_layer)
            check_raster(written_dt, single)
            check_raster(read_dt, single)
        }
        band_count_rows <- DBI::dbGetQuery(conn, paste(
            "SELECT r.table_name, m.metadata",
            "FROM main.gpkg_metadata_reference r",
            "JOIN main.gpkg_metadata m ON r.md_file_id = m.id",
            "WHERE m.md_standard_uri = 'http://gdal.org'",
            "AND m.metadata LIKE '%key=\"BAND_COUNT\"%'",
            "ORDER BY r.table_name"))
        stopifnot(identical(band_count_rows$table_name,
            c("int1u_1", "int1u_2", "int1u_3")))
        check_seed()
        stopifnot(DBI::dbIsValid(conn))
        message("GeoPackage raster append and rejection assertions passed.")
    })

    local({
        write_error <- function(expr) {
            error <- tryCatch(expr, error = identity)
            stopifnot(inherits(error, "error"))
            conditionMessage(error)
        }

        directory <- tempfile("geopackage zero tile write ")
        dir.create(directory)
        on.exit(unlink(directory, recursive = TRUE))
        path <- file.path(directory, "zero_tile_write.gpkg")

        seed <- terra::rast(nrows = 2L, ncols = 3L, xmin = 0, xmax = 3,
            ymin = 0, ymax = 2, crs = "EPSG:4326", vals = seq_len(6L))
        terra::writeRaster(seed, path, filetype = "GPKG", datatype = "FLT4S",
            gdal = "RASTER_TABLE=seed")
        terra::writeRaster(seed, path, filetype = "GPKG", datatype = "FLT4S",
            gdal = c("RASTER_TABLE=broken_empty", "APPEND_SUBDATASET=YES"))

        conn <- DBI::dbConnect(RSQLite::SQLite(), path)
        on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
        DBI::dbExecute(conn, "DELETE FROM main.broken_empty")

        all_na <- terra::rast(nrows = 2L, ncols = 3L, xmin = 0, xmax = 3,
            ymin = 0, ymax = 2, crs = "EPSG:4326", vals = NA_real_)
        stopifnot(
            grepl("already exists", write_error(
                terra::writeRaster(seed, conn, layer = "broken_empty"))),
            grepl("contains no tiles|empty or incomplete", write_error(
                terra::rast(conn, layer = "broken_empty"))),
            grepl("contains no tiles|empty or incomplete", write_error(
                terra::writeRaster(all_na, conn, layer = "all_na_flt"))),
            grepl("contains no tiles|empty or incomplete", write_error(
                terra::rast(conn, layer = "all_na_flt"))),
            identical(as.numeric(terra::values(terra::rast(conn, layer = "seed"))),
                as.numeric(terra::values(seed))),
            DBI::dbIsValid(conn)
        )
        if ("gpkg_metadata_reference" %in% DBI::dbListTables(conn) &&
            "gpkg_metadata" %in% DBI::dbListTables(conn)) {
            meta_rows <- DBI::dbGetQuery(conn, paste(
                "SELECT r.table_name FROM main.gpkg_metadata_reference r",
                "JOIN main.gpkg_metadata m ON r.md_file_id = m.id",
                "WHERE r.table_name = 'all_na_flt'",
                "AND m.metadata LIKE '%key=\"BAND_COUNT\"%'"))
            stopifnot(nrow(meta_rows) == 0L)
        }
        message("GeoPackage 0-tile write rejection assertions passed.")
    })

    local({
        write_error <- function(expr) {
            error <- tryCatch(expr, error = identity)
            stopifnot(inherits(error, "error"))
            conditionMessage(error)
        }

        directory <- tempfile("geopackage-lock-race-")
        dir.create(directory)
        on.exit(unlink(directory, recursive = TRUE))
        path <- file.path(directory, "race.gpkg")
        lock_dir <- paste0(path, ".terradbi.lock")

        seed <- terra::rast(nrows = 2L, ncols = 3L, xmin = 0, xmax = 3,
            ymin = 0, ymax = 2, crs = "EPSG:4326", vals = seq_len(6L))
        terra::writeRaster(seed, path, filetype = "GPKG", datatype = "FLT4S",
            gdal = "RASTER_TABLE=seed")

        # Residual GDAL lock error surfaced with package-level message and lock cleanup
        conn <- DBI::dbConnect(RSQLite::SQLite(), path)
        on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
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
                terra::writeRaster(seed, conn, layer = "locked_write")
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
            identical(as.numeric(terra::values(terra::rast(conn, layer = "seed"))),
                as.numeric(terra::values(seed))),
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
            "x <- terra::rast(nrows = 2L, ncols = 3L, nlyr = 2L,",
            "    xmin = 0, xmax = 3, ymin = 0, ymax = 2, crs = 'EPSG:4326')",
            "terra::values(x) <- as.numeric(offset + seq_len(12L))",
            "writeLines('ready', ready_path)",
            "deadline <- proc.time()[['elapsed']] + 10",
            "while (!file.exists(go_path)) {",
            "    if (proc.time()[['elapsed']] >= deadline) {",
            "        stop('Timed out waiting for go signal', call. = FALSE)",
            "    }",
            "    Sys.sleep(0.01)",
            "}",
            "res <- tryCatch({",
            "    r <- terra::writeRaster(x, conn, layer = 'raced_layer', datatype = 'INT1U')",
            "    list(status = 'ok', offset = offset, values = as.numeric(terra::values(r)))",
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

        expected_winner <- terra::rast(nrows = 2L, ncols = 3L, nlyr = 2L,
            xmin = 0, xmax = 3, ymin = 0, ymax = 2, crs = "EPSG:4326")
        terra::values(expected_winner) <- as.numeric(winner$offset + seq_len(12L))
        stopifnot(identical(winner$values, as.numeric(terra::values(expected_winner))))

        readback <- terra::rast(conn, layer = "raced_layer")
        stopifnot(
            identical(
                DBI::dbGetQuery(conn,
                    "SELECT table_name FROM main.gpkg_contents ORDER BY table_name")$table_name,
                c("raced_layer", "seed")
            ),
            identical(terra::nlyr(readback), 2),
            identical(terra::datatype(readback), c("INT1U", "INT1U")),
            identical(as.numeric(terra::values(readback)),
                as.numeric(terra::values(expected_winner))),
            identical(as.vector(terra::ext(readback)),
                as.vector(terra::ext(expected_winner))),
            terra::same.crs(readback, expected_winner),
            identical(as.numeric(terra::values(terra::rast(conn, layer = "seed"))),
                as.numeric(terra::values(seed))),
            DBI::dbIsValid(conn)
        )
        meta_rows <- DBI::dbGetQuery(conn, paste(
            "SELECT r.table_name FROM main.gpkg_metadata_reference r",
            "JOIN main.gpkg_metadata m ON r.md_file_id = m.id",
            "WHERE r.table_name = 'raced_layer'",
            "AND m.md_standard_uri = 'http://gdal.org'",
            "AND m.metadata LIKE '%key=\"BAND_COUNT\"%'"))
        stopifnot(nrow(meta_rows) == 1L)
        message("GeoPackage concurrent write race assertions passed.")
    })
} else {
    message("Skipping GeoPackage raster write assertions: RSQLite is unavailable.")
}
