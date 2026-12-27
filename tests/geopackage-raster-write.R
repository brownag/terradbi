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

        plain <- DBI::dbConnect(RSQLite::SQLite(), file.path(directory, "plain.sqlite"))
        on.exit(DBI::dbDisconnect(plain), add = TRUE, after = FALSE)
        memory <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        on.exit(DBI::dbDisconnect(memory), add = TRUE, after = FALSE)
        closed <- DBI::dbConnect(RSQLite::SQLite(), path)
        DBI::dbDisconnect(closed)
        for (invalid in list(plain, memory, closed)) {
            stopifnot(grepl("file-backed GeoPackage",
                write_error(terra::writeRaster(expected, invalid, layer = "third"))))
        }

        if (.Platform$OS.type != "windows") {
            colon_path <- file.path(directory, "colon:path.gpkg")
            stopifnot(file.copy(path, colon_path))
            colon <- DBI::dbConnect(RSQLite::SQLite(), colon_path)
            on.exit(DBI::dbDisconnect(colon), add = TRUE, after = FALSE)
            stopifnot(grepl("cannot contain a colon",
                write_error(terra::writeRaster(expected, colon, layer = "third"))),
                identical(unname(tools::md5sum(colon_path)), unname(before)))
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
} else {
    message("Skipping GeoPackage raster write assertions: RSQLite is unavailable.")
}
