ordinary <- terra::rast(nrows = 2L, ncols = 2L, xmin = 0, xmax = 2,
    ymin = 0, ymax = 2, crs = "EPSG:4326", vals = 1:4)
library(terradbi)
ordinary_after <- terra::rast(nrows = 2L, ncols = 2L, xmin = 0, xmax = 2,
    ymin = 0, ymax = 2, crs = "EPSG:4326", vals = 1:4)
stopifnot(
    identical(as.numeric(terra::values(ordinary_after)),
        as.numeric(terra::values(ordinary))),
    terra::same.crs(ordinary_after, ordinary)
)

if (requireNamespace("RSQLite", quietly = TRUE)) {
    local({
        to_geotiff_blob <- function(raster) {
            tmp <- tempfile(fileext = ".tif")
            on.exit(unlink(tmp), add = TRUE)
            terra::writeRaster(raster, tmp, datatype = "FLT8S",
                overwrite = TRUE)
            readBin(tmp, "raw", file.info(tmp)$size)
        }

        read_error <- function(expr) {
            error <- tryCatch(expr, error = identity)
            stopifnot(inherits(error, "error"))
            conditionMessage(error)
        }

        expected1 <- terra::rast(nrows = 3L, ncols = 4L, nlyr = 2L,
            xmin = -10, xmax = 10, ymin = 20, ymax = 40, crs = "EPSG:4326")
        terra::values(expected1) <- c(
            1, NA_real_, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12,
            101, 102, 103, NA_real_, 105, 106, 107, 108, 109, 110, 111, 112
        )

        expected2 <- terra::rast(nrows = 2L, ncols = 2L, nlyr = 1L,
            xmin = 1000, xmax = 2000, ymin = 3000, ymax = 4000,
            crs = "EPSG:3857", vals = c(25.5, -3.25, NA_real_, 99))

        blob1 <- to_geotiff_blob(expected1)
        blob2 <- to_geotiff_blob(expected2)

        # Single-row and multi-row in-memory reads remain valid after disconnect
        conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        DBI::dbExecute(conn,
            "CREATE TABLE rasters (id INTEGER, label TEXT, img BLOB)")
        DBI::dbExecute(conn, "INSERT INTO rasters VALUES (?, ?, ?)",
            params = list(1:2, c("first", "second"), list(blob1, blob2)))

        single <- terra::rast(conn,
            query = "SELECT id, label, img FROM rasters WHERE id = 1")
        collection <- terra::rast(conn,
            query = "SELECT id, img FROM rasters ORDER BY id DESC")
        stopifnot(DBI::dbIsValid(conn))
        DBI::dbDisconnect(conn)

        assert_matches <- function(actual, expected) {
            actual_vals <- as.numeric(terra::values(actual))
            expected_vals <- as.numeric(terra::values(expected))
            stopifnot(
                inherits(actual, "SpatRaster"),
                all(terra::inMemory(actual)),
                identical(terra::nlyr(actual), terra::nlyr(expected)),
                identical(as.vector(terra::ext(actual)),
                    as.vector(terra::ext(expected))),
                terra::same.crs(actual, expected),
                identical(is.na(actual_vals), is.na(expected_vals)),
                identical(actual_vals[!is.na(actual_vals)],
                    expected_vals[!is.na(expected_vals)])
            )
        }

        assert_matches(single, expected1)
        stopifnot(
            inherits(collection, "SpatRasterCollection"),
            length(collection) == 2L
        )
        assert_matches(collection[1L], expected2)
        assert_matches(collection[2L], expected1)

        # Error branches
        err_conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        on.exit(DBI::dbDisconnect(err_conn), add = TRUE)
        DBI::dbExecute(err_conn,
            "CREATE TABLE rasters (id INTEGER, label TEXT, img BLOB)")
        DBI::dbExecute(err_conn, "INSERT INTO rasters VALUES (?, ?, ?)",
            params = list(
                1:4,
                c("valid", "null_blob", "empty_blob", "corrupt_blob"),
                list(blob1, NULL, raw(), as.raw(1:8))
            ))

        bad_sql <- "SELECT * FROM missing_table"
        dbi_error <- tryCatch(DBI::dbGetQuery(err_conn, bad_sql),
            error = conditionMessage)

        stopifnot(
            grepl("0 rows", read_error(
                terra::rast(err_conn,
                    query = "SELECT id, img FROM rasters WHERE 0"))),
            grepl("row 1: SQL NULL", read_error(
                terra::rast(err_conn,
                    query = "SELECT img FROM rasters WHERE id = 2"))),
            grepl("row 2: SQL NULL", read_error(
                terra::rast(err_conn,
                    query = "SELECT img FROM rasters WHERE id IN (1, 2) ORDER BY id"))),
            grepl("row 1: expected a nonempty raw raster BLOB", read_error(
                terra::rast(err_conn,
                    query = "SELECT img FROM rasters WHERE id = 3"))),
            grepl("row 1: cannot decode raster BLOB", read_error(
                terra::rast(err_conn,
                    query = "SELECT img FROM rasters WHERE id = 4"))),
            grepl("found 0", read_error(
                terra::rast(err_conn,
                    query = "SELECT id, label FROM rasters WHERE id = 1"))),
            grepl("found 0", read_error(
                terra::rast(err_conn,
                    query = "SELECT NULL AS img"))),
            grepl("found 2", read_error(
                terra::rast(err_conn,
                    query = "SELECT img, img AS img2 FROM rasters WHERE id = 1"))),
            grepl("Supply exactly one of 'layer' or 'query'", read_error(
                terra::rast(err_conn, layer = "rasters",
                    query = "SELECT img FROM rasters WHERE id = 1"))),
            grepl("Supply a single", read_error(terra::rast(err_conn))),
            identical(
                read_error(terra::rast(err_conn, query = bad_sql)),
                dbi_error
            ),
            DBI::dbIsValid(err_conn)
        )

        for (bad_query in list("", NA_character_,
            c("SELECT 1", "SELECT 2"), 1L, NULL)) {
            stopifnot(grepl("Supply a single SQL statement in 'query'",
                read_error(terra::rast(err_conn, query = bad_query))))
        }

        message("Raster query assertions passed.")
    })
} else {
    message("Skipping raster query assertions: RSQLite is unavailable.")
}
