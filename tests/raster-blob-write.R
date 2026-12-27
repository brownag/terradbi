library(terradbi)

expect_error_match <- function(expr, pattern) {
    err <- tryCatch(
        {
            force(expr)
            NULL
        },
        error = identity
    )
    stopifnot(inherits(err, "error"))
    msg <- conditionMessage(err)
    if (!grepl(pattern, msg)) {
        stop("Expected error matching '", pattern, "', got: ", msg,
            call. = FALSE)
    }
    invisible(msg)
}

assert_raster_matches <- function(actual, expected) {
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

# Argument validation without requiring RSQLite
local({
    library(DBI)
    methods::setClass("TerradbiMockBlobConnection", contains = "DBIConnection")
    methods::setMethod("dbIsValid", "TerradbiMockBlobConnection",
        function(dbObj, ...) TRUE)
    on.exit({
        methods::removeMethod("dbIsValid", "TerradbiMockBlobConnection")
        methods::removeClass("TerradbiMockBlobConnection")
    }, add = TRUE)
    mock_conn <- methods::new("TerradbiMockBlobConnection")

    sample_rast <- terra::rast(nrows = 2L, ncols = 2L, xmin = 0, xmax = 2,
        ymin = 0, ymax = 2, crs = "EPSG:4326", vals = 1:4)

    for (bad_x in list(NULL, 1L, "not_a_raster",
        terra::vect("POINT (0 0)", crs = "EPSG:4326"))) {
        expect_error_match(
            writeRasterBlob(bad_x, mock_conn, "rasters"),
            "SpatRaster"
        )
    }
    expect_error_match(
        writeRasterBlob(conn = mock_conn, table = "rasters"),
        "SpatRaster"
    )

    for (bad_conn in list(NULL, "conn", 1L, list())) {
        expect_error_match(
            writeRasterBlob(sample_rast, bad_conn, "rasters"),
            "open DBI connection"
        )
    }
    expect_error_match(
        writeRasterBlob(sample_rast, table = "rasters"),
        "open DBI connection"
    )

    expect_error_match(
        writeRasterBlob(sample_rast, mock_conn),
        "'table'"
    )
    for (bad_str in list("", NA_character_, c("a", "b"), 1L, NULL)) {
        expect_error_match(
            writeRasterBlob(sample_rast, mock_conn, bad_str),
            "'table'"
        )
        expect_error_match(
            writeRasterBlob(sample_rast, mock_conn, "rasters",
                column = bad_str),
            "'column'"
        )
        expect_error_match(
            writeRasterBlob(sample_rast, mock_conn, "rasters",
                filetype = bad_str),
            "'filetype'"
        )
    }

    for (bad_flag in list(NA, c(TRUE, FALSE), logical(), 1L, "TRUE", NULL)) {
        expect_error_match(
            writeRasterBlob(sample_rast, mock_conn, "rasters",
                overwrite = bad_flag),
            "'overwrite'"
        )
        expect_error_match(
            writeRasterBlob(sample_rast, mock_conn, "rasters",
                append = bad_flag),
            "'append'"
        )
    }

    expect_error_match(
        writeRasterBlob(sample_rast, mock_conn, "rasters",
            overwrite = TRUE, append = TRUE),
        "both 'overwrite' and 'append'"
    )
})

if (requireNamespace("RSQLite", quietly = TRUE)) {
    local({
        # Closed connection rejection
        closed_conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        DBI::dbDisconnect(closed_conn)
        r0 <- terra::rast(nrows = 2L, ncols = 2L, xmin = 0, xmax = 2,
            ymin = 0, ymax = 2, crs = "EPSG:4326", vals = 1:4)
        expect_error_match(
            writeRasterBlob(r0, closed_conn, "rasters"),
            "open DBI connection"
        )

        # Round-trip tests on an in-memory SQLite connection
        conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        on.exit(DBI::dbDisconnect(conn), add = TRUE)

        r1 <- terra::rast(nrows = 3L, ncols = 4L, nlyr = 2L,
            xmin = -10, xmax = 10, ymin = 20, ymax = 40, crs = "EPSG:4326")
        terra::values(r1) <- c(
            1, NA_real_, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12,
            101, 102, 103, NA_real_, 105, 106, 107, 108, 109, 110, 111, 112
        )

        r2 <- terra::rast(nrows = 2L, ncols = 2L, nlyr = 1L,
            xmin = 1000, xmax = 2000, ymin = 3000, ymax = 4000,
            crs = "EPSG:3857", vals = c(25.5, -3.25, NA_real_, 99))

        r3 <- terra::rast(nrows = 2L, ncols = 3L, nlyr = 1L,
            xmin = 0, xmax = 6, ymin = 0, ymax = 4,
            crs = "EPSG:4326", vals = c(10, 20, 30, 40, 50, 60))

        # 1. Single-row write & return value + round-trip via terra::rast()
        ret <- writeRasterBlob(r1, conn, "blob_rasters", column = "img")
        stopifnot(identical(ret, "blob_rasters"), DBI::dbIsValid(conn))

        out1 <- terra::rast(conn, query = "SELECT img FROM blob_rasters")
        assert_raster_matches(out1, r1)

        # 2. Collision rejection when overwrite = FALSE && append = FALSE
        expect_error_match(
            writeRasterBlob(r2, conn, "blob_rasters", column = "img"),
            "exists"
        )
        stopifnot(
            identical(
                DBI::dbGetQuery(conn,
                    "SELECT COUNT(*) AS n FROM blob_rasters")$n,
                1L
            )
        )

        # 3. Multi-row append = TRUE returns SpatRasterCollection via rast()
        ret_append <- writeRasterBlob(r2, conn, "blob_rasters",
            column = "img", append = TRUE)
        stopifnot(identical(ret_append, "blob_rasters"))

        collection <- terra::rast(conn,
            query = "SELECT rowid, img FROM blob_rasters ORDER BY rowid")
        stopifnot(
            inherits(collection, "SpatRasterCollection"),
            length(collection) == 2L
        )
        assert_raster_matches(collection[1L], r1)
        assert_raster_matches(collection[2L], r2)

        # 4. overwrite = TRUE replaces table with new single row
        ret_overwrite <- writeRasterBlob(r3, conn, "blob_rasters",
            column = "rast_new", overwrite = TRUE)
        stopifnot(identical(ret_overwrite, "blob_rasters"))
        stopifnot(
            identical(
                DBI::dbGetQuery(conn,
                    "SELECT COUNT(*) AS n FROM blob_rasters")$n,
                1L
            ),
            identical(DBI::dbListFields(conn, "blob_rasters"), "rast_new")
        )
        out3 <- terra::rast(conn,
            query = "SELECT rast_new FROM blob_rasters")
        assert_raster_matches(out3, r3)

        # 5. Default column name ("rast") and non-alphanumeric column name
        writeRasterBlob(r0, conn, "default_col_tbl")
        stopifnot(identical(DBI::dbListFields(conn, "default_col_tbl"), "rast"))
        out0 <- terra::rast(conn, query = "SELECT rast FROM default_col_tbl")
        assert_raster_matches(out0, r0)

        writeRasterBlob(r0, conn, "weird_col_tbl", column = "my raster")
        stopifnot(
            identical(DBI::dbListFields(conn, "weird_col_tbl"), "my raster")
        )
        out_weird <- terra::rast(conn,
            query = 'SELECT "my raster" FROM weird_col_tbl')
        assert_raster_matches(out_weird, r0)

        message("Raster BLOB write assertions passed.")
    })
} else {
    message("Skipping RSQLite raster BLOB write assertions: RSQLite is unavailable.")
}
