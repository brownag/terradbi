library(DBI)
library(terradbi)

write_error <- function(expr) {
    error <- tryCatch(expr, error = identity)
    stopifnot(inherits(error, "error"))
    conditionMessage(error)
}

# 1. Mock validation tests (no duckdb package required)
local({
    methods::setClass("duckdb_connection",
        slots = c(state = "environment"),
        contains = "DBIConnection"
    )
    on.exit(methods::removeClass("duckdb_connection"), add = TRUE)

    methods::setMethod("dbIsValid", "duckdb_connection",
        function(dbObj, ...) isTRUE(dbObj@state$valid)
    )
    on.exit(methods::removeMethod("dbIsValid", "duckdb_connection"),
        add = TRUE, after = FALSE)
    methods::setMethod("dbExecute",
        methods::signature(conn = "duckdb_connection", statement = "character"),
        function(conn, statement, ...) {
            conn@state$executed <- c(conn@state$executed, statement)
            if (isTRUE(conn@state$fail_execute)) {
                stop("Extension 'spatial' not found locally.", call. = FALSE)
            }
            0L
        }
    )
    on.exit(methods::removeMethod("dbExecute",
        methods::signature(conn = "duckdb_connection", statement = "character")),
        add = TRUE, after = FALSE)

    make_mock_duck <- function(valid = TRUE, fail_execute = FALSE) {
        st <- new.env(parent = emptyenv())
        st$valid <- valid
        st$fail_execute <- fail_execute
        st$executed <- character()
        methods::new("duckdb_connection", state = st)
    }

    sample_vec <- terra::vect(c("POINT (1 2)", "POINT (3 4)"),
        crs = "EPSG:4326")
    sample_vec$label <- c("a", "b")

    open_mock <- make_mock_duck(valid = TRUE, fail_execute = TRUE)
    for (bad_layer in list("", NA_character_, c("a", "b"), 1L, NULL,
        ".pts", "pts.", "a.b.c", "   ")) {
        stopifnot(grepl("single layer name",
            write_error(terra::writeVector(sample_vec, open_mock,
                layer = bad_layer))))
    }
    stopifnot(grepl("single layer name",
        write_error(terra::writeVector(sample_vec, open_mock))))

    for (bad_overwrite in list(NA, c(TRUE, FALSE), "TRUE", 1L, NULL)) {
        stopifnot(grepl("Supply TRUE or FALSE for 'overwrite'",
            write_error(terra::writeVector(sample_vec, open_mock,
                layer = "pts", overwrite = bad_overwrite))))
    }

    closed_mock <- make_mock_duck(valid = FALSE)
    stopifnot(grepl("open DuckDB DBI connection",
        write_error(terra::writeVector(sample_vec, closed_mock,
            layer = "pts"))))

    stopifnot(grepl("Install it first.*INSTALL spatial",
        write_error(terra::writeVector(sample_vec, open_mock,
            layer = "pts"))))
    stopifnot(
        identical(open_mock@state$executed, "LOAD spatial"),
        !any(grepl("INSTALL", open_mock@state$executed, ignore.case = TRUE))
    )
})

# 2. Live DuckDB + spatial write/read-back tests (skip gracefully if unavailable)
duckdb_spatial_available <- function() {
    if (!requireNamespace("duckdb", quietly = TRUE)) {
        return(FALSE)
    }
    con <- tryCatch(DBI::dbConnect(duckdb::duckdb()), error = function(e) NULL)
    if (is.null(con)) {
        return(FALSE)
    }
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    tryCatch({
        DBI::dbExecute(con, "LOAD spatial")
        TRUE
    }, error = function(e) FALSE)
}

if (duckdb_spatial_available()) {
    local({
        conn <- DBI::dbConnect(duckdb::duckdb())
        on.exit(DBI::dbDisconnect(conn, shutdown = TRUE), add = TRUE)

        read_duck_layer <- function(layer, geom = NULL) {
            meta <- terradbi:::duckdb_layer(conn, layer, geom = geom)
            terra::vect(conn, query = meta$query, geom = meta$geom,
                crs = meta$crs)
        }

        check_vector <- function(actual, reference, key = NULL) {
            stopifnot(
                inherits(actual, "SpatVector"),
                nrow(actual) == nrow(reference),
                identical(terra::geomtype(actual), terra::geomtype(reference))
            )
            if (nrow(reference) == 0L) {
                return(invisible(TRUE))
            }
            if (!is.null(key)) {
                actual_df <- terra::values(actual)
                ref_df <- terra::values(reference)
                order <- match(ref_df[[key]], actual_df[[key]])
                stopifnot(!anyNA(order))
                actual <- actual[order]
                actual_df <- terra::values(actual)
                for (col in names(ref_df)) {
                    stopifnot(identical(actual_df[[col]], ref_df[[col]]))
                }
            }
            stopifnot(identical(terra::geom(actual), terra::geom(reference)))
            invisible(TRUE)
        }

        # Preserve an unrelated table across writes and overwrites
        DBI::dbExecute(conn, "CREATE TABLE other (id INTEGER, note VARCHAR)")
        DBI::dbExecute(conn, "INSERT INTO other VALUES (42, 'keep')")

        # Create layer with mixed attribute types
        pts <- terra::vect(c("POINT (10 20)", "POINT (30 40)"),
            crs = "EPSG:4326")
        pts$label <- c("alpha", "beta")
        pts$count <- c(1L, 2L)
        pts$score <- c(1.5, 2.5)
        pts$active <- c(TRUE, FALSE)

        vis <- withVisible(terra::writeVector(pts, conn, layer = "pts"))
        stopifnot(!vis$visible)
        check_vector(vis$value, pts, key = "label")
        check_vector(read_duck_layer("pts"), pts, key = "label")
        stopifnot(DBI::dbIsValid(conn))

        # Verify no leftover staging tables
        leftover <- DBI::dbGetQuery(conn, paste(
            "SELECT table_name FROM information_schema.tables",
            "WHERE table_name LIKE 'terradbi_wkb_%'"
        ))
        stopifnot(nrow(leftover) == 0L)

        # Collision rejection when overwrite = FALSE
        stopifnot(grepl("already exists",
            write_error(terra::writeVector(pts, conn, layer = "pts",
                overwrite = FALSE))))
        check_vector(read_duck_layer("pts"), pts, key = "label")

        # Replacement when overwrite = TRUE preserves other tables
        lines <- terra::vect(
            c("LINESTRING (0 0, 1 1)", "LINESTRING (2 2, 3 4)"),
            crs = "EPSG:4326"
        )
        lines$label <- c("l1", "l2")
        lines$weight <- c(3.25, 6.75)

        replaced <- terra::writeVector(lines, conn, layer = "pts",
            overwrite = TRUE)
        check_vector(replaced, lines, key = "label")
        check_vector(read_duck_layer("pts"), lines, key = "label")
        stopifnot(identical(
            DBI::dbGetQuery(conn, "SELECT id, note FROM other"),
            data.frame(id = 42L, note = "keep", stringsAsFactors = FALSE)
        ))

        # Creating a brand-new layer with overwrite = TRUE also works
        new_pt <- terra::vect("POINT (5 6)", crs = "EPSG:4326")
        new_pt$label <- "gamma"
        written_new <- terra::writeVector(new_pt, conn, layer = "pts_new",
            overwrite = TRUE)
        check_vector(written_new, new_pt, key = "label")
        check_vector(read_duck_layer("pts_new"), new_pt, key = "label")

        # Schema-qualified layer creation, collision rejection, and replacement
        DBI::dbExecute(conn, "CREATE SCHEMA analytics")
        polys <- terra::vect(
            "POLYGON ((0 0, 2 0, 2 2, 0 2, 0 0))",
            crs = "EPSG:4326"
        )
        polys$label <- "box"
        written_schema <- terra::writeVector(polys, conn,
            layer = "analytics.boxes")
        check_vector(written_schema, polys, key = "label")
        check_vector(read_duck_layer("analytics.boxes"), polys, key = "label")
        stopifnot(grepl("already exists",
            write_error(terra::writeVector(polys, conn,
                layer = "analytics.boxes", overwrite = FALSE))))
        replaced_schema <- terra::writeVector(pts, conn,
            layer = "analytics.boxes", overwrite = TRUE)
        check_vector(replaced_schema, pts, key = "label")
        check_vector(read_duck_layer("analytics.boxes"), pts, key = "label")

        # Zero-attribute SpatVector
        no_attr <- terra::vect(
            c("POLYGON ((0 0, 1 0, 1 1, 0 1, 0 0))",
              "POLYGON ((2 2, 3 2, 3 3, 2 3, 2 2))"),
            crs = "EPSG:4326"
        )
        written_no_attr <- terra::writeVector(no_attr, conn, layer = "no_attr")
        stopifnot(ncol(terra::values(written_no_attr)) == 0L)
        check_vector(written_no_attr, no_attr)
        check_vector(read_duck_layer("no_attr"), no_attr)

        # Attribute column named "geom" does not collide with geometry column
        geom_attr <- terra::vect(c("POINT (7 8)", "POINT (9 10)"),
            crs = "EPSG:4326")
        geom_attr$geom <- c(101L, 102L)
        geom_attr$label <- c("g1", "g2")
        written_geom_attr <- terra::writeVector(geom_attr, conn,
            layer = "geom_attr")
        check_vector(written_geom_attr, geom_attr, key = "label")
        check_vector(read_duck_layer("geom_attr"), geom_attr, key = "label")

        # Zero-row SpatVector (with attributes and without attributes)
        empty_with_attr <- pts[0]
        written_empty <- terra::writeVector(empty_with_attr, conn,
            layer = "empty_with_attr")
        stopifnot(
            nrow(written_empty) == 0L,
            identical(names(terra::values(written_empty)),
                names(terra::values(empty_with_attr)))
        )
        read_empty <- read_duck_layer("empty_with_attr")
        stopifnot(
            nrow(read_empty) == 0L,
            identical(names(terra::values(read_empty)),
                names(terra::values(empty_with_attr)))
        )

        empty_no_attr <- terra::vect()
        written_empty_no_attr <- terra::writeVector(empty_no_attr, conn,
            layer = "empty_no_attr")
        stopifnot(
            nrow(written_empty_no_attr) == 0L,
            ncol(terra::values(written_empty_no_attr)) == 0L
        )

        message("DuckDB vector write assertions passed.")
    })
} else {
    message("Skipping live DuckDB vector write assertions: duckdb or spatial extension is unavailable.")
}
