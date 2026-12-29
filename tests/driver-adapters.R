library(DBI)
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
        stop("Expected error matching '", pattern, "', got: ", msg, call. = FALSE)
    }
    invisible(msg)
}

# 1. Mock tests for validation, duckdb_ensure_spatial() failure, and postgis_layer()
local({
    methods::setClass("TerradbiMockAdapterConn",
        slots = c(state = "environment"),
        contains = "DBIConnection"
    )
    on.exit(methods::removeClass("TerradbiMockAdapterConn"), add = TRUE)

    methods::setMethod("dbIsValid", "TerradbiMockAdapterConn",
        function(dbObj, ...) isTRUE(dbObj@state$valid)
    )
    methods::setMethod("dbExecute",
        methods::signature(conn = "TerradbiMockAdapterConn", statement = "character"),
        function(conn, statement, ...) {
            conn@state$executed <- c(conn@state$executed, statement)
            if (isTRUE(conn@state$fail_execute)) {
                stop("Extension 'spatial' not found locally.", call. = FALSE)
            }
            0L
        }
    )
    methods::setMethod("dbGetQuery",
        methods::signature(conn = "TerradbiMockAdapterConn", statement = "character"),
        function(conn, statement, ...) {
            conn@state$query_handler(statement)
        }
    )
    methods::setMethod("dbListFields",
        methods::signature(conn = "TerradbiMockAdapterConn", name = "character"),
        function(conn, name, ...) {
            key <- paste0("public.", name)
            conn@state$fields[[key]]
        }
    )
    methods::setMethod("dbListFields",
        methods::signature(conn = "TerradbiMockAdapterConn", name = "Id"),
        function(conn, name, ...) {
            parts <- name@name
            schema <- if ("schema" %in% names(parts)) parts[["schema"]] else "public"
            key <- paste0(schema, ".", parts[["table"]])
            conn@state$fields[[key]]
        }
    )

    make_mock <- function(valid = TRUE, fail_execute = FALSE,
                          query_handler = NULL, fields = list()) {
        st <- new.env(parent = emptyenv())
        st$valid <- valid
        st$fail_execute <- fail_execute
        st$executed <- character()
        st$query_handler <- query_handler
        st$fields <- fields
        methods::new("TerradbiMockAdapterConn", state = st)
    }

    # Connection and argument validation
    closed_conn <- make_mock(valid = FALSE)
    expect_error_match(terradbi:::duckdb_ensure_spatial(closed_conn),
        "open DuckDB DBI connection")
    expect_error_match(terradbi:::duckdb_ensure_spatial("not_a_conn"),
        "open DuckDB DBI connection")
    expect_error_match(terradbi:::duckdb_layer(closed_conn, "pts"),
        "open DuckDB DBI connection")
    expect_error_match(terradbi:::postgis_layer(closed_conn, "pts"),
        "open PostGIS DBI connection")

    open_conn <- make_mock(valid = TRUE)
    for (bad_layer in list("", NA_character_, c("a", "b"), 1L, ".pts", "pts.",
        "a.b.c", "   ")) {
        expect_error_match(terradbi:::duckdb_layer(open_conn, bad_layer),
            "single layer name")
        expect_error_match(terradbi:::postgis_layer(open_conn, bad_layer),
            "single layer name")
    }

    # duckdb_ensure_spatial() fails cleanly and never runs INSTALL spatial
    fail_conn <- make_mock(valid = TRUE, fail_execute = TRUE)
    expect_error_match(terradbi:::duckdb_ensure_spatial(fail_conn),
        "Install it first.*INSTALL spatial")
    stopifnot(
        identical(fail_conn@state$executed, "LOAD spatial"),
        !any(grepl("INSTALL", fail_conn@state$executed, ignore.case = TRUE))
    )

    # PostGIS mock connection tests
    pg_handler <- function(sql) {
        if (grepl("FROM pg_catalog.pg_extension", sql, fixed = TRUE)) {
            return(data.frame(schema = character()))
        }
        if (grepl("FROM geometry_columns", sql, fixed = TRUE)) {
            if (grepl("f_table_schema = current_schema\\(\\) AND f_table_name = 'pts'", sql)) {
                return(data.frame(geom = "geom", srid = 4326L, stringsAsFactors = FALSE))
            }
            if (grepl("f_table_schema = 'analytics' AND f_table_name = 'parcels'", sql)) {
                return(data.frame(geom = "wkb_geometry", srid = 3857L, stringsAsFactors = FALSE))
            }
            if (grepl("f_table_schema = current_schema\\(\\) AND f_table_name = 'nosrid'", sql)) {
                return(data.frame(geom = "geom", srid = 0L, stringsAsFactors = FALSE))
            }
            if (grepl("f_table_schema = current_schema\\(\\) AND f_table_name = 'nasrid'", sql)) {
                return(data.frame(geom = "geom", srid = NA_integer_, stringsAsFactors = FALSE))
            }
            if (grepl("f_table_schema = current_schema\\(\\) AND f_table_name = 'multi'", sql)) {
                return(data.frame(geom = c("geom1", "geom2"), srid = c(4326L, 3857L),
                    stringsAsFactors = FALSE))
            }
            if (grepl("f_table_schema = current_schema\\(\\) AND f_table_name = 'mixed_spatial'", sql)) {
                return(data.frame(geom = "geom", srid = 3857L, stringsAsFactors = FALSE))
            }
            return(data.frame(geom = character(), srid = integer(), stringsAsFactors = FALSE))
        }
        if (grepl("FROM geography_columns", sql, fixed = TRUE)) {
            if (grepl("f_table_schema = 'global' AND f_table_name = 'tracks'", sql)) {
                return(data.frame(geom = "geog", srid = 4326L, stringsAsFactors = FALSE))
            }
            if (grepl("f_table_schema = current_schema\\(\\) AND f_table_name = 'mixed_spatial'", sql)) {
                return(data.frame(geom = "geog", srid = 4326L, stringsAsFactors = FALSE))
            }
            return(data.frame(geom = character(), srid = integer(), stringsAsFactors = FALSE))
        }
        stop("Unexpected SQL in PostGIS mock: ", sql, call. = FALSE)
    }

    pg_conn <- make_mock(
        valid = TRUE,
        query_handler = pg_handler,
        fields = list(
            "public.pts" = c("id", "name", "geom"),
            "analytics.parcels" = c("parcel_id", "wkb_geometry", "area"),
            "public.nosrid" = c("id", "geom"),
            "public.nasrid" = c("id", "geom"),
            "public.multi" = c("id", "geom1", "geom2", "label"),
            "public.mixed_spatial" = c("id", "geom", "geog", "label"),
            "global.tracks" = c("track_id", "geog", "vessel")
        )
    )

    pg_pts <- terradbi:::postgis_layer(pg_conn, "pts")
    stopifnot(
        identical(pg_pts$geom, "geom"),
        identical(pg_pts$crs, "EPSG:4326"),
        identical(pg_pts$query,
            'SELECT "id", "name", ST_AsEWKB("geom") AS "geom" FROM "pts"')
    )

    pg_parcels <- terradbi:::postgis_layer(pg_conn, "analytics.parcels")
    stopifnot(
        identical(pg_parcels$geom, "wkb_geometry"),
        identical(pg_parcels$crs, "EPSG:3857"),
        identical(pg_parcels$query,
            'SELECT "parcel_id", ST_AsEWKB("wkb_geometry") AS "wkb_geometry", "area" FROM "analytics"."parcels"')
    )

    stopifnot(
        identical(terradbi:::postgis_layer(pg_conn, "nosrid")$crs, ""),
        identical(terradbi:::postgis_layer(pg_conn, "nasrid")$crs, "")
    )

    pg_geog <- terradbi:::postgis_layer(pg_conn, "global.tracks")
    stopifnot(
        identical(pg_geog$geom, "geog"),
        identical(pg_geog$crs, "EPSG:4326"),
        identical(pg_geog$query,
            'SELECT "track_id", ST_AsEWKB(CAST("geog" AS geometry)) AS "geog", "vessel" FROM "global"."tracks"')
    )

    expect_error_match(terradbi:::postgis_layer(pg_conn, "multi"),
        "multiple geometry columns.*Specify 'geom'")
    expect_error_match(terradbi:::postgis_layer(pg_conn, "multi", geom = "missing"),
        "not a geometry column")
    pg_multi <- terradbi:::postgis_layer(pg_conn, "multi", geom = "geom2")
    stopifnot(
        identical(pg_multi$geom, "geom2"),
        identical(pg_multi$crs, "EPSG:3857"),
        identical(pg_multi$query,
            'SELECT "id", ST_AsEWKB("geom2") AS "geom2", "label" FROM "multi"')
    )

    expect_error_match(terradbi:::postgis_layer(pg_conn, "mixed_spatial"),
        "multiple geometry columns.*Specify 'geom'")
    pg_mixed_geom <- terradbi:::postgis_layer(pg_conn, "mixed_spatial", geom = "geom")
    stopifnot(
        identical(pg_mixed_geom$geom, "geom"),
        identical(pg_mixed_geom$crs, "EPSG:3857"),
        identical(pg_mixed_geom$query,
            'SELECT "id", ST_AsEWKB("geom") AS "geom", "label" FROM "mixed_spatial"')
    )
    pg_mixed_geog <- terradbi:::postgis_layer(pg_conn, "mixed_spatial", geom = "geog")
    stopifnot(
        identical(pg_mixed_geog$geom, "geog"),
        identical(pg_mixed_geog$crs, "EPSG:4326"),
        identical(pg_mixed_geog$query,
            'SELECT "id", ST_AsEWKB(CAST("geog" AS geometry)) AS "geog", "label" FROM "mixed_spatial"')
    )

    expect_error_match(terradbi:::postgis_layer(pg_conn, "missing_table"),
        "registered PostGIS layer")
})

# 2. Live DuckDB + spatial integration tests (skip gracefully if unavailable)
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

        stopifnot(isTRUE(terradbi:::duckdb_ensure_spatial(conn)))
        stopifnot(isTRUE(terradbi:::duckdb_ensure_spatial(conn)))

        DBI::dbExecute(conn, "CREATE TABLE pts (id INTEGER, label VARCHAR, geom GEOMETRY)")
        DBI::dbExecute(conn, "INSERT INTO pts VALUES (1, 'alpha', ST_Point(10, 20))")

        meta <- terradbi:::duckdb_layer(conn, "pts")
        stopifnot(
            identical(meta$geom, "geom"),
            identical(meta$crs, "")
        )
        res <- DBI::dbGetQuery(conn, meta$query)
        stopifnot(
            identical(names(res), c("id", "label", "geom")),
            identical(res$id, 1L),
            identical(res$label, "alpha"),
            is.list(res$geom),
            is.raw(res$geom[[1L]])
        )

        DBI::dbExecute(conn, "CREATE SCHEMA geo")
        DBI::dbExecute(conn, "CREATE TABLE geo.lines (fid INTEGER, shape GEOMETRY, note VARCHAR)")
        DBI::dbExecute(conn, "INSERT INTO geo.lines VALUES (7, ST_GeomFromText('LINESTRING (0 0, 1 1)'), 'seg')")

        schema_meta <- terradbi:::duckdb_layer(conn, "geo.lines")
        stopifnot(
            identical(schema_meta$geom, "shape"),
            identical(schema_meta$crs, "")
        )
        schema_res <- DBI::dbGetQuery(conn, schema_meta$query)
        stopifnot(
            identical(names(schema_res), c("fid", "shape", "note")),
            identical(schema_res$fid, 7L),
            identical(schema_res$note, "seg"),
            is.raw(schema_res$shape[[1L]])
        )

        DBI::dbExecute(conn, "CREATE VIEW v_pts AS SELECT id, geom FROM pts")
        view_meta <- terradbi:::duckdb_layer(conn, "v_pts")
        view_res <- DBI::dbGetQuery(conn, view_meta$query)
        stopifnot(identical(names(view_res), c("id", "geom")), nrow(view_res) == 1L)

        DBI::dbExecute(conn, "CREATE TABLE plain_tbl (id INTEGER, val VARCHAR)")
        DBI::dbExecute(conn, "CREATE TABLE two_geoms (id INTEGER, g1 GEOMETRY, g2 GEOMETRY, tag VARCHAR)")
        DBI::dbExecute(conn, "INSERT INTO two_geoms VALUES (3, ST_Point(0, 0), ST_Point(5, 6), 'second')")

        expect_error_match(terradbi:::duckdb_layer(conn, "absent_tbl"),
            "was not found")
        expect_error_match(terradbi:::duckdb_layer(conn, "plain_tbl"),
            "has no geometry column")
        expect_error_match(terradbi:::duckdb_layer(conn, "two_geoms"),
            "multiple geometry columns.*Specify 'geom'")
        expect_error_match(terradbi:::duckdb_layer(conn, "two_geoms", geom = "tag"),
            "not a geometry column")

        disambig <- terradbi:::duckdb_layer(conn, "two_geoms", geom = "g2")
        stopifnot(identical(disambig$geom, "g2"))
        disambig_res <- DBI::dbGetQuery(conn, disambig$query)
        stopifnot(
            identical(names(disambig_res), c("id", "g2", "tag")),
            identical(disambig_res$id, 3L),
            identical(disambig_res$tag, "second"),
            is.raw(disambig_res$g2[[1L]])
        )
    })
} else {
    message("Skipping live DuckDB adapter assertions: duckdb or spatial extension is unavailable.")
}
