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

point_wkb <- function(x, y) {
    c(as.raw(c(1, 1, 0, 0, 0)),
      writeBin(c(x, y), raw(), size = 8L, endian = "little"))
}

point_ewkb_srid <- function(x, y, srid = 4326L) {
    c(as.raw(c(1, 1, 0, 0, 0x20)),
      writeBin(as.integer(srid), raw(), size = 4L, endian = "little"),
      writeBin(c(x, y), raw(), size = 8L, endian = "little"))
}

point_z_ewkb_srid <- function(x, y, z, srid = 4326L) {
    c(as.raw(c(1, 1, 0, 0, 0xA0)),
      writeBin(as.integer(srid), raw(), size = 4L, endian = "little"),
      writeBin(c(x, y, z), raw(), size = 8L, endian = "little"))
}

to_hex <- function(raw_vec) {
    paste(sprintf("%02x", as.integer(raw_vec)), collapse = "")
}

# 1. Unsupported DBIConnection rejection
local({
    methods::setClass("TerradbiUnsupportedConn", contains = "DBIConnection")
    on.exit(methods::removeClass("TerradbiUnsupportedConn"), add = TRUE)
    conn <- methods::new("TerradbiUnsupportedConn")

    expect_error_match(
        terra::vect(conn, layer = "pts"),
        "Unsupported connection class 'TerradbiUnsupportedConn' for named layers"
    )
    expect_error_match(
        terra::vect(conn, layer = ""),
        "Supply a single feature layer name in 'layer'"
    )
})

# 2. PostGIS dispatch via mock PqConnection
local({
    if (!methods::isClass("PqConnection")) {
        methods::setClass("PqConnection",
            slots = c(state = "environment"),
            contains = "DBIConnection"
        )
        on.exit(methods::removeClass("PqConnection"), add = TRUE)
        mock_class <- "PqConnection"
    } else {
        methods::setClass("TerradbiMockPqConnection",
            slots = c(state = "environment"),
            contains = "PqConnection"
        )
        on.exit(methods::removeClass("TerradbiMockPqConnection"), add = TRUE)
        mock_class <- "TerradbiMockPqConnection"
    }

    methods::setMethod("dbIsValid", mock_class,
        function(dbObj, ...) isTRUE(dbObj@state$valid)
    )
    methods::setMethod("dbGetQuery",
        methods::signature(conn = mock_class, statement = "character"),
        function(conn, statement, ...) {
            conn@state$query_handler(statement)
        }
    )
    methods::setMethod("dbListFields",
        methods::signature(conn = mock_class, name = "character"),
        function(conn, name, ...) {
            conn@state$fields[[paste0("public.", name)]]
        }
    )
    methods::setMethod("dbListFields",
        methods::signature(conn = mock_class, name = "Id"),
        function(conn, name, ...) {
            parts <- name@name
            schema <- if ("schema" %in% names(parts)) parts[["schema"]] else "public"
            conn@state$fields[[paste0(schema, ".", parts[["table"]])]]
        }
    )

    make_pq_mock <- function(query_handler, fields, valid = TRUE) {
        st <- new.env(parent = emptyenv())
        st$valid <- valid
        st$query_handler <- query_handler
        st$fields <- fields
        methods::new(mock_class, state = st)
    }

    catalog_wkt <- terra::crs(terra::vect("POINT (0 0)", crs = "EPSG:4269"))
    point_srid <- 4326L
    point_srtext <- character()
    catalog_queries <- character()
    catalog_select <- 'SELECT srtext FROM "postgis"."spatial_ref_sys" WHERE srid ='
    pg_handler <- function(sql) {
        if (grepl("FROM pg_catalog.pg_extension", sql, fixed = TRUE)) {
            catalog_queries <<- c(catalog_queries, "discover catalog")
            return(data.frame(schema = "postgis"))
        }
        if (startsWith(sql, catalog_select)) {
            catalog_queries <<- c(catalog_queries, sql)
            return(data.frame(srtext = switch(trimws(substring(sql,
                nchar(catalog_select) + 1L)),
                "4326" = point_srtext,
                "3857" = " \t\n",
                "990001" = catalog_wkt,
                stop("Unexpected catalog lookup: ", sql)
            )))
        }
        if (grepl("FROM geometry_columns", sql, fixed = TRUE)) {
            if (grepl("f_table_schema = current_schema\\(\\) AND f_table_name = 'pts'", sql)) {
                return(data.frame(geom = "geom", srid = point_srid, stringsAsFactors = FALSE))
            }
            if (grepl("f_table_schema = 'analytics' AND f_table_name = 'empty_pts'", sql)) {
                return(data.frame(geom = "shape", srid = 3857L, stringsAsFactors = FALSE))
            }
            if (grepl("f_table_schema = current_schema\\(\\) AND f_table_name = 'multi'", sql)) {
                return(data.frame(geom = c("g1", "g2"), srid = c(4326L, 3857L),
                    stringsAsFactors = FALSE))
            }
            if (grepl("f_table_schema = current_schema\\(\\) AND f_table_name = 'pts_z'", sql)) {
                return(data.frame(geom = "geom", srid = 4326L, stringsAsFactors = FALSE))
            }
            if (grepl("f_table_schema = current_schema\\(\\) AND f_table_name = 'pts_hex'", sql)) {
                return(data.frame(geom = "geom", srid = 4326L, stringsAsFactors = FALSE))
            }
            return(data.frame(geom = character(), srid = integer(), stringsAsFactors = FALSE))
        }
        if (grepl("FROM geography_columns", sql, fixed = TRUE)) {
            if (grepl("f_table_schema = current_schema\\(\\) AND f_table_name = 'multi'", sql)) {
                return(data.frame(geom = "geog", srid = 990001L))
            }
            return(data.frame(geom = character(), srid = integer(), stringsAsFactors = FALSE))
        }
        if (identical(sql, 'SELECT "id", "label", ST_AsEWKB("geom") AS "geom" FROM "pts"')) {
            return(data.frame(
                id = 1:2,
                label = c("alpha", "beta"),
                geom = I(list(point_ewkb_srid(10, 20, 4326L), point_wkb(30, 40))),
                stringsAsFactors = FALSE
            ))
        }
        if (identical(sql, 'SELECT "id", ST_AsEWKB("shape") AS "shape" FROM "analytics"."empty_pts"')) {
            return(data.frame(
                id = integer(),
                shape = I(list()),
                stringsAsFactors = FALSE
            ))
        }
        if (identical(sql, 'SELECT "id", ST_AsEWKB("g2") AS "g2", "tag" FROM "multi"')) {
            return(data.frame(
                id = 7L,
                g2 = I(list(point_ewkb_srid(5, 6, 3857L))),
                tag = "second",
                stringsAsFactors = FALSE
            ))
        }
        if (identical(sql, paste(
            'SELECT "id", ST_AsEWKB(CAST("geog" AS geometry)) AS "geog", "tag"',
            'FROM "multi"'
        ))) {
            return(data.frame(id = 8L, geog = I(list(point_wkb(5, 6))), tag = "third"))
        }
        if (identical(sql, 'SELECT "id", ST_AsEWKB("geom") AS "geom" FROM "pts_z"')) {
            return(data.frame(
                id = 1L,
                geom = I(list(point_z_ewkb_srid(1, 2, 3, 4326L))),
                stringsAsFactors = FALSE
            ))
        }
        if (identical(sql, 'SELECT "id", ST_AsEWKB("geom") AS "geom" FROM "pts_hex"')) {
            return(data.frame(
                id = 1L,
                geom = paste0("\\x", to_hex(point_ewkb_srid(8, 9, 4326L))),
                stringsAsFactors = FALSE
            ))
        }
        stop("Unexpected SQL in mock PqConnection: ", sql, call. = FALSE)
    }

    pq <- make_pq_mock(
        query_handler = pg_handler,
        fields = list(
            "public.pts" = c("id", "label", "geom"),
            "analytics.empty_pts" = c("id", "shape"),
            "public.multi" = c("id", "g1", "g2", "geog", "tag"),
            "public.pts_z" = c("id", "geom"),
            "public.pts_hex" = c("id", "geom")
        )
    )

    v_pts <- terra::vect(pq, layer = "pts")
    stopifnot(
        identical(catalog_queries, c("discover catalog", paste(catalog_select, 4326))),
        inherits(v_pts, "SpatVector"),
        nrow(v_pts) == 2L,
        terra::same.crs(v_pts, "EPSG:4326"),
        identical(unname(terra::crds(v_pts)), matrix(c(10, 30, 20, 40), nrow = 2L)),
        identical(terra::values(v_pts),
            data.frame(id = 1:2, label = c("alpha", "beta")))
    )

    point_srtext <- NA_character_
    stopifnot(terra::same.crs(terra::vect(pq, layer = "pts"), "EPSG:4326"))
    catalog_queries <- character()
    for (srid in c(NA_integer_, 0L, -1L)) {
        point_srid <- srid
        stopifnot(identical(terra::crs(terra::vect(pq, layer = "pts")), ""))
    }
    stopifnot(length(catalog_queries) == 0L)
    point_srid <- 4326L
    point_srtext <- catalog_wkt
    v_override <- terra::vect(pq, layer = "pts", crs = "EPSG:3857")
    v_blank <- terra::vect(pq, layer = "pts", crs = "")
    stopifnot(
        length(catalog_queries) == 0L,
        terra::same.crs(v_override, "EPSG:3857"),
        identical(terra::crs(v_blank), "")
    )
    point_srtext <- character()

    v_empty <- terra::vect(pq, layer = "analytics.empty_pts")
    stopifnot(
        nrow(v_empty) == 0L,
        terra::same.crs(v_empty, "EPSG:3857"),
        identical(terra::values(v_empty), data.frame(id = integer()))
    )

    catalog_queries <- character()
    v_multi <- terra::vect(pq, layer = "multi", geom = "g2")
    stopifnot(
        identical(catalog_queries, c("discover catalog", paste(catalog_select, 3857))),
        nrow(v_multi) == 1L,
        terra::same.crs(v_multi, "EPSG:3857"),
        identical(unname(terra::crds(v_multi)), matrix(c(5, 6), nrow = 1L)),
        identical(terra::values(v_multi), data.frame(id = 7L, tag = "second"))
    )
    catalog_queries <- character()
    v_geog <- terra::vect(pq, layer = "multi", geom = "geog")
    stopifnot(
        identical(catalog_queries, c("discover catalog", paste(catalog_select, 990001))),
        terra::same.crs(v_geog, "EPSG:4269"),
        identical(terra::values(v_geog), data.frame(id = 8L, tag = "third"))
    )

    v_z <- terra::vect(pq, layer = "pts_z")
    stopifnot(identical(terra::geom(v_z, wkt = TRUE), "POINT Z (1 2 3)"))

    v_hex <- terra::vect(pq, layer = "pts_hex")
    stopifnot(
        identical(terra::geom(v_hex, wkt = TRUE), "POINT (8 9)"),
        terra::same.crs(v_hex, "EPSG:4326")
    )

    expect_error_match(terra::vect(pq, layer = "multi"),
        "multiple geometry columns.*Specify 'geom'")
    expect_error_match(terra::vect(pq, layer = "multi", geom = "tag"),
        "not a geometry column")
    expect_error_match(terra::vect(pq, layer = "absent"),
        "registered PostGIS layer")

    closed_pq <- make_pq_mock(query_handler = pg_handler, fields = list(), valid = FALSE)
    expect_error_match(terra::vect(closed_pq, layer = "pts"),
        "open PostGIS DBI connection")
})

# 3. End-to-end DuckDB vect(conn, layer = ...) integration tests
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
        DBI::dbExecute(conn, "LOAD spatial")

        DBI::dbExecute(conn,
            "CREATE TABLE pts (id INTEGER, label VARCHAR, weight DOUBLE, geom GEOMETRY)")
        DBI::dbExecute(conn,
            "INSERT INTO pts VALUES (1, 'first', 1.5, ST_Point(10, 20)), (2, 'second', 2.5, ST_Point(30, 40))")

        v_pts <- terra::vect(conn, layer = "pts")
        order <- match(c("first", "second"), v_pts$label)
        stopifnot(
            inherits(v_pts, "SpatVector"),
            nrow(v_pts) == 2L,
            identical(terra::crs(v_pts), ""),
            identical(unname(terra::crds(v_pts)[order, ]),
                matrix(c(10, 30, 20, 40), nrow = 2L)),
            identical(terra::values(v_pts)[order, ],
                data.frame(id = 1:2, label = c("first", "second"),
                    weight = c(1.5, 2.5), stringsAsFactors = FALSE))
        )

        v_crs <- terra::vect(conn, layer = "pts", crs = "EPSG:4326")
        stopifnot(
            terra::same.crs(v_crs, "EPSG:4326"),
            identical(terra::crds(v_crs), terra::crds(v_pts))
        )

        DBI::dbExecute(conn, "CREATE SCHEMA geo")
        DBI::dbExecute(conn,
            "CREATE TABLE geo.lines (fid INTEGER, shape GEOMETRY, note VARCHAR)")
        DBI::dbExecute(conn,
            "INSERT INTO geo.lines VALUES (7, ST_GeomFromText('LINESTRING (0 0, 1 1)'), 'seg')")
        v_lines <- terra::vect(conn, layer = "geo.lines", crs = "EPSG:4326")
        stopifnot(
            nrow(v_lines) == 1L,
            identical(terra::geomtype(v_lines), "lines"),
            identical(terra::geom(v_lines, wkt = TRUE), "LINESTRING (0 0, 1 1)"),
            identical(terra::values(v_lines),
                data.frame(fid = 7L, note = "seg", stringsAsFactors = FALSE))
        )

        DBI::dbExecute(conn, "CREATE VIEW v_pts AS SELECT id, geom FROM pts")
        v_view <- terra::vect(conn, layer = "v_pts")
        stopifnot(nrow(v_view) == 2L, identical(names(v_view), "id"))

        DBI::dbExecute(conn,
            "CREATE TABLE empty_pts (id INTEGER, label VARCHAR, geom GEOMETRY)")
        v_empty <- terra::vect(conn, layer = "empty_pts", crs = "EPSG:4326")
        stopifnot(
            nrow(v_empty) == 0L,
            terra::same.crs(v_empty, "EPSG:4326"),
            identical(terra::values(v_empty),
                data.frame(id = integer(), label = character()))
        )

        DBI::dbExecute(conn,
            "CREATE TABLE two_geoms (id INTEGER, g1 GEOMETRY, g2 GEOMETRY, tag VARCHAR)")
        DBI::dbExecute(conn,
            "INSERT INTO two_geoms VALUES (3, ST_Point(0, 0), ST_Point(5, 6), 'second')")
        expect_error_match(terra::vect(conn, layer = "two_geoms"),
            "multiple geometry columns.*Specify 'geom'")
        expect_error_match(terra::vect(conn, layer = "two_geoms", geom = "tag"),
            "not a geometry column")
        v_two <- terra::vect(conn, layer = "two_geoms", geom = "g2")
        stopifnot(
            nrow(v_two) == 1L,
            identical(unname(terra::crds(v_two)), matrix(c(5, 6), nrow = 1L)),
            identical(terra::values(v_two),
                data.frame(id = 3L, tag = "second", stringsAsFactors = FALSE))
        )

        DBI::dbExecute(conn,
            "CREATE TABLE null_geom (id INTEGER, geom GEOMETRY)")
        DBI::dbExecute(conn, "INSERT INTO null_geom VALUES (1, NULL)")
        expect_error_match(terra::vect(conn, layer = "null_geom"),
            "SQL NULL geometry")

        DBI::dbExecute(conn,
            "CREATE TABLE mixed_geom (id INTEGER, geom GEOMETRY)")
        DBI::dbExecute(conn,
            "INSERT INTO mixed_geom VALUES (1, ST_Point(0, 0)), (2, ST_GeomFromText('LINESTRING (0 0, 1 1)'))")
        expect_error_match(terra::vect(conn, layer = "mixed_geom"),
            "different geometry family")

        DBI::dbExecute(conn, "CREATE TABLE plain_tbl (id INTEGER, val VARCHAR)")
        expect_error_match(terra::vect(conn, layer = "absent_tbl"),
            "was not found")
        expect_error_match(terra::vect(conn, layer = "plain_tbl"),
            "has no geometry column")

        stopifnot(DBI::dbIsValid(conn))
    })
} else {
    message("Skipping DuckDB vect(layer) integration assertions: duckdb or spatial extension is unavailable.")
}
