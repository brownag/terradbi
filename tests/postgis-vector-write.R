library(DBI)
library(terradbi)

write_error <- function(expr) {
    error <- tryCatch(expr, error = identity)
    stopifnot(inherits(error, "error"))
    conditionMessage(error)
}

local({
    if (!methods::isClass("PqConnection")) {
        methods::setClass("PqConnection",
            slots = c(state = "environment"),
            contains = "DBIConnection"
        )
        on.exit(methods::removeClass("PqConnection"), add = TRUE)
        mock_class <- "PqConnection"
    } else {
        methods::setClass("TerradbiMockPgWriteConnection",
            slots = c(state = "environment"),
            contains = "PqConnection"
        )
        on.exit(methods::removeClass("TerradbiMockPgWriteConnection"),
            add = TRUE)
        mock_class <- "TerradbiMockPgWriteConnection"
    }

    methods::setMethod("dbIsValid", mock_class,
        function(dbObj, ...) isTRUE(dbObj@state$valid)
    )
    methods::setMethod("dbBegin", mock_class,
        function(conn, ...) {
            conn@state$log <- c(conn@state$log, "BEGIN")
            invisible(TRUE)
        }
    )
    methods::setMethod("dbCommit", mock_class,
        function(conn, ...) {
            conn@state$log <- c(conn@state$log, "COMMIT")
            invisible(TRUE)
        }
    )
    methods::setMethod("dbRollback", mock_class,
        function(conn, ...) {
            conn@state$log <- c(conn@state$log, "ROLLBACK")
            invisible(TRUE)
        }
    )
    exists_impl <- function(conn, key) {
        existing <- conn@state$existing
        if (is.function(existing)) {
            isTRUE(existing(key))
        } else {
            key %in% existing
        }
    }
    methods::setMethod("dbExistsTable",
        methods::signature(conn = mock_class, name = "character"),
        function(conn, name, ...) {
            conn@state$exists_checks <- c(conn@state$exists_checks, name)
            exists_impl(conn, name)
        }
    )
    methods::setMethod("dbExistsTable",
        methods::signature(conn = mock_class, name = "Id"),
        function(conn, name, ...) {
            parts <- name@name
            key <- if ("schema" %in% names(parts)) {
                paste0(parts[["schema"]], ".", parts[["table"]])
            } else {
                parts[["table"]]
            }
            conn@state$exists_checks <- c(conn@state$exists_checks, key)
            exists_impl(conn, key)
        }
    )
    methods::setMethod("dbWriteTable",
        methods::signature(conn = mock_class, name = "character",
            value = "data.frame"),
        function(conn, name, value, ...) {
            dots <- list(...)
            st <- conn@state
            st$last_staging <- name
            if (isTRUE(st$fail_write_table)) {
                stop("mock staging write failed", call. = FALSE)
            }
            st$write_calls[[length(st$write_calls) + 1L]] <- list(
                name = name,
                value = value,
                temporary = isTRUE(dots$temporary)
            )
            st$log <- c(st$log, paste0("dbWriteTable:", name,
                ":temporary=", isTRUE(dots$temporary)))
            invisible(TRUE)
        }
    )
    methods::setMethod("dbExecute",
        methods::signature(conn = mock_class, statement = "character"),
        function(conn, statement, ...) {
            st <- conn@state
            st$executed <- c(st$executed, statement)
            st$log <- c(st$log, statement)
            if (is.function(st$execute_fail_fn) &&
                isTRUE(st$execute_fail_fn(statement))) {
                stop("mock execute failed: ", statement, call. = FALSE)
            }
            0L
        }
    )
    parse_meta_key <- function(statement) {
        table_name <- sub(".*f_table_name = '([^']*)'.*", "\\1", statement)
        if (grepl("f_table_schema = current_schema()", statement, fixed = TRUE)) {
            table_name
        } else {
            schema_name <- sub(".*f_table_schema = '([^']*)'.*", "\\1", statement)
            paste0(schema_name, ".", table_name)
        }
    }
    methods::setMethod("dbGetQuery",
        methods::signature(conn = mock_class, statement = "character"),
        function(conn, statement, ...) {
            st <- conn@state
            st$queries <- c(st$queries, statement)
            if (grepl("FROM geometry_columns", statement, fixed = TRUE)) {
                meta <- st$layers[[parse_meta_key(statement)]]
                if (is.null(meta)) {
                    return(data.frame(geom = character(), srid = integer(),
                        stringsAsFactors = FALSE))
                }
                return(data.frame(geom = meta$geom,
                    srid = as.integer(meta$srid), stringsAsFactors = FALSE))
            }
            if (grepl("FROM geography_columns", statement, fixed = TRUE)) {
                return(data.frame(geom = character(), srid = integer(),
                    stringsAsFactors = FALSE))
            }
            if (grepl("FROM pg_catalog.pg_extension", statement, fixed = TRUE)) {
                return(data.frame(schema = character()))
            }
            if (is.function(st$readback_fn)) {
                return(st$readback_fn(statement))
            }
            st$readback
        }
    )
    fields_impl <- function(conn, key) {
        fields <- conn@state$fields[[key]]
        if (is.null(fields)) character() else fields
    }
    methods::setMethod("dbListFields",
        methods::signature(conn = mock_class, name = "character"),
        function(conn, name, ...) fields_impl(conn, name)
    )
    methods::setMethod("dbListFields",
        methods::signature(conn = mock_class, name = "Id"),
        function(conn, name, ...) {
            parts <- name@name
            key <- if ("schema" %in% names(parts)) {
                paste0(parts[["schema"]], ".", parts[["table"]])
            } else {
                parts[["table"]]
            }
            fields_impl(conn, key)
        }
    )

    make_pq <- function(layers = list(), existing = character(),
                        fields = list(), readback = NULL,
                        fail_write_table = FALSE, execute_fail_fn = NULL,
                        valid = TRUE) {
        st <- new.env(parent = emptyenv())
        st$valid <- valid
        st$layers <- layers
        st$existing <- existing
        st$fields <- fields
        st$readback <- readback
        st$readback_fn <- NULL
        st$fail_write_table <- fail_write_table
        st$execute_fail_fn <- execute_fail_fn
        st$log <- character()
        st$executed <- character()
        st$queries <- character()
        st$exists_checks <- character()
        st$write_calls <- list()
        st$last_staging <- NULL
        methods::new(mock_class, state = st)
    }

    config_for <- function(layer, geom, srid, attrs, wkb) {
        fields <- c(names(attrs), geom)
        readback <- attrs
        if (ncol(attrs) == 0L) {
            readback <- data.frame(row.names = seq_along(wkb))
        }
        readback[[geom]] <- I(wkb)
        list(
            layers = stats::setNames(list(list(geom = geom, srid = srid)), layer),
            fields = stats::setNames(list(fields), layer),
            readback = readback
        )
    }

    quoted <- function(conn, value) {
        as.character(DBI::dbQuoteIdentifier(conn, value))
    }

    # 1. Validation and non-PostGIS append rejection
    sample_vec <- terra::vect(c("POINT (1 2)", "POINT (9 10)"),
        crs = "EPSG:4326")
    sample_vec$label <- c("a", "b")
    open_mock <- make_pq()

    for (bad_layer in list("", NA_character_, c("a", "b"), ".pts", "pts.",
        "a.b.c", "   ", 1L, NULL)) {
        stopifnot(grepl("single layer name",
            write_error(terra::writeVector(sample_vec, open_mock,
                layer = bad_layer))))
    }
    stopifnot(grepl("single layer name",
        write_error(terra::writeVector(sample_vec, open_mock))))

    for (arg in c("overwrite", "append", "spatial_index")) {
        for (bad in list(NA, c(TRUE, FALSE), "TRUE", 1L, NULL)) {
            args <- list(x = sample_vec, filename = open_mock, layer = "pts")
            args[arg] <- list(bad)
            stopifnot(grepl(paste0("Supply TRUE or FALSE for '", arg, "'"),
                write_error(do.call(terra::writeVector, args))))
        }
    }

    stopifnot(grepl("Cannot set both",
        write_error(terra::writeVector(sample_vec, open_mock, layer = "pts",
            overwrite = TRUE, append = TRUE))))

    closed_mock <- make_pq(valid = FALSE)
    stopifnot(grepl("open PostGIS DBI connection",
        write_error(terra::writeVector(sample_vec, closed_mock,
            layer = "pts"))))

    if (!methods::isClass("duckdb_connection")) {
        methods::setClass("duckdb_connection", contains = "DBIConnection")
        on.exit(methods::removeClass("duckdb_connection"), add = TRUE)
        duckdb_mock_class <- "duckdb_connection"
    } else {
        methods::setClass("TerradbiMockDuckWriteConn",
            contains = "duckdb_connection")
        on.exit(methods::removeClass("TerradbiMockDuckWriteConn"), add = TRUE)
        duckdb_mock_class <- "TerradbiMockDuckWriteConn"
    }
    duck_mock <- methods::new(duckdb_mock_class)
    stopifnot(grepl("append = TRUE is only supported for PostGIS",
        write_error(terra::writeVector(sample_vec, duck_mock, layer = "pts",
            append = TRUE))))

    if (!methods::isClass("SQLiteConnection")) {
        methods::setClass("SQLiteConnection", contains = "DBIConnection")
        on.exit(methods::removeClass("SQLiteConnection"), add = TRUE)
        sqlite_mock_class <- "SQLiteConnection"
    } else {
        methods::setClass("TerradbiMockSQLiteWriteConn",
            contains = "SQLiteConnection")
        on.exit(methods::removeClass("TerradbiMockSQLiteWriteConn"), add = TRUE)
        sqlite_mock_class <- "TerradbiMockSQLiteWriteConn"
    }
    sqlite_mock <- methods::new(sqlite_mock_class)
    stopifnot(grepl("append = TRUE is only supported for PostGIS",
        write_error(terra::writeVector(sample_vec, sqlite_mock,
            layer = "valid_layer", append = TRUE))))

    # 2. Create new unqualified table, staging shape, SQL, index, cleanup
    pts <- terra::vect(c("POINT (10 20)", "POINT (30 40)"),
        crs = "EPSG:4326")
    pts$label <- c("alpha", "beta")
    pts$count <- c(1L, 2L)
    wkb_pts <- terra::geom(pts, wkb = TRUE)
    cfg_pts <- config_for("pts", "geom", 4326L, terra::values(pts), wkb_pts)
    pq <- make_pq(layers = cfg_pts$layers, fields = cfg_pts$fields,
        readback = cfg_pts$readback)
    vis <- withVisible(terra::writeVector(pts, pq, layer = "pts"))
    stopifnot(
        !vis$visible,
        inherits(vis$value, "SpatVector"),
        nrow(vis$value) == 2L,
        terra::same.crs(vis$value, "EPSG:4326"),
        identical(terra::values(vis$value), terra::values(pts))
    )
    stopifnot(length(pq@state$write_calls) == 1L)
    wc <- pq@state$write_calls[[1L]]
    staging <- wc$name
    qstaging <- quoted(pq, staging)
    drop_staging <- paste0("DROP TABLE IF EXISTS pg_temp.", qstaging)
    stopifnot(
        startsWith(staging, "terradbi_pg_wkb_"),
        isTRUE(wc$temporary),
        identical(names(wc$value),
            c("label", "count", "__terradbi_wkb__")),
        nrow(wc$value) == 2L,
        is.list(wc$value[["__terradbi_wkb__"]]),
        all(vapply(wc$value[["__terradbi_wkb__"]], is.raw, logical(1L))),
        identical(unclass(wc$value[["__terradbi_wkb__"]]), wkb_pts)
    )
    create_sql <- paste(
        'CREATE TABLE "pts" AS SELECT "label", "count",',
        'ST_SetSRID(ST_GeomFromWKB("__terradbi_wkb__"), 4326) AS "geom"',
        paste0("FROM pg_temp.", qstaging)
    )
    index_sql <- 'CREATE INDEX "idx_pts_geom" ON "pts" USING GIST ("geom")'
    stopifnot(
        identical(pq@state$exists_checks, "pts"),
        identical(pq@state$executed, c(create_sql, index_sql, drop_staging)),
        identical(pq@state$log, c(
            "BEGIN",
            paste0("dbWriteTable:", staging, ":temporary=TRUE"),
            create_sql,
            index_sql,
            "COMMIT",
            drop_staging
        ))
    )

    # 3. Schema-qualified layer and unique Id existence check
    boxes <- terra::vect("POLYGON ((0 0, 2 0, 2 2, 0 2, 0 0))",
        crs = "EPSG:4326")
    boxes$label <- "box"
    wkb_boxes <- terra::geom(boxes, wkb = TRUE)
    cfg_boxes <- config_for("analytics.boxes", "geom", 4326L,
        terra::values(boxes), wkb_boxes)
    pq <- make_pq(layers = cfg_boxes$layers, fields = cfg_boxes$fields,
        readback = cfg_boxes$readback)
    vis <- withVisible(terra::writeVector(boxes, pq,
        layer = "analytics.boxes"))
    stopifnot(
        !vis$visible,
        identical(terra::values(vis$value), terra::values(boxes))
    )
    staging <- pq@state$write_calls[[1L]]$name
    qstaging <- quoted(pq, staging)
    create_sql <- paste(
        'CREATE TABLE "analytics"."boxes" AS SELECT "label",',
        'ST_SetSRID(ST_GeomFromWKB("__terradbi_wkb__"), 4326) AS "geom"',
        paste0("FROM pg_temp.", qstaging)
    )
    index_sql <- paste(
        'CREATE INDEX "idx_boxes_geom" ON "analytics"."boxes"',
        'USING GIST ("geom")'
    )
    stopifnot(
        identical(pq@state$exists_checks, "analytics.boxes"),
        identical(pq@state$executed, c(create_sql, index_sql,
            paste0("DROP TABLE IF EXISTS pg_temp.", qstaging)))
    )

    # 4. Zero-attribute SpatVector
    no_attr <- terra::vect(c("POINT (1 2)", "POINT (3 4)"),
        crs = "EPSG:4326")
    wkb_no_attr <- terra::geom(no_attr, wkb = TRUE)
    cfg_no_attr <- config_for("noattr", "geom", 4326L,
        terra::values(no_attr), wkb_no_attr)
    pq <- make_pq(layers = cfg_no_attr$layers, fields = cfg_no_attr$fields,
        readback = cfg_no_attr$readback)
    vis <- withVisible(terra::writeVector(no_attr, pq, layer = "noattr"))
    stopifnot(
        !vis$visible,
        nrow(vis$value) == 2L,
        ncol(terra::values(vis$value)) == 0L
    )
    staging <- pq@state$write_calls[[1L]]$name
    qstaging <- quoted(pq, staging)
    wc <- pq@state$write_calls[[1L]]
    stopifnot(
        identical(names(wc$value), "__terradbi_wkb__"),
        nrow(wc$value) == 2L,
        identical(pq@state$executed[[1L]], paste(
            'CREATE TABLE "noattr" AS SELECT',
            'ST_SetSRID(ST_GeomFromWKB("__terradbi_wkb__"), 4326) AS "geom"',
            paste0("FROM pg_temp.", qstaging)
        ))
    )

    # 5. Unknown SRID uses 0, spatial_index = FALSE omits index
    unknown <- terra::vect(c("POINT (1 2)", "POINT (3 4)"), crs = "")
    wkb_unknown <- terra::geom(unknown, wkb = TRUE)
    cfg_unknown <- config_for("unknown_srid", "geom", 0L,
        terra::values(unknown), wkb_unknown)
    pq <- make_pq(layers = cfg_unknown$layers, fields = cfg_unknown$fields,
        readback = cfg_unknown$readback)
    vis <- withVisible(terra::writeVector(unknown, pq,
        layer = "unknown_srid", spatial_index = FALSE))
    stopifnot(
        !vis$visible,
        identical(terra::crs(vis$value), ""),
        !any(grepl("^CREATE INDEX", pq@state$executed)),
        any(grepl(
            'ST_SetSRID\\(ST_GeomFromWKB\\("__terradbi_wkb__"\\), 0\\)',
            pq@state$executed))
    )

    # 6. Attribute collisions with geom and __terradbi_wkb__
    collide <- terra::vect(c("POINT (7 8)", "POINT (9 10)"),
        crs = "EPSG:4326")
    collide$geom <- c(101L, 102L)
    collide[["__terradbi_wkb__"]] <- c("w1", "w2")
    collide$label <- c("g1", "g2")
    wkb_collide <- terra::geom(collide, wkb = TRUE)
    cfg_collide <- config_for("collide", "geom_1", 4326L,
        terra::values(collide), wkb_collide)
    pq <- make_pq(layers = cfg_collide$layers, fields = cfg_collide$fields,
        readback = cfg_collide$readback)
    vis <- withVisible(terra::writeVector(collide, pq, layer = "collide"))
    stopifnot(
        !vis$visible,
        identical(terra::values(vis$value), terra::values(collide))
    )
    wc <- pq@state$write_calls[[1L]]
    staging <- wc$name
    qstaging <- quoted(pq, staging)
    stopifnot(
        identical(names(wc$value),
            c("geom", "__terradbi_wkb__", "label", "__terradbi_wkb___1")),
        identical(pq@state$executed[[1L]], paste(
            'CREATE TABLE "collide" AS SELECT "geom", "__terradbi_wkb__", "label",',
            'ST_SetSRID(ST_GeomFromWKB("__terradbi_wkb___1"), 4326) AS "geom_1"',
            paste0("FROM pg_temp.", qstaging)
        )),
        identical(pq@state$executed[[2L]], paste(
            'CREATE INDEX "idx_collide_geom_1" ON "collide"',
            'USING GIST ("geom_1")'
        ))
    )

    # 7. Collision rejection when overwrite = FALSE and append = FALSE
    pq <- make_pq(existing = "pts")
    err <- write_error(terra::writeVector(pts, pq, layer = "pts"))
    stopifnot(
        grepl("already exists", err),
        identical(pq@state$exists_checks, "pts"),
        length(pq@state$write_calls) == 0L,
        !("BEGIN" %in% pq@state$log)
    )
    pq <- make_pq(existing = "analytics.boxes")
    stopifnot(
        grepl("already exists",
            write_error(terra::writeVector(boxes, pq,
                layer = "analytics.boxes"))),
        identical(pq@state$exists_checks, "analytics.boxes")
    )

    # 8. overwrite = TRUE drops then recreates inside the transaction
    pq <- make_pq(layers = cfg_pts$layers, existing = "pts",
        fields = cfg_pts$fields, readback = cfg_pts$readback)
    vis <- withVisible(terra::writeVector(pts, pq, layer = "pts",
        overwrite = TRUE))
    stopifnot(
        !vis$visible,
        identical(terra::values(vis$value), terra::values(pts))
    )
    staging <- pq@state$write_calls[[1L]]$name
    qstaging <- quoted(pq, staging)
    drop_target <- 'DROP TABLE IF EXISTS "pts"'
    create_sql <- paste(
        'CREATE TABLE "pts" AS SELECT "label", "count",',
        'ST_SetSRID(ST_GeomFromWKB("__terradbi_wkb__"), 4326) AS "geom"',
        paste0("FROM pg_temp.", qstaging)
    )
    index_sql <- 'CREATE INDEX "idx_pts_geom" ON "pts" USING GIST ("geom")'
    drop_staging <- paste0("DROP TABLE IF EXISTS pg_temp.", qstaging)
    stopifnot(identical(pq@state$executed,
        c(drop_target, create_sql, index_sql, drop_staging)))
    log <- pq@state$log
    stopifnot(
        match("BEGIN", log) < match(drop_target, log),
        match(drop_target, log) < match(create_sql, log),
        match(index_sql, log) < match("COMMIT", log),
        match("COMMIT", log) < match(drop_staging, log)
    )

    # overwrite = TRUE on a new layer does not drop a target table
    cfg_fresh <- config_for("fresh", "geom", 4326L,
        terra::values(pts), wkb_pts)
    pq <- make_pq(layers = cfg_fresh$layers, fields = cfg_fresh$fields,
        readback = cfg_fresh$readback)
    invisible(terra::writeVector(pts, pq, layer = "fresh", overwrite = TRUE))
    stopifnot(!any(grepl('^DROP TABLE IF EXISTS "fresh"$',
        pq@state$executed)))

    # 9. append = TRUE on existing table uses existing geometry column
    append_vec <- terra::vect(c("POINT (50 60)", "POINT (70 80)"),
        crs = "EPSG:4326")
    append_vec$label <- c("gamma", "delta")
    wkb_append <- terra::geom(append_vec, wkb = TRUE)
    readback_append <- terra::values(append_vec)
    readback_append[["shape"]] <- I(wkb_append)
    pq <- make_pq(
        layers = list(pts = list(geom = "shape", srid = 4326L)),
        existing = "pts",
        fields = list(pts = c("label", "shape")),
        readback = readback_append
    )
    vis <- withVisible(terra::writeVector(append_vec, pq, layer = "pts",
        append = TRUE))
    stopifnot(
        !vis$visible,
        identical(terra::values(vis$value), terra::values(append_vec)),
        any(grepl("FROM geometry_columns", pq@state$queries, fixed = TRUE)),
        sum(grepl("spatial_ref_sys", pq@state$queries, fixed = TRUE)) == 1L
    )
    staging <- pq@state$write_calls[[1L]]$name
    qstaging <- quoted(pq, staging)
    insert_sql <- paste(
        'INSERT INTO "pts" ("label", "shape") SELECT "label",',
        'ST_SetSRID(ST_GeomFromWKB("__terradbi_wkb__"), 4326)',
        paste0("FROM pg_temp.", qstaging)
    )
    drop_staging <- paste0("DROP TABLE IF EXISTS pg_temp.", qstaging)
    stopifnot(
        identical(names(pq@state$write_calls[[1L]]$value),
            c("label", "__terradbi_wkb__")),
        identical(pq@state$executed, c(insert_sql, drop_staging)),
        identical(pq@state$log, c(
            "BEGIN",
            paste0("dbWriteTable:", staging, ":temporary=TRUE"),
            insert_sql,
            "COMMIT",
            drop_staging
        ))
    )

    # Append rejecting an input attribute that collides with existing geometry
    collide_append <- append_vec
    collide_append$shape <- c("x", "y")
    pq <- make_pq(
        layers = list(pts = list(geom = "shape", srid = 4326L)),
        existing = "pts",
        fields = list(pts = c("label", "shape"))
    )
    err <- write_error(terra::writeVector(collide_append, pq, layer = "pts",
        append = TRUE))
    stopifnot(
        grepl("collides with the existing PostGIS geometry column", err),
        !("BEGIN" %in% pq@state$log),
        length(pq@state$write_calls) == 0L
    )

    # append = TRUE creates a new table when the target does not exist
    cfg_new <- config_for("appended_new", "geom", 4326L,
        terra::values(append_vec), wkb_append)
    pq <- make_pq(layers = cfg_new$layers, fields = cfg_new$fields,
        readback = cfg_new$readback)
    vis <- withVisible(terra::writeVector(append_vec, pq,
        layer = "appended_new", append = TRUE))
    stopifnot(
        !vis$visible,
        any(grepl('^CREATE TABLE "appended_new"', pq@state$executed)),
        !any(grepl('^INSERT INTO', pq@state$executed))
    )

    # 10. Rollback cleanup: staging write failure
    pq <- make_pq(layers = cfg_pts$layers, existing = "pts",
        fields = cfg_pts$fields, readback = cfg_pts$readback,
        fail_write_table = TRUE)
    err <- write_error(terra::writeVector(pts, pq, layer = "pts",
        overwrite = TRUE))
    stopifnot(grepl("mock staging write failed", err))
    staging <- pq@state$last_staging
    qstaging <- quoted(pq, staging)
    drop_staging <- paste0("DROP TABLE IF EXISTS pg_temp.", qstaging)
    log <- pq@state$log
    stopifnot(
        identical(pq@state$executed, drop_staging),
        "BEGIN" %in% log,
        "ROLLBACK" %in% log,
        !("COMMIT" %in% log),
        match("ROLLBACK", log) < match(drop_staging, log),
        !any(grepl('^DROP TABLE IF EXISTS "pts"$', pq@state$executed)),
        !any(grepl('^DROP TABLE IF EXISTS "terradbi_pg_wkb_',
            pq@state$executed))
    )

    # 11. Rollback cleanup: overwrite CREATE failure
    pq <- make_pq(layers = cfg_pts$layers, existing = "pts",
        fields = cfg_pts$fields, readback = cfg_pts$readback,
        execute_fail_fn = function(sql) grepl("^CREATE TABLE ", sql))
    err <- write_error(terra::writeVector(pts, pq, layer = "pts",
        overwrite = TRUE))
    stopifnot(grepl("mock execute failed", err))
    staging <- pq@state$last_staging
    qstaging <- quoted(pq, staging)
    drop_staging <- paste0("DROP TABLE IF EXISTS pg_temp.", qstaging)
    log <- pq@state$log
    stopifnot(
        "BEGIN" %in% log,
        "ROLLBACK" %in% log,
        !("COMMIT" %in% log),
        match("ROLLBACK", log) < match(drop_staging, log),
        any(grepl('^DROP TABLE IF EXISTS "pts"$', pq@state$executed)),
        any(grepl('^CREATE TABLE "pts"', pq@state$executed)),
        identical(tail(pq@state$executed, 1L), drop_staging),
        !any(grepl("^CREATE INDEX", pq@state$executed)),
        !any(grepl('^DROP TABLE IF EXISTS "terradbi_pg_wkb_',
            pq@state$executed))
    )

    # 12. Rollback cleanup: append INSERT failure
    pq <- make_pq(
        layers = list(pts = list(geom = "shape", srid = 4326L)),
        existing = "pts",
        fields = list(pts = c("label", "shape")),
        readback = readback_append,
        execute_fail_fn = function(sql) grepl("^INSERT INTO ", sql)
    )
    err <- write_error(terra::writeVector(append_vec, pq, layer = "pts",
        append = TRUE))
    stopifnot(grepl("mock execute failed", err))
    staging <- pq@state$last_staging
    qstaging <- quoted(pq, staging)
    drop_staging <- paste0("DROP TABLE IF EXISTS pg_temp.", qstaging)
    log <- pq@state$log
    stopifnot(
        "BEGIN" %in% log,
        "ROLLBACK" %in% log,
        !("COMMIT" %in% log),
        match("ROLLBACK", log) < match(drop_staging, log),
        any(grepl('^INSERT INTO "pts"', pq@state$executed)),
        identical(tail(pq@state$executed, 1L), drop_staging),
        !any(grepl('^DROP TABLE IF EXISTS "pts"$', pq@state$executed)),
        !any(grepl("^CREATE TABLE", pq@state$executed)),
        !any(grepl('^DROP TABLE IF EXISTS "terradbi_pg_wkb_',
            pq@state$executed))
    )

    message("PostGIS vector write mock assertions passed.")
})
