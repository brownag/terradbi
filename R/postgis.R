postgis_layer <- function(conn, layer, geom = NULL, infer_crs = TRUE) {
    .validate_open_dbi(conn, "PostGIS")
    parsed <- .parse_layer_name(layer)

    schema_cond <- if (is.null(parsed$schema)) {
        "f_table_schema = current_schema()"
    } else {
        paste("f_table_schema =", DBI::dbQuoteString(conn, parsed$schema))
    }
    table_cond <- paste("f_table_name =", DBI::dbQuoteString(conn, parsed$table))

    geom_sql <- paste(
        "SELECT f_geometry_column AS geom, srid",
        "FROM geometry_columns",
        "WHERE", schema_cond, "AND", table_cond
    )
    geom_meta <- DBI::dbGetQuery(conn, geom_sql)
    geom_meta$is_geography <- rep(FALSE, nrow(geom_meta))

    geog_sql <- paste(
        "SELECT f_geography_column AS geom, srid",
        "FROM geography_columns",
        "WHERE", schema_cond, "AND", table_cond
    )
    geog_meta <- tryCatch(
        DBI::dbGetQuery(conn, geog_sql),
        error = function(e) data.frame(geom = character(), srid = integer())
    )
    geog_meta$is_geography <- rep(TRUE, nrow(geog_meta))
    meta <- rbind(geom_meta, geog_meta)

    if (nrow(meta) == 0L) {
        stop("Expected a registered PostGIS layer named '", layer,
            "'; no matching entry was found in geometry_columns or ",
            "geography_columns.", call. = FALSE)
    }

    selected_geom <- .select_geometry_column(meta$geom, geom, layer, "PostGIS")
    row <- meta[match(selected_geom, meta$geom), , drop = FALSE]

    srid <- row$srid[1L]
    crs <- if (infer_crs && !is.null(srid) && length(srid) == 1L && !is.na(srid) &&
        is.numeric(srid) && srid > 0) {
        .postgis_catalog_crs(conn, as.integer(srid))
    } else {
        ""
    }

    fields <- DBI::dbListFields(conn, .layer_id(parsed))

    geom_expr_fn <- if (isTRUE(row$is_geography[1L])) {
        function(qcol) paste0("ST_AsEWKB(CAST(", qcol, " AS geometry)) AS ", qcol)
    } else {
        function(qcol) paste0("ST_AsEWKB(", qcol, ") AS ", qcol)
    }
    query <- .build_layer_query(conn, parsed, fields, meta$geom, selected_geom,
        geom_expr_fn)

    list(geom = selected_geom, crs = crs, query = query)
}

.postgis_catalog_crs <- function(conn, srid) {
    fallback <- paste0("EPSG:", srid)
    # Check privileges in the catalogs before reading the extension table:
    # a failed SELECT would abort a transaction opened by the caller.
    relation <- DBI::dbGetQuery(conn, paste(
        "SELECT n.nspname AS schema",
        "FROM pg_catalog.pg_extension e",
        "JOIN pg_catalog.pg_depend d ON d.refobjid = e.oid",
        "JOIN pg_catalog.pg_class c ON c.oid = d.objid",
        "JOIN pg_catalog.pg_namespace n ON n.oid = c.relnamespace",
        "JOIN pg_catalog.pg_attribute id ON id.attrelid = c.oid AND id.attname = 'srid'",
        "JOIN pg_catalog.pg_attribute wkt ON wkt.attrelid = c.oid AND wkt.attname = 'srtext'",
        "WHERE e.extname = 'postgis' AND d.deptype = 'e'",
        "AND d.refclassid = 'pg_catalog.pg_extension'::pg_catalog.regclass",
        "AND d.classid = 'pg_catalog.pg_class'::pg_catalog.regclass",
        "AND c.relname = 'spatial_ref_sys'",
        "AND pg_catalog.has_schema_privilege(n.oid, 'USAGE')",
        "AND pg_catalog.has_column_privilege(c.oid, id.attnum, 'SELECT')",
        "AND pg_catalog.has_column_privilege(c.oid, wkt.attnum, 'SELECT')",
        "AND (pg_catalog.current_setting('row_security') = 'on'",
        "OR NOT pg_catalog.row_security_active(c.oid))"
    ))
    if (nrow(relation) != 1L) {
        return(fallback)
    }
    table <- DBI::dbQuoteIdentifier(conn,
        DBI::Id(schema = relation$schema, table = "spatial_ref_sys"))
    srtext <- DBI::dbGetQuery(conn, paste("SELECT srtext FROM", table,
        "WHERE srid =", srid))$srtext
    if (length(srtext) != 1L || is.na(srtext) || !nzchar(trimws(srtext))) {
        return(fallback)
    }
    probe <- terra::vect()
    suppressWarnings(terra::crs(probe) <- srtext)
    if (nzchar(terra::crs(probe))) srtext else fallback
}
