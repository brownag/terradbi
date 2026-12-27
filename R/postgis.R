postgis_layer <- function(conn, layer, geom = NULL) {
    .validate_open_dbi(conn, "PostGIS")
    parsed <- .parse_layer_name(layer)
    .validate_geom_arg(geom)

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

    meta <- geom_meta
    if (nrow(geom_meta) == 0L || (!is.null(geom) && !(geom %in% geom_meta$geom))) {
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
    }

    if (nrow(meta) == 0L) {
        stop("Expected a registered PostGIS layer named '", layer,
            "'; no matching entry was found in geometry_columns or ",
            "geography_columns.", call. = FALSE)
    }

    selected_geom <- .select_geometry_column(meta$geom, geom, layer, "PostGIS")
    row <- meta[match(selected_geom, meta$geom), , drop = FALSE]

    srid <- row$srid[1L]
    crs <- if (!is.null(srid) && length(srid) == 1L && !is.na(srid) &&
        is.numeric(srid) && srid > 0) {
        paste0("EPSG:", as.integer(srid))
    } else {
        ""
    }

    field_target <- if (is.null(parsed$schema)) {
        parsed$table
    } else {
        DBI::Id(schema = parsed$schema, table = parsed$table)
    }
    fields <- DBI::dbListFields(conn, field_target)

    geom_expr_fn <- if (isTRUE(row$is_geography[1L])) {
        function(qcol) paste0("ST_AsEWKB(CAST(", qcol, " AS geometry)) AS ", qcol)
    } else {
        function(qcol) paste0("ST_AsEWKB(", qcol, ") AS ", qcol)
    }
    query <- .build_layer_query(conn, parsed, fields, meta$geom, selected_geom,
        geom_expr_fn)

    list(geom = selected_geom, crs = crs, query = query)
}
