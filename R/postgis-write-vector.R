.write_vector_postgis <- function(x, conn, layer, overwrite = FALSE,
                                  append = FALSE, spatial_index = TRUE) {
    .validate_open_dbi(conn, "PostGIS")
    if (missing(layer)) {
        stop("Supply a single layer name as 'table' or 'schema.table'.",
            call. = FALSE)
    }
    parsed <- .parse_layer_name(layer)
    .assert_single_logical(overwrite, "overwrite")
    .assert_single_logical(append, "append")
    .assert_single_logical(spatial_index, "spatial_index")
    if (overwrite && append) {
        stop("Cannot set both 'overwrite = TRUE' and 'append = TRUE'.",
            call. = FALSE)
    }

    exists <- suppressMessages(DBI::dbExistsTable(conn, .layer_id(parsed)))
    if (exists && !overwrite && !append) {
        stop("PostGIS layer '", layer, "' already exists.", call. = FALSE)
    }

    wkb <- terra::geom(x, wkb = TRUE)
    attrs <- terra::values(x)
    attr_names <- names(attrs)
    wkb_col <- .unique_col_name("__terradbi_wkb__", attr_names)
    if (append && exists) {
        geom_col <- postgis_layer(conn, layer, infer_crs = FALSE)$geom
        if (geom_col %in% attr_names) {
            stop("Attribute column '", geom_col,
                "' collides with the existing PostGIS geometry column '",
                geom_col, "'. Rename the attribute before appending.",
                call. = FALSE)
        }
    } else {
        geom_col <- .unique_col_name("geom", attr_names)
    }

    # RPostgres maps list columns to BYTEA and binds each raw WKB element as
    # a bytea value (via COPY or SQL append), so stage WKB as a raw list column.
    if (ncol(attrs) == 0L) {
        staging_df <- data.frame(wkb = I(wkb), stringsAsFactors = FALSE)
        names(staging_df) <- wkb_col
    } else {
        staging_df <- attrs
        staging_df[[wkb_col]] <- I(wkb)
    }

    srid <- .crs_to_srid(x)
    staging_table <- basename(tempfile("terradbi_pg_wkb_"))
    qstaging <- as.character(DBI::dbQuoteIdentifier(conn, staging_table))
    # Qualify staging references with pg_temp so cleanup cannot resolve a
    # permanent table of the same name through search_path after rollback.
    qstaging_ref <- paste0("pg_temp.", qstaging)
    on.exit(
        try(DBI::dbExecute(conn,
            paste("DROP TABLE IF EXISTS", qstaging_ref)), silent = TRUE),
        add = TRUE
    )

    target_ref <- .quote_layer_ref(conn, parsed)
    qwkb <- as.character(DBI::dbQuoteIdentifier(conn, wkb_col))
    qgeom <- as.character(DBI::dbQuoteIdentifier(conn, geom_col))
    attr_sql <- if (length(attr_names) > 0L) {
        vapply(attr_names, function(col) {
            as.character(DBI::dbQuoteIdentifier(conn, col))
        }, character(1L), USE.NAMES = FALSE)
    } else {
        character()
    }

    DBI::dbWithTransaction(conn, {
        DBI::dbWriteTable(conn, staging_table, staging_df, temporary = TRUE)
        geom_select <- paste0("ST_SetSRID(ST_GeomFromWKB(", qwkb, "), ",
            as.integer(srid), ")")
        if (append && exists) {
            DBI::dbExecute(conn, paste(
                "INSERT INTO", target_ref,
                paste0("(", paste(c(attr_sql, qgeom), collapse = ", "), ")"),
                "SELECT", paste(c(attr_sql, geom_select), collapse = ", "),
                "FROM", qstaging_ref
            ))
        } else {
            if (overwrite && exists) {
                DBI::dbExecute(conn,
                    paste("DROP TABLE IF EXISTS", target_ref))
            }
            DBI::dbExecute(conn, paste(
                "CREATE TABLE", target_ref, "AS SELECT",
                paste(c(attr_sql, paste(geom_select, "AS", qgeom)),
                    collapse = ", "),
                "FROM", qstaging_ref
            ))
            if (spatial_index) {
                qidx <- as.character(DBI::dbQuoteIdentifier(conn,
                    paste0("idx_", parsed$table, "_", geom_col)))
                DBI::dbExecute(conn, paste(
                    "CREATE INDEX", qidx, "ON", target_ref,
                    paste0("USING GIST (", qgeom, ")")
                ))
            }
        }
    })

    invisible(terra::vect(conn, layer = layer, geom = geom_col))
}
