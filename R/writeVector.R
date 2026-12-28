#' Append or replace a named vector layer through a DBI connection
#'
#' After loading terradbi, call [terra::writeVector()] with a `SpatVector` and
#' an open RSQLite connection to an existing, file-backed GeoPackage, an open
#' DuckDB connection with the `spatial` extension available, or an open PostGIS
#' connection (`PqConnection`). By default (`overwrite = FALSE`), the method
#' creates a new feature layer and rejects collisions (including GeoPackage
#' names that differ from an existing SQLite object only in ASCII letter case,
#' or an existing PostGIS table). When `overwrite = TRUE`, it replaces the
#' named layer while preserving all other layers in the database. For PostGIS,
#' `append = TRUE` appends rows to an existing table (or creates it if absent).
#'
#' For GeoPackage (`RSQLite`) connections, GDAL writes through a separate file
#' connection. The write does not participate in DBI transactions and cannot be
#' rolled back through DBI; any partial changes from a failed or interrupted
#' GDAL write are not undone by DBI. Finish any transaction on `filename`
#' before calling this method. The caller's connection stays open. The database
#' path must not end in whitespace or contain a colon (except in a Windows
#' drive prefix).
#'
#' Concurrent `terradbi` writes to the same GeoPackage file are serialized with
#' an advisory directory lock (`<path>.terradbi.lock`, 5-second timeout) around
#' GeoPackage validation, collision checks, the GDAL write, and read-back. A
#' concurrent `terradbi` writer waits up to 5 seconds before timing out (or
#' fails on layer collision if `overwrite = FALSE` and an earlier writer
#' succeeded). External processes that write directly without `terradbi` are
#' not coordinated by this advisory lock and surface GeoPackage lock/busy
#' errors if they hold a SQLite write lock.
#'
#' For DuckDB connections, `terradbi` loads the `spatial` extension, stages
#' WKB geometries and attributes into a temporary table via
#' [DBI::dbWriteTable()], materializes the target table using
#' `ST_GeomFromWKB()`, and drops the temporary staging table on exit. DuckDB
#' and GeoPackage connections do not support `append = TRUE`.
#'
#' For PostGIS connections, `terradbi` validates the connection and layer name,
#' stages WKB geometries (as a raw list column) and attributes in a `pg_temp`
#' temporary table via [DBI::dbWriteTable()], and executes the insert or table
#' creation inside [DBI::dbWithTransaction()]. Geometries are converted with
#' `ST_SetSRID(ST_GeomFromWKB(...), srid)`, where `srid` is extracted from the
#' input CRS and defaults to `0` when no EPSG code is known. Creating a table
#' uses `CREATE TABLE ... AS SELECT`, choosing a collision-free geometry column
#' name (`geom`, with a numeric suffix when an attribute already uses that
#' name). `overwrite = TRUE` drops an existing target table inside the same
#' transaction before creating it; a failed write rolls back and drops the
#' staging table. With `append = TRUE` on an existing table, rows are inserted
#' into the table's registered PostGIS geometry/geography column, and an input
#' attribute with that same name is rejected. A GiST index on the geometry
#' column is created only on create/replace paths and only when
#' `spatial_index = TRUE`; no index is created by an append. The method
#' invisibly returns the written layer read back with [terra::vect()].
#'
#' @param x A `SpatVector` to write.
#' @param filename An open [DBI connection][DBI::DBIConnection-class] (an
#'   RSQLite GeoPackage connection, a DuckDB connection, or a PostGIS
#'   connection).
#' @param layer The target feature layer name. For GeoPackage connections, start
#'   with an ASCII letter and use only ASCII letters, digits, and underscores
#'   (avoiding the `sqlite_` prefix in any letter case). For DuckDB and PostGIS
#'   connections, supply `"table"` or `"schema.table"`.
#' @param overwrite Logical flag (`FALSE` by default). When `FALSE`, existing
#'   layers (and existing SQLite objects matching `layer` case-insensitively on
#'   GeoPackage) are rejected. When `TRUE`, replaces the named layer while
#'   preserving other layers. Cannot be combined with `append = TRUE`.
#' @param append Logical flag (`FALSE` by default). When `TRUE`, appends rows
#'   to an existing PostGIS table (or creates the table if it does not exist),
#'   reusing the table's registered geometry column. Supported only for PostGIS
#'   connections; DuckDB and GeoPackage reject `append = TRUE`.
#' @param spatial_index Logical flag (`TRUE` by default). For PostGIS, create a
#'   GiST index on the geometry column when creating or replacing a table.
#'   Ignored on append and for other backends.
#'
#' @returns Invisibly, a `SpatVector` read back from the written layer.
#' @name writeVector-dbi
#' @aliases writeVector,SpatVector,DBIConnection-method
#' @importFrom terra writeVector
#' @export
setMethod("writeVector", signature(x = "SpatVector", filename = "DBIConnection"),
    function(x, filename, layer, overwrite = FALSE, append = FALSE,
             spatial_index = TRUE) {
        .assert_single_logical(overwrite, "overwrite")
        .assert_single_logical(append, "append")
        .assert_single_logical(spatial_index, "spatial_index")
        if (overwrite && append) {
            stop("Cannot set both 'overwrite = TRUE' and 'append = TRUE'.",
                call. = FALSE)
        }
        backend <- .dbi_backend(filename)
        if (append && backend != "postgis") {
            stop("append = TRUE is only supported for PostGIS connections.",
                call. = FALSE)
        }
        if (backend == "duckdb") {
            if (missing(layer)) {
                stop("Supply a single layer name as 'table' or 'schema.table'.",
                    call. = FALSE)
            }
            return(.write_vector_duckdb(x, filename, layer, overwrite))
        }
        if (backend == "postgis") {
            if (missing(layer)) {
                stop("Supply a single layer name as 'table' or 'schema.table'.",
                    call. = FALSE)
            }
            return(.write_vector_postgis(x, filename, layer,
                overwrite = overwrite, append = append,
                spatial_index = spatial_index))
        }
        if (missing(layer) || !is.character(layer) || length(layer) != 1L ||
            is.na(layer) || !grepl("\\A[A-Za-z][A-Za-z0-9_]*\\z", layer,
                perl = TRUE, useBytes = TRUE) ||
            grepl("^[sS][qQ][lL][iI][tT][eE]_", layer, useBytes = TRUE)) {
            stop("Supply a new table name in 'layer': start with an ASCII letter, ",
                "use only ASCII letters, digits and underscores, and avoid ",
                "the reserved 'sqlite_' prefix.", call. = FALSE)
        }
        source_error <- "Use an open RSQLite connection to an existing file-backed GeoPackage."
        path <- .geopackage_main_path(filename, source_error)
        colon_path <- path
        if (.Platform$OS.type == "windows") {
            colon_path <- sub("^([A-Za-z]):", "\\1", path)
        }
        # terra reopens the plain path after writing; paths ending in
        # whitespace or containing a colon cannot be passed reliably to GDAL.
        if (path != trimws(path) || grepl(":", colon_path, fixed = TRUE)) {
            stop("The GeoPackage path cannot contain a colon (except a Windows ",
                "drive prefix) or end in whitespace.", call. = FALSE)
        }
        invisible(.with_geopackage_lock(path, {
            application_id <- DBI::dbGetQuery(filename,
                "PRAGMA main.application_id")[[1L]]
            tables <- DBI::dbGetQuery(filename,
                "SELECT name FROM main.sqlite_master WHERE type = 'table'")$name
            # GPKG and the legacy GP10/GP11 application IDs.
            if (!application_id %in% c(0x47504b47, 0x47503130, 0x47503131) ||
                !all(c("gpkg_contents", "gpkg_spatial_ref_sys") %in% tables)) {
                stop(source_error, call. = FALSE)
            }
            if (!overwrite) {
                collision <- DBI::dbGetQuery(filename, paste(
                    "SELECT name FROM main.sqlite_master WHERE name = ? COLLATE NOCASE",
                    "UNION ALL",
                    "SELECT table_name FROM main.gpkg_contents WHERE table_name = ? COLLATE NOCASE"),
                    params = list(layer, layer))
                if (nrow(collision)) {
                    stop("A GeoPackage object named '", layer, "' already exists.",
                        call. = FALSE)
                }
            }

            gdal_warnings <- character()
            tryCatch(
                withCallingHandlers(
                    terra::writeVector(x, path, layer = layer, filetype = "GPKG",
                        insert = TRUE, overwrite = overwrite),
                    warning = function(w) {
                        gdal_warnings <<- c(gdal_warnings, conditionMessage(w))
                    }
                ),
                error = function(e) {
                    details <- paste(c(conditionMessage(e), gdal_warnings),
                        collapse = "; ")
                    if (grepl("already exists|exists", details, ignore.case = TRUE)) {
                        stop("A GeoPackage object named '", layer,
                            "' already exists (", details, ").", call. = FALSE)
                    }
                    if (grepl("lock|busy", details, ignore.case = TRUE)) {
                        stop("GeoPackage database is locked while writing layer '",
                            layer, "': ", details, call. = FALSE)
                    }
                    stop("Failed to write GeoPackage vector layer '", layer,
                        "': ", details, call. = FALSE)
                }
            )
            terra::vect(filename, layer = layer)
        }))
    }
)

.unique_col_name <- function(base, existing) {
    if (!(base %in% existing)) {
        return(base)
    }
    i <- 1L
    repeat {
        candidate <- paste0(base, "_", i)
        if (!(candidate %in% existing)) {
            return(candidate)
        }
        i <- i + 1L
    }
}

.write_vector_duckdb <- function(x, filename, layer, overwrite = FALSE) {
    parsed <- .parse_layer_name(layer)
    .assert_single_logical(overwrite, "overwrite")
    duckdb_ensure_spatial(filename)

    table_ref <- .layer_id(parsed)
    if (!overwrite && suppressMessages(DBI::dbExistsTable(filename, table_ref))) {
        stop("DuckDB layer '", layer, "' already exists.", call. = FALSE)
    }

    wkb <- terra::geom(x, wkb = TRUE)
    attrs <- terra::values(x)
    attr_names <- names(attrs)
    wkb_col <- .unique_col_name("__terradbi_wkb__", attr_names)
    geom_col <- .unique_col_name("geom", attr_names)

    if (ncol(attrs) == 0L) {
        staging_df <- data.frame(wkb = I(wkb), stringsAsFactors = FALSE)
        names(staging_df) <- wkb_col
    } else {
        staging_df <- attrs
        staging_df[[wkb_col]] <- I(wkb)
    }

    staging_table <- basename(tempfile("terradbi_wkb_"))
    qstaging <- as.character(DBI::dbQuoteIdentifier(filename, staging_table))
    on.exit(
        try(DBI::dbExecute(filename, paste("DROP TABLE IF EXISTS", qstaging)),
            silent = TRUE),
        add = TRUE
    )
    DBI::dbWriteTable(filename, staging_table, staging_df, temporary = TRUE)

    qwkb <- as.character(DBI::dbQuoteIdentifier(filename, wkb_col))
    qgeom <- as.character(DBI::dbQuoteIdentifier(filename, geom_col))
    geom_select <- paste0("ST_GeomFromWKB(CAST(", qwkb, " AS BLOB)) AS ", qgeom)
    attr_select <- if (length(attr_names) > 0L) {
        vapply(attr_names, function(col) {
            as.character(DBI::dbQuoteIdentifier(filename, col))
        }, character(1L), USE.NAMES = FALSE)
    } else {
        character()
    }
    create_kw <- if (overwrite) "CREATE OR REPLACE TABLE" else "CREATE TABLE"
    target_ref <- .quote_layer_ref(filename, parsed)
    sql <- paste(
        create_kw, target_ref, "AS SELECT",
        paste(c(attr_select, geom_select), collapse = ", "),
        "FROM", qstaging
    )
    DBI::dbExecute(filename, sql)

    invisible(terra::vect(filename, layer = layer, geom = geom_col))
}
