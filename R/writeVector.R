#' Append or replace a named GeoPackage vector layer through a DBI connection
#'
#' After loading terradbi, call [terra::writeVector()] with a `SpatVector` and
#' an open RSQLite connection to an existing, file-backed GeoPackage. By default
#' (`overwrite = FALSE`), the method appends a new feature layer and rejects
#' collisions, including names that differ from an existing SQLite object only
#' in ASCII letter case. When `overwrite = TRUE`, it replaces the named layer
#' while preserving all other layers in the GeoPackage.
#'
#' GDAL writes through a separate file connection. The write does not
#' participate in DBI transactions and cannot be rolled back through DBI; any
#' partial changes from a failed or interrupted GDAL write are not undone by
#' DBI. Finish any transaction on `filename` before calling this method. The
#' caller's connection stays open. The database path must not end in
#' whitespace or contain a colon (except in a Windows drive prefix).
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
#' @param x A `SpatVector` to write.
#' @param filename An open RSQLite [DBI connection][DBI::DBIConnection-class].
#' @param layer The target feature layer name. Start with an ASCII letter and
#'   use only ASCII letters, digits, and underscores. The `sqlite_` prefix is
#'   reserved in any letter case. The table name is stored as supplied.
#' @param overwrite Logical flag (`FALSE` by default). When `FALSE`, existing
#'   SQLite objects or GeoPackage layers matching `layer` (case-insensitively)
#'   are rejected. When `TRUE`, replaces the named layer while preserving other
#'   layers.
#'
#' @returns Invisibly, a `SpatVector` read back from the written layer via
#'   `terra::vect(filename, layer = layer)`.
#' @name writeVector-dbi
#' @aliases writeVector,SpatVector,DBIConnection-method
#' @importFrom terra writeVector
#' @export
setMethod("writeVector", signature(x = "SpatVector", filename = "DBIConnection"),
    function(x, filename, layer, overwrite = FALSE) {
        if (missing(layer) || !is.character(layer) || length(layer) != 1L ||
            is.na(layer) || !grepl("\\A[A-Za-z][A-Za-z0-9_]*\\z", layer,
                perl = TRUE, useBytes = TRUE) ||
            grepl("^[sS][qQ][lL][iI][tT][eE]_", layer, useBytes = TRUE)) {
            stop("Supply a new table name in 'layer': start with an ASCII letter, ",
                "use only ASCII letters, digits and underscores, and avoid ",
                "the reserved 'sqlite_' prefix.", call. = FALSE)
        }
        if (!is.logical(overwrite) || length(overwrite) != 1L ||
            is.na(overwrite)) {
            stop("Supply TRUE or FALSE for 'overwrite'.", call. = FALSE)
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
