#' Append a named GeoPackage raster through a DBI connection
#'
#' After loading terradbi, call [terra::writeRaster()] with a raster and an
#' open RSQLite connection to an existing, file-backed GeoPackage. The method
#' appends a new raster table and rejects collisions, including names that
#' differ from an existing SQLite object only in ASCII letter case.
#'
#' GDAL writes through a separate file connection. The write does not
#' participate in DBI transactions and cannot be rolled back through DBI.
#' Finish any transaction on `filename` before calling this method. The
#' caller's connection stays open. The database path must not end in
#' whitespace or contain a colon (except in a Windows drive prefix).
#'
#' The supported input matrix is verified against the installed GDAL
#' GeoPackage raster driver. `"FLT4S"`, `"INT2S"`, and `"INT2U"` accept
#' only single-band rasters. `"INT1U"` accepts one to four bands; five or
#' more bands are rejected. Unsupported band-count and datatype
#' combinations fail before GDAL is called, so the GeoPackage is left
#' unchanged. No datatype inference is performed.
#'
#' `"INT1U"` values must be representable as Byte integers from 0 to 255;
#' values outside that range are not coerced or otherwise adapted.
#'
#' When writing `"INT1U"`, the terra write path does not store GDAL's
#' `BAND_COUNT` metadata. Default reads through `terra::rast(conn, layer =
#' ...)` therefore open `"INT1U"` tables as four bands: only a four-band
#' `"INT1U"` write round-trips band count, band order, and values exactly
#' through that default reader. One- to three-band `"INT1U"` tiles store
#' the written values but require an explicit GDAL `BAND_COUNT` open
#' option to recover their exact band count; this package's reader does
#' not expose that option.
#'
#' @param x A `SpatRaster` containing values. Its band count must satisfy
#'   the datatype contract: one band for `"FLT4S"`, `"INT2S"`, and
#'   `"INT2U"`; one to four bands for `"INT1U"`.
#' @param filename An open RSQLite [DBI connection][DBI::DBIConnection-class].
#' @param layer The new table name. Start with an ASCII letter and use only
#'   ASCII letters, digits, and underscores. The `sqlite_` prefix is reserved
#'   in any letter case. The table name is stored as supplied.
#' @param datatype One of `"FLT4S"` (the default), `"INT1U"`, `"INT2S"` or
#'   `"INT2U"`. Choose a type that can represent the raster's values;
#'   `"INT1U"` requires Byte values in 0–255 and is the only datatype that
#'   accepts multiple bands (up to four). The datatype is never inferred.
#'
#' @returns Invisibly, a file-backed `SpatRaster` read from the new table.
#' @name writeRaster-dbi
#' @aliases writeRaster,SpatRaster,DBIConnection-method
#' @importFrom terra writeRaster
#' @export
setMethod("writeRaster", signature(x = "SpatRaster", filename = "DBIConnection"),
    function(x, filename, layer, datatype = "FLT4S") {
        if (missing(layer) || !is.character(layer) || length(layer) != 1L ||
            is.na(layer) || !grepl("\\A[A-Za-z][A-Za-z0-9_]*\\z", layer,
                perl = TRUE, useBytes = TRUE) ||
            grepl("^[sS][qQ][lL][iI][tT][eE]_", layer, useBytes = TRUE)) {
            stop("Supply a new table name in 'layer': start with an ASCII letter, ",
                "use only ASCII letters, digits and underscores, and avoid ",
                "the reserved 'sqlite_' prefix.", call. = FALSE)
        }
        if (!is.character(datatype) || length(datatype) != 1L ||
            !datatype %in% c("FLT4S", "INT1U", "INT2S", "INT2U")) {
            stop("Use one of 'FLT4S', 'INT1U', 'INT2S' or 'INT2U' for 'datatype'.",
                call. = FALSE)
        }
        bands <- terra::nlyr(x)
        if (datatype == "INT1U") {
            if (bands < 1L || bands > 4L) {
                stop("Use 1 to 4 bands for datatype 'INT1U'.",
                    call. = FALSE)
            }
        } else if (bands != 1L) {
            stop("Use a single-band raster for datatype '", datatype,
                "'; multiple bands require 'INT1U'.", call. = FALSE)
        }
        source_error <- "Use an open RSQLite connection to an existing file-backed GeoPackage."
        if (!inherits(filename, "SQLiteConnection") || !DBI::dbIsValid(filename)) {
            stop(source_error, call. = FALSE)
        }
        databases <- DBI::dbGetQuery(filename, "PRAGMA database_list")
        path <- databases$file[databases$name == "main"]
        if (length(path) != 1L || !nzchar(path) || !file.exists(path)) {
            stop(source_error, call. = FALSE)
        }
        colon_path <- path
        if (.Platform$OS.type == "windows") {
            colon_path <- sub("^([A-Za-z]):", "\\1", path)
        }
        # terra reopens the plain path after writing; its subdataset paths
        # cannot reliably represent a GeoPackage path containing a colon.
        if (path != trimws(path) || grepl(":", colon_path, fixed = TRUE)) {
            stop("The GeoPackage path cannot contain a colon (except a Windows ",
                "drive prefix) or end in whitespace.", call. = FALSE)
        }
        application_id <- DBI::dbGetQuery(filename, "PRAGMA main.application_id")[[1L]]
        tables <- DBI::dbGetQuery(filename,
            "SELECT name FROM main.sqlite_master WHERE type = 'table'")$name
        # GPKG and the legacy GP10/GP11 application IDs.
        if (!application_id %in% c(0x47504b47, 0x47503130, 0x47503131) ||
            !all(c("gpkg_contents", "gpkg_spatial_ref_sys") %in% tables)) {
            stop(source_error, call. = FALSE)
        }
        collision <- DBI::dbGetQuery(filename, paste(
            "SELECT name FROM main.sqlite_master WHERE name = ? COLLATE NOCASE",
            "UNION ALL",
            "SELECT table_name FROM main.gpkg_contents WHERE table_name = ? COLLATE NOCASE"),
            params = list(layer, layer))
        if (nrow(collision)) {
            stop("A GeoPackage object named '", layer, "' already exists.", call. = FALSE)
        }

        terra::writeRaster(x, path, overwrite = FALSE, filetype = "GPKG",
            datatype = datatype,
            gdal = c(paste0("RASTER_TABLE=", layer), "APPEND_SUBDATASET=YES"))
        invisible(terra::rast(filename, layer = layer))
    }
)
