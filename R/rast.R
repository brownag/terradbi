#' Read a named GeoPackage raster from a DBI connection
#'
#' After loading terradbi, call [terra::rast()] with an open RSQLite
#' connection to a file-backed GeoPackage and the exact raster table name.
#' GDAL opens the file separately and reads committed raster data. Keep the
#' GeoPackage file available while using the returned raster. The DBI
#' connection remains open and is owned by the caller.
#'
#' @param x An open RSQLite [DBI connection][DBI::DBIConnection-class].
#' @param layer The exact name of a registered GeoPackage raster table.
#'
#' @returns A file-backed `SpatRaster`.
#' @name rast-dbi
#' @aliases rast,DBIConnection-method
#' @importFrom terra rast
#' @export
setMethod("rast", signature(x = "DBIConnection"),
    function(x, layer) {
        if (missing(layer) || !is.character(layer) || length(layer) != 1L ||
            is.na(layer) || !nzchar(layer)) {
            stop("Supply a single GeoPackage raster table name in 'layer'.",
                call. = FALSE)
        }
        source_error <- "Use an open RSQLite connection to a file-backed GeoPackage."
        if (!inherits(x, "SQLiteConnection") || !DBI::dbIsValid(x)) {
            stop(source_error, call. = FALSE)
        }
        databases <- DBI::dbGetQuery(x, "PRAGMA database_list")
        path <- databases$file[databases$name == "main"]
        if (length(path) != 1L || !nzchar(path) || !file.exists(path)) {
            stop(source_error, call. = FALSE)
        }
        tables <- DBI::dbGetQuery(x,
            "SELECT name FROM main.sqlite_master WHERE type = 'table'")$name
        if (!all(c("gpkg_contents", "gpkg_spatial_ref_sys") %in% tables)) {
            stop(source_error, call. = FALSE)
        }
        contents <- DBI::dbGetQuery(x,
            "SELECT data_type FROM main.gpkg_contents WHERE table_name = ?",
            params = list(layer))
        if (identical(contents$data_type, "features")) {
            stop("GeoPackage layer '", layer, "' is a vector layer. ",
                "Use terra::vect() to read it.", call. = FALSE)
        }
        if (!("gpkg_tile_matrix_set" %in% tables) ||
            !any(contents$data_type %in% c("tiles", "2d-gridded-coverage")) ||
            nrow(DBI::dbGetQuery(x, paste(
                "SELECT table_name FROM main.gpkg_tile_matrix_set",
                "WHERE table_name = ?"), params = list(layer))) != 1L) {
            stop("No registered GeoPackage raster table named '", layer,
                "'. Check the exact raster table name.", call. = FALSE)
        }

        tryCatch(terra::rast(path, opts = paste0("TABLE=", layer)),
            error = function(e) {
                stop("Cannot open GeoPackage raster table '", layer,
                    "'. Check that the raster is committed and readable by GDAL: ",
                    conditionMessage(e), call. = FALSE)
            })
    }
)
