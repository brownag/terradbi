# terradbi

terradbi connects terra's spatial API to open DBI connections. It reads
vectors from queries that return Well-Known Binary geometries and reads
or appends named raster tables in GeoPackages.

## Append and read back a GeoPackage raster

This example requires the optional RSQLite package and a terra installation
with GDAL GeoPackage raster read and write support.

```r
library(terradbi)

local({
    path <- tempfile(fileext = ".gpkg")
    on.exit(unlink(path))

    original <- terra::rast(
        nrows = 2, ncols = 3, xmin = 0, xmax = 3, ymin = 0, ymax = 2,
        crs = "EPSG:4326", vals = 1:6
    )
    terra::writeRaster(original, path, filetype = "GPKG", datatype = "FLT4S",
        gdal = "RASTER_TABLE=Original")

    conn <- DBI::dbConnect(RSQLite::SQLite(), path)
    on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)

    new_raster <- terra::rast(original)
    terra::values(new_raster) <- 11:16
    terra::writeRaster(new_raster, conn, layer = "New_Raster")
    read_back <- terra::rast(conn, layer = "New_Raster")
    original_read_back <- terra::rast(conn, layer = "Original")

    stopifnot(
        identical(as.numeric(terra::values(read_back)), as.numeric(11:16)),
        identical(as.vector(terra::ext(read_back)), as.vector(terra::ext(new_raster))),
        terra::same.crs(read_back, new_raster),
        identical(as.numeric(terra::values(original_read_back)), as.numeric(1:6))
    )
})
```

Supply an explicit new `layer` name starting with an ASCII letter and using
only ASCII letters, digits, and underscores. The `sqlite_` prefix is
reserved. The name is stored as supplied; use that exact spelling and case
when reading it back. An existing SQLite object with the same name, even
with different letter case, causes the append to fail.

GDAL accesses the GeoPackage file separately from the DBI connection.
Finish any open DBI transaction before appending: DBI cannot roll back the
raster write. The caller owns the DBI connection, and the GeoPackage file
must remain available while using a file-backed raster returned by terra.

## Cache a GeoTIFF tile in a SQLite BLOB

`terra::encodeRaster()` and `terra::rast()` pass raster bytes without a
temporary file. terradbi's GeoPackage raster reader opens a file-backed table
through GDAL and does not currently read raster BLOBs, so this is a new
workflow rather than a replacement for an existing temporary-file path.

```r
library(terradbi)

local({
    conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(conn))

    original <- terra::rast(
        nrows = 3L, ncols = 4L, xmin = 10, xmax = 14, ymin = 20, ymax = 23,
        crs = "EPSG:32631"
    )
    terra::values(original) <- c(NA, 2:11, NA)

    bytes <- terra::encodeRaster(original, datatype = "INT2S", NAflag = -9999)
    DBI::dbExecute(conn,
        "CREATE TABLE tile_cache (tile_id INTEGER PRIMARY KEY, data BLOB)")
    DBI::dbExecute(conn, "INSERT INTO tile_cache VALUES (?, ?)",
        params = list(1L, list(bytes)))

    blob <- DBI::dbGetQuery(conn,
        "SELECT data FROM tile_cache WHERE tile_id = ?",
        params = list(1L))$data[[1L]]
    cached <- terra::rast(blob)

    stopifnot(
        is.raw(blob),
        terra::inMemory(cached),
        identical(terra::sources(cached), ""),
        identical(as.numeric(terra::values(cached)),
            as.numeric(terra::values(original))),
        identical(as.vector(terra::ext(cached)),
            as.vector(terra::ext(original))),
        terra::same.crs(cached, original),
        identical(is.na(terra::values(cached)),
            is.na(terra::values(original)))
    )
})
```

The raw read avoids a temporary raster file but still decodes the whole tile
into memory.

## Datatypes, band counts, and read-back

`writeRaster()` accepts these `datatype` choices without inferring a type:

- `"FLT4S"` (the default), `"INT2S"`, and `"INT2U"` accept only
  single-band rasters.
- `"INT1U"` accepts one to four bands. `"INT1U"` values must be
  representable as Byte integers from 0 to 255; values outside that range
  are not coerced or adapted.

Unsupported band-count and datatype combinations fail before GDAL is
called, leaving the GeoPackage unchanged. This matches the verified write
limits of the installed GDAL GeoPackage raster driver.

There is a read-back caveat for `"INT1U"`: the terra write path does not
store GDAL's `BAND_COUNT` metadata, so default reads through
`terra::rast(conn, layer = ...)` open `"INT1U"` tables as four bands. Only
a four-band `"INT1U"` write round-trips band count, band order, and values
exactly. One- to three-band `"INT1U"` tiles contain the written values but
need an explicit GDAL `BAND_COUNT` open option to recover their exact
bands; the package reader does not expose that option. Use four-band
`"INT1U"` rasters when exact default round-trip matters, or keep
single-band rasters as `"FLT4S"`, `"INT2S"`, or `"INT2U"`.
