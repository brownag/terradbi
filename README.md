# terradbi

terradbi connects terra's spatial API to open DBI connections. It reads
vectors from SQL queries returning Well-Known Binary (raw or hex-encoded
WKB/EWKB) geometries or named layers on GeoPackage (`RSQLite`), DuckDB
(`spatial`), and PostGIS (`RPostgres`) connections, writes named vector layers
to GeoPackage, DuckDB, or PostGIS connections (including transactional PostGIS
append), reads named GeoPackage or PostGIS raster tables, appends named
GeoPackage raster tables, and writes or reads query-backed raster BLOBs.
Driver-agnostic database helpers are shared internally across backends; no
additional API is exported for them.

## Read vectors from raw or hex-encoded WKB/EWKB queries

`terra::vect(conn, query = ..., crs = ...)` reads a `SpatVector` from any
DBI query returning Well-Known Binary geometries. Raw blob columns are
auto-detected when `geom` is omitted; character columns containing
hex-encoded WKB or EWKB (plain hexadecimal or prefixed with `0x`, `0X`, or
`\x`) are decoded when named explicitly in `geom`.

```r
library(terradbi)

local({
    conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(conn))

    DBI::dbExecute(conn, "CREATE TABLE pts (id INTEGER, geom_hex TEXT)")
    DBI::dbExecute(conn, "INSERT INTO pts VALUES (1, '0101000000000000000000f03f0000000000000040')")
    DBI::dbExecute(conn, "INSERT INTO pts VALUES (2, '0x010100000000000000000008400000000000001040')")

    v <- terra::vect(
        conn,
        query = "SELECT id, geom_hex FROM pts ORDER BY id",
        geom = "geom_hex",
        crs = "EPSG:4326"
    )

    stopifnot(
        inherits(v, "SpatVector"),
        nrow(v) == 2L,
        identical(v$id, 1:2),
        identical(terra::geom(v, wkt = TRUE), c("POINT (1 2)", "POINT (3 4)"))
    )
})
```

## Read and write named vector layers (GeoPackage, DuckDB, PostGIS)

`terra::vect(conn, layer = ...)` supports named layers on open `RSQLite`
(GeoPackage), `duckdb` (with the `spatial` extension available), and
`RPostgres` (PostGIS) connections:

- **GeoPackage (`RSQLite`)**: pass the exact `layer` name; `crs` defaults to the
  GeoPackage CRS definition.
- **DuckDB (`duckdb`)**: pass `"table"` or `"schema.table"`; `terradbi` loads
  `spatial`, converts the `GEOMETRY` column with `ST_AsWKB()`, and defaults
  `crs` to `""` unless specified. When a table has multiple geometry columns,
  specify `geom` to select one (other geometry columns are excluded).
- **PostGIS (`RPostgres`)**: pass `"table"` or `"schema.table"`; `terradbi`
  looks up `geometry_columns` / `geography_columns`, converts geometries with
  `ST_AsEWKB()`, and defaults `crs` to `"EPSG:<srid>"` when `srid > 0`. Use
  `geom` to select among multiple geometry/geography columns.

`terra::writeVector(x, conn, layer = ..., overwrite = FALSE, append = FALSE,
spatial_index = TRUE)` writes a `SpatVector` to an existing, file-backed
GeoPackage over an open `RSQLite` connection, an open `duckdb` connection, or
an open PostGIS connection (`PqConnection`), and invisibly returns the written
layer read back as a `SpatVector`.

For **PostGIS**, `writeVector()` stages WKB geometries and attributes in a
`pg_temp` temporary table via `DBI::dbWriteTable(..., temporary = TRUE)`
inside `DBI::dbWithTransaction()`, then creates the table with
`CREATE TABLE ... AS SELECT` using `ST_SetSRID(ST_GeomFromWKB(...), srid)`.
The SRID comes from the input CRS and defaults to `0` when no EPSG code is
known. By default (`overwrite = FALSE`) an existing table is rejected;
`overwrite = TRUE` drops and recreates it transactionally. `append = TRUE`
inserts rows into an existing table using its registered geometry or geography
column (or creates the table if it does not exist), works only for PostGIS, and
cannot be combined with `overwrite = TRUE`. A GiST index on the geometry column
is created when creating or replacing a table if `spatial_index = TRUE`
(default), and is not created on append. If a write fails, the transaction
rolls back and the temporary staging table is dropped.

For **GeoPackage** and **DuckDB**, `writeVector()` continues to reject
`append = TRUE`. DuckDB stages WKB geometries via `DBI::dbWriteTable()` and
materializes the target table with `ST_GeomFromWKB()`; GeoPackage writes
through GDAL.

```r
library(terradbi)

local({
    path <- tempfile(fileext = ".gpkg")
    on.exit(unlink(path))

    pts1 <- terra::vect("POINT (1 2)", crs = "EPSG:4326")
    terra::writeVector(pts1, path, layer = "base_pts", filetype = "GPKG")

    conn <- DBI::dbConnect(RSQLite::SQLite(), path)
    on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)

    pts2 <- terra::vect("POINT (3 4)", crs = "EPSG:4326")
    terra::writeVector(pts2, conn, layer = "extra_pts")

    # Replace an existing layer without disturbing other layers
    pts2_updated <- terra::vect("POINT (5 6)", crs = "EPSG:4326")
    terra::writeVector(pts2_updated, conn, layer = "extra_pts", overwrite = TRUE)

    read_back <- terra::vect(conn, layer = "extra_pts")
    stopifnot(
        nrow(read_back) == 1L,
        identical(terra::geom(read_back, wkt = TRUE), "POINT (5 6)")
    )
})
```

By default (`overwrite = FALSE`), `writeVector()` rejects collisions with
existing SQLite objects or GeoPackage layers (including names differing only
in ASCII letter case). Setting `overwrite = TRUE` replaces only the target
layer. Like `writeRaster()`, `writeVector()` writes via GDAL outside DBI
transactions (finish open DBI transactions beforehand) and serializes
concurrent `terradbi` writes on the same file with the `<path>.terradbi.lock`
advisory directory lock (5-second timeout).

## Read PostGIS raster layers

`terra::rast(conn, layer = ..., mode = 2L, where = NULL)` reads a PostGIS
raster table registered in `raster_columns` through a GDAL `PG:` handoff.
`layer` is `"table"` or `"schema.table"`; `mode = 2L` (the default) uses
regular blocking, while `mode = 1L` reads one raster per row. `where` is an
optional SQL filter expression.

```r
# Requires an open RPostgres connection with PostGIS raster credentials
# available to GDAL via PGPASSWORD, ~/.pgpass, or pg_service.conf.
r <- terra::rast(conn, layer = "public.elev", mode = 2L,
    where = "band = 1 AND label = 'O''Brien'")
```

`DBI::dbGetInfo()` does not expose the connection password, so GDAL looks for
credentials in `PGPASSWORD`, `~/.pgpass`, or `pg_service.conf`. If you cannot
provide credentials that way, use `terra::rast(conn, query = ...)` with
`ST_AsGDALRaster()` to return raster bytes as a BLOB instead.

GDAL's `PG:` DSN parser converts double quotes to single quotes, so `where`
expressions containing `"` are rejected; use single-quoted SQL literals
instead. Single quotes in `where` (including SQL `''`) are escaped and
preserved. `mode` and `where` apply only to PostGIS layers; with `query` they
must remain `mode = 2L` and `where = NULL`.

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
raster write, including partial changes from an interrupted or failed GDAL
write. After GDAL writes, `writeRaster()` verifies that the new tile table
exists and contains at least one tile before recording metadata; similarly,
`terra::rast(conn, layer = ...)` rejects registered raster tables that
contain zero tiles.

Concurrent `terradbi` `writeRaster()` calls on the same GeoPackage file are
serialized using an advisory directory lock (`<path>.terradbi.lock`, 5-second
timeout) around collision checks, writing, tile verification, metadata
updates, and read-back. External writers that do not use `terradbi` are not
coordinated by this advisory lock and fail with a GeoPackage lock/busy error
if they hold a SQLite write lock. The caller owns the DBI connection, and the
GeoPackage file must remain available while using a file-backed raster
returned by terra.

## Read raster BLOBs from a DBI query

`terra::rast(conn, query = ...)` decodes GDAL-readable raster BLOBs (such as
GeoTIFF) stored in SQL tables directly into memory. A 1-row query returns an
in-memory `SpatRaster`, and a multi-row query returns an in-memory
`SpatRasterCollection` (`terra::sprc()`) in query order; both remain usable
after the DBI connection is closed.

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

    tmp <- tempfile(fileext = ".tif")
    on.exit(unlink(tmp), add = TRUE)
    terra::writeRaster(original, tmp, datatype = "INT2S", NAflag = -9999,
        overwrite = TRUE)
    bytes <- readBin(tmp, "raw", file.info(tmp)$size)

    DBI::dbExecute(conn,
        "CREATE TABLE tile_cache (tile_id INTEGER PRIMARY KEY, data BLOB)")
    DBI::dbExecute(conn, "INSERT INTO tile_cache VALUES (?, ?)",
        params = list(1L, list(bytes)))

    cached <- terra::rast(conn,
        query = "SELECT data FROM tile_cache WHERE tile_id = 1")

    stopifnot(
        inherits(cached, "SpatRaster"),
        all(terra::inMemory(cached)),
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

The query reader decodes each BLOB into memory (rejecting 0-row results,
SQL `NULL`, empty `raw(0)` values, and undecodable BLOBs).

## Write raster BLOBs to a DBI table

`writeRasterBlob(x, conn, table, column = "rast", filetype = "GTiff", overwrite = FALSE, append = FALSE)`
serializes a `SpatRaster` to a temporary file via `terra::writeRaster()` and
stores the resulting bytes in a single-row BLOB column via `DBI::dbWriteTable()`,
ready to be read back with `terra::rast(conn, query = ...)`.

```r
library(terradbi)

local({
    conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(conn))

    r <- terra::rast(nrows = 2L, ncols = 3L, xmin = 0, xmax = 3, ymin = 0,
        ymax = 2, crs = "EPSG:4326", vals = 1:6)
    writeRasterBlob(r, conn, table = "raster_blobs")

    read_back <- terra::rast(conn, query = "SELECT rast FROM raster_blobs")
    stopifnot(identical(as.numeric(terra::values(read_back)), as.numeric(1:6)))
})
```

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

For one- to three-band `"INT1U"` writes, `terradbi` records GDAL's
`BAND_COUNT` metadata in `gpkg_metadata`, so `terra::rast(conn, layer = ...)`
round-trips exact band count, band order, values in 0 to 255, extent, and
CRS for all one- to four-band `"INT1U"` tables. Multi-band `"INT1U"`
GeoPackage tables do not preserve R `NA` as a separate `NoData` mask.
