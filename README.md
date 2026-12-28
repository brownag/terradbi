# terradbi

Use [terra](https://rspatial.org/terra/) to read and write spatial data through an open [DBI](https://dbi.r-dbi.org/) connection.

## Install

Install from GitHub with [remotes](https://remotes.r-lib.org/):

```r
# install.packages("remotes")
remotes::install_github("brownag/terradbi")
```

Install the R driver for your database separately, then load `terradbi` to register its terra methods. You open and close the DBI connection.

## Choose an operation

| Data source | Vectors | Rasters |
| --- | --- | --- |
| GeoPackage (`RSQLite`) | Read a named layer; create or replace a layer in an existing file-backed GeoPackage | Read a named raster table; add a new table to an existing GeoPackage |
| DuckDB (`duckdb`, with the `spatial` extension available) | Read, create, or replace a named layer | Use the query and BLOB operations below |
| PostGIS (`RPostgres`) | Read, create, replace, or append to a named layer | Read a registered raster table with GDAL's PostGIS raster driver |
| SQL query on a DBI connection | Read raw WKB/EWKB or hex-encoded geometry | Read GDAL-readable BLOBs; use `writeRasterBlob()` to store raster bytes in a table |

## Try a raster round trip

This example uses `RSQLite` and keeps the database in memory.

```r
library(terradbi)

local({
    conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(conn))

    r <- terra::rast(nrows = 2, ncols = 3, xmin = 0, xmax = 3,
        ymin = 0, ymax = 2, crs = "EPSG:4326", vals = 1:6)
    writeRasterBlob(r, conn, table = "tiles")

    cached <- terra::rast(conn, query = "SELECT rast FROM tiles")
    terra::values(cached)
})
```

A one-row query returns a `SpatRaster`; multiple rows return a `SpatRasterCollection` in query order. Both hold their values in memory and remain usable after disconnecting.

## Work with vector layers

Given an open connection `conn` and a `SpatVector` `x`:

```r
terra::writeVector(x, conn, layer = "sites")
sites <- terra::vect(conn, layer = "sites")
```

Set `overwrite = TRUE` to replace an existing layer. On PostGIS, use `append = TRUE` instead to insert rows; `spatial_index = FALSE` skips GiST index creation when creating or replacing a table. DuckDB and PostGIS accept `schema.table` names. For SQL query results, use `terra::vect(conn, query = ...)` and specify `geom` explicitly for a hex-encoded geometry column.

## Work with raster layers

- **GeoPackage:** Use `terra::rast(conn, layer = "Elevation")` with the exact table name. To add a raster, use `terra::writeRaster(x, conn, layer = "NewElevation")`. Finish any open DBI transaction before writing: GDAL writes through a separate connection, so DBI cannot roll back that operation. Keep the file available while using a file-backed raster.
- **PostGIS:** Use `terra::rast(conn, layer = "public.elev", mode = 2L)` for a table registered in `raster_columns`. GDAL connects separately and needs its own credentials, for example via `PGPASSWORD` or `~/.pgpass`. If the credentials are unavailable to GDAL, or your filter needs double quotes, use `query = ...` with `ST_AsGDALRaster()` to return raster bytes over the open DBI connection.

See the R help for [`vect`](man/vect-dbi.Rd), [`writeVector`](man/writeVector-dbi.Rd), [`rast`](man/rast-dbi.Rd), [`writeRaster`](man/writeRaster-dbi.Rd), and [`writeRasterBlob`](man/writeRasterBlob.Rd) for arguments, format limits, and examples.
