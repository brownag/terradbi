main <- function(database, port) {
    library(terradbi)
    connect <- function() {
        DBI::dbConnect(RPostgres::Postgres(), host = "127.0.0.1",
            port = port, dbname = database, user = database,
            password = Sys.getenv("PGPASSWORD"), connect_timeout = "5")
    }
    conn <- connect()
    on.exit(DBI::dbDisconnect(conn))
    DBI::dbExecute(conn, "CREATE EXTENSION IF NOT EXISTS postgis_raster")

    cat(R.version.string, "\n")
    cat("terra", as.character(packageVersion("terra")), "\n")
    cat("GDAL", terra::gdal(), "\n")
    cat("RPostgres", as.character(packageVersion("RPostgres")), "\n")
    cat(DBI::dbGetQuery(conn, "SELECT version()")[[1L]], "\n")
    cat(DBI::dbGetQuery(conn, "SELECT postgis_full_version()")[[1L]], "\n")

    DBI::dbExecute(conn, "CREATE SCHEMA fixtures")
    DBI::dbExecute(conn, paste(
        "CREATE TABLE fixtures.points",
        "(id integer PRIMARY KEY, label text, geom geometry(Point, 4326))"
    ))
    DBI::dbExecute(conn, paste(
        "INSERT INTO fixtures.points VALUES",
        "(1, 'alpha', ST_SetSRID(ST_MakePoint(10, 20), 4326)),",
        "(2, 'beta', ST_SetSRID(ST_MakePoint(30, 40), 4326))"
    ))

    check_points <- function(points, ids, labels, xy) {
        points <- points[order(points$id), ]
        stopifnot(identical(points$id, ids), identical(points$label, labels),
            isTRUE(all.equal(unname(terra::crds(points)), xy)))
    }
    points <- terra::vect(conn, layer = "fixtures.points")
    check_points(points, 1:2, c("alpha", "beta"),
        rbind(c(10, 20), c(30, 40)))
    stopifnot(terra::same.crs(points, "EPSG:4326"))
    cat("PASS: named vector attributes, coordinates and CRS\n")

    DBI::dbExecute(conn, paste(
        "INSERT INTO spatial_ref_sys (srid, auth_name, auth_srid, srtext, proj4text)",
        "SELECT 990001, 'TEST', 990001, srtext, proj4text FROM spatial_ref_sys",
        "WHERE srid = 32631"
    ))
    DBI::dbExecute(conn, paste(
        "CREATE TABLE fixtures.custom_points",
        "(id integer PRIMARY KEY, label text, geom geometry(Point, 990001))"
    ))
    DBI::dbExecute(conn, paste(
        "INSERT INTO fixtures.custom_points VALUES",
        "(1, 'custom', ST_SetSRID(ST_MakePoint(500000, 1000000), 990001))"
    ))
    custom <- terra::vect(conn, layer = "fixtures.custom_points")
    check_points(custom, 1L, "custom", rbind(c(500000, 1000000)))
    stopifnot(terra::same.crs(custom, "EPSG:32631"))
    cat("PASS: named vector preserves the custom SRID's catalog CRS\n")

    DBI::dbExecute(conn,
        "CREATE TABLE fixtures.dem (rid integer PRIMARY KEY, rast raster)")
    DBI::dbExecute(conn, paste(
        "INSERT INTO fixtures.dem VALUES (1, ST_SetValues(",
        "ST_AddBand(ST_MakeEmptyRaster(2, 2, 100, 200, 10, -10, 0, 0, 3857),",
        "'16BSI'::text, 0, -9999), 1, 1, 1, ARRAY[[1, 2], [3, 4]]",
        "::double precision[][]))"
    ))
    registered <- DBI::dbGetQuery(conn,
        "SELECT AddRasterConstraints('fixtures'::name, 'dem'::name, 'rast'::name)")
    stopifnot(isTRUE(registered[[1L]]))
    raster <- terra::rast(conn, layer = "fixtures.dem")
    stopifnot(identical(as.numeric(terra::values(raster)), c(1, 2, 3, 4)),
        identical(unname(as.vector(terra::ext(raster))), c(100, 120, 180, 200)),
        terra::same.crs(raster, "EPSG:3857"))
    cat("PASS: named raster values, extent and CRS\n")

    make_point <- function(id, label, wkt) {
        point <- terra::vect(wkt, crs = "EPSG:4326")
        point$id <- id
        point$label <- label
        point
    }
    layer <- "fixtures.written"
    check_written <- function(ids, labels, xy) {
        reader <- connect()
        on.exit(DBI::dbDisconnect(reader))
        check_points(terra::vect(reader, layer = layer), ids, labels, xy)
    }
    terra::writeVector(make_point(1L, "created", "POINT (1 2)"), conn,
        layer = layer)
    check_written(1L, "created", rbind(c(1, 2)))
    cat("PASS: vector create persisted the initial point\n")

    terra::writeVector(make_point(2L, "replaced", "POINT (3 4)"), conn,
        layer = layer, overwrite = TRUE)
    check_written(2L, "replaced", rbind(c(3, 4)))
    cat("PASS: vector replace removed the initial point\n")

    terra::writeVector(make_point(3L, "appended", "POINT (5 6)"), conn,
        layer = layer, append = TRUE)
    check_written(2:3, c("replaced", "appended"), rbind(c(3, 4), c(5, 6)))
    cat("PASS: vector append retained both points\n")
}

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
main(args[[1L]], as.integer(args[[2L]]))
