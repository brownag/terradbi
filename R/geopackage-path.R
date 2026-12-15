.geopackage_main_path <- function(conn, source_error) {
    if (!inherits(conn, "SQLiteConnection") || !DBI::dbIsValid(conn)) {
        stop(source_error, call. = FALSE)
    }
    databases <- DBI::dbGetQuery(conn, "PRAGMA database_list")
    path <- databases$file[databases$name == "main"]
    if (length(path) != 1L || !nzchar(path) || !file.exists(path)) {
        stop(source_error, call. = FALSE)
    }
    path
}
