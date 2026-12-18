#' @title init_qc_meta
#' @description intiates metadata table for filenames etc.
#' @param con connection
#' @keywords internal
#' @noRd
init_qc_meta <- function(con) {
  invisible(DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS qc_meta (
      name TEXT,
      key TEXT,
      value TEXT
    )
  "))
}

set_qc_meta <- function(con, name, key, value) {
  invisible(DBI::dbExecute(con, sprintf(
    "DELETE FROM qc_meta WHERE name = %s AND key = %s",
    khtools::sql_quote_S(con, name),
    khtools::sql_quote_S(con, key)
  )))

  invisible(DBI::dbExecute(con, sprintf(
    "INSERT INTO qc_meta VALUES (%s, %s, %s)",
    khtools::sql_quote_S(con, name),
    khtools::sql_quote_S(con, key),
    khtools::sql_quote_S(con, value)
  )))
  invisible(NULL)
}


get_qc_meta <- function(con, name, key) {
  DBI::dbGetQuery(con, sprintf(
    "SELECT value FROM qc_meta WHERE name = %s AND key = %s",
    khtools::sql_quote_S(con, name),
    khtools::sql_quote_S(con, key)))$value
}

#' @title msg_qc_cubename
#' @description Rapporterer hvilken kube som er aktiv i QC-databasen.
#' @param con DuckDB-tilkobling.
#' @keywords internal
#' @noRd
msg_qc_cubename <- function(con) {
  cubename <- get_qc_meta(con, "general", "cubename")

  if (length(cubename) != 1L || is.na(cubename) || !nzchar(cubename)) {
    stop("Kubenavn mangler i qc_meta", call. = FALSE)
  }

  khtools::msg("* Kvalitetskontroll av kube:", cubename, "\n")
  invisible(NULL)
}

#' @keywords internal
#' @noRd
qc_connect <- function(){
  tryCatch(
    khtools::duckdb_connect(
      dbname = getOption("kh.workdb")$qualcontrol
    ),
    error = function(e){
      stop(
        "QC-arbeidsdatabasen kunne ikke åpnes.\n",
        "Kjør qualcontrol::readfiles() for å opprette databasen ",
        "og laste inn kubefilene før videre kvalitetskontroll.\n",
        "Opprinnelig feil: ", conditionMessage(e),
        call. = FALSE
      )
    }
  )
}
