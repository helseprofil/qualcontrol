#' @title Dekningsgrad per strata
#' @description
#' Beregner dekningsgrad for siste tilgjengelige år,
#' gruppert etter GEOniv og øvrige dimensjoner.
#'
#' Bruker SPVFLAGG == 0 dersom SPVFLAGG finnes.
#' Ellers brukes første tilgjengelige TELLER-kolonne
#' etter prioriteringen i select_teller_pri().
#'
#' @param dbname Navn på DuckDB-database. NULL bruker QC-databasen.
#' @param table Tabellnavn. NULL bruker newcube.
#'
#' @return Filtrerbar tabell med dekningsgrad per strata.
#' @export
check_coverage_strata <- function(dbname = NULL, table = NULL, save = TRUE) {

  if (is.null(table)) table <- "newcube"

  qccon <- qc_connect(dbname = dbname)
  on.exit(khtools::duckdb_disconnect(qccon), add = TRUE)

  msg_qc_cubename(qccon)

  if (!table %in% khtools::duckdb_get_tables(qccon)) {
    stop(sprintf("Tabellen '%s' finnes ikke.", table), call. = FALSE)
  }

  cols <- khtools::duckdb_get_columns(qccon, table)

  required <- c("AAR", "GEOniv")
  missing <- setdiff(required, cols)

  if (length(missing)) {
    stop(
      sprintf(
        "Manglende kolonner i '%s': %s",
        table,
        paste(missing, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  colinfo <- identify_coltypes(cols)

  by <- c(
    "GEOniv",
    setdiff(colinfo$dims.new, c("GEO", "GEOniv", "AAR"))
  )

  # Velg kolonne og uttrykk for dekningsgrad
  if ("SPVFLAGG" %in% cols) {

    value <- "SPVFLAGG"
    value_sql <- khtools::sql_quote_I(qccon, value)

    count_sql <- sprintf(
      "COUNT(*) FILTER (WHERE %s = 0)",
      value_sql
    )

  } else {

    value <- select_teller_pri(colinfo$vals.new)

    if (is.na(value)) {
      stop(
        sprintf(
          "Ingen SPVFLAGG- eller TELLER-kolonne funnet i '%s'.",
          table
        ),
        call. = FALSE
      )
    }

    value_sql <- khtools::sql_quote_I(qccon, value)
    count_sql <- sprintf("COUNT(%s)", value_sql)
  }

  by_sql <- paste(
    khtools::sql_quote_I(qccon, by),
    collapse = ", "
  )

  table_sql <- khtools::sql_quote_I(qccon, table)
  aar_sql <- khtools::sql_quote_I(qccon, "AAR")

  sql <- sprintf("
    SELECT
      %s,
      COUNT(*) AS N_totalt,
      %s AS N_har_tall,
      ROUND(
        100.0 * %s / COUNT(*),
        2
      ) AS 'Dekningsgrad_prosent'
    FROM %s
    WHERE %s = (
      SELECT MAX(%s)
      FROM %s
    )
    GROUP BY %s
    ORDER BY %s
  ",
                 by_sql,
                 count_sql,
                 count_sql,
                 table_sql,
                 aar_sql,
                 aar_sql,
                 table_sql,
                 by_sql,
                 by_sql
  )

  out <- data.table::as.data.table(
    DBI::dbGetQuery(qccon, sql)
  )

  out[, Kontrollkolonne := value]

  data.table::setcolorder(
    out,
    c(by, "Kontrollkolonne", "N_totalt", "N_har_tall", "Dekningsgrad_prosent")
  )

  if(save){
    filename <- get_qc_meta(qccon, "newcube", "filename")
    cube <- get_qc_meta(qccon, "general", "cubename")
    savepath <- get_table_savefolder(cube)
    save_table_output(table = out, savepath = savepath, cubefile = filename, suffix = "dekningsgrad")
  }

  for (col in by) data.table::set(out, j = col, value = as.factor(out[[col]]))

  return(tab_output(
    table = out,
    nosearchcolumns = c("N_totalt", "N_har_tall", "Dekningsgrad_prosent")
  ))
}
