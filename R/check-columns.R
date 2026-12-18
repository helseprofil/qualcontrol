#' @title compare_colnames
#' @description
#' Compares column names between new and old cubes in DuckDB.
#' Reports new, expired and uncensored columns.
#' @export
compare_colnames <- function() {
  qccon <- qc_connect()
  on.exit(khtools::duckdb_disconnect(qccon), add = TRUE)
  msg_qc_cubename(qccon)

  if(!khtools::duckdb_table_exists(qccon, "newcube")){
    stop("newcube finnes ikke i databasen, kjør readfiles() for å laste inn filer")
  }

  new.cols <- setdiff(khtools::duckdb_get_columns(qccon, "newcube"), .qc_misc_cols)

  if(!khtools::duckdb_table_exists(qccon, "oldcube")){
    cat("Kolonner i newcube: ", paste(new.cols, collapse = ", "))
    return(invisible(NULL))
  }

  old.cols <- setdiff(khtools::duckdb_get_columns(qccon, "oldcube"), .qc_misc_cols)
  new.uprikk <- grep("_uprikk$", new.cols, value = T)
  old.uprikk <- grep("_uprikk$", old.cols, value = T)

  newcols <- setdiff(new.cols, c(new.uprikk, old.cols))
  expcols <- setdiff(old.cols, c(old.uprikk, new.cols))

  msgnew <- if(length(newcols) == 0){
    "\n- No new columns."
  } else {
    sprintf("\n- New columns found: %s", paste(newcols, collapse = ", "))
  }

  msgexp <- if(length(expcols) == 0){
    "\n- No expired columns."
  } else {
    sprintf("\n- Expired columns found: %s", paste(expcols, collapse = ", "))
  }

  msguprikk <- if(length(new.uprikk) == 0){
    "\n- No '_uprikk'-columns in new file"
  } else {
    sprintf("\n- New file _uprikk columns: %s", paste(new.uprikk, collapse = ", "))
  }

  cat("- Columns in new file: ", paste(new.cols, collapse = ", "))
  cat(msgnew, msgexp, msguprikk, sep = "")

  invisible(NULL)
}

#' @title Sammenlign dimensjonsnivåer
#' @description
#' Sammenligner dimensjonene i `newcube` og `oldcube` i DuckDB.
#'
#' Beregner antall unike nivåer i hver dimensjon i `newcube`,
#' og identifiserer nye og utgåtte nivåer sammenlignet med `oldcube`.
#'
#' Nye og utgåtte GEO-koder skrives ut i konsollen og vises som
#' "Se egen liste" i resultattabellen.
#'
#' Dersom `oldcube` ikke finnes, rapporteres bare antall nivåer
#' i hver dimensjon i `newcube`.
#'
#' @return En `data.table` med dimensjonsnavn, antall nivåer og
#' eventuelle nye og utgåtte nivåer.
#' @export
compare_dimensions <- function() {

  qccon <- qc_connect()
  on.exit(khtools::duckdb_disconnect(qccon), add = TRUE)
  msg_qc_cubename(qccon)

  if(!khtools::duckdb_table_exists(qccon, "newcube")){
    stop("newcube finnes ikke i databasen, kjør readfiles() for å laste inn filer")
  }

  has.old <- khtools::duckdb_table_exists(qccon, "oldcube")
  new.cols <- khtools::duckdb_get_columns(qccon, "newcube")
  old.cols <- if(has.old) khtools::duckdb_get_columns(qccon, "oldcube") else NULL

  colinfo <- identify_coltypes(new.cols, old.cols)
  dims <- if(has.old){
    colinfo$commondims
  } else {
    colinfo$dims.new
  }

  out <- data.table::data.table(Dimension = dims,
                                `N levels` = integer(length(dims)))

  if(has.old){
    out[, let(`New levels` = "", `Expired levels` = "")]
  }

  geo.new <- character()
  geo.old <- character()

  for(i in seq_along(dims)){
    dim <- dims[[i]]
    qdim <- khtools::sql_quote_I(qccon, dim)
    qnew <- khtools::sql_quote_I(qccon, "newcube")

    # Antall unike nivåer, inkludert NULL
    sql <- sprintf(
    "SELECT COUNT(DISTINCT %s) +
    CASE WHEN COUNT(*) > COUNT(%s) THEN 1 ELSE 0 END AS n
    FROM %s",
    qdim, qdim, qnew
    )

    data.table::set(out, i = i, j = "N levels",
                    value = as.integer(DBI::dbGetQuery(qccon, sql)$n)
    )

    if(!has.old) next

    # Dimensjon finnes bare i newcube
    if(!dim %in% old.cols){

      sql <- sprintf(
        "SELECT DISTINCT %s AS level
         FROM %s
         ORDER BY level",
        qdim, qnew
      )

      if(dim == "GEO"){
        geo.new <- as.character(DBI::dbGetQuery(qccon, sql)$level)
        if(length(geo.new)){
          data.table::set(out, i = i, j = "New levels", "Se egen liste")
        }
      } else {
        sql <- sprintf(
        "SELECT STRING_AGG(
           COALESCE(CAST(level AS VARCHAR), 'NA'),
           ', ' ORDER BY level
         ) AS levels
         FROM (%s)",
        sql)

        levels <- DBI::dbGetQuery(qccon, sql)$levels

        data.table::set(out, i = i, j = "New levels",
                        value = ifelse(is.na(levels), "", levels))
      }
      next
    }

    qold <- khtools::sql_quote_I(qccon, "oldcube")

    # Finn nye og utgåtte nivåer
    sql.new <- sprintf(
      "SELECT DISTINCT %s AS level FROM %s
      EXCEPT SELECT DISTINCT %s AS level FROM %s",
      qdim, qnew, qdim, qold
    )

    sql.old <- sprintf(
      "SELECT DISTINCT %s AS level FROM %s
     EXCEPT
     SELECT DISTINCT %s AS level FROM %s",
      qdim, qold, qdim, qnew
    )

    # GEO: skriv ut egne lister
    if(dim == "GEO"){

      geo.new <- as.character(DBI::dbGetQuery(
        qccon, sprintf("SELECT level FROM (%s) ORDER BY level", sql.new)
      )$level)

      geo.old <- as.character(DBI::dbGetQuery(
        qccon, sprintf("SELECT level FROM (%s) ORDER BY level", sql.old)
      )$level)

      if(length(geo.new)){
        data.table::set(out, i = i, j = "New levels", "Se egen liste")
      }

      if(length(geo.old)){
        data.table::set(out, i = i, j = "Expired levels", "Se egen liste")
      }

      next
    }

    # Øvrige dimensjoner: samle nivåene som tekst
    sql <- sprintf(
      "SELECT
       (SELECT STRING_AGG(
          COALESCE(CAST(level AS VARCHAR), 'NA'),
          ', ' ORDER BY level
        ) FROM (%s)) AS newlevels,
       (SELECT STRING_AGG(
          COALESCE(CAST(level AS VARCHAR), 'NA'),
          ', ' ORDER BY level
        ) FROM (%s)) AS oldlevels",
      sql.new, sql.old
    )

    levels <- DBI::dbGetQuery(qccon, sql)

    data.table::set(out, i = i, j = "New levels",
                    value = ifelse(is.na(levels$newlevels), "", levels$newlevels))

    data.table::set(out, i = i, j = "Expired levels",
                    value = ifelse(is.na(levels$oldlevels), "", levels$oldlevels))
  }

  if(length(geo.new) || length(geo.old)){

    n <- max(length(geo.new), length(geo.old))

    length(geo.new) <- n
    length(geo.old) <- n

    geo.diff <- data.table::data.table(
      `Ny GEO` = geo.new,
      `Utgått GEO` = geo.old
    )

    utils::View(geo.diff, title = "Nye og utgåtte GEO-koder")
  }

    return(out[])
}
