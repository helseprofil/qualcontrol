# COMPARE
#' @title make_comparecube
#' @description
#' Oppretter flaggede kuber og sammenligner ny og gammel kube.
#' Eksporterer valgte tabeller til CSV dersom dumps er angitt.
#' @param con DuckDB-tilkobling.
#' @param outliers Skal ekstremverdier beregnes? Standard TRUE.
#' @param dumps Tabeller som skal eksporteres til CSV.
#'   NULL betyr ingen eksport.
#' @return Usynlig NULL.
#' @export
make_comparecube <- function(con, outliers = TRUE, dumps = getOption("qualcontrol.dumps")){

  # Opprett flaggede kuber
  make_flagged_cubes(con = con, outliers = outliers)
  has_old <- khtools::duckdb_table_exists(con, "oldcube_flag")

  if(!has_old){
    khtools::duckdb_drop_tables(con, "comparecube")
    save_cube_dumps(con = con, dumps = dumps)
    return(invisible(NULL))
  }

  colinfo <- identify_coltypes(khtools::duckdb_get_columns(con, "newcube_flag"),
                               khtools::duckdb_get_columns(con, "oldcube_flag"))


  # Kobling, diffberegning og formattering av comparecube
  dims <- colinfo$commondims
  vals <- colinfo$commonvals

  if(!length(dims)) stop("Ingen felles dimensjoner", call. = FALSE)

  join_sql <- paste(sprintf("n.%s IS NOT DISTINCT FROM o.%s",
                            khtools::sql_quote_I(con, dims), khtools::sql_quote_I(con, dims)),
                    collapse = " AND ")

  idcols <- unique(c("GEOniv", "newrow", dims))
  id_sql <- sprintf("n.%s", khtools::sql_quote_I(con, idcols))

  # Felles verdikolonner med suffix
  newcols <- sprintf("n.%s AS %s",
                     khtools::sql_quote_I(con, vals),
                     khtools::sql_quote_I(con, paste0(vals, "_new")))

  oldcols <- sprintf("o.%s AS %s",
                     khtools::sql_quote_I(con, vals),
                     khtools::sql_quote_I(con, paste0(vals, "_old")))

  # Absolutte og relative differanser
  diff_sql <- character()
  diffcols <- character()
  difforder <- character()

  for (val in vals) {
    new <- khtools::sql_quote_I(con, paste0(val, "_new"))
    old <- khtools::sql_quote_I(con, paste0(val, "_old"))
    diff <- khtools::sql_quote_I(con, paste0(val, "_diff"))

    diff_sql <- c(diff_sql, sprintf(
    "CASE WHEN %s IS NULL AND %s IS NULL THEN 0 ELSE %s - %s END AS %s",
      new, old,
      new, old,
      diff))

    diffcols <- c(diffcols, paste0(val, "_diff"))
    difforder <- c(difforder, paste0(val, "_diff"))

    if (!val %in% c("SPVFLAGG", "RATE.n", "RATE.n_uprikk")) {
      reldiff <- khtools::sql_quote_I(con, paste0(val, "_reldiff"))
      diff_sql <- c(diff_sql, sprintf(
      "CASE WHEN %s IS NULL AND %s IS NULL THEN 1 ELSE %s / NULLIF(%s, 0) END AS %s",
      new, old,
      new, old,
      reldiff))

      difforder <- c(difforder, paste0(val, "_reldiff"))
    }
  }

  # Marker rader med minst én differanse > 0.1
  anydiff_sql <- if(length(diffcols)){
    sprintf("CASE WHEN %s THEN 1 ELSE 0 END AS %s",
      paste(sprintf("ABS(%s) > 0.1", khtools::sql_quote_I(con, diffcols)), collapse = " OR "),
      khtools::sql_quote_I(con, "any_diffs")
    )
  } else {
    "0 AS any_diffs"
  }

  # Eksplisitt kolonnerekkefølge
  valueorder <- as.vector(rbind(paste0(vals, "_new"), paste0(vals, "_old")))
  colorder <- c(idcols, valueorder, difforder, "any_diffs")

  # Koble sammen kubene
  joined_sql <- sprintf(
    "SELECT %s FROM %s AS n
    LEFT JOIN %s AS o
    ON %s",
    paste(c(id_sql, newcols, oldcols), collapse = ",\n"),
    khtools::sql_quote_I(con, "newcube_flag"),
    khtools::sql_quote_I(con, "oldcube_flag"),
    join_sql
  )

  # Beregn differanser
  diff_select <- if(length(diff_sql)) {
    sprintf("SELECT *, %s FROM joined",
            paste(diff_sql, collapse = ",\n"))
  } else {
    "SELECT * FROM joined"
  }

  # Endelig SQL med eksplisitt kolonnerekkefølge
  sql <- sprintf(
    "WITH joined AS (%s),
   differences AS (%s),
   flagged AS (SELECT *, %s FROM differences)
   SELECT %s FROM flagged",
    joined_sql,
    diff_select,
    anydiff_sql,
    paste(khtools::sql_quote_I(con, colorder), collapse = ", ")
  )

  khtools::duckdb_drop_tables(con, "comparecube")
  khtools::duckdb_create_new_table(con, "comparecube", sql)

  save_cube_dumps(con = con, dumps = dumps)
  invisible(NULL)
}


# FLAGGEDE KUBER ----

#' @title make_flagged_cubes
#'
#' @description
#' Oppretter newcube_flag og eventuelt oldcube_flag i DuckDB.
#'
#' Tilpasser dimensjoner mellom ny og gammel kube, identifiserer
#' nye og utgåtte dimensjonsnivåer og beregner eventuelt ekstremverdier.
#'
#' Dersom oldcube ikke finnes, opprettes bare newcube_flag.
#'
#' @inheritParams comparecube con outliers
#' @return Usynlig NULL. Oppretter tabeller i DuckDB.
#' @keywords internal
#' @noRd
make_flagged_cubes <- function(con, outliers = TRUE) {
  if (!khtools::duckdb_table_exists(con, "newcube")) {
    stop("newcube finnes ikke i DuckDB", call. = FALSE)
  }

  khtools::msg("Flagger nye rader og ekstremverdier:")

  has_old <- khtools::duckdb_table_exists(con, "oldcube")
  colinfo <- if(has_old){
    identify_coltypes(khtools::duckdb_get_columns(con, "newcube"),
                      khtools::duckdb_get_columns(con, "oldcube"))
    } else {
    identify_coltypes(khtools::duckdb_get_columns(con, "newcube"))
  }

  outlierval <- select_outliercol(colinfo)
  flagcubeprep <- prepare_cube_flags(con = con, colinfo = colinfo, has_old = has_old)

  khtools::msg("- newcube_flag")
  sql <- sprintf("SELECT n.*, %s AS newrow
                 FROM (SELECT *%s FROM newcube) n",
                 flagcubeprep$newrow_sql, flagcubeprep$newcols_sql)
  khtools::duckdb_drop_tables(con, "newcube_flag")
  khtools::duckdb_create_new_table(con, "newcube_flag", sql)

  if(has_old) {
    khtools::msg("- oldcube_flag")
    sql <- sprintf("SELECT o.*, %s AS exprow
                   FROM (SELECT *%s FROM oldcube) o",
                   flagcubeprep$exprow_sql, flagcubeprep$oldcols_sql
    )
    khtools::duckdb_drop_tables(con, "oldcube_flag")
    khtools::duckdb_create_new_table(con, "oldcube_flag", sql)
  } else {
    khtools::duckdb_drop_tables(con, "oldcube_flag")
  }

  # Oppdater colinfo bare dersom dimensjoner er lagt til
  if (has_old && (nzchar(flagcubeprep$newcols_sql) || nzchar(flagcubeprep$oldcols_sql))) {
    colinfo <- identify_coltypes(
      khtools::duckdb_get_columns(con, "newcube_flag"),
      khtools::duckdb_get_columns(con, "oldcube_flag")
    )
  }

  if (outliers && !is.na(outlierval)) {
    split_geoniv(con, "newcube_flag")
    flag_outliers(con = con, source = "newcube_flag", outlierval = outlierval, dims = colinfo$dims.new, change = FALSE)
    add_change(con = con, source = "newcube_flag", outlierval = outlierval, dims = colinfo$dims.new)
    flag_outliers(con = con, source = "newcube_flag", outlierval = outlierval, dims = colinfo$dims.new, change = TRUE)

    if (has_old) {
      split_geoniv(con, "oldcube_flag")
      flag_outliers(con = con, source = "oldcube_flag", outlierval = outlierval, dims = colinfo$dims.old, change = FALSE)
      add_change(con = con, source = "oldcube_flag", outlierval = outlierval, dims = colinfo$dims.old)
      flag_outliers(con = con, source = "oldcube_flag", outlierval = outlierval, dims = colinfo$dims.old, change = TRUE)
      identify_new_outlier(con = con, newtable = "newcube_flag", oldtable = "oldcube_flag", dims = colinfo$commondims)
    }
  }
  invisible(NULL)
}


#' @keywords internal
#' @noRd
prepare_cube_flags <- function(con, colinfo, has_old) {

  totals.new <- list()
  totals.old <- list()
  newcols_sql <- ""
  oldcols_sql <- ""
  newrow_sql <- "1"
  exprow_sql <- "1"

  if (has_old) {

    for (dim in colinfo$expdims) {
      sql <- sprintf("SELECT DISTINCT %s FROM oldcube", khtools::sql_quote_I(con, dim))
      values <- data.table::as.data.table(DBI::dbGetQuery(con, sql))
      total <- find_total(values, dim)

      if (length(total) != 1L || is.na(total)) {
        stop(sprintf("Dimensjonen %s mangler i newcube, og oldcube har ikke noen totalverdi", dim), call. = FALSE)
      }
      totals.new[[dim]] <- total
    }

    types.old <- khtools::duckdb_get_column_types(con, "oldcube")
    newcube_totals <- vapply(names(totals.new), function(dim) {
      sprintf("CAST(%s AS %s) AS %s",
              as.character(DBI::dbQuoteLiteral(con, totals.new[[dim]])),
              types.old[[dim]],
              khtools::sql_quote_I(con, dim))
    }, character(1))

    if (length(newcube_totals)) {
      newcols_sql <- sprintf(", %s", paste(newcube_totals, collapse = ", "))
    }

    for (dim in colinfo$newdims) {
      sql <- sprintf("SELECT DISTINCT %s FROM newcube", khtools::sql_quote_I(con, dim))
      values <- data.table::as.data.table(DBI::dbGetQuery(con, sql))
      total <- find_total(values, dim)

      if (length(total) != 1L || is.na(total)) {
        stop(sprintf("Dimensjonen %s mangler i oldcube, og newcube har ikke noen totalverdi", dim), call. = FALSE)
      }
      totals.old[[dim]] <- total
    }

    types.new <- khtools::duckdb_get_column_types(con, "newcube")
    oldcube_totals <- vapply(names(totals.old), function(dim) {
      sprintf("CAST(%s AS %s) AS %s",
              as.character(DBI::dbQuoteLiteral(con, totals.old[[dim]])),
              types.new[[dim]],
              khtools::sql_quote_I(con, dim))
    }, character(1))

    if (length(oldcube_totals)) {
      oldcols_sql <- sprintf(", %s", paste(oldcube_totals, collapse = ", "))
    }

    commondims <- union(colinfo$commondims, c(names(totals.new), names(totals.old)))

    join_sql <- paste(
      sprintf("n.%s IS NOT DISTINCT FROM o.%s",
              khtools::sql_quote_I(con, commondims),
              khtools::sql_quote_I(con, commondims)),
      collapse = " AND "
    )

    newrow_sql <- sprintf(
      "CASE WHEN EXISTS (
         SELECT 1 FROM (SELECT *%s FROM oldcube) o
         WHERE %s
       ) THEN 0 ELSE 1 END",
      oldcols_sql, join_sql
    )

    exprow_sql <- sprintf(
      "CASE WHEN EXISTS (
         SELECT 1 FROM newcube_flag n
         WHERE %s
       ) THEN 0 ELSE 1 END",
      join_sql
    )
  }

  list(
    newcols_sql = newcols_sql,
    oldcols_sql = oldcols_sql,
    newrow_sql = newrow_sql,
    exprow_sql = exprow_sql
  )
}

#' @title split_geoniv
#' @description
#' Deler kommunenivået i store (K) og små (k) kommuner
#' basert på befolkningsvekter.
#'
#' Kommunekoder som slutter på 99 beholdes som K.
#' Øvrige geografiske nivåer endres ikke.
#'
#' @inheritParams qc_file_load_and_format con tablename
#' @return Usynlig NULL.
#' @keywords internal
#' @noRd
split_geoniv <- function(con, tablename){

  sql <- sprintf(
    "UPDATE %s
     SET GEOniv = CASE
       WHEN WEIGHTS < 10000
         AND RIGHT(GEO, 2) <> '99'
       THEN 'k'
       ELSE 'K'
     END
     WHERE GEOniv IN ('K', 'k')",
    khtools::sql_quote_I(con, tablename)
  )

  invisible(DBI::dbExecute(con, sql))
}

#' @title flag_outliers
#' @description Beregner vektede kvantilgrenser og flagger ekstremverdier i DuckDB.
#' @inheritParams comparecube con
#' @param source Kildetabell i DuckDB.
#' @param outlierval Verdikolonne for ekstremverdiberegning.
#' @param dims dimensjonskolonner i for gruppering
#' @param change Beregn ekstremverdier for endringsvariabelen.
#' @return Usynlig NULL. Oppdaterer kildetabellen.
#' @keywords internal
#' @noRd
flag_outliers <- function(con, source, outlierval, dims, change = FALSE) {

  val <- if (change) paste0("change_", outlierval) else outlierval
  prefix <- if (change) "change_" else ""

  if(change){
    years <- DBI::dbGetQuery(con, sprintf(
      "SELECT COUNT(DISTINCT AAR) AS n FROM %s", khtools::sql_quote_I(con, source)))$n
    if(years < 2L) return(invisible(NULL))
  }

  by <- unique(sub("^GEO$", "GEOniv", setdiff(dims, "AAR")))
  cols <- unique(c(by, "WEIGHTS", val))

  sql <- sprintf(
    "SELECT %s FROM %s WHERE GEOniv IS NOT NULL",
    paste(khtools::sql_quote_I(con, cols), collapse = ", "),
    khtools::sql_quote_I(con, source)
  )

  dt <- data.table::as.data.table(DBI::dbGetQuery(con, sql))
  if(!nrow(dt)) return(invisible(NULL))

  g <- collapse::GRP(dt, by = by)
  w <- dt[["WEIGHTS"]]

  cutoffs <- collapse::fmutate(
    g[["groups"]],
    MIN = collapse::fmin(dt[[val]], g = g),
    wq25 = collapse::fnth(dt[[val]], n = 0.25, g = g, w = w, ties = 1),
    wq50 = collapse::fnth(dt[[val]], n = 0.50, g = g, w = w, ties = 1),
    wq75 = collapse::fnth(dt[[val]], n = 0.75, g = g, w = w, ties = 1),
    MAX = collapse::fmax(dt[[val]], g = g),
    LOW = wq25 - 1.5 * (wq75 - wq25),
    HIGH = wq75 + 1.5 * (wq75 - wq25)
  )

  data.table::setDT(cutoffs)

  if(change) {
    cols <- setdiff(names(cutoffs), by)
    data.table::setnames(cutoffs, cols, paste0(prefix, cols))
  }

  rm(dt, g, w)
  gc(verbose = FALSE)

  tmp <- paste0(source, "_quantiles_tmp")
  on.exit(khtools::duckdb_drop_tables(con, tmp), add = TRUE)
  khtools::duckdb_write_table(con = con, tablename = tmp, data = cutoffs, temp = TRUE)
  khtools::duckdb_merge_tables(con = con, mergeto = source, mergefrom = tmp, join_cols = by, .silent = T)

  outliercol <- paste0(prefix, "OUTLIER")
  low <- paste0(prefix, "LOW")
  high <- paste0(prefix, "HIGH")
  khtools::duckdb_ensure_columns(con, source, stats::setNames("INTEGER", outliercol))

  sql <- sprintf(
  "UPDATE %s
  SET %s = CASE WHEN %s < %s OR %s > %s THEN 1 ELSE 0 END",
    khtools::sql_quote_I(con, source),
    khtools::sql_quote_I(con, outliercol),
    khtools::sql_quote_I(con, val),
    khtools::sql_quote_I(con, low),
    khtools::sql_quote_I(con, val),
    khtools::sql_quote_I(con, high)
  )

  invisible(DBI::dbExecute(con, sql))
  invisible(NULL)
}

#' @title add_change
#' @description
#' Beregner prosentvis endring fra siste tilgjengelige verdi
#' innen hver dimensjonskombinasjon, sortert etter AAR.
#' @inheritParams flag_outliers con source outlierval dims
#' @return Usynlig NULL. Legger til change_<outlierval> i kildetabellen.
#' @keywords internal
#' @noRd
add_change <- function(con, source, outlierval, dims) {

  table <- khtools::sql_quote_I(con, source)
  val <- khtools::sql_quote_I(con, outlierval)
  changeval <- khtools::sql_quote_I(con, paste0("change_", outlierval))

  # Ingen endringsberegning ved bare ett år
  sql <- sprintf("SELECT COUNT(DISTINCT AAR) AS n FROM %s", table)
  if (DBI::dbGetQuery(con, sql)$n < 2L) return(invisible(NULL))

  # Alle dimensjoner unntatt AAR
  dims <- setdiff(dims, "AAR")
  partition <- paste(khtools::sql_quote_I(con, dims), collapse = ", ")

  # Minste ikke-nullverdi i hele kuben
  sql <- sprintf("SELECT MIN(%s) AS minval FROM %s WHERE %s <> 0", val, table, val)
  minval <- DBI::dbGetQuery(con, sql)$minval / 2

  # Forrige verdi, der manglende verdier videreføres
  window <- sprintf("PARTITION BY %s ORDER BY AAR
     ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING",
    partition
  )

  khtools::duckdb_ensure_columns(con, source, stats::setNames("DOUBLE", paste0("change_", outlierval)))

  sql <- sprintf(
    "WITH changes AS (
       SELECT
         rowid,
         %s,
         LAST_VALUE(%s IGNORE NULLS) OVER (%s) AS previous
       FROM %s
     )
     UPDATE %s AS t
     SET %s = 100 * (
       c.%s / NULLIF(
         CASE WHEN c.previous = 0 THEN %s
              ELSE c.previous END, 0
       ) - 1
     )
     FROM changes AS c
     WHERE t.rowid = c.rowid",
    val,
    val, window,
    table,
    table,
    changeval,
    val,
    if (is.na(minval)) "NULL" else as.character(minval)
  )

  invisible(DBI::dbExecute(con, sql))
  invisible(NULL)
}

#' @title identify_new_outlier
#' @description
#' Identifiserer uteliggere i newcube_flag som ikke var uteliggere
#' for samme observasjon i oldcube_flag.
#'
#' Kobler på felles dimensjoner, inkludert AAR.
#' Oppdaterer newcube_flag direkte i DuckDB.
#'
#' @inheritParams flag_outliers con dims
#' @param newtable Navn på ny flagget kube
#' @param oldtable Navn på gammel flagget kube
#' @return Usynlig NULL
#' @keywords internal
#' @noRd
identify_new_outlier <- function(con, newtable = "newcube_flag", oldtable = "oldcube_flag", dims) {

  # Kolonner i begge tabeller
  newcols <- khtools::duckdb_get_columns(con, newtable)
  oldcols <- khtools::duckdb_get_columns(con, oldtable)

  if(!"OUTLIER" %in% newcols || !"OUTLIER" %in% oldcols){
    stop("OUTLIER må finnes i begge tabeller")
  }

  if(!"AAR" %in% dims){
    stop("AAR må finnes blant felles dimensjoner")
  }

  # Identifiser hvilke uteliggerkolonner som finnes i begge tabeller
  outliercols <- intersect(
    c("OUTLIER", "change_OUTLIER"),
    intersect(newcols, oldcols)
  )

  # Opprett kolonner for tidligere og nye uteliggere
  prevcols <- sub("OUTLIER$", "PREV_OUTLIER", outliercols)
  newflagcols <- sub("OUTLIER$", "NEW_OUTLIER", outliercols)

  khtools::duckdb_ensure_columns(con = con, table = newtable,
                                 cols = stats::setNames(rep("INTEGER", length(c(prevcols, newflagcols))),
                                                        c(prevcols, newflagcols)))

  newtable_sql <- khtools::sql_quote_I(con, newtable)
  oldtable_sql <- khtools::sql_quote_I(con, oldtable)

  # NULL-sikker kobling på alle felles dimensjoner
  join <- paste(sprintf(
      "n.%s IS NOT DISTINCT FROM o.%s",
      khtools::sql_quote_I(con, dims),
      khtools::sql_quote_I(con, dims)
    ), collapse = " AND ")

  DBI::dbWithTransaction(con, {

    for(i in seq_along(outliercols)){

      outlier <- khtools::sql_quote_I(con, outliercols[i])
      prev <- khtools::sql_quote_I(con, prevcols[i])
      newflag <- khtools::sql_quote_I(con, newflagcols[i])

      # Initialiser alle rader.
      # Uten treff i gammel fil blir PREV_OUTLIER NULL.
      sql <- sprintf(
        "UPDATE %s
         SET %s = NULL,
             %s = CASE WHEN %s = 1 THEN 1 ELSE 0 END",
        newtable_sql,
        prev,
        newflag,
        outlier
      )

      invisible(DBI::dbExecute(con, sql))

      # Hent uteliggerstatus fra gammel fil.
      # Beregn om uteliggeren er ny.
      sql <- sprintf(
        "UPDATE %s AS n
         SET %s = o.%s,
             %s = CASE
               WHEN n.%s = 1 AND COALESCE(o.%s, 0) = 0
               THEN 1
               ELSE 0
             END
         FROM %s AS o
         WHERE %s",
        newtable_sql,
        prev, outlier,
        newflag,
        outlier, outlier,
        oldtable_sql,
        join
      )

      invisible(DBI::dbExecute(con, sql))
    }
  })

  invisible(NULL)
}

# LAGRE DUMPER ----

#' @title save_cube_dumps
#' @description
#' Oppretter QC-mapper, arkiverer tidligere CSV-filer
#' og eksporterer valgte DuckDB-tabeller.
#'
#' @inheritParams make_flagged_cubes con
#' @param dumps Tabeller som skal eksporteres. NULL gir ingen eksport.
#' @return Usynlig NULL.
#' @keywords internal
#' @noRd
save_cube_dumps <- function(con, dumps = getOption("qualcontrol.dumps")){

  if (is.null(dumps) || !length(dumps)) return(invisible(NULL))
  cubename <- get_qc_meta(con, "general", "cubename")
  if(length(cubename) != 1L || is.na(cubename) || !nzchar(cubename)) stop("Kubenavn mangler i qc_meta", call. = FALSE)

  # Opprett mappestruktur
  generate_qcfolders(cubename = cubename, year = getOption("qualcontrol.profileyear"))
  path <- get_dump_folder(cubename)

  # Eksporter ønskede tabeller
  khtools::msg("Skriver fildumper")
  for (dump in dumps) save_dump(con = con, dump = dump, path = path)
  invisible(NULL)
}

#' @title save_dump
#' @description
#' Eksporterer en flagget kube eller comparecube fra DuckDB til CSV.
#' Filnavn hentes fra qc_meta.
#'
#' @inheritParams make_flagged_cubes con
#' @param dump Tabell som skal eksporteres.
#' @param path Mappe for CSV-eksport.
#' @return Usynlig NULL.
#' @keywords internal
#' @noRd
save_dump <- function(con, dump, path) {
  if(!dump %in% c("newcube_flag", "oldcube_flag", "comparecube")) {
    stop(sprintf("Ukjent dump: %s", dump), call. = FALSE)
  }

  if (!khtools::duckdb_table_exists(con, dump)){
    message("Dump: ", dump, " finnes ikke. Ingen fil lagret.")
    return(invisible(NULL))
  }

  newfile <- get_qc_meta(con, "newcube", "filename")
  if(length(newfile) != 1L || is.na(newfile) || !nzchar(newfile)) {
    stop("Filnavn for newcube mangler i qc_meta", call. = FALSE)
  }
  newfile <- tools::file_path_sans_ext(basename(newfile))

  if(dump != "newcube_flag"){
    oldfile <- get_qc_meta(con, "oldcube", "filename")
    if (length(oldfile) != 1L || is.na(oldfile) || !nzchar(oldfile)) {
      stop("Filnavn for oldcube mangler i qc_meta", call. = FALSE)
    }
    oldfile <- tools::file_path_sans_ext(basename(oldfile))
  }

  filename <- switch(dump,
                     newcube_flag = sprintf("newflag_%s.csv", newfile),
                     oldcube_flag = sprintf("oldflag_%s.csv", oldfile),
                     comparecube = sprintf("compare_%s_vs_%s.csv", newfile, oldfile))
  filepath <- file.path(path, filename)

  # Arkiver bare eksisterende fil med samme navn
  if (file.exists(filepath)) {
    archive_old_files(path, paste0("^", basename(filepath), "$"))
  }

  sql <- qc_round_sql(con = con, source = dump)

  if(dump == "comparecube") {
    sql <- sprintf("SELECT * FROM (%s) WHERE GEOniv IS DISTINCT FROM 'V'", sql)
  }

  khtools::msg("--", filename)
  khtools::duckdb_save_file(con = con,
                            source = sql,
                            filepath = filepath)

  message("FILEDUMP saved: ", filename)
  invisible(NULL)
}

#' @title get_dump_folder
#' @keywords internal
#' @noRd
#' @description
#' Helper function to save file dumps created by [qualcontrol::make_comparecube()]. Generate file path.
get_dump_folder <- function(cubename){
  file.path(getOption("kh.paths")$qc$output,
            getOption("qualcontrol.profileyear"),
            cubename, "FILDUMPER")
}
