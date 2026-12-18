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
  khtools::msg("- Skriver fildumper")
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
  sql <- sprintf("SELECT * FROM (%s) WHERE GEOniv IS DISTINCT FROM 'V'", sql)

  khtools::msg("--", filename)
  khtools::duckdb_save_file(con = con,
                            source = sprintf("(%s)", sql),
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
