#' @title readfiles
#' @description
#' Oppretter en lokal DuckDB-arbeidsdatabase og leser nye og gamle
#' kubefiler direkte fra Parquet.
#'
#' @param cube.new Filnavn med datotag for ny kube.
#' @param recode.new Skal geografiske koder i ny kube omkodes?
#' @param cube.old Filnavn med datotag for gammel kube, eller NULL.
#' @param recode.old Skal geografiske koder i gammel kube omkodes?
#' @param comparecube Beholdes midlertidig for bakoverkompatibilitet.
#' @param outliers Beholdes midlertidig for bakoverkompatibilitet.
#' @param dumps Beholdes midlertidig for bakoverkompatibilitet.
#' @param geoyear Referanseår for geografisk omkoding.
#' @export
readfiles <- function(cube.new = NULL,
                      recode.new = FALSE,
                      cube.old = NULL,
                      recode.old = FALSE,
                      comparecube = TRUE,
                      outliers = TRUE,
                      dumps = getOption("qualcontrol.dumps"),
                      geoyear = getOption("qualcontrol.geoyear")){

  readfiles_checkargs(cube.new = cube.new, cube.old = cube.old,
                      recode.new = recode.new, recode.old = recode.old,
                      comparecube = comparecube, outliers = outliers)

  if((recode.new || recode.old) &&
      (is.null(geoyear) || length(geoyear) != 1L || is.na(geoyear))) {
    stop("'geoyear' må angis når recode.new eller recode.old er TRUE.", call. = FALSE)
  }

  cubename <- sub("^QC_|_\\d{4}-\\d{2}-\\d{2}-\\d{2}-\\d{2}(\\.parquet|\\.csv)?$", "", cube.new)
  generate_qcfolders(cubename = cubename, year = getOption("qualcontrol.profileyear"))
  con <- khtools::duckdb_init(dbname = getOption("kh.workdb")$qualcontrol)
  on.exit(khtools::duckdb_disconnect(con), add = TRUE)

  init_qc_meta(con = con)
  set_qc_meta(con = con, name = "general", key = "cubename", value = cubename)
  set_qc_meta(con = con, name = "newcube", key = "filename", value = cube.new)
  if(!is.null(cube.old)){
    set_qc_meta(con = con, name = "oldcube", key = "filename", value = cube.old)
  }

  geo_weights_load(con = con)
  if(recode.new || recode.old) geo_recode_load(con = con, geoyear = geoyear)

  # Les inn ny og gammel kube
  khtools::msg("- Leser inn filer:")
  qc_file_load_and_format(con = con,
                          filename = cube.new,
                          recode = recode.new,
                          tablename = "newcube")
  qc_file_load_and_format(con = con,
                          filename = cube.old,
                          recode = recode.old,
                          tablename = "oldcube")

  if(comparecube) make_comparecube(con = con, outliers = outliers, dumps = dumps)

  # LAG FLAGGEDE KUBER
  # LAG COMPARECUBE - egne funksjoner
  #

  invisible(NULL)
}

#' @keywords internal
#' @noRd
readfiles_checkargs <- function(cube.new, cube.old, recode.new, recode.old, comparecube, outliers){
  if (is.null(cube.new) ||
      !grepl(".*_\\d{4}-\\d{2}-\\d{2}-\\d{2}-\\d{2}(\\.csv)?$", cube.new))
    stop("cube.new must be provided in the format FILENAME_YYYY-MM-DD-hh-mm")

  if (!is.null(cube.old) &&
      !grepl(".*_\\d{4}-\\d{2}-\\d{2}-\\d{2}-\\d{2}(\\.csv)?$", cube.old))
    stop("cube.old must be NULL or provided in the format FILENAME_YYYY-MM-DD-hh-mm")

  if(!is.logical(recode.new) || length(recode.new) != 1L || is.na(recode.new))
    stop("recode.new must be TRUE/FALSE")

  if(!is.logical(recode.old) || length(recode.old) != 1L || is.na(recode.old))
    stop("recode.old must be TRUE/FALSE")

  if(!is.logical(comparecube) || length(comparecube) != 1L || is.na(comparecube))
    stop("comparecube must be TRUE/FALSE")

  if(!is.logical(outliers) || length(outliers) != 1L || is.na(outliers))
    stop("outliers must be TRUE/FALSE")

  invisible()
}


# LES FIL ----

#' @title qc_file_load_and_format
#' @description
#' Leser en QC-fil fra Parquet til DuckDB og klargjør den
#' for kvalitetskontroll.
#'
#' Standardiserer kolonnenavn under innlesing, utfører eventuell
#' geografisk omkoding og legger til GEOniv og WEIGHTS.
#'
#' @param con Tilkobling til arbeidsdatabasen i DuckDB.
#' @param filename Filnavn inkludert datotag, uten QC_ og .parquet.
#' @param recode Om GEO skal omkodes til gjeldende geografiske koder.
#' @param tablename Navn på tabellen som skal opprettes.
#'
#' @return Usynlig NULL. Oppdaterer angitt tabell i DuckDB.
#' @keywords internal
#' @noRd
qc_file_load_and_format <- function(con, filename, recode, tablename){

  if(is.null(filename)) return(invisible(NULL))
  khtools::msg(sprintf("-- %s = %s", tablename, filename))

  qc_file_load(con = con, filename = filename, tablename = tablename)

  if(recode) geo_recode_apply(con = con, tablename = tablename)

  prikkeinfo_add(con = con, tablename = tablename)
  geo_level_add(con = con, tablename = tablename)
  geo_weights_add(con = con, tablename = tablename)

  invisible(NULL)
}

## INNLESING ----

#' @title qc_file_load
#' @description
#' Leser en QC-fil fra Parquet direkte inn i DuckDB.
#' Standardiserer kolonnenavn basert på qualcontrol.rename
#' og skriver ut hvilke kolonner som er omdøpt.
#'
#' @inheritParams qc_file_load_and_format con filename tablename
#' @return Usynlig NULL.
#' @keywords internal
#' @noRd
qc_file_load <- function(con, filename, tablename){

  path <- qc_file_find(filename = filename)
  cols <- qc_file_get_cols(con = con, path = path, tablename = tablename)

  sql <- sprintf("SELECT %s FROM read_parquet(%s)",
                 cols,
                 khtools::sql_quote_S(con, path))

  khtools::duckdb_drop_tables(con, tablename)
  khtools::duckdb_create_new_table(con, tablename, sql)
  invisible(NULL)
}

#' @title qc_file_find
#' @description
#' Finner filsti til QC-filen med parquet-format
#'
#' @inheritParams qc_file_load_and_format filename
#'
#' @return filsti til QC-filen
#' @keywords internal
#' @noRd
qc_file_find <- function(filename){
  if(is.null(filename)) return(NULL)
  path <- getOption("kh.paths")$kube$statbank$qc
  expected_file <- paste0("QC_", filename, ".parquet")
  qc_file <- file.path(path, expected_file)

  if(!file.exists(qc_file)){
    stop(sprintf("Ingen fil funnet: %s", qc_file), call. = FALSE)
  }

  return(qc_file)
}

#' @title qc_file_get_cols
#' @description
#' Henter kolonnenavn fra en Parquet-fil og bygger en SQL-kolonneliste
#' med standardiserte navn basert på qualcontrol.rename.
#' Rapporterer eventuelle omdøpinger.
#'
#' @inheritParams qc_file_load_and_format con tablename
#' @param path Filsti til Parquet-filen fra qc_file_find.
#'
#' @return SQL-kolonneliste som tekst.
#' @keywords internal
#' @noRd
qc_file_get_cols <- function(con, path, tablename){

  sql <- sprintf("DESCRIBE SELECT * FROM read_parquet(%s)",
                 khtools::sql_quote_S(con, path))
  orgnames <- DBI::dbGetQuery(con, sql)$column_name
  rename <- unlist(getOption("qualcontrol.rename"), use.names = TRUE)
  newnames <- orgnames
  idx <- match(orgnames, names(rename))
  changed <- !is.na(idx)
  newnames[changed] <- unname(rename[idx[changed]])
  changed <- orgnames != newnames

  if(anyDuplicated(tolower(newnames))){
    stop(sprintf("Omd\u00f8ping av kolonner i %s gir duplikate kolonnenavn: %s",
                 tablename,
                 paste(newnames[duplicated(tolower(newnames))], collapse = ", ")),
         call. = FALSE)
  }

  cols <- as.character(khtools::sql_quote_I(con, orgnames))
  cols[changed] <- sprintf(
    "%s AS %s",
    cols[changed],
    as.character(khtools::sql_quote_I(con, newnames[changed]))
  )

  if(any(changed)){
    message(
      "Leser inn ", tablename, " med f\u00f8lgende omd\u00f8pinger\n",
      paste(
        sprintf(" * %s => %s", orgnames[changed], newnames[changed]),
        collapse = "\n"
      )
    )
  }

  paste(cols, collapse = ", ")
}


## HJELPEKOLONNER ----

#' @title geo_recode_load
#' @description
#' Leser geografiske omkodinger fra geokodedatabasen og oppretter
#' tabellen `georecode` i DuckDB.
#'
#' Henter oldCode og currentCode fra tabellene bydelXXXX,
#' kommuneXXXX og fylkeXXXX, der XXXX er angitt geoår.
#' Rader uten oldCode og rader der oldCode == currentCode utelates.
#'
#' Tabellen inneholder kolonnene `oldgeo` og `currentgeo`, og brukes
#' til å erstatte GEO med gjeldende geografisk kode ved behov.
#'
#' @inheritParams qc_file_load_and_format con
#' @param geoyear År for geografisk kodeverk.
#'
#' @return Usynlig NULL. Oppretter tabellen `georecode` i DuckDB.
#' @keywords internal
#' @noRd
geo_recode_load <- function(con, geoyear){

  if (is.null(geoyear) || length(geoyear) != 1L ||
      is.na(geoyear) || !nzchar(as.character(geoyear))) {
    stop("geoyear må være angitt.", call. = FALSE)
  }

  path <- getOption("kh.paths")$database$geo
  con_geo <- khtools::connect_access(path)
  on.exit(DBI::dbDisconnect(con_geo), add = TRUE)

  tables <- sprintf("%s%s", c("fylke", "kommune", "bydel"), geoyear)

  sql <- sprintf(
    "SELECT oldCode AS oldgeo, currentCode AS currentgeo
     FROM %s
     WHERE oldCode IS NOT NULL
       AND oldCode <> currentCode",
    DBI::dbQuoteIdentifier(con_geo, tables)
  )

  sql <- paste(sql, collapse = "\nUNION ALL\n")

  recodings <- data.table::as.data.table(DBI::dbGetQuery(con_geo, sql))

  for(col in c("oldgeo", "currentgeo")){
    data.table::set(recodings, j = col,
                    value = data.table::fifelse(
                      recodings[[col]] != "0" & nchar(recodings[[col]]) %in% c(1L, 3L, 5L),
                      paste0("0", recodings[[col]]),
                      recodings[[col]])
    )
  }

  duplicates <- recodings[duplicated(oldgeo) | duplicated(oldgeo, fromLast = TRUE)]
  if(nrow(duplicates)){
    stop(sprintf("Duplikater i oldCode i geokodedatabasen:\n%s",
                 paste(unique(duplicates$oldgeo), collapse = ", ")),
         call. = FALSE)
  }

  khtools::duckdb_write_table(con = con,
                              tablename = "georecode",
                              data = recodings,
                              temp = FALSE,
                              overwrite = TRUE)

  invisible(NULL)
}

#' @title geo_recode_apply
#' @description
#' Omkoder geografiske koder i en DuckDB-tabell ved hjelp av
#' omkodingstabellen `georecode`, opprettet av `geo_recode_load()`.
#'
#' Erstatter GEO med currentgeo der GEO matcher oldgeo.
#' Geografiske koder uten treff beholdes uendret.
#'
#' Oppdateringen utføres direkte i DuckDB uten å hente kuben inn i R.
#'
#' @inheritParams qc_file_load_and_format con tablename
#'
#' @return Usynlig NULL. Oppdaterer GEO i angitt tabell.
#' @keywords internal
#' @noRd
geo_recode_apply <- function(con, tablename){

  sql <- sprintf(
    "UPDATE %s AS cube
     SET GEO = recode.currentgeo
     FROM georecode AS recode
     WHERE cube.GEO = recode.oldgeo",
    khtools::sql_quote_I(con, tablename)
  )

  invisible(DBI::dbExecute(con, sql))
}

#' @title geo_level_add
#' @description
#' Legger til geografisk nivå (GEOniv) i en DuckDB-tabell.
#'
#' Dersom GEOniv allerede finnes, beholdes eksisterende verdier.
#' Manglende verdier bestemmes ut fra GEO.
#'
#' Geografiske nivåer:
#' - L: Land
#' - F: Fylke
#' - K: Kommune
#' - B: Bydel
#' - V: Levekårssone
#'
#' @inheritParams qc_file_load_and_format con tablename
#'
#' @return Usynlig NULL. Oppdaterer tabellen direkte i DuckDB.
#' @keywords internal
#' @noRd
geo_level_add <- function(con, tablename){
  khtools::duckdb_ensure_columns(con = con,
                                 table = tablename,
                                 cols = c(GEOniv = "VARCHAR"))

  sql <- sprintf(
    "UPDATE %s
     SET GEOniv = CASE
       WHEN GEO = '0' THEN 'L'
       WHEN LENGTH(GEO) = 2 THEN 'F'
       WHEN LENGTH(GEO) = 4 THEN 'K'
       WHEN LENGTH(GEO) = 6 THEN 'B'
       WHEN LENGTH(GEO) = 10 THEN 'V'
     END
     WHERE GEOniv IS NULL",
    khtools::sql_quote_I(con, tablename)
  )

  invisible(DBI::dbExecute(con, sql))
  invisible(NULL)
}

#' @title geo_weights_load
#' @description
#' Leser befolkningstall fra en Parquet-fil og oppretter tabellen
#' `popinfo` i DuckDB.
#'
#' Filnavn for befolkningsfilen hentes fra options qualcontrol.popfile
#'
#' Bruker samlet befolkning for begge kjønn og alle aldre
#' fra siste tilgjengelige år.
#'
#' @inheritParams qc_file_load_and_format con
#'
#' @return Usynlig NULL. Oppretter tabellen `popinfo`.
#' @keywords internal
#' @noRd
geo_weights_load <- function(con){

  popfile <- getOption("qualcontrol.popfile")
  pattern <- "^.+_[0-9]{4}-[0-9]{2}-[0-9]{2}-[0-9]{2}-[0-9]{2}(\\.parquet)?$"
  if(!grepl(pattern, popfile)) {
    stop("Ugyldig filnavn i backend - config-qualcontrol.yml: qualcontrol.popfile: ", popfile,
         "\nForventet format: BEFOLK_GK_2026-09-28-14-22.parquet")
  }
  popfile <- sub("\\.parquet$", "", popfile)
  popfile <- sprintf("%s.parquet", popfile)
  path <- file.path(getOption("kh.paths")$kube$statbank$dat$full, popfile)

  if(!file.exists(path)) stop(sprintf("Befolkningsfilen finnes ikke: %s", path), call. = FALSE)

  sql <- sprintf(
    "SELECT GEO, TELLER AS WEIGHTS
     FROM read_parquet(%s)
     WHERE
       ALDERl = 0 AND ALDERh = 120
       AND KJONN = 0
       AND AAR = (SELECT MAX(AAR) FROM read_parquet(%s))",
    khtools::sql_quote_S(con, path),
    khtools::sql_quote_S(con, path)
  )

  khtools::duckdb_drop_tables(con, "popinfo")
  khtools::duckdb_create_new_table(con, "popinfo", sql)

  invisible(NULL)
}

#' @title geo_weights_add
#' @description
#' Legger til befolkningsvekter (WEIGHTS) i en DuckDB-tabell.
#'
#' Henter vektene fra tabellen `popinfo`, som opprettes av
#' `geo_weights_load()`.
#'
#' Befolkningsvektene matches på GEO og er uavhengige av
#' observasjonsåret i kuben.
#'
#' Geografiske koder uten treff i popinfo får WEIGHTS = 0
#' Eksisterende WEIGHTS-verdier erstattes med gjeldende vekter.
#'
#' @inheritParams qc_file_load_and_format con tablename
#'
#' @return Usynlig NULL. Oppdaterer WEIGHTS i angitt tabell.
#' @keywords internal
#' @noRd
geo_weights_add <- function(con, tablename){

  khtools::duckdb_ensure_columns(con = con, table = tablename, cols = c(WEIGHTS = "DOUBLE"))

  sql <- sprintf(
    "UPDATE %s AS cube
     SET WEIGHTS = COALESCE((
       SELECT pop.WEIGHTS
       FROM popinfo AS pop
       WHERE pop.GEO = cube.GEO
     ), 0)",
    khtools::sql_quote_I(con, tablename)
  )

  invisible(DBI::dbExecute(con, sql))
  invisible(NULL)
}

#' @title prikkeinfo_add
#' @description
#' Sørger for at alle standardiserte prikkekolonner finnes
#' i en DuckDB-tabell.
#'
#' Kolonnene hentes fra getOption("kh.prikkeinfo").
#' Eksisterende prikkekolonner og verdier beholdes uendret.
#' Manglende prikkekolonner opprettes som INTEGER med NULL.
#'
#' Dersom naboprikket mangler, men eldre kolonner med prefikset
#' naboprikketIomg finnes, beregnes naboprikket fra disse.
#' Naboprikket settes til 1 dersom minst én kolonne er positiv,
#' ellers 0. Manglende verdier i disse kolonnene behandles som 0.
#'
#' Dersom verken naboprikket eller eldre naboprikketIomg-kolonner
#' finnes, opprettes naboprikket med NULL.
#'
#' Alle operasjoner utføres direkte i DuckDB.
#'
#' @inheritParams qc_file_load_and_format con tablename
#'
#' @return Usynlig NULL. Oppdaterer angitt tabell i DuckDB.
#' @keywords internal
#' @noRd
prikkeinfo_add <- function(con, tablename){

  cols <- khtools::duckdb_get_columns(con, tablename)
  prikkcols <- getOption("kh.prikkeinfo")

  # Finn eldre naboprikkekolonner
  nabocols <- grep("^naboprikketIomg", cols, value = TRUE)

  # Opprett manglende standardiserte prikkekolonner med NULL
  missing <- setdiff(prikkcols, cols)

  if(length(missing)){
    khtools::duckdb_ensure_columns(
      con = con,
      table = tablename,
      cols = stats::setNames(rep("INTEGER", length(missing)), missing)
    )
  }

  # Beregn naboprikket fra eldre kolonner dersom nødvendig
  if("naboprikket" %in% missing && length(nabocols)){

    sql <- sprintf(
      "UPDATE %s
       SET naboprikket = CASE
         WHEN GREATEST(%s) > 0 THEN 1
         ELSE 0
       END",
      khtools::sql_quote_I(con, tablename),
      paste(
        sprintf(
          "COALESCE(%s, 0)",
          khtools::sql_quote_I(con, nabocols)
        ),
        collapse = ", "
      )
    )

    invisible(DBI::dbExecute(con, sql))
  }

  invisible(NULL)
}
