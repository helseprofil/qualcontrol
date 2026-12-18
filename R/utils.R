#' @title aggregate_cube
#' @keywords internal
#' @description
#' Aggregates value columns according to a given dimension variable.
#' If a total exists, the rows corresponding to the total is kept. If
#' no total exists, value columns will be aggregated according to their types.
#' Counts (TELLER, sumTELLER) are aggregated to the sum, while other value columns
#' are aggregated to their mean.
#'
#' @param cube cube file
#' @param dim dimension to aggregate on
aggregate_cube <- function(cube, dim){

  if(dim %in% c("AAR")) stop("cannot aggregate on 'AAR'")
  cube <- data.table::copy(cube)
  colorder <- names(cube)
  total <- find_total(cube, dim)

  if(!is.na(total)){
    return(cube[x == total, env = list(x = dim)])
  }

  if(is.na(total)){
    colinfo <- identify_coltypes(cube)
    vals <- grep("SPVFLAGG", colinfo$vals.new, value = T, invert = T)
    cube[, (vals) := lapply(.SD, as.numeric), .SDcols = vals]
    sumvals <- grep("TELLER", vals, value = T)
    avgvals <- setdiff(vals, sumvals)
    groupdims <- setdiff(colinfo$dims.new, dim)
    uniquevals <- intersect(names(cube), c("GEOniv", "WEIGHTS"))
    maxvals <- setdiff(names(cube), c(sumvals, avgvals, groupdims, uniquevals, dim))


    g <- collapse::GRP(cube, groupdims)

    agg <- collapse::add_vars(
      g[["groups"]],
      collapse::fsum(collapse::get_vars(cube, sumvals), g = g),
      collapse::fmean(collapse::get_vars(cube, avgvals), g = g),
      collapse::fmax(collapse::get_vars(cube, maxvals), g = g),
      collapse::ffirst(collapse::get_vars(cube, uniquevals), g = g)
    )

    for(j in avgvals) data.table::set(agg, i = which(is.nan(agg[[j]])), j = j, value = NA_real_)
    agg[, (dim) := "Total"]
    data.table::setcolorder(agg, colorder)
    return(agg)
  }
}

#' @title aggregate_cube_multi
#' @keywords internal
#' @description
#' Wrapper around [aggregate_cube()] to apply to multiple dimensions
#' #'
#' @param cube data file
#' @param dimensions vector of dimensions to aggregate by
#'
#' @return data.table
aggregate_cube_multi <- function(cube, dimensions){
  d <- data.table::copy(cube)
  for(dim in dimensions){
    d <- aggregate_cube(d, dim)
  }
  return(d)
}

#' @title archive_old_files
#' @description
#' move all existing files into the arkiv-folder
#'
#' @keywords internal
#' @noRd
archive_old_files <- function(savepath, pattern){
  # cat("Moving existing files (if any) to archive")
  files <- list.files(savepath, pattern = pattern)
  archive <- file.path(savepath, "arkiv")
  for(file in files){
    try(fs::file_move(file.path(savepath, file),
                      file.path(archive, file)))
  }
}

#' @keywords internal
#' @noRd
convert_coltype <- function(data,
                            columns,
                            format = c("factor", "numeric", "integer", "character")){

  format <- match.arg(format)
  as.numeric.qc <- function(x){
    if(is.factor(x) && !any(grepl("[^0-9]", levels(x)))){
      as.numeric(as.character(x))
    } else {
      as.numeric(x)
    }
  }

  fun <- switch(format,
                factor = as.factor,
                numeric = as.numeric.qc,
                integer = as.integer,
                character = as.character)

  data[, (columns) := lapply(.SD, fun), .SDcols = columns]
}

#' @title create_empty_standard_dt
#' @keywords internal
#' @noRd
#' @description
#' Initiates an empty data.table with the standard dimension and value columns, mainly for testing purposes.
create_empty_standard_dt <- function(){
  vals <- c(getOption("kh.dim.standard"), getOption("kh.val.standard"))
  x <- as.list(setNames(rep(NA_character_, length(vals)), vals))
  data.table::setDT(x)
  return(x)
}

#' @title find_total
#' @keywords internal
#' @description
#' Identifies if a total/aggregated level exist for a dimension. For ALDER,
#' the min_max is used as total if existing, for other dimensions 0 is the total value.
#' @param cube datafile
#' @param dim dimension name
#' @return the total category, or NA
#' @examples
#' # find_total(newcube, "ALDER")
find_total <- function(cube, dim){

  if(dim != "ALDER"){
    total <- data.table::fcase(0 %in% unique(cube[[dim]]), 0,
                               default = NA)
  }

  if(dim == "ALDER"){
    ALDERlevels <- unique(cube$ALDER)
    ALDERl <- collapse::fmin(as.numeric(sub("(\\d*)_(\\d*)", "\\1", ALDERlevels)))
    ALDERh <- collapse::fmax(as.numeric(sub("(\\d*)_(\\d*)", "\\2", ALDERlevels)))
    ALDERtot <- paste0(ALDERl, "_", ALDERh)
    if(ALDERtot %in% ALDERlevels){
      total <- ALDERtot
    } else {
      total <- NA
    }
  }

  return(total)
}

#' @title filter_cube
#' @description
#' Filters out new and expired levels in new and old file, respectively, for comparison.
#'
#' If filter = "new", rows with new levels are removed from cube.new.
#' If filter = "old", rows with expired levels are removed from cube.old
#'
#' @param cube.new new file
#' @param cube.old old file
#' @param dimtable table generated with [qualcontrol::compare_dimensions()]
#' @param filter "new" or "old", indicating whether the file to filter is the new or old file
filter_cube <- function(cube.new, cube.old, dimtable, filter = c("new", "old")){
  filter <- match.arg(filter)
  filteron <- switch(filter,
                     new = "New levels",
                     old = "Expired levels")
  filtercube <- switch(filter,
                       new = data.table::copy(cube.new),
                       old = data.table::copy(cube.old))
  refcube <- switch(filter,
                    new = data.table::copy(cube.old),
                    old = data.table::copy(cube.new))
  filterdims <- data.table::copy(dimtable)[x != "", env = list(x = filteron)][["Dimension"]]

  if(length(filterdims) > 0){
    for(dim in filterdims){
      filtercube <- filtercube[x %in% unique(refcube[[dim]]), env = list(x = dim)]
    }
  }

  return(filtercube)
}

#' @title generate_folders
#' @keywords internal
#' @description
#' Create Folder structure according to profile year and cube name of new data file
#'
#' @param cubename name of cube
#' @param year profileyear, defaults to options(qualcontrol.year)
generate_qcfolders <- function(cubename,
                               year = NULL){

  if(is.null(year)) year <- getOption("qualcontrol.profileyear")
  path <- file.path(getOption("kh.paths")$qc$output, year)

  if(!dir.exists(path)) dir.create(path)

  cubedir <- file.path(path, cubename)
  filedumpdir <- file.path(cubedir, "FILDUMPER")
  plotdir <- file.path(cubedir, "PLOTT")
  tabledir <- file.path(cubedir, "TABELLER")
  bpdir <- file.path(plotdir, "Boxplot")
  bpcdir <- file.path(plotdir, "Boxplot_change")
  tsdir <- file.path(plotdir, "TimeSeries")
  tscdir <- file.path(plotdir, "TimeSeries_change")
  tsbdir <- file.path(plotdir, "TimeSeries_bydel")
  tsldir <- file.path(plotdir, "TimeSeries_country")
  tsdiffdir <- file.path(plotdir, "Diff_timetrends")

  folders <- c(cubedir,
               filedumpdir,
               plotdir,
               tabledir,
               bpdir,
               bpcdir,
               tsdir,
               tscdir,
               tsbdir,
               tsldir,
               tsdiffdir)

  for(i in folders){
    if(!dir.exists(i)) dir.create(i)
    if(!dir.exists(file.path(i, "arkiv"))) dir.create(file.path(i, "arkiv"))
  }
}

#' @title get_all_combinations
#' @keywords internal
#' @description
#' Find all combinations of unique levels of selected columns in a dataset.
#' Can be used for rectangularization, as it returns a data.table with all possible
#' combinations.
#'
#' @param dt a data.table
#' @param columns character vector of the columns to identify combinations
#'
#' @return data.table containing all possible combinations of selected variables
#' @examples
#' # get_all_combinations(newcube, c("KJONN", "ALDER", "UTDANN"))
get_all_combinations <- function(dt,
                                 columns){

  if(any(columns %notin% names(dt))){
    missing <- paste0(columns[columns %notin% names(dt)], collapse = ", ")
    stop("Column(s) (", missing, ") not found in data")
  }

  d <- do.call(data.table::CJ, lapply(columns, function(x) unique(dt[[x]])))
  d <- data.table::setnames(d, columns)
  return(d)
}

#' @title get_complete_strata
#' @keywords internal
#' @description
#' Returns only complete strata, as defined by the columns in `by`. Generate
#' a new column called `n_censored`, indicating the number of censored observations in
#' each strata, and returns rows where `n_censored` = 0.
#' `n_censored` is added by reference to the data file. To also filter the data, the data must be assigned, see examples.
#' @param data data file
#' @param by dimension columns to get complete strata by
#' @param type Should complete strata be identified by SPVFLAGG ("censored") or by missing value column ("missing")
#' @param valuecolumn must be provided when type = "missing", which value column should be used to identify complete strata?
#'
#' @examples
#' # Add n_censored, no filtering
#' # get_complete_strata(data, by = bycols, type = "censored")
#' # Actually filter data
#' # data <- get_complete_strata(data, by = bycols, type = "censored")
get_complete_strata <- function(data, by, type = c("censored", "missing"), valuecolumn = NULL){
  if("GEO" %in% by) by <- grep("^GEO$", by, invert = T, value = T)

  if(type == "missing" && (is.null(valuecolumn) || valuecolumn %notin% names(data))){
    stop("When type = 'missing', a valid column name must be provided to the value argument")
  }

  switch(type,
         censored = data[, let(n_censored = sum(SPVFLAGG != 0)), by = by],
         missing = data[, let(n_censored = sum(is.na(x))), by = by, env = list(x = valuecolumn)])
  data <- data[n_censored == 0]
  data[, let(n_censored = NULL)]
  return(data)
}

#' @keywords internal
#' @noRd
get_cubename <- function(cube){
  gsub("^QC_|_\\d{4}-\\d{2}-\\d{2}-\\d{2}-\\d{2}|\\.csv$|.parquet$", "", attributes(cube)$Filename)
}

#' @keywords internal
#' @noRd
get_cubedatetag <- function(cube){
  gsub(".*(\\d{4}-\\d{2}-\\d{2}-\\d{2}-\\d{2}).*", "\\1", attributes(cube)$Filename)
}

#' @keywords internal
#' @noRd
get_cubefilename <- function(cube){
  paste(get_cubename(cube), get_cubedatetag(cube), sep = "_")
}

#' @keywords internal
#' @noRd
get_table_savefolder <- function(cubename){
  path <- file.path(getOption("kh.paths")$qc$output,
                    getOption("qualcontrol.profileyear"),
                    cubename,
                    "TABELLER")
  if(!dir.exists(path)){
    dir.create(path)
    dir.create(file.path(path, "arkiv"))
  }
  return(path)
}

#' @title Identify column types in QC cubes
#'
#' @description
#' Classifies columns in one or two cubes as dimensions, values or
#' censoring information. Columns used internally by qualcontrol are
#' excluded from the classification.
#'
#' Dimension and censoring columns are identified using the shared
#' configuration options, while internal QC columns are identified
#' using the package-specific list `.qc_misc_cols`.
#'
#' @param cube.new A data.frame, data.table or character vector of
#'   column names representing the new cube.
#' @param cube.old Optional data.frame, data.table or character vector
#'   of column names representing the previous cube. Defaults to NULL.
#'
#' @return A named list containing:
#' \describe{
#'   \item{dims.new}{Dimension columns in the new cube.}
#'   \item{vals.new}{Value columns in the new cube.}
#'   \item{censor.new}{Censoring columns in the new cube.}
#'   \item{dims.old}{Dimension columns in the previous cube.}
#'   \item{vals.old}{Value columns in the previous cube.}
#'   \item{censor.old}{Censoring columns in the previous cube.}
#'   \item{commondims}{Dimensions present in both cubes.}
#'   \item{commonvals}{Values present in both cubes.}
#'   \item{commoncols}{Common dimension and value columns.}
#'   \item{newdims}{Dimensions present only in the new cube.}
#'   \item{expdims}{Dimensions present only in the previous
identify_coltypes <- function(cube.new, cube.old = NULL) {

  cols.new <- if (is.character(cube.new)) cube.new else names(cube.new)
  cols.old <- if (is.character(cube.old)) cube.old else names(cube.old)

  alldims <- c(getOption("kh.dim.standard"),
               getOption("kh.dim.interval"),
               getOption("kh.dim.tab"))

  censorparams <- getOption("kh.prikkeinfo")

  classify <- function(cols) {
    dims <- intersect(cols, alldims)
    censor <- intersect(cols, censorparams)
    misc <- intersect(cols, .qc_misc_cols)
    misc <- union(misc, grep("^change_(MEIS|RATE|SMR|MALTALL)$|^naboprikketIomg[0-9]+$",
                             cols, value = TRUE, ignore.case = TRUE))
    vals <- setdiff(cols, c(dims, censor, misc))
    list(dims = dims,
         vals = vals,
         censor = censor)
  }

  new <- classify(cols.new)
  out <- list(dims.new = new$dims,
              vals.new = new$vals,
              censor.new = new$censor)

  if(!is.null(cube.old)){
    old <- classify(cols.old)
    out$dims.old <- old$dims
    out$vals.old <- old$vals
    out$censor.old <- old$censor
    out$commondims <- intersect(new$dims, old$dims)
    out$commonvals <- intersect(new$vals, old$vals)
    out$commoncols <- c(out$commondims, out$commonvals)
    out$newdims <- setdiff(new$dims, old$dims)
    out$expdims <- setdiff(old$dims, new$dims)
    out$newvals <- setdiff(new$vals, old$vals)
    out$expvals <- setdiff(old$vals, new$vals)
  }

  return(out)
}

#' @keywords internal
#' @description
#' Selects first available from sumTELLER_uprikk > sumTELLER > TELLER
#' @noRd
#' @export
select_teller_pri <- function(valuecolumns){

  teller <- data.table::fcase("sumTELLER_uprikk" %in% valuecolumns, "sumTELLER_uprikk",
                              "sumTELLER" %in% valuecolumns, "sumTELLER",
                              "TELLER_uprikk" %in% valuecolumns, "TELLER_uprikk",
                              "TELLER" %in% valuecolumns, "TELLER",
                              default = NA_character_)
  return(teller)
}

#' @keywords internal
#' @description
#' Selects first available from sumTELLER_uprikk > sumTELLER > TELLER
#' @noRd
#' @export
select_nevner_pri <- function(valuecolumns){

  nevner <- data.table::fcase("sumNEVNER_uprikk"  %in% valuecolumns, "sumNEVNER_uprikk",
                              "sumNEVNER" %in% valuecolumns, "sumNEVNER",
                              "NEVNER_uprikk" %in% valuecolumns, "NEVNER_uprikk",
                              "NEVNER" %in% valuecolumns, "NEVNER",
                              default = NA_character_)
  return(nevner)
}

#' @keywords internal
#' @description
#' Selects first available from MEIS > RATE > SMR > MALTALL
#' @noRd
#' @export
select_outliercol <- function(colinfo){

  valuecols <- if(!is.null(colinfo$commonvals)){
    colinfo$commonvals
  } else {
    colinfo$vals.new
  }

  data.table::fcase(
    "MEIS" %in% valuecols, "MEIS",
    "RATE" %in% valuecols, "RATE",
    "SMR" %in% valuecols, "SMR",
    "MALTALL" %in% valuecols, "MALTALL",
    default = NA_character_
  )
}

#' @title split_kommuneniv
#' @description
#' Splits GEOniv = K into K (WEIGHTS > 10000) and k (WEIGHTS < 10000). Used for plotting purposes.
#' Invalid 99-geocodes are kept as K
#' @keywords internal
#' @noRd
split_kommuneniv <- function(data){
  if(all(c("GEOniv", "WEIGHTS") %in% names(data)) && "K" %in% levels(data$GEOniv)){
    data[, let(GEOniv = forcats::fct_expand(GEOniv, "k", after = which(levels(GEOniv) == "K")))]
    data[GEOniv == "K" & WEIGHTS < 10000 & !grepl("99$", GEO), let(GEOniv = "k")]
    levels <- c("L", "H", "F")
  }
  return(data)
}

#' @keywords internal
#' @noRd
translate_geoniv <- function(dt){
  if("GEOniv" %notin% names(dt)) stop("GEOniv column not present")
  dt <- data.table::copy(dt)[, let(GEOniv = factor(data.table::fcase(GEOniv == "T", "Total",
                                                                     GEOniv == "L", "Land",
                                                                     GEOniv == "F", "Fylke",
                                                                     GEOniv == "K", "Kommune",
                                                                     GEOniv == "k", "Kommune",
                                                                     GEOniv == "B", "Bydel",
                                                                     GEOniv == "V", "Levekaar"),
                                                   levels = c("Total", "Land", "Fylke", "Kommune", "Bydel", "Levekaar")))]
  dt[, let(GEOniv = forcats::fct_drop(GEOniv))]

  return(dt)
}

#' @title update_qcyear
#' @param year corresponding to which output folder you want the output to go into.
#' Default value is given in the config_qualcontrol.yml file.
#' @export
#' @examples
#' # To use 2025 as the base folder for output:
#' # update_qcyear(year = 2025)
#' # To use the year as defined in the config file:
#' # update_qcyear(year = NULL)
update_qcyear <- function(year = NULL){
  if(is.null(year)) year <- yaml::yaml.load_file(paste("https://raw.githubusercontent.com/helseprofil/config/main/config-qualcontrol.yml"))$year
  options(qualcontrol.year = year)
}


#' @title save_table_ouput
#' @description
#' Function to save table output to TABELLER-folder
#' @param table table object
#' @param savepath path to TABELLER folder, generated with get_table_savefolder
#' @param cubefile name of cube file, generated with get_cubefilename
#' @param suffix name of output file, which will be cubefile_suffix.csv
#' @noRd
#' @keywords internal
save_table_output <- function(table, savepath, cubefile, suffix){
  suffix <- paste0("dekningsgrad.csv")
  capture.output(archive_old_files(savepath, pattern = suffix))
  filename <- paste0(cubefile, "_", suffix)
  data.table::fwrite(table, file.path(savepath, filename), sep = ";")
}

#' @title qc_round
#' @keywords internal
#' @noRd
qc_round_dt <- function(dt){
  if(is.null(dt)) return(invisible(NULL))
  dt <- data.table::copy(dt)
  values <- identify_coltypes(names(dt))$vals.new
  round <- intersect(names(dt), c(values, ))
  round0 <- values[grepl("SPVFLAGG.*|RATE\\.n.*", values)]
  round1 <- values[grepl("TELLER|NEVNER", values) & !grepl("_reldiff", values)]
  round2 <- values[grepl("RATE|SMR|MEIS|MIN$|MAX$|LOW$|HIGH$|.*wq\\d{2}$", values, perl = T) | grepl("_reldiff", values)]

  for(val in round0) data.table::set(dt, j = val, value = round(dt[[val]], 0))
  for(val in round1) data.table::set(dt, j = val, value = round(dt[[val]], 1))
  for(val in round2) data.table::set(dt, j = val, value = round(dt[[val]], 2))

  return(dt)
}

#' @title qc_round_sql
#' @description
#' Genererer SELECT med samme antall desimaler som gamle qc_round(),
#' men bruker DuckDBs ROUND(), som avrunder halvverdier bort fra null
#' i stedet for R sin round half to even.
#' Avrunder bare ved eksport, uten å endre DuckDB-tabellen.
#'
#' @inheritParams make_flagged_cubes con
#' @param source Tabell i DuckDB.
#' @return SQL SELECT-uttrykk.
#' @keywords internal
#' @noRd
qc_round_sql <- function(con, source) {
  cols <- khtools::duckdb_get_columns(con, source)
  # Alle verdikolonner skal avrundes
  values <- identify_coltypes(cols)$vals.new

  # Avrundingsregler fra qc_round()
  round0 <- values[grepl("^(SPVFLAGG|RATE\\.n)($|_)", values)]
  round1 <- values[grepl("TELLER|NEVNER", values) & !grepl("_reldiff", values)]
  round2 <- values[grepl("^RATE|^SMR|MEIS|MIN$|MAX$|LOW$|HIGH$|.*wq\\d{2}$",values, perl = TRUE) |
                     grepl("_reldiff", values)]

  digits <- stats::setNames(rep(NA_integer_, length(cols)), cols)
  digits[round2] <- 2L
  digits[round1] <- 1L
  digits[round0] <- 0L

  select_cols <- vapply(cols, function(col) {
    quoted <- khtools::sql_quote_I(con, col)
    n <- digits[[col]]
    if(is.na(n)) return(as.character(quoted))
    sprintf("ROUND(%s, %d) AS %s", quoted, n, quoted)
  }, character(1))

  sprintf("SELECT %s FROM %s",
          paste(select_cols, collapse = ",\n"),
          khtools::sql_quote_I(con, source))
}

