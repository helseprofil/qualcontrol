#' @title check_censoring
#' @description
#' Fetches censoring limits from ACCESS, and check if all values <= the censoring
#' limit has been removed. If ok, the function returns a confirmation.
#' If any observation below or equal to the limit is detected,
#' all rows containing unacceptable values are returned for inspection.
#'
#' @param dt cube file, defaults to newcube
#'
#' @export
check_censoring <- function(dt = newcube){

  cubename <- get_cubename(dt)
  colinfo <- identify_coltypes(dt)

  # Find censoring limits from ACCESS
  khcon <- khtools::connect_access(getOption("kh.paths")$database$khelsa)
  on.exit(DBI::dbDisconnect(khcon), add = TRUE)
  limits <- data.table::setDT(DBI::dbGetQuery(khcon,
                                              sprintf("SELECT PRIKK_T, PRIKK_N, Stata_PRIKK_T, Stata_PRIKK_N FROM KUBER WHERE KUBE_NAVN='%s'",
                                                      cubename)))
  if(nrow(limits) == 0){
    stop("KUBE ", cubename, " not found in ACCESS::KUBER")
  }

  lim_teller <- ifelse(is.na(limits$Stata_PRIKK_T), limits$PRIKK_T, limits$Stata_PRIKK_T)
  lim_nevner <- ifelse(is.na(limits$Stata_PRIKK_N), limits$PRIKK_N, limits$Stata_PRIKK_N)
  if(is.na(lim_teller) && is.na(lim_nevner)){
    cat("No censor-limits in ACCESS, is the cube uncensored?")
    return(invisible(NULL))
  }

  tellerval <- select_teller_pri(colinfo$vals.new)
  nevnerval <- select_nevner_pri(colinfo$vals.new)

  # Check censoring on TELLER
  if(is.na(tellerval)){
    cat("\nTELLER variable not available in cube, censoring on TELLER not controlled")
    notcensored_teller <- NULL
  } else {
    cat(paste0("\nTELLER variable controlled: ", tellerval))
    cat(paste0("\nCriteria: No values <= ", lim_teller))
    notcensored_teller <- dt[SPVFLAGG == 0 & x <= lim_teller, env = list(x = tellerval)]
  }

  if(!is.null(notcensored_teller)){
    if(nrow(notcensored_teller) == 0) cat("\nNo TELLER values <= limit")
    if(nrow(notcensored_teller) > 0){
      cat(paste0("\nN values <= limit: ", nrow(notcensored_teller)))
      cat(paste0("\nView all rows with ", tellerval, " <= ", lim_teller, " with View(notcensored_teller)"))
      notcensored_teller <<- notcensored_teller
      View(notcensored_teller)
    }
  }

  # Check censoring on NEVNER
  cat("\n---")
  if(is.na(nevnerval)){
    cat("\nNEVNER variable not available in cube, censoring on NEVNER not controlled")
    notcensored_nevner <- NULL
  } else {
    cat(paste0("\nNEVNER variable controlled: ", nevnerval))
    cat(paste0("\nCriteria: No values <= ", lim_nevner))
    notcensored_nevner <- dt[SPVFLAGG == 0 & x <= lim_nevner, env = list(x = nevnerval)]
  }

  if(!is.null(notcensored_nevner)){
    if(nrow(notcensored_nevner) == 0) cat("\nNo NEVNER values <= limit")
    if(nrow(notcensored_nevner) > 0){
      cat(paste0("\nN values <= limit: ", nrow(notcensored_nevner)))
      cat(paste0("\nView all rows with ", nevnerval, " <= ", lim_nevner, " with View(notcensored_nevner)"))
      notcensored_nevner <<- notcensored_nevner
      View(notcensored_nevner)
    }
  }
}

#' @title explore_different_censoring
#' @description filters out strata with different censoring and prints out censor-info columns to identify the reason for differences.
#' @param compare comparecube
#' @param dt_new newcube
#' @param dt_old oldcube
#' @export
explore_different_censoring <- function(compare = comparecube, dt_new = newcube, dt_old = oldcube){
  if(is.null(dt_old)){
    message("No old cube, check not possible")
    return(invisible(NULL))
  }
  colinfo <- identify_coltypes(dt_new, dt_old)
  dims <- colinfo$commondims
  diffs <- compare[(SPVFLAGG_new == 0 & SPVFLAGG_old > 0) | (SPVFLAGG_new > 0 & SPVFLAGG_old == 0), .SD, .SDcols = c(dims, "SPVFLAGG_new", "SPVFLAGG_old")]
  diffs[, SPVFLAGG_DIFF := SPVFLAGG_new - SPVFLAGG_old]
  colorder <- names(diffs)
  censor_new <- colinfo$censor.new

  diffs <- collapse::join(diffs, dt_new, on = dims, overid = 2, verbose = 0)[, .SD, .SDcols = c(names(diffs), censor_new)]
  data.table::setnames(diffs, censor_new, paste0(censor_new, "_new"))

  censor_old <- colinfo$censor.old
  if(length(censor_old) > 0){
    diffs <- collapse::join(diffs, dt_old, on = dims, overid = 2, verbose = 0)[, .SD, .SDcols = c(names(diffs), censor_old)]
    data.table::setnames(diffs, censor_old, paste0(censor_old, "_old"))
    for(col in intersect(censor_new, censor_old))  colorder <- c(colorder, paste0(col, c("_new", "_old")))
  }

  data.table::setcolorder(diffs, colorder)
  return(diffs)
}

#' @@title compare_censoring
#' @description
#' Calculate number of censored observations and calculate absolute and relative difference
#'
#' @param cube.new new KUBE file
#' @param cube.old old KUBE file or NULL
#' @param filter.cubes Should the cubes be filtered for better comparison? New and expired levels are removed,
#' and new/expired dimensions are aggregated. Default = TRUE
#'
#' @return a table containing the number of censored rows in the new and old KUBE, and the absolute and relative difference, grouped by type of SPVFLAGG and an additional dimension (optional)
#' @export
compare_censoring <- function(cube.new = newcube,
                              cube.old = oldcube,
                              by = NULL,
                              filter.cubes = TRUE,
                              save = TRUE){

  if(is.null(cube.new)) stop("cube.new must be provided")

  cubefile <- get_cubefilename(cube.new)
  savepath <- get_table_savefolder(get_cubename(cube.new))
  suffix <- "compare_censoring"
  if(!is.null(by)) suffix <- paste0(suffix, "_by_", paste0(by, collapse = "_"))

  # If only new file available (new indicator), return table of new file
  if (is.null(cube.old)) {
    output <- cube.new[, .("N (new)" = .N), keyby = c("SPVFLAGG", by)]
    convert_coltype(output, "SPVFLAGG", "factor")
    if(save) save_table_output(table = output, savepath = savepath, cubefile = cubefile, suffix = suffix)
    return(tab_output(output,
                      nosearchcolumns = grep("SPVFLAGG", names(output), invert = T, value = T)))
  }

  if(filter.cubes){
    colinfo <- identify_coltypes(cube.new, cube.old)
    diminfo <- compare_dimensions(cube.new, cube.old)

    cube.new <- filter_cube(cube.new, cube.old, diminfo, "new")
    cube.old <- filter_cube(cube.new, cube.old, diminfo, "old")

    cube.old <- aggregate_cube_multi(cube.old, colinfo$expdims)
    cube.new <- aggregate_cube_multi(cube.new, colinfo$newdims)
  }

  new <- cube.new[, .("N (new)" = .N), keyby = c("SPVFLAGG", by)]
  old <- cube.old[, .("N (old)" = .N), keyby = c("SPVFLAGG", by)]
  output <- collapse::join(new, old, on = c("SPVFLAGG", by), how = "left", verbose = 0, overid = 2)

  cols <- c("N (new)", "N (old)")
  output[, (cols) := lapply(.SD, collapse::replace_na, 0), .SDcols = cols]

  output[, let(Absolute = `N (new)` - `N (old)`,
               Relative = round(`N (new)` / `N (old)`, 3))]

  nosearch <- names(output)[names(output) %notin% c("SPVFLAGG", by)]
  convert_coltype(output, c("SPVFLAGG", by), "factor")

  if(save) save_table_output(table = output, savepath = savepath, cubefile = cubefile, suffix = suffix)
  return(tab_output(output,
                    nosearchcolumns = nosearch))

}

#' @title compare_censoring_timeseries
#' @description
#' Compare censored observations within each time series. List number and proportion
#' of time series with 0, 1, 2, ..., n censored observations.
#'
#' @param cube.new new file
#' @param cube.old old file
#'
#' @export
compare_censoring_timeseries <- function(cube.new = newcube,
                                         cube.old = oldcube,
                                         save = TRUE){

  if(is.null(cube.new)) stop("cube.new must be provided")

  cubefile <- get_cubefilename(cube.new)
  savepath <- get_table_savefolder(get_cubename(cube.new))
  suffix <- "compare_censoring_timeseries"

  colinfo <- identify_coltypes(cube.new, cube.old)

  if(is.null(cube.old)){
    d <- data.table::copy(cube.new)
    groupdims <- grep("^AAR$", colinfo$dims.new, invert = T, value = T)
    d <- d[, .(N_censored = sum(SPVFLAGG != 0, na.rm = T)), by = groupdims]
    d <- d[, .N, by = N_censored][order(N_censored)]
    d[, let(Proportion = paste(round(100*N/sum(N), 1), "%"))]
  }

  if(!is.null(cube.old)){
    d <- data.table::rbindlist(list(data.table::copy(cube.new)[!grepl("99$", GEO), .SD, .SDcols = colinfo$commoncols][, cube := "New"],
                                    data.table::copy(cube.old)[!grepl("99$", GEO), .SD, .SDcols = colinfo$commoncols][, cube := "Old"]))

    groupdims <- grep("^AAR$", c(colinfo$commondims), invert = T, value = T)
    d <- d[, .(N_censored = sum(SPVFLAGG != 0, na.rm = T)), by = c("cube", groupdims)]
    d <- d[, .N, by = .(cube, N_censored)]
    d[, let(Proportion = paste(round(100*N/sum(N), 1), "%")), by = cube]
    d <- data.table::dcast(d, N_censored~cube, value.var = c("N", "Proportion"))[order(N_censored)]
    data.table::setcolorder(d, c("N_censored",
                                 grep("New", names(d), value = T),
                                 grep("Old", names(d), value = T)))
    convert_coltype(d, "N_censored", "factor")
    data.table::setnames(d, names(d), gsub("_", " ", names(d)))
  }

  if(save) save_table_output(table = d, savepath = savepath, cubefile = cubefile, suffix = suffix)
  return(tab_output(d, nosearchcolumns = 2:ncol(d) - 1))
}

#' @title check_coverage_geolevel
#' @description
#' Calculates the number and proportion of GEO-codes per level getting at least 1 number.
#'
#' @param dt new datafile
#' @param save save as csv?
#' @export
check_coverage_geolevel <- function(dt = newcube, save = TRUE){
  cubefile <- get_cubefilename(dt)
  savepath <- get_table_savefolder(get_cubename(dt))
  suffix <- "coverage_per_geolevel"

  split_kommuneniv(dt)
  bycols = c("GEOniv", "AAR")
  total <- dt[, .("Total codes" = length(unique(GEO))), by = bycols]
  get_data <- dt[SPVFLAGG == 0, .("Gets data" = length(unique(GEO))), by = bycols]
  out <- collapse::join(total, get_data, how = "l", on = bycols, verbose = 0, overid = 2)
  out <- collapse::fmutate(out, `Coverage (%)` = round(100*`Gets data`/`Total codes`, 1))[order(`Coverage (%)`)]

  convert_coltype(out, c("GEOniv", "AAR"), "factor")
  nosearch = grep("GEOniv|AAR", names(out), invert = T, value = T)
  if(save) save_table_output(table = out, savepath = savepath, cubefile = cubefile, suffix = suffix)
  return(tab_output(out, nosearchcolumns = nosearch))
}

#' @title check_coverage_geocode
#' @description
#' For each geo-code, calculate the proportion of uncensored and censored rows per year.
#'
#' @param dt new data file
#' @param save save as csv?
#' @returns a table showing the proportion of censored rows per geo-code
#' @export
check_coverage_geocode <- function(dt = newcube, save = TRUE){

  cubefile <- get_cubefilename(dt)
  savepath <- get_table_savefolder(get_cubename(dt))
  suffix <- "coverage_per_geocode"

  g <- collapse::GRP(dt, c("GEO", "AAR"))
  out <- collapse::add_vars(g[["groups"]],
                            `Total rows` = collapse::fnobs(dt$SPVFLAGG, g = g),
                            Uncensored = collapse::fsum(dt$SPVFLAGG == 0, g = g),
                            Censored = collapse::fsum(dt$SPVFLAGG > 0, g = g))
  out <- out[Censored > 0]
  out <- collapse::fmutate(out,
                           `Coverage (%)` = round(100*Uncensored/`Total rows`, 1),
                           `Censored (%)` = round(100*Censored/`Total rows`, 1))[order(`Coverage (%)`)]
  convert_coltype(out, c("GEO", "AAR"), "factor")
  nosearch = grep("GEO|AAR", names(out), invert = T, value = T)

  if(save) save_table_output(table = out, savepath = savepath, cubefile = cubefile, suffix = suffix)
  return(tab_output(out, nosearchcolumns = nosearch))
}
