#' @title Oppsummer forskjeller mellom to kuber
#' @description
#' Oppsummerer identiske og forskjellige observasjoner,
#' endringer i prikking og statistikk for absolutte og
#' relative differanser per GEOniv og verdikolonne.
#'
#' Beregningen utføres i DuckDB. Nye rader utelates.
#'
#' @param save Lagre resultat som CSV når QC-metadata finnes.
#'
#' @return Filtrerbar DT-tabell.
#' @export
comparecube_summary <- function(save = TRUE) {

  qccon <- qc_connect()
  on.exit(khtools::duckdb_disconnect(qccon), add = TRUE)
  msg_qc_cubename(qccon)
  table <- "comparecube"

  if (!table %in% khtools::duckdb_get_tables(qccon)) {
    stop(sprintf("Tabellen '%s' finnes ikke.", table), call. = FALSE)
  }

  cols <- khtools::duckdb_get_columns(qccon, table)
  required <- c("GEOniv", "newrow")
  missing <- setdiff(required, cols)

  if (length(missing)) {
    stop(sprintf("Manglende kolonner i '%s': %s", table, paste(missing, collapse = ", ")), call. = FALSE)
  }

  diffvals <- sub("_diff$", "", grep("_diff$", cols, value = TRUE))
  if (!length(diffvals)) stop("Ingen differansekolonner funnet.", call. = FALSE)

  table_sql <- khtools::sql_quote_I(qccon, table)
  geo_sql <- khtools::sql_quote_I(qccon, "GEOniv")
  newrow_sql <- khtools::sql_quote_I(qccon, "newrow")
  out <- vector("list", length(diffvals))

  for (i in seq_along(diffvals)) {
    value <- diffvals[[i]]
    new <- paste0(value, "_new")
    old <- paste0(value, "_old")
    diff <- paste0(value, "_diff")
    reldiff <- paste0(value, "_reldiff")
    required_value <- c(new, old, diff)
    missing_value <- setdiff(required_value, cols)

    if (length(missing_value)) {
      stop(sprintf("Manglende kolonner for '%s': %s", value, paste(missing_value, collapse = ", ")), call. = FALSE)
    }

    new_sql <- khtools::sql_quote_I(qccon, new)
    old_sql <- khtools::sql_quote_I(qccon, old)
    diff_sql <- khtools::sql_quote_I(qccon, diff)

    # Samme avrundingsregler som qc_round_dt()
    digits <- if (grepl("SPVFLAGG|RATE\\.n", value)) {
      0L
    } else if (grepl("TELLER|NEVNER", value)) {
      1L
    } else {
      2L
    }

    # Avrund før sammenligning
    rounded_new <- sprintf("ROUND(%s, %d)", new_sql, digits)
    rounded_old <- sprintf("ROUND(%s, %d)", old_sql, digits)
    rounded_diff <- sprintf("ROUND(%s, %d)", diff_sql, digits)

    # Relative differanser avrundes til to desimaler
    if (reldiff %in% cols) {

      reldiff_sql <- sprintf("ROUND(%s, 2) AS reldiff", khtools::sql_quote_I(qccon, reldiff))
      relative_sql <- "
        ROUND(AVG(reldiff) FILTER (
          WHERE diff <> 0
            AND newval IS NOT NULL
            AND oldval IS NOT NULL
        ), 3) AS Mean_reldiff,

        ROUND(MIN(reldiff) FILTER (
          WHERE diff <> 0
            AND newval IS NOT NULL
            AND oldval IS NOT NULL
        ), 3) AS Min_reldiff,

        ROUND(MAX(reldiff) FILTER (
          WHERE diff <> 0
            AND newval IS NOT NULL
            AND oldval IS NOT NULL
        ), 3) AS Max_reldiff
      "

    } else {

      reldiff_sql <- "NULL::DOUBLE AS reldiff"
      relative_sql <- "
        NULL::DOUBLE AS Mean_reldiff,
        NULL::DOUBLE AS Min_reldiff,
        NULL::DOUBLE AS Max_reldiff
      "
    }

    # Endringer i prikking beregnes bare for SPVFLAGG
    if (value == "SPVFLAGG") {

      prikk_sql <- "
        COUNT(*) FILTER (
          WHERE newval > 0 AND oldval = 0
        ) AS New_prikk,

        COUNT(*) FILTER (
          WHERE newval = 0 AND oldval > 0
        ) AS Expired_prikk
      "

    } else {
      prikk_sql <- "
        NULL::BIGINT AS New_prikk,
        NULL::BIGINT AS Expired_prikk
      "
    }

    sql <- sprintf("
      WITH rounded AS (
        SELECT
          %s AS GEOniv,
          %s AS newval,
          %s AS oldval,
          %s AS diff,
          %s
        FROM %s WHERE %s = 0
      )

      SELECT
        CASE
          WHEN GROUPING(GEOniv) = 1 THEN 'T'
          ELSE CAST(GEOniv AS VARCHAR)
        END AS GEOniv,

        COUNT(*) FILTER (
          WHERE diff = 0
        ) AS Identical,

        COUNT(*) FILTER (
          WHERE diff <> 0
        ) AS Different,

        %s,

        ROUND(AVG(diff) FILTER (
          WHERE diff <> 0
            AND newval IS NOT NULL
            AND oldval IS NOT NULL
        ), 3) AS Mean_diff,

        ROUND(MIN(diff) FILTER (
          WHERE diff <> 0
            AND newval IS NOT NULL
            AND oldval IS NOT NULL
        ), 3) AS Min_diff,

        ROUND(MAX(diff) FILTER (
          WHERE diff <> 0
            AND newval IS NOT NULL
            AND oldval IS NOT NULL
        ), 3) AS Max_diff,

        %s

      FROM rounded

      GROUP BY GROUPING SETS (
        (),
        (GEOniv)
      )
    ",
                   geo_sql,
                   rounded_new,
                   rounded_old,
                   rounded_diff,
                   reldiff_sql,
                   table_sql,
                   newrow_sql,
                   prikk_sql,
                   relative_sql
    )

    out[[i]] <- data.table::as.data.table(
      DBI::dbGetQuery(qccon, sql)
    )

    out[[i]][, Value := value]
  }

  out <- data.table::rbindlist(out, use.names = TRUE)

  data.table::setcolorder(
    out,
    c(
      "GEOniv",
      "Value",
      "Identical",
      "Different",
      "New_prikk",
      "Expired_prikk",
      "Mean_diff",
      "Min_diff",
      "Max_diff",
      "Mean_reldiff",
      "Min_reldiff",
      "Max_reldiff"
    )
  )

 out <- translate_geoniv(out)
 out[, Value := factor(Value, levels = diffvals)]
 data.table::setorder(out, GEOniv, Value)

# Lagre bare dersom QC-metadata er tilgjengelige
if (save && "qc_meta" %in% khtools::duckdb_get_tables(qccon)) {
  cubename <- get_qc_meta(qccon, "general", "cubename")
  filename <- get_qc_meta(qccon, "newcube", "filename")

  if(length(cubename) == 1L && !is.na(cubename) && nzchar(cubename) &&
     length(filename) == 1L && !is.na(filename) && nzchar(filename)) {

    savepath <- get_table_savefolder(cubename)
    cubefile <- tools::file_path_sans_ext(basename(filename))
    save_table_output(table = out,
                      savepath = savepath,
                      cubefile = cubefile,
                      suffix = "comparecube_summary")
    }
  }

  return(tab_output(table = out,
                    nosearchcolumns = setdiff(names(out), c("GEOniv", "Value"))))
}


#' @title diffvals_summary
#' @description
#' Summarises number of diffrows and the sum of the diffs.
#'
#' @param dt comparecube
#' @param byyear Get output by year, default = FALSE
#' @export
diffvals_summary <- function(dt = comparecube,
                             byyear = FALSE,
                             save = TRUE){

  if(is.null(dt)){
    cat("comparecube is NULL, no check performed")
    return(invisible(NULL))
  }

  cubefile <- get_cubefilename(dt)
  savepath <- get_table_savefolder(get_cubename(dt))
  suffix <- paste0("diffvals_summary", ifelse(byyear, "_by_year", ""))

  d <- data.table::copy(dt[newrow == 0])
  diffvals <- grep("_diff$", names(d), value = T)
  diffvals_rmdiff <- sub("_diff", "", diffvals)
  diffvals_rmTN <- grep("TELLER|NEVNER", diffvals_rmdiff, invert = T, value = T)
  teller <- select_teller_pri(diffvals_rmdiff)
  nevner <- select_nevner_pri(diffvals_rmdiff)
  diffvals <- c(teller, nevner, diffvals_rmTN)
  diffvals <- diffvals[!is.na(diffvals)]

  if(!byyear){
    out <- list(AAR = "TOTAL")
    for(val in diffvals){
      diff <- paste0(val, "_diff")
      out[[paste0(val, "_ndiff")]] <- d[round(x,1) != 0, .N, env = list(x = diff)]
      out[[paste0(val, "_sumdiff")]] <- d[round(x,1) != 0, sum(x, na.rm = T), env = list(x = diff)]
    }
    data.table::setDT(out)
    if(save) save_table_output(table = out, savepath = savepath, cubefile = cubefile, suffix = suffix)
    return(tab_output(qc_round_dt(out), dom = "t", filter = "none"))
  }

  out <- data.table::data.table(AAR = unique(d$AAR))
  for(val in diffvals){
    diff <- paste0(val, "_diff")
    dd <- d[round(x,1) != 0, .(ndiff = .N,
                               sumdiff = sum(x, na.rm = T)),
          by = AAR, env = list(x = diff)]
    data.table::setnames(dd,
                         old = 2:3,
                         new = function(x) paste0(val, "_", x))
    out <- collapse::join(out, dd, how = "left", on = "AAR", verbose = 0, overid = 2)
  }
  if(save) save_table_output(table = out, savepath = savepath, cubefile = cubefile, suffix = suffix)
  return(tab_output(qc_round_dt(out), dom = "tp", filter = "none"))
}

#' @title plot_diff_timeseries
#' @description
#' Plots differences between new and old cube file across time.
#' Used to see if there are any patterns in the diffs over time. For indicators with strong trends,
#' the differences are expected to become smaller with time as the data is standardized to the last year/period
#' @param dt comparecube
#' @param save Should plots be saved in the Diff_timetrends folder? Default = TRUE. If FALSE, the plot is just printed in the console.
#' @return plot
#' @export
plot_diff_timetrends <- function(dt = comparecube,
                                 save = TRUE){
  if(is.null(dt)){
    cat("comparecube is NULL, no check performed")
    return(invisible(NULL))
  }

  diffval <- select_diffval_pri(names(dt))
  if(is.na(diffval)) return(invisible(NULL))
  reldiffval <- sub("_diff", "_reldiff", diffval)
  labelval <- sub("_diff", "", diffval)
  cubename <- get_cubename(dt)
  cubefile <- get_cubefilename(dt)
  savepath <- get_plotsavefolder(cubename, "Diff_timetrends")
  if(save) archive_old_files(savepath, ".png")

  d <- data.table::copy(dt[newrow == 0 & SPVFLAGG_new == 0 & SPVFLAGG_old == 0]) |>
    translate_geoniv()

  d[, let(Absolute = x, Relative = y), env = list(x = diffval, y = reldiffval)]
  d <- data.table::melt(d, measure.vars = c("Absolute", "Relative"))[, .(GEOniv, AAR, variable, value)]
  allyears <- get_all_combinations(d, c("GEOniv", "AAR", "variable"))
  d <- d[!(variable == "Absolute" & value == 0 | variable == "Relative" & value == 1)]
  if(nrow(d) == 0) return("No rows with diffs, no plots generated")

  plotdata <- collapse::join(allyears, d, on = c("GEOniv", "AAR", "variable"), how = "left", multiple = T, verbose = 0, overid = 2)
  xsize <- ifelse(length(unique(plotdata$AAR)) > 12, 10, 20)

  for(geoniv in unique(d$GEOniv)){
    subset <- plotdata[GEOniv == geoniv]
    plot <- plot_diff_timetrends_plotfun(subset, geoniv, labelval, xsize)
    plot_diff_timetrends_savefun(plot, savepath, cubefile, geoniv, save = save)
    print(plot)
  }
}

#' @title diffvals_which_levels
#' @description Prints a list of unique values of a dimensions with diffs of a specified value
#' @param dt comparecube
#' @param dim dimension to list levels with diffs
#' @param val value column to identify diffs
#' @export
diffvals_which_levels <- function(dt = comparecube, dim = "GEO", val = "sumTELLER_uprikk"){
  if(is.null(dt)){
    cat("comparecube is NULL, no check performed")
    return(invisible(NULL))
  }
  colinfo <- identify_coltypes(comparecube)
  available_vals <- unique(sub("_new$|_old$", "", grep("_diff$|_reldiff$", colinfo$vals.new, invert = T, value = T)))

  if(dim %notin% colinfo$dims.new) stop("dim må være en dimensjon i filen: ", paste(colinfo$dims.new, collapse = ", "))
  if(val %notin% available_vals) stop("val må være en verdikolonne i filen: ", paste(available_vals, collapse = ", "))

  diffval <- paste0(val, "_diff")
  cat("Unike verdier for ", dim, " som har differ for ", val, ":\n")
  qc_round_dt(dt)[any_diffs == 1 & x != 0, unique(y), env = list(x = diffval, y = dim)]
}

## ---- HELPER FUNCTIONS ----

#' @title select_diffval_pri
#' @keywords internal
#' @description
#' Selects first available from MEIS_diff > RATE_diff > SMR_diff
#' @noRd
#' @export
select_diffval_pri <- function(valuecolumns){

  diffval <- data.table::fcase("MEIS_diff"  %in% valuecolumns, "MEIS_diff",
                               "RATE_diff" %in% valuecolumns, "RATE_diff",
                               "SMR_diff" %in% valuecolumns, "SMR_diff",
                               default = NA_character_)
  return(diffval)
}

#' @title plot_diff_timetrends_plotfun
#' @description
#' Plotting function for [plot_diff_timetrends()]
#' @keywords internal
#' @noRd
plot_diff_timetrends_plotfun <- function(plotdata,
                                         geoniv,
                                         label,
                                         xsize){

  plot <- ggplot2::ggplot(plotdata,
                          mapping = ggplot2::aes(x = AAR)) +
    ggplot2::geom_boxplot(ggplot2::aes(x = AAR,
                                       y = value),
                          na.rm = T) +
    ggplot2::facet_wrap(ggplot2::vars(variable),
                        scales = "free_y") +
    ggplot2::labs(title = geoniv,
                  x = "",
                  y = label) +
    theme_qc() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, size = xsize))

  return(plot)
}

#' @title plot_diff_timetrends_savefun
#' @description
#' Save function for [plot_diff_timetrends()]
#' @keywords internal
#' @noRd
plot_diff_timetrends_savefun <- function(plot,
                                         savepath,
                                         cubefile,
                                         geoniv,
                                         save = TRUE){

  savename <- paste0(cubefile, "_difftrend_", geoniv, ".png")

  if(save){
    ggplot2::ggsave(file.path(savepath, savename),
                    plot,
                    width = ggplot2::unit(12, "cm"),
                    height = ggplot2::unit(7, "cm"))
  }
}
