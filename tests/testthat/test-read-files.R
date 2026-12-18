# test-readfiles.R

# TESTDATA OG TILKOBLING ----

test_con <- function(){
  DBI::dbConnect(
    duckdb::duckdb(),
    dbdir = ":memory:"
  )
}

test_cube <- function(){
  data.table::data.table(
    GEO = c("0", "03", "0301", "1103", "110301", "4601030228"),
    AAR = rep("2024_2024", 6),
    antall = as.double(1:6),
    Crude = as.double(11:16),
    SPVFLAGG = rep(0L, 6)
  )
}

test_pop <- function(){
  data.table::data.table(
    GEO = rep(c("0", "03", "0301", "1103", "110301"), 2),
    AAR = rep(c("2023_2023", "2024_2024"), each = 5),
    ALDERl = rep(0, 10),
    ALDERh = rep(120, 10),
    KJONN = rep(0, 10),
    TELLER = as.double(c(
      100, 200, 300, 400, 500,
      110, 220, 330, 440, 550
    ))
  )
}


# ARGUMENTKONTROLL ----

testthat::test_that("readfiles_checkargs validerer argumenter", {

  filename <- "TEST_2024-02-28-20-41"

  testthat::expect_no_error(
    readfiles_checkargs(
      cube.new = filename,
      cube.old = NULL,
      recode.new = FALSE,
      recode.old = FALSE,
      comparecube = TRUE,
      outliers = TRUE
    )
  )

  testthat::expect_no_error(
    readfiles_checkargs(
      cube.new = filename,
      cube.old = filename,
      recode.new = TRUE,
      recode.old = TRUE,
      comparecube = TRUE,
      outliers = TRUE
    )
  )

  testthat::expect_error(
    readfiles_checkargs(
      cube.new = NULL,
      cube.old = NULL,
      recode.new = FALSE,
      recode.old = FALSE,
      comparecube = TRUE,
      outliers = TRUE
    )
  )

  testthat::expect_error(
    readfiles_checkargs(
      cube.new = "UGYLDIG",
      cube.old = NULL,
      recode.new = FALSE,
      recode.old = FALSE,
      comparecube = TRUE,
      outliers = TRUE
    )
  )

  testthat::expect_error(
    readfiles_checkargs(
      cube.new = filename,
      cube.old = NULL,
      recode.new = NA,
      recode.old = FALSE,
      comparecube = TRUE,
      outliers = TRUE
    )
  )
})


# FINN PARQUET ----

testthat::test_that("qc_file_find finner riktig Parquet-fil", {

  path <- withr::local_tempdir()

  filename <- "TEST_2024-02-28-20-41"
  filepath <- file.path(path, paste0("QC_", filename, ".parquet"))

  arrow::write_parquet(test_cube(), filepath)

  withr::local_options(
    kh.paths = list(
      kube = list(
        statbank = list(qc = path)
      )
    )
  )

  testthat::expect_identical(
    qc_file_find(filename),
    filepath
  )

  testthat::expect_null(qc_file_find(NULL))

  testthat::expect_error(
    qc_file_find("FINNES_IKKE"),
    "Ingen fil funnet"
  )
})


# KOLONNENAVN ----

testthat::test_that("qc_file_get_cols standardiserer kolonnenavn", {

  con <- test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  path <- tempfile(fileext = ".parquet")

  dt <- data.table::data.table(
    antall = 1,
    Crude = 2,
    Adjusted = 3,
    sumteller = 4,
    sumnevner = 5,
    smr = 6,
    `Utdanningsnivå` = "1"
  )

  arrow::write_parquet(dt, path)

  withr::local_options(
    qualcontrol.rename = list(
      antall = "TELLER",
      Crude = "RATE",
      Adjusted = "MEIS",
      sumteller = "sumTELLER",
      sumnevner = "sumNEVNER",
      smr = "SMR",
      FLx = "MEIS",
      `Utdanningsnivå` = "UTDANN"
    )
  )

  capture.output(cols <- qc_file_get_cols(
    con = con,
    path = path,
    tablename = "newcube"
  ))

  sql <- sprintf(
    "CREATE TABLE newcube AS
     SELECT %s FROM read_parquet(%s)",
    cols,
    khtools::sql_quote_S(con, path)
  )

  invisible(DBI::dbExecute(con, sql))

  testthat::expect_identical(
    khtools::duckdb_get_columns(con, "newcube"),
    c(
      "TELLER", "RATE", "MEIS",
      "sumTELLER", "sumNEVNER", "SMR", "UTDANN"
    )
  )
})


testthat::test_that("qc_file_get_cols stopper ved navnekollisjoner", {

  con <- test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  path <- tempfile(fileext = ".parquet")

  arrow::write_parquet(
    data.table::data.table(
      Adjusted = 1,
      FLx = 2
    ),
    path
  )

  withr::local_options(
    qualcontrol.rename = list(
      Adjusted = "MEIS",
      FLx = "MEIS"
    )
  )

  testthat::expect_error(
    qc_file_get_cols(con, path, "newcube"),
    "duplikate kolonnenavn"
  )
})


# INNLESING ----

testthat::test_that("qc_file_load leser Parquet direkte til DuckDB", {

  con <- test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  path <- withr::local_tempdir()
  filename <- "TEST_2024-02-28-20-41"

  arrow::write_parquet(
    test_cube(),
    file.path(path, paste0("QC_", filename, ".parquet"))
  )

  withr::local_options(
    kh.paths = list(
      kube = list(statbank = list(qc = path))
    ),
    qualcontrol.rename = list(
      antall = "TELLER",
      Crude = "RATE"
    )
  )

  testthat::expect_no_error(
    qc_file_load(con, filename, "newcube")
  )

  testthat::expect_true(
    khtools::duckdb_table_exists(con, "newcube")
  )

  cols <- khtools::duckdb_get_columns(con, "newcube")

  testthat::expect_true(
    all(c("GEO", "AAR", "TELLER", "RATE") %in% cols)
  )

  testthat::expect_false(
    any(c("antall", "Crude") %in% cols)
  )

  types <- khtools::duckdb_get_column_types(con, "newcube")

  testthat::expect_identical(
    unname(types["GEO"]),
    "VARCHAR"
  )

  testthat::expect_identical(
    DBI::dbGetQuery(con, "SELECT GEO FROM newcube")$GEO,
    test_cube()$GEO
  )

  testthat::expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM newcube")$n,
    6
  )
})


# GEO-OMKODING ----

testthat::test_that("geo_recode_apply omkoder bare matchende GEO", {

  con <- test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  DBI::dbWriteTable(
    con,
    "newcube",
    data.frame(
      GEO = c("01", "02", "0301", "1103")
    )
  )

  DBI::dbWriteTable(
    con,
    "georecode",
    data.frame(
      oldgeo = c("01", "02"),
      currentgeo = c("31", "32")
    )
  )

  geo_recode_apply(con, "newcube")

  result <- DBI::dbGetQuery(
    con,
    "SELECT GEO FROM newcube"
  )

  testthat::expect_identical(
    result$GEO,
    c("31", "32", "0301", "1103")
  )
})


# GEOGRAFISK NIVÅ ----

testthat::test_that("geo_level_add oppretter riktige nivåer", {

  con <- test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  DBI::dbWriteTable(
    con,
    "newcube",
    data.frame(
      GEO = c("0", "03", "0301", "110301", "4601030228", "999")
    )
  )

  geo_level_add(con, "newcube")

  result <- DBI::dbGetQuery(
    con,
    "SELECT GEOniv FROM newcube"
  )

  testthat::expect_identical(
    result$GEOniv,
    c("L", "F", "K", "B", "V", NA_character_)
  )

  # Kontroller at eksisterende nivåer beholdes
  invisible(DBI::dbExecute(
    con,
    "UPDATE newcube SET GEOniv = 'X' WHERE GEO = '03'"
  ))

  geo_level_add(con, "newcube")

  result <- DBI::dbGetQuery(
    con,
    "SELECT GEOniv FROM newcube WHERE GEO = '03'"
  )

  testthat::expect_identical(result$GEOniv, "X")
})


# BEFOLKNINGSVEKTER ----

testthat::test_that("geo_weights_load velger siste befolkningsår", {

  con <- test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  path <- withr::local_tempdir()
  popfile <- "BEFOLK_TEST.parquet"

  arrow::write_parquet(
    test_pop(),
    file.path(path, popfile)
  )

  withr::local_options(
    qualcontrol.popfile = popfile,
    kh.paths = list(
      kube = list(
        statbank = list(
          dat = list(full = path)
        )
      )
    )
  )

  geo_weights_load(con)

  result <- DBI::dbGetQuery(
    con,
    "SELECT GEO, WEIGHTS FROM popinfo ORDER BY GEO"
  )

  testthat::expect_equal(
    result$WEIGHTS,
    c(110, 220, 330, 440, 550)
  )

  testthat::expect_identical(
    names(result),
    c("GEO", "WEIGHTS")
  )

  testthat::expect_equal(
    nrow(result),
    5
  )
})


testthat::test_that("geo_weights_add legger til riktige vekter", {

  con <- test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  DBI::dbWriteTable(
    con,
    "popinfo",
    data.frame(
      GEO = c("03", "0301"),
      WEIGHTS = c(1000, 2000)
    )
  )

  DBI::dbWriteTable(
    con,
    "newcube",
    data.frame(
      GEO = c("03", "0301", "9999")
    )
  )

  geo_weights_add(con, "newcube")

  result <- DBI::dbGetQuery(
    con,
    "SELECT WEIGHTS FROM newcube"
  )

  testthat::expect_equal(
    result$WEIGHTS,
    c(1000, 2000, 0)
  )

  # Kontroller at gjentatt kjøring gir samme resultat
  geo_weights_add(con, "newcube")

  result2 <- DBI::dbGetQuery(
    con,
    "SELECT WEIGHTS FROM newcube"
  )

  testthat::expect_identical(
    result,
    result2
  )
})


# PRIKKEKOLONNER ----

testthat::test_that("qc_prikk_add oppretter manglende kolonner med NULL", {

  con <- test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  withr::local_options(
    kh.prikkeinfo = c(
      "pvern", "orgprikket", "serieprikket",
      "naboprikket", "dekningprikket",
      "geoprikket", "manuellprikket"
    )
  )

  DBI::dbWriteTable(
    con,
    "newcube",
    data.frame(
      GEO = c("03", "0301"),
      orgprikket = c(0L, 1L)
    )
  )

  qc_prikk_add(con, "newcube")

  result <- khtools::duckdb_fetch_table(con, "newcube")

  testthat::expect_true(
    all(getOption("kh.prikkeinfo") %in% names(result))
  )

  testthat::expect_identical(
    result$orgprikket,
    c(0L, 1L)
  )

  testthat::expect_true(
    all(is.na(result$naboprikket))
  )

  testthat::expect_true(
    all(is.na(result$pvern))
  )
})


testthat::test_that("qc_prikk_add rekonstruerer eldre naboprikking", {

  con <- test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  withr::local_options(
    kh.prikkeinfo = c(
      "pvern", "orgprikket", "serieprikket",
      "naboprikket", "dekningprikket",
      "geoprikket", "manuellprikket"
    )
  )

  DBI::dbWriteTable(
    con,
    "oldcube",
    data.frame(
      GEO = c("03", "0301", "1103", "110301"),
      naboprikketIomg1 = c(0L, 1L, 0L, NA_integer_),
      naboprikketIomg2 = c(0L, 0L, 1L, NA_integer_)
    )
  )

  qc_prikk_add(con, "oldcube")

  result <- DBI::dbGetQuery(
    con,
    "SELECT naboprikket FROM oldcube"
  )

  testthat::expect_identical(
    result$naboprikket,
    c(0L, 1L, 1L, 0L)
  )
})


testthat::test_that("qc_prikk_add bevarer eksisterende naboprikket", {

  con <- test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  withr::local_options(
    kh.prikkeinfo = c("naboprikket", "orgprikket")
  )

  DBI::dbWriteTable(
    con,
    "newcube",
    data.frame(
      GEO = c("03", "0301"),
      naboprikket = c(0L, 1L),
      naboprikketIomg1 = c(1L, 0L)
    )
  )

  qc_prikk_add(con, "newcube")

  result <- DBI::dbGetQuery(
    con,
    "SELECT naboprikket FROM newcube"
  )

  testthat::expect_identical(
    result$naboprikket,
    c(0L, 1L)
  )
})


# SAMLET KLARGJØRING ----

testthat::test_that("qc_file_load_and_format håndterer NULL", {

  con <- test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  testthat::expect_null(
    qc_file_load_and_format(
      con = con,
      filename = NULL,
      recode = FALSE,
      tablename = "oldcube"
    )
  )

  testthat::expect_false(
    khtools::duckdb_table_exists(con, "oldcube")
  )
})


testthat::test_that("qc_file_load_and_format klargjør kube", {

  con <- test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  path <- withr::local_tempdir()
  filename <- "TEST_2024-02-28-20-41"

  arrow::write_parquet(
    test_cube(),
    file.path(path, paste0("QC_", filename, ".parquet"))
  )

  withr::local_options(
    kh.paths = list(
      kube = list(statbank = list(qc = path))
    ),
    qualcontrol.rename = list(
      antall = "TELLER",
      Crude = "RATE"
    ),
    kh.prikkeinfo = c(
      "pvern", "orgprikket", "serieprikket",
      "naboprikket", "dekningprikket",
      "geoprikket", "manuellprikket"
    )
  )

  DBI::dbWriteTable(
    con,
    "popinfo",
    data.frame(
      GEO = test_cube()$GEO,
      WEIGHTS = as.double(seq(100, 600, by = 100))
    )
  )

  testthat::expect_no_error(
    qc_file_load_and_format(
      con = con,
      filename = filename,
      recode = FALSE,
      tablename = "newcube"
    )
  )

  result <- khtools::duckdb_fetch_table(con, "newcube")

  testthat::expect_true(
    all(c(
      "TELLER", "RATE", "GEOniv", "WEIGHTS"
    ) %in% names(result))
  )

  testthat::expect_true(
    all(getOption("kh.prikkeinfo") %in% names(result))
  )

  testthat::expect_identical(
    result$GEOniv,
    c("L", "F", "K", "K", "B", "V")
  )

  testthat::expect_equal(
    result$WEIGHTS,
    as.double(seq(100, 600, by = 100))
  )

  testthat::expect_true(
    all(is.na(result$naboprikket))
  )
})
