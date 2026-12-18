# DEV

# Read test files
system.time({
readfiles(cube.new = "BEFOLK_GK_2026-09-28-14-22",
          cube.old = "BEFOLK_GK_2025-10-21-10-34",
          recode.old = T,
          recode.new = F,
          comparecube = T,
          outliers = T,
          dumps = NULL)
})

# dt <- data.table::copy(comparecube)


# cube = data.table::copy(newcube)
# cube.new = data.table::copy(newcube)
# cube.old = data.table::copy(oldcube)
#
# colinfo <- identify_coltypes(cube.new, cube.old)


# cube.new = "FORSVARET_SVOMMING_3_2026-12-11-13-45"
# cube.old = "FORSVARET_SVOMMING_3_2026-01-15-10-18"
# recode.old = T
# recode.new = F
# comparecube = T
# outliers = T
# dumps = NULL
# geoyear = getOption("qualcontrol.geoyear")
