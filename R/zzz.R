.onLoad <- function(libname, pkgname){
  khtools:::load_package_options("qualcontrol")
  invisible()
}

.onAttach <- function(libname, pkgname){
  khtools:::check_package_update(package = "qualcontrol", branch = "main")
  packageStartupMessage("qualcontrol version: ",
                        utils::packageDescription("qualcontrol")[["Version"]],
                        "\n- Population file used for weighting and geo-level: ", attributes(.popinfo)$popfile,
                        "\n- Geo recode year: ", attributes(.georecode)$year)
}
