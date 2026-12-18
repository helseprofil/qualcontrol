.qualcontrol_package_branch <- "main"
.qualcontrol_config_branch <- "main"

.onLoad <- function(libname, pkgname){
  khtools::config_load_package_options(
    package = "qualcontrol",
    config_branch = .qualcontrol_config_branch
    )
  invisible(NULL)
}


.onAttach <- function(libname, pkgname){
  khtools::config_check_package_update(
    package = "qualcontrol",
    package_branch = .qualcontrol_package_branch
    )

  packageStartupMessage("qualcontrol version: ",
                        utils::packageDescription("qualcontrol")[["Version"]],
                        "\n\n- Profil\u00e5r: ", getOption("qualcontrol.profileyear"),
                        "\n- Geo\u00e5r: ", getOption("qualcontrol.geoyear"),
                        "\n- Befolkningsvekter fra: ", getOption("qualcontrol.popfile"))

  options_are_default <- tryCatch(
    khtools::config_package_options_are_default(package = "qualcontrol",
                                                config_branch = .qualcontrol_config_branch),
    error = function(e) {
      packageStartupMessage(
        "Kunne ikke kontrollere qualcontrol-options mot gjeldende defaults: ",
        conditionMessage(e)
      )
      TRUE
    }
  )

  if(!options_are_default){
    packageStartupMessage("Options for qualcontrol avviker fra gjeldende defaults.")
    if (interactive()) {
      choice <- utils::menu(choices = c("Overskriv options med gjeldende defaults",
                                        "Behold n\u00e5v\u00e6rende options"),
                            title = "Vil du resette options for qualcontrol?"
      )

      if(identical(choice, 1L)) {
        khtools::config_load_package_options(
          package = "qualcontrol",
          config_branch = .qualcontrol_config_branch,
          overwrite = TRUE
        )
        packageStartupMessage("Options for qualcontrol er overskrevet til gjeldende defaults.")
      }
    }
  }
  invisible(NULL)
}
