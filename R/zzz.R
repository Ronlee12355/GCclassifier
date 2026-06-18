# Welcome information of the package
.onAttach <- function(libname, pkgname){
  version <- utils::packageDescription(pkgname, fields = "Version")
  msg <- paste0(
    "========================================
",
    pkgname,
    " version ",
    version,
    "
Github page: https://github.com/Ronlee12355/GCclassifier
Report bugs: https://github.com/Ronlee12355/GCclassifier/issues

For academic usage, please run: citation('GCclassifier')

This message can be suppressed by:
  suppressPackageStartupMessages(library(GCclassifier))
========================================
"
  )
  packageStartupMessage(msg)
}
