# startup functions


.onAttach <- function(libname, pkgname) {
  packageStartupMessage(paste0("Attaching package: ", pkgname, "version: ", 0.04))

}
