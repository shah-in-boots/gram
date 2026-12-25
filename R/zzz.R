# Before R 4.3 the base `@` reads only S4 slots, so S7 properties need S7's own
#' @rawNamespace if (getRversion() < "4.3.0") importFrom("S7", "@")
NULL

# S7 methods for generics owned by other packages, such as print(), are only
# found in an installed package once they are registered
.onLoad <- function(libname, pkgname) {
  S7::methods_register()
}
