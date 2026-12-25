# S7 methods for generics owned by other packages, such as print(), are only
# found in an installed package once they are registered
.onLoad <- function(libname, pkgname) {
  S7::methods_register()
}
