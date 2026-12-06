# Package initialization ---------------------------------------------------

.onLoad <- function(libname, pkgname) {

  assign(
    x = ".rainfitr_distributions",
    value = new.env(parent = emptyenv()),
    envir = asNamespace(pkgname)
  )

  register_builtin_distributions()
}
