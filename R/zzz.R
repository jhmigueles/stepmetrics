# Register the step-detection methods shipped with the package. Each method
# file defines an internal function whose name starts with
# ".register_builtin_"; all of them are called when the package is loaded.
.register_all_methods = function(ns = environment(.register_all_methods)) {
  fns = sort(ls(ns, all.names = TRUE, pattern = "^\\.register_builtin_[a-z]"))
  for (f in fns) get(f, envir = ns)()
  invisible(fns)
}

.onLoad = function(libname, pkgname) {
  .register_all_methods()
}
