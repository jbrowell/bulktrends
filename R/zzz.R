# The compiled code in src/ is optional, so that the package can be installed
# without a compiler, using `R CMD INSTALL --no-libs`. It is therefore loaded
# here if it exists, not with `useDynLib()` in NAMESPACE, which would make
# loading the package fail without it.

#' @importFrom Rcpp sourceCpp
NULL

.onLoad <- function(libname, pkgname) {
  tryCatch(
    library.dynam(pkgname, pkgname, libname),
    error = function(e) {
      .load_dev_dll(getNamespaceInfo(pkgname, "path"), pkgname)
    }
  )
  invisible()
}

.onAttach <- function(libname, pkgname) {
  if (!.has_compiled_code()) {
    packageStartupMessage(
      "bulktrends was installed without compiled code, so break_method = ",
      "\"robust_fastcpd\" will use its slower R implementation."
    )
  }
}

.onUnload <- function(libpath) {
  if (.has_compiled_code()) {
    # library.dynam() keeps its own record of what is loaded, so it must be
    # undone with library.dynam.unload() or the package cannot be reloaded
    tryCatch(
      library.dynam.unload("bulktrends", libpath),
      error = function(e) {
        dyn.unload(getLoadedDLLs()[["bulktrends"]][["path"]])
      }
    )
  }
}

# devtools::load_all() compiles in src/ and only loads the result itself if
# NAMESPACE has useDynLib(). A copy is loaded, because Windows locks the file
# and it could not be recompiled in the same session. Does nothing for an
# installed package, which has no src/ directory.
.load_dev_dll <- function(path, pkgname) {
  dll <- file.path(path, "src", paste0(pkgname, .Platform$dynlib.ext))
  if (!file.exists(dll)) {
    return(invisible())
  }

  # Remove a version loaded by an earlier call to load_all()
  previous <- getLoadedDLLs()[[pkgname]]
  if (!is.null(previous)) {
    dyn.unload(previous[["path"]])
  }

  dll_dir <- tempfile("dll")
  dir.create(dll_dir)
  file.copy(dll, dll_dir)
  dyn.load(file.path(dll_dir, basename(dll)))
  invisible()
}

# Was the package installed with its compiled code?
.has_compiled_code <- function() {
  is.loaded("_bulktrends_tukey_cost_cpp", PACKAGE = "bulktrends")
}
