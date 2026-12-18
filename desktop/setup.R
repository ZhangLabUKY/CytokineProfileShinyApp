# Run with Rscript --vanilla desktop/setup.R.

if (getRversion() < "4.5.0") {
  stop("The desktop build tools require R 4.5.0 or later.", call. = FALSE)
}

library_path <- strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep,
                        fixed = TRUE)[[1L]][1L]
if (is.na(library_path) || !nzchar(library_path)) {
  stop("Set R_LIBS_USER to a writable R library directory.", call. = FALSE)
}
dir.create(library_path, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(library_path, .libPaths()))

minimum_version <- package_version("0.3.0")
installed_version <- tryCatch(utils::packageVersion("shinyelectron"),
                              packageNotFoundError = function(error) NULL)
if (is.null(installed_version) || installed_version < minimum_version) {
  utils::install.packages("shinyelectron", lib = library_path,
                          repos = "https://cloud.r-project.org")
}

namespace <- tryCatch(loadNamespace("shinyelectron"), error = function(error) {
  stop("Could not load shinyelectron after setup. ", conditionMessage(error), call. = FALSE)
})
version <- getNamespaceVersion(namespace)
if (package_version(version) < minimum_version) {
  stop("Desktop builds require shinyelectron 0.3.0 or newer. Found ", version, ".",
       call. = FALSE)
}
node_ready <- function(system) {
  isTRUE(system$node$installed) && numeric_version(system$node$version) >= "22.12.0" &&
    isTRUE(system$npm$installed) && numeric_version(system$npm$version) >= "11.5.0"
}

system <- shinyelectron::sitrep_electron_system(verbose = FALSE)
if (!node_ready(system)) {
  message("Installing Node.js and npm in the shinyelectron cache.")
  shinyelectron::install_nodejs(force = isTRUE(system$nodejs_local$installed))
  system <- shinyelectron::sitrep_electron_system(verbose = FALSE)
}
if (!node_ready(system)) {
  stop("shinyelectron could not run Node.js 22.12+ and npm 11.5+. ",
       paste(system$issues, collapse = "; "), call. = FALSE)
}
message("Desktop build tools ready: shinyelectron ", version, ", Node.js ",
        system$node$version, ", npm ", system$npm$version)
