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

# shinyelectron 0.3.0 calls renv for native exports even with auto_detect disabled.
minimum_versions <- c(shinyelectron = "0.3.0", renv = "1.2.3")
needs_install <- vapply(names(minimum_versions), function(package) {
  installed <- tryCatch(utils::packageVersion(package),
                        packageNotFoundError = function(error) NULL)
  is.null(installed) || installed < minimum_versions[[package]]
}, logical(1L))
if (any(needs_install)) {
  utils::install.packages(names(minimum_versions)[needs_install], lib = library_path,
                          repos = "https://cloud.r-project.org")
}

for (package in names(minimum_versions)) {
  minimum <- package_version(minimum_versions[[package]])
  tryCatch(loadNamespace(package, versionCheck = list(op = ">=", version = minimum)),
           error = function(error) {
             stop("Could not load ", package, " after setup. ",
                  conditionMessage(error), call. = FALSE)
           })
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
message("Desktop build tools ready: shinyelectron ", utils::packageVersion("shinyelectron"),
        ", renv ", utils::packageVersion("renv"), ", Node.js ",
        system$node$version, ", npm ", system$npm$version)
