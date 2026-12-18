# Appended to the generated Linux setup script after the dependency lists.

target_series <- strsplit(r_version, ".", fixed = TRUE)[[1L]][1:2]
current_series <- strsplit(as.character(getRversion()), ".", fixed = TRUE)[[1L]][1:2]
if (!identical(current_series, target_series)) {
  stop("Use R ", paste(target_series, collapse = "."),
       ".x for this desktop build's package repositories.", call. = FALSE)
}

library_path <- strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep,
                        fixed = TRUE)[[1L]][1L]
if (is.na(library_path) || !nzchar(library_path)) {
  stop("Set R_LIBS_USER to a writable R library directory.", call. = FALSE)
}
dir.create(library_path, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(library_path, .libPaths()))
options(repos = repos)
if (!requireNamespace("pak", quietly = TRUE)) {
  install.packages("pak", lib = library_path)
}
pak::pkg_install(packages, lib = library_path, dependencies = NA)
