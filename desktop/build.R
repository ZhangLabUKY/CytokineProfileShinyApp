# Run with Rscript --vanilla desktop/build.R [devel|master] [--prepare-only].

project_files <- function() {
  files <- system2(
    "git",
    c("-c", "core.quotePath=false", "ls-files", "--cached", "--others",
      "--exclude-standard", "--", ".Rbuildignore", "DESCRIPTION", "NAMESPACE",
      "LICENSE.md", "NEWS.md", "app.R", "R", "data", "inst/app", "man"),
    stdout = TRUE
  )
  if (!is.null(attr(files, "status"))) {
    stop("Could not read the package files from this Git checkout.", call. = FALSE)
  }
  unique(files[file.exists(files)])
}

copy_files <- function(files, destination, paths = files) {
  for (i in seq_along(files)) {
    target <- file.path(destination, paths[i])
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(files[i], target)) {
      stop("Could not stage ", files[i], call. = FALSE)
    }
  }
}

installer_version <- function(package_version) {
  parts <- strsplit(package_version, "[.-]")[[1L]]
  padded <- c(parts, rep("0", max(0L, 3L - length(parts))))
  version <- paste(padded[1:3], collapse = ".")
  if (length(parts) > 3L) {
    version <- paste0(version, "-r.", paste(parts[-(1:3)], collapse = "."))
  }
  version
}

write_linux_setup <- function(path, description, repos, r_version) {
  fields <- intersect(c("Depends", "Imports", "LinkingTo"), colnames(description))
  entries <- strsplit(paste(description[1L, fields], collapse = ","), ",")[[1L]]
  packages <- unique(trimws(sub("\\s*\\(.*$", "", trimws(entries))))
  packages <- setdiff(packages, c("", "R"))

  connection <- file(path, "wt")
  on.exit(close(connection))
  writeLines("# Run with Rscript --vanilla install-linux-dependencies.R", connection)
  settings <- list(packages = packages, repos = repos, r_version = r_version)
  for (entry in names(settings)) {
    cat(entry, " <- ", sep = "", file = connection)
    dput(settings[[entry]], file = connection)
  }
  writeLines(readLines("desktop/linux-setup.R", warn = FALSE), connection)
}

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  prepare_only <- "--prepare-only" %in% args
  branch <- args[args != "--prepare-only"]
  if (!file.exists("DESCRIPTION") || !file.exists("inst/app/app.R")) {
    stop("Run this script from the CytokineProfile repository root.", call. = FALSE)
  }
  if (!length(branch)) {
    branch <- system2("git", c("branch", "--show-current"), stdout = TRUE)
  }
  if (length(branch) != 1L || !branch %in% c("devel", "master")) {
    stop("Usage: Rscript --vanilla desktop/build.R [devel|master] [--prepare-only]",
         call. = FALSE)
  }
  if (!prepare_only && !(requireNamespace("shinyelectron", quietly = TRUE) &&
                        requireNamespace("renv", quietly = TRUE))) {
    stop("Run Rscript --vanilla desktop/setup.R to install shinyelectron and renv first.",
         call. = FALSE)
  }

  platform <- switch(Sys.info()[["sysname"]], Windows = "win", Darwin = "mac",
                     Linux = "linux")
  arch <- switch(R.version$arch, x86_64 = "x64", aarch64 = "arm64", arm64 = "arm64")
  if (is.null(platform) || is.null(arch)) {
    stop("Unsupported build host or R architecture.", call. = FALSE)
  }
  runtime <- if (platform == "linux") "system" else "bundled"
  development <- branch == "devel"
  slug <- if (development) "cytokineprofile-dev" else "cytokineprofile"
  app_name <- if (development) "CytokineProfile (Dev)" else "CytokineProfile"
  app_profile <- if (development) "devel" else "default"

  description <- read.dcf("DESCRIPTION")
  version <- Sys.getenv("CYTOKINEPROFILE_DESKTOP_VERSION")
  if (!nzchar(version)) {
    version <- installer_version(description[1L, "Version"])
    build_number <- Sys.getenv("CYTOKINEPROFILE_DESKTOP_BUILD_NUMBER")
    if (nzchar(build_number)) {
      label <- if (development) "dev" else "ci"
      version <- paste0(sub("-.*$", "", version), "-", label, ".", build_number)
    }
  }
  lock <- jsonlite::read_json("renv.lock")
  repos <- vapply(lock$R$Repositories, `[[`, character(1L), "URL")
  if (!length(repos) || is.null(lock$R$Version)) {
    stop("renv.lock must specify an R version and package repositories.", call. = FALSE)
  }
  output <- Sys.getenv("CYTOKINEPROFILE_DESKTOP_OUTPUT", unset = "desktop-builds")
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  output <- normalizePath(output, winslash = "/", mustWork = TRUE)
  run_dir <- tempfile(paste0(branch, "-", platform, "-", arch, "-"), tmpdir = output)
  app_dir <- file.path(run_dir, "app")
  electron_dir <- file.path(run_dir, "electron")
  message("Build directory: ", run_dir)
  files <- project_files()

  r_config <- list(repos = as.list(repos))
  if (runtime == "bundled") {
    copy_files(setdiff(files, "app.R"), file.path(run_dir, "package"))
    app_files <- files[startsWith(files, "inst/app/")]
    copy_files(app_files, app_dir, sub("^inst/app/", "", app_files))
    r_config$version <- lock$R$Version
    r_config$local_packages <- list("../package")
  } else {
    source_files <- files[files %in% c("DESCRIPTION", "NEWS.md", "app.R") |
                            grepl("^(R/|data/|inst/app/)", files)]
    copy_files(source_files, app_dir)
    write_linux_setup(file.path(run_dir, "install-linux-dependencies.R"),
                      description, repos, lock$R$Version)
  }

  launcher <- file.path(app_dir, "app.R")
  writeLines(c(sprintf('Sys.setenv(R_CONFIG_ACTIVE = "%s")', app_profile),
               readLines(launcher, warn = FALSE)), launcher, useBytes = TRUE)
  yaml::write_yaml(list(
    app = list(name = app_name, slug = slug, version = version),
    build = list(type = "r-shiny", runtime_strategy = runtime),
    installer = list(app_id = paste0("org.cytokineprofile.", slug)),
    dependencies = list(auto_detect = FALSE, r = r_config)
  ), file.path(app_dir, "_shinyelectron.yml"))

  if (prepare_only) {
    message("App files staged in ", app_dir)
    return(invisible(NULL))
  }
  exported <- shinyelectron::export(appdir = app_dir, destdir = electron_dir,
                                    platform = platform, arch = arch, sign = FALSE)

  extension <- switch(platform, win = "exe", mac = "dmg", linux = "AppImage")
  dist_dir <- file.path(exported$electron_app, "dist")
  installers <- list.files(dist_dir, full.names = TRUE,
                           pattern = paste0("\\.", extension, "$"))
  if (!length(installers)) {
    stop("No ", extension, " installer was found in ", dist_dir,
         ". Check the Electron build output above.", call. = FALSE)
  }
  if (platform == "linux") {
    installers <- c(installers, file.path(run_dir, "install-linux-dependencies.R"))
  }
  installer_dir <- file.path(run_dir, "installers")
  copy_files(installers, installer_dir, basename(installers))
  message("Pilot downloads: ", installer_dir)
}

if (sys.nframe() == 0L) {
  main()
}
