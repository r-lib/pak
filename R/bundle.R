#' Bundle packages and their dependencies into a single zip file
#'
#' `pkg_bundle()` downloads packages and their dependencies, like
#' [pkg_download()], and puts them into a single zip file, that you can
#' move to another machine, e.g. one without internet access, and install
#' there with [bundle_install()].
#'
#' @details
#' The bundle is a zipped CRAN-like repository. If pak is not available on
#' the other machine, then unzip the bundle and use it as a repository:
#'
#' ```r
#' unzip("bundle.zip", exdir = "bundle")
#' install.packages("dplyr", repos = "file:///absolute/path/to/bundle")
#' ```
#'
#' A bundle can only contain packages from CRAN-like repositories, i.e.
#' CRAN, Bioconductor, and the repositories in `getOption("repos")`.
#' Use the `platforms` and `r_versions` arguments to select the package
#' files that are right for the machine that will install the bundle. Source
#' packages work on every platform, if the machine can compile them.
#' Binary packages for Linux, e.g. from Posit Package Manager, cannot be
#' bundled, use `platforms = "source"` for Linux machines.
#'
#' Note that `dependencies` defaults to `NA` here, so the bundle includes
#' the hard dependencies of `pkg`, unlike [pkg_download()].
#'
#' @param pkg Package names or package references, see [pkg_download()].
#' @param bundle Path of the zip file to create. An existing file is
#'   overwritten.
#' @inheritParams pkg_download
#' @return Data frame with information about the bundled packages,
#'   invisibly. It has the same columns as the result of [pkg_download()],
#'   except for `fulltarget` and `fulltarget_tree`. `target` is the path of
#'   the package file within the bundle.
#'
#' @family package functions
#' @export
#' @examplesIf FALSE
#' pkg_bundle("dplyr", "dplyr-bundle.zip", platforms = "source")
#' bundle_install("dplyr-bundle.zip")
#'
#' # Windows binaries for a machine that runs R 4.4
#' pkg_bundle(
#'   "dplyr",
#'   "dplyr-windows.zip",
#'   platforms = "windows",
#'   r_versions = "4.4"
#' )

pkg_bundle <- function(
  pkg,
  bundle = "bundle.zip",
  dependencies = NA,
  platforms = NULL,
  r_versions = NULL
) {
  stopifnot(is.character(bundle), length(bundle) == 1, !is.na(bundle))
  args <- list(
    pkg = pkg,
    bundle = file.path(
      normalizePath(dirname(bundle), mustWork = TRUE),
      basename(bundle)
    ),
    dependencies = dependencies,
    platforms = platforms,
    r_versions = r_versions
  )

  dl <- remote(
    function(...) {
      get("pkg_bundle_internal", asNamespace("pak"))(...)
    },
    args
  )

  load_extra("pillar")
  invisible(dl)
}

pkg_bundle_internal <- function(
  pkg,
  bundle,
  dependencies = NA,
  platforms = NULL,
  r_versions = NULL
) {
  dir.create(tmp <- tempfile("pak-bundle-"))
  on.exit(rimraf(tmp), add = TRUE)
  repo <- file.path(tmp, "repo")

  dl <- pkg_download_internal(
    pkg,
    file.path(tmp, "download"),
    dependencies,
    platforms,
    r_versions
  )
  bundle_check(dl)

  # Some repositories, e.g. R-universe, have download URLs that do not map
  # to a file in the repository directory
  target <- file.path(dl$repodir, basename(dl$target))
  new <- !duplicated(target)
  for (dir in unique(dl$repodir)) {
    mkdirp(file.path(repo, dir))
  }
  file.rename(dl$fulltarget[new], file.path(repo, target[new]))
  for (dir in unique(dl$repodir)) {
    tools::write_PACKAGES(file.path(repo, dir), type = bundle_repo_type(dir))
  }
  zip::zip(
    bundle,
    dir(repo),
    root = repo,
    include_directories = FALSE,
    compression_level = 1
  )

  dl$target <- target
  dl$fulltarget <- dl$fulltarget_tree <- NULL
  dl
}

bundle_check <- function(dl) {
  bad <- !dl$type %in% c("standard", "cran", "bioc")
  if (any(bad)) {
    stop(
      "Cannot bundle packages that are not from a CRAN-like repository: ",
      paste(unique(dl$ref[bad]), collapse = ", ")
    )
  }
  bad <- dl$platform != "source" & !startsWith(dl$repodir, "bin/")
  if (any(bad)) {
    stop(
      "Cannot bundle binary packages for ",
      paste(unique(dl$platform[bad]), collapse = ", "),
      ", only source, Windows and macOS packages can be bundled. ",
      "Use `platforms = \"source\"` to bundle packages for Linux."
    )
  }
}

bundle_repo_type <- function(dir) {
  if (startsWith(dir, "bin/windows")) {
    "win.binary"
  } else if (startsWith(dir, "bin/macosx")) {
    "mac.binary"
  } else {
    "source"
  }
}

#' Install the packages of a bundle
#'
#' Install all packages from a bundle that was created with
#' [pkg_bundle()]. This does not need internet access, packages are only
#' installed from the bundle.
#'
#' @param bundle Path to the bundle, a zip file.
#' @inheritParams pkg_install
#' @return (Invisibly) A data frame with information about the installed
#'   package(s), see [pkg_install()].
#'
#' @family package functions
#' @export
#' @examplesIf FALSE
#' pkg_bundle("dplyr", "dplyr-bundle.zip", platforms = "source")
#' bundle_install("dplyr-bundle.zip", lib = tempfile())

bundle_install <- function(
  bundle,
  lib = NULL,
  upgrade = FALSE,
  ask = interactive()
) {
  stopifnot(is.character(bundle), length(bundle) == 1, file.exists(bundle))
  dir.create(repo <- tempfile("pak-bundle-"))
  on.exit(unlink(repo, recursive = TRUE), add = TRUE)
  utils::unzip(bundle, exdir = repo)

  pkgs <- bundle_packages(repo)
  if (length(pkgs) == 0) {
    stop("No packages found in bundle '", bundle, "', is it a pak bundle?")
  }

  url <- bundle_repo_url(repo)
  old <- options(
    repos = c(CRAN = url),
    pkg.cran_mirror = url,
    pkg.use_bioconductor = FALSE
  )
  on.exit(options(old), add = TRUE)
  pkg_install(pkgs, lib = lib, upgrade = upgrade, ask = ask)
}

bundle_packages <- function(repo) {
  index <- list.files(
    repo,
    pattern = "^PACKAGES$",
    recursive = TRUE,
    full.names = TRUE
  )
  pkgs <- lapply(index, read.dcf, fields = "Package")
  sort(unique(as.character(unlist(pkgs))))
}

bundle_repo_url <- function(repo) {
  repo <- normalizePath(repo, winslash = "/")
  paste0(
    if (startsWith(repo, "/")) "file://" else "file:///",
    utils::URLencode(repo)
  )
}
