test_that("bundle_repo_type() maps repository directories to package types", {
  expect_equal(bundle_repo_type("src/contrib"), "source")
  expect_equal(bundle_repo_type("bin/windows/contrib/4.4"), "win.binary")
  expect_equal(
    bundle_repo_type("bin/macosx/big-sur-arm64/contrib/4.4"),
    "mac.binary"
  )
})

test_that("bundle_repo_url() creates an encoded file URL", {
  tmp <- file.path(test_temp_dir(), "with space")
  dir.create(tmp)
  tmp <- normalizePath(tmp, winslash = "/")
  expect_equal(
    bundle_repo_url(tmp),
    paste0(
      if (startsWith(tmp, "/")) "file://" else "file:///",
      sub(" ", "%20", tmp, fixed = TRUE)
    )
  )
})

bundle_downloads <- data.frame(
  ref = c("pkga", "user/pkgb"),
  type = c("standard", "github"),
  platform = "source",
  repodir = "src/contrib",
  stringsAsFactors = FALSE
)

test_that("bundle_check() accepts source, Windows and macOS packages", {
  expect_silent(bundle_check(bundle_downloads[1, ]))
  win <- bundle_downloads[1, ]
  win$repodir <- "bin/windows/contrib/4.4"
  win$platform <- "x86_64-w64-mingw32"
  expect_silent(bundle_check(win))
})

test_that("bundle_check() refuses packages that are not from a repository", {
  expect_error(
    bundle_check(bundle_downloads),
    "not from a CRAN-like repository: user/pkgb"
  )
})

test_that("bundle_check() refuses Linux binary packages", {
  linux <- bundle_downloads[1, ]
  linux$platform <- "x86_64-pc-linux-gnu-ubuntu-22.04"
  expect_error(
    bundle_check(linux),
    "Cannot bundle binary packages for x86_64-pc-linux-gnu-ubuntu-22.04"
  )
})

test_that("bundle_install() errors for a zip file that is not a bundle", {
  skip_if(Sys.which("zip") == "", "No zip program")
  tmp <- test_temp_dir()
  writeLines("foo", file.path(tmp, "foo.txt"))
  bundle <- file.path(tmp, "notabundle.zip")
  withr::local_dir(tmp)
  utils::zip(bundle, "foo.txt", flags = "-q")
  expect_error(
    suppressMessages(bundle_install(bundle)),
    "No packages found"
  )
})

test_that("pkg_bundle() creates a bundle that bundle_install() installs", {
  skip_on_cran()
  local_source_repo()
  bundle <- file.path(test_temp_dir(), "bundle.zip")

  dl <- suppressMessages(
    pkg_bundle("paktesta", bundle, platforms = "source")
  )
  expect_setequal(dl$package, c("paktesta", "paktestb"))
  expect_false("fulltarget" %in% names(dl))
  expect_setequal(
    utils::unzip(bundle, list = TRUE)$Name,
    c(
      dl$target,
      file.path("src/contrib", c("PACKAGES", "PACKAGES.gz", "PACKAGES.rds"))
    )
  )

  withr::local_options(
    repos = c(CRAN = "http://127.0.0.1:9"),
    pkg.cran_mirror = NULL
  )
  withr::local_envvar(PKG_CRAN_MIRROR = "http://127.0.0.1:9")
  lib <- file.path(test_temp_dir(), "with space")
  dir.create(lib)
  suppressMessages(bundle_install(bundle, lib = lib, ask = FALSE))
  expect_true(all(c("paktesta", "paktestb") %in% dir(lib)))
  expect_equal(getOption("repos"), c(CRAN = "http://127.0.0.1:9"))
})
