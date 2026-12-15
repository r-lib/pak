describe("bundle_repo_type()", {
  it("maps repository directories to package types", {
    expect_equal(bundle_repo_type("src/contrib"), "source")
    expect_equal(bundle_repo_type("bin/windows/contrib/4.4"), "win.binary")
    expect_equal(
      bundle_repo_type("bin/macosx/big-sur-arm64/contrib/4.4"),
      "mac.binary"
    )
  })
})

describe("bundle_repo_url()", {
  it("creates an encoded file URL", {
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
})

describe("bundle_check()", {
  dl <- data.frame(
    ref = c("pkga", "user/pkgb"),
    type = c("standard", "github"),
    platform = "source",
    repodir = "src/contrib",
    stringsAsFactors = FALSE
  )

  it("accepts source, Windows and macOS packages from repositories", {
    expect_silent(bundle_check(dl[1, ]))
    win <- dl[1, ]
    win$repodir <- "bin/windows/contrib/4.4"
    win$platform <- "x86_64-w64-mingw32"
    expect_silent(bundle_check(win))
  })

  it("refuses packages that are not from a repository", {
    expect_error(
      bundle_check(dl),
      "not from a CRAN-like repository: user/pkgb"
    )
  })

  it("refuses Linux binary packages", {
    linux <- dl[1, ]
    linux$platform <- "x86_64-pc-linux-gnu-ubuntu-22.04"
    expect_error(
      bundle_check(linux),
      "Cannot bundle binary packages for x86_64-pc-linux-gnu-ubuntu-22.04"
    )
  })
})

describe("bundle_packages()", {
  it("lists the packages of all repository directories", {
    repo <- test_temp_dir()
    dirs <- file.path(repo, c("src/contrib", "bin/windows/contrib/4.4"))
    for (dir in dirs) {
      dir.create(dir, recursive = TRUE)
    }
    writeLines(
      c("Package: b", "", "Package: a"),
      file.path(dirs[1], "PACKAGES")
    )
    writeLines(
      c("Package: a", "", "Package: c"),
      file.path(dirs[2], "PACKAGES")
    )
    expect_equal(bundle_packages(repo), c("a", "b", "c"))
  })

  it("returns no packages for a directory that is not a repository", {
    expect_equal(bundle_packages(test_temp_dir()), character())
  })
})

describe("bundle_install()", {
  it("errors for a zip file that is not a bundle", {
    skip_if(Sys.which("zip") == "", "No zip program")
    tmp <- test_temp_dir()
    writeLines("foo", file.path(tmp, "foo.txt"))
    bundle <- file.path(tmp, "notabundle.zip")
    withr::local_dir(tmp)
    utils::zip(bundle, "foo.txt", flags = "-q")
    expect_error(bundle_install(bundle), "No packages found")
  })
})

describe("pkg_bundle()", {
  it("creates a bundle that bundle_install() installs", {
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
})
