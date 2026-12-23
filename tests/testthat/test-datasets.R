find_pkg_root <- function() {
  candidates <- c(".", file.path("..", ".."))
  for (cand in candidates) {
    if (file.exists(file.path(cand, "DESCRIPTION")) && dir.exists(file.path(cand, "data"))) {
      return(normalizePath(cand, winslash = "/", mustWork = TRUE))
    }
  }
  NULL
}

test_that("all .rda filenames match their contained object names", {
  pkg_root <- find_pkg_root()
  if (is.null(pkg_root)) {
    rds_path <- system.file("data", "Rdata.rds", package = "fastR2")
    skip_if_not(nzchar(rds_path) && file.exists(rds_path))
    rds <- readRDS(rds_path)
    for (nm in names(rds)) {
      expect_identical(rds[[nm]], nm, info = nm)
    }
    return(invisible(NULL))
  }

  rda_files <- list.files(
    file.path(pkg_root, "data"),
    pattern = "[.]rda$",
    full.names = TRUE,
    ignore.case = TRUE
  )
  expect_gt(length(rda_files), 0L)

  for (f in rda_files) {
    e <- new.env(parent = emptyenv())
    objs <- load(f, envir = e)
    stem <- sub("[.]rda$", "", basename(f), ignore.case = TRUE)
    expect_identical(objs, stem, info = basename(f))
  }
})

test_that("data() loads TireWear, Traffic, and all package datasets without attaching fastR2", {
  pkg_root <- find_pkg_root()
  if (!is.null(pkg_root)) {
    tmp_lib <- tempfile("fastR2_lib_")
    on.exit(unlink(tmp_lib, recursive = TRUE), add = TRUE)
    tmp_pkg <- file.path(tmp_lib, "fastR2")
    dir.create(file.path(tmp_pkg, "data"), recursive = TRUE)
    expect_true(file.copy(file.path(pkg_root, "DESCRIPTION"), file.path(tmp_pkg, "DESCRIPTION")))
    rda_files <- list.files(file.path(pkg_root, "data"), pattern = "[.]rda$", full.names = TRUE, ignore.case = TRUE)
    expect_true(all(file.copy(rda_files, file.path(tmp_pkg, "data"))))
    dataset_names <- sub("[.]rda$", "", basename(rda_files), ignore.case = TRUE)
    lib_loc <- tmp_lib
  } else {
    rds_path <- system.file("data", "Rdata.rds", package = "fastR2")
    skip_if_not(nzchar(rds_path) && file.exists(rds_path))
    dataset_names <- names(readRDS(rds_path))
    lib_loc <- NULL
  }

  expect_true("TireWear" %in% dataset_names)
  expect_true("Traffic" %in% dataset_names)

  for (nm in dataset_names) {
    e <- new.env(parent = emptyenv())
    expect_warning(
      utils::data(list = nm, package = "fastR2", lib.loc = lib_loc, envir = e),
      regexp = NA,
      info = nm
    )
    expect_true(exists(nm, envir = e, inherits = FALSE), info = nm)
  }
})
