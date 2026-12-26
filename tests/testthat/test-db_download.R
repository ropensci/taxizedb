context("db_download")
test_that("db_download - are functions", {
  skip_on_cran()
  expect_is(db_download_col, "function")
  expect_is(db_download_gbif, "function")
  expect_is(db_download_itis, "function")
  expect_is(db_download_tpl, "function")

  expect_named(formals(db_download_col), c("verbose", "overwrite"))
  expect_named(formals(db_download_gbif), c("verbose", "overwrite"))
  expect_named(formals(db_download_itis), c("verbose", "overwrite"))
  expect_named(formals(db_download_tpl), c("verbose", "overwrite"))
})

test_that("db_download_tpl()", {
  file <- file.path(tdb_cache$cache_path_get(), 'plantlist.sqlite')
  if (file.exists(file)) {
    # existing file can be imported
    suppressMessages(expect_no_error(db_download_tpl()))
    expect_equal(
      capture_messages(db_download_tpl()),
      "Database already exists, returning old file\n"
    )
    # existing file cannot be updated
    expect_error(db_download_tpl(overwrite = TRUE))
  } else {
    # new file cannot be downloaded
    expect_error(db_download_tpl())
  }
})

test_that("col_download_url() uses 3LR when available and falls back otherwise", {
  expect_equal(
    col_download_url(
      url_exists = function(url) grepl("/dataset/3LR/", url, fixed = TRUE),
      fetch_releases = function() stop("should not be called")
    ),
    "https://api.checklistbank.org/dataset/3LR/export.zip?extended=true&format=DwCA"
  )

  fallback_json <- paste0(
    '{"result":[',
    '{"key":317052,"sourceKey":3,"alias":"COL26 Base"},',
    '{"key":317005,"sourceKey":3,"alias":"COL26.11"}',
    ']}'
  )
  checked <- character(0)
  resolved <- col_download_url(
    url_exists = function(url) {
      checked <<- c(checked, url)
      grepl("/dataset/317005/", url, fixed = TRUE)
    },
    fetch_releases = function() fallback_json
  )
  expect_equal(
    resolved,
    "https://api.checklistbank.org/dataset/317005/export.zip?extended=true&format=DwCA"
  )
  expect_equal(
    checked,
    c(
      "https://api.checklistbank.org/dataset/3LR/export.zip?extended=true&format=DwCA",
      "https://api.checklistbank.org/dataset/317052/export.zip?extended=true&format=DwCA",
      "https://api.checklistbank.org/dataset/317005/export.zip?extended=true&format=DwCA"
    )
  )

  expect_error(
    col_download_url(
      url_exists = function(url) FALSE,
      fetch_releases = function() fallback_json
    ),
    "No CoL DwCA export found"
  )
})

test_that("col_download_url() resolves an active, current CoL export live", {
  skip_on_cran()
  skip_if_offline("api.checklistbank.org")

  url <- col_download_url()
  expect_false(grepl("/dataset/294826/", url, fixed = TRUE))
  expect_match(
    url,
    "^https://api\\.checklistbank\\.org/dataset/(3LR|[0-9]+)/export\\.zip\\?extended=true&format=DwCA$"
  )
  res <- curl::curl_fetch_memory(url, handle = curl::new_handle(nobody = TRUE))
  expect_equal(res$status_code, 200L)
})

test_that("db_download_col() resolves current CoL URL and imports 2026 DwCA schemas", {
  tmp_dir <- tempfile("col_dwca_")
  tmp_cache <- tempfile("tdb_cache_")
  zip_file <- tempfile("col_", fileext = ".zip")
  dir.create(tmp_dir)
  dir.create(tmp_cache)
  old_cache <- tdb_cache$cache_path_get()
  tdb_cache$cache_path_set(full_path = tmp_cache)
  on.exit({
    tdb_cache$cache_path_set(full_path = old_cache)
    unlink(tmp_dir, recursive = TRUE)
    unlink(tmp_cache, recursive = TRUE)
    unlink(zip_file)
  }, add = TRUE)

  writeLines(
    c(
      paste(
        c(
          "dwc:taxonID", "dwc:establishmentMeans", "dwc:degreeOfEstablishment",
          "iucn:threatStatus", "dwc:pathway", "dwc:lifeStage",
          "dwc:occurrenceStatus", "dwc:locationID", "dwc:locality",
          "dwc:countryCode", "dcterms:source", "clb:merged"
        ),
        collapse = "\t"
      ),
      paste(c("4D8VN", "native", "", "", "", "", "", "", "China", "", "", "false"), collapse = "\t")
    ),
    file.path(tmp_dir, "Distribution.tsv")
  )
  writeLines(
    c(
      "dwc:taxonID\tgbif:isExtinct\tgbif:isMarine\tgbif:isFreshwater\tgbif:isTerrestrial",
      "32222\tfalse\tfalse\tfalse\ttrue"
    ),
    file.path(tmp_dir, "SpeciesProfile.tsv")
  )
  writeLines(
    c(
      "dwc:taxonID\tdcterms:language\tdwc:vernacularName\tclb:merged",
      "32222\teng\tMealybug\tfalse"
    ),
    file.path(tmp_dir, "VernacularName.tsv")
  )
  writeLines(
    c(
      paste(
        c(
          "dwc:taxonID", "dwc:parentNameUsageID", "dwc:acceptedNameUsageID",
          "dwc:originalNameUsageID", "dwc:scientificNameID", "dwc:datasetID",
          "dwc:taxonomicStatus", "dwc:taxonRank", "dwc:scientificName",
          "dwc:scientificNameAuthorship", "col:notho", "dwc:genericName",
          "dwc:infragenericEpithet", "dwc:specificEpithet",
          "dwc:infraspecificEpithet", "dwc:cultivarEpithet",
          "dwc:nameAccordingTo", "dwc:namePublishedIn",
          "dwc:nomenclaturalCode", "dwc:nomenclaturalStatus", "dwc:kingdom",
          "dwc:phylum", "dwc:class", "dwc:order", "dwc:superfamily",
          "dwc:family", "dwc:subfamily", "dwc:tribe", "dwc:subtribe",
          "dwc:genus", "dwc:subgenus", "dwc:taxonRemarks",
          "dcterms:references", "clb:merged"
        ),
        collapse = "\t"
      ),
      paste(
        c(
          "3WSG", "", "", "", "id0", "315880", "accepted", "genus",
          "Cryptoripersia", "", "", "Cryptoripersia", "", "", "", "",
          "", "", "ICZN", "", "Animalia", "Arthropoda", "Insecta",
          "Hemiptera", "Coccoidea", "Pseudococcidae", "", "", "",
          "Cryptoripersia", "", "", "", "false"
        ),
        collapse = "\t"
      ),
      paste(
        c(
          "32222", "3WSG", "", "", "id1", "315880", "accepted", "species",
          "Cryptoripersia corpulenta", "De Lotto, 1964", "SPECIFIC",
          "Cryptoripersia", "", "corpulenta", "", "", "",
          "\"Notes on mealybugs\"", "ICZN", "", "Animalia", "Arthropoda",
          "Insecta", "Hemiptera", "Coccoidea", "Pseudococcidae", "", "", "",
          "Cryptoripersia", "", "", "", "false"
        ),
        collapse = "\t"
      )
    ),
    file.path(tmp_dir, "Taxon.tsv")
  )

  tsv_files <- c("Distribution.tsv", "SpeciesProfile.tsv", "VernacularName.tsv", "Taxon.tsv")
  if (nzchar(Sys.which("zip"))) {
    old_wd <- setwd(tmp_dir)
    on.exit(setwd(old_wd), add = TRUE, after = FALSE)
    utils::zip(zip_file, files = tsv_files, flags = "-q")
    setwd(old_wd)
  } else if (nzchar(Sys.which("tar"))) {
    system2("tar", c("-a", "-cf", zip_file, "-C", tmp_dir, tsv_files))
  } else {
    skip("No zip or tar executable available to build test archive")
  }

  downloaded_url <- NULL
  testthat::local_mocked_bindings(
    curl_fetch_memory = function(url, ...) {
      list(
        status_code = if (grepl("/dataset/3LR/", url, fixed = TRUE)) 200L else 404L,
        content = raw(0)
      )
    },
    curl_download = function(url, destfile, ...) {
      downloaded_url <<- url
      file.copy(zip_file, destfile, overwrite = TRUE)
      destfile
    },
    .package = "curl"
  )

  expect_no_warning(
    db_file <- db_download_col(verbose = FALSE, overwrite = TRUE)
  )
  expect_equal(
    downloaded_url,
    "https://api.checklistbank.org/dataset/3LR/export.zip?extended=true&format=DwCA"
  )
  expect_true(file.exists(db_file))

  src <- src_col(db_file)
  on.exit(DBI::dbDisconnect(src$con), add = TRUE, after = FALSE)
  expect_true(all(c("distribution", "speciesprofile", "vernacular", "taxa") %in% DBI::dbListTables(src$con)))
  taxa_tbl <- DBI::dbReadTable(src$con, "taxa")
  expect_equal(nrow(taxa_tbl), 2L)
  expect_equal(ncol(taxa_tbl), 34L)
  expect_equal(taxa_tbl$notho[2], "SPECIFIC")
  expect_equal(col_taxid2name(src, "32222"), "Cryptoripersia corpulenta")
  expect_equal(col_taxid2rank(src, "32222"), "species")
  expect_equal(col_children(src, "3WSG")[["3WSG"]]$id, "32222")
})
