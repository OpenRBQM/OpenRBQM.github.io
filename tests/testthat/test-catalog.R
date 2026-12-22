# A package nobody has told the site about: one metric and one report.
fake_package <- function() {
  d <- file.path(tempfile(), "gsm.brandnew")
  dir.create(file.path(d, "inst/workflow/2_metrics"), recursive = TRUE)
  dir.create(file.path(d, "inst/workflow/4_modules"), recursive = TRUE)
  writeLines(c("meta:", "  ID: new0001", "  GroupLevel: Site", "  Metric: Brand New Rate",
    "  Threshold: -2,-1,2,3", "  Flag: \"-2,-1,0,1,2\"",
    "spec:", "  Mapped_AE:", "    subjid:", "      type: character",
    "steps:", "  - output: Analysis_Input", "    name: gsm.core::Input_Rate",
    "    params:", "      dfNumerator: Mapped_AE", "      dfSubjects: Mapped_SUBJ"),
    file.path(d, "inst/workflow/2_metrics/new0001.yaml"))
  writeLines(c("meta:", "  ID: report_new", "  Name: New Report", "spec:",
    "  Reporting_Results:", "    _all:", "      required: true", "steps:",
    "  - output: x", "    name: workr::RunQuery", "    params:", "      df: Reporting_Results",
    "      strQuery: \"SELECT * FROM df WHERE MetricID = 'Analysis_new0001'\""),
    file.path(d, "inst/workflow/4_modules/report_new.yaml"))
  d
}

test_that("a new package's metric and report appear and link up with no configuration", {
  d <- fake_package()
  out <- link_catalog(read_package(d, "gsm.brandnew"), list(gsm.brandnew = d))
  m <- out[[1]]; r <- out[[2]]
  expect_equal(c(m$stage, r$stage), c("metric", "report"))
  expect_equal(m$name, "Brand New Rate")
  expect_equal(as.numeric(m$threshold), c(-2, -1, 2, 3))
  expect_equal(as.character(r$metrics), "gsm.brandnew/new0001")
  expect_equal(r$metricsHow, "workflow")
})

test_that("data used but missing from spec is still recorded, and flagged", {
  m <- read_package(fake_package(), "gsm.brandnew")[[1]]
  expect_setequal(as.character(m$reads), c("Mapped_AE", "Mapped_SUBJ"))
  expect_equal(as.character(m$undeclared), "Mapped_SUBJ")
})

test_that("an unreadable file warns and does not take the rest down", {
  d <- fake_package()
  writeLines("meta: [unclosed", file.path(d, "inst/workflow/2_metrics/bad.yaml"))
  expect_warning(out <- read_package(d, "gsm.brandnew"), "bad.yaml could not be read")
  expect_length(out, 2)
})

met <- function(id, pkg = "p", level = "Site") list(id = id, pkg = pkg, key = paste0(pkg, "/", id), level = level)

test_that("metric ranges, families and other packages' metrics resolve", {
  ms <- list(met("kri0020a"), met("kri0020b"), met("kri0020c"), met("kri0001"), met("kri0001", "q"), met("qtl0001", "q"))
  expect_setequal(metrics_named("kri0020a-b", ms, "p"), c("p/kri0020a", "p/kri0020b"))
  expect_length(metrics_named("starts with kri0020", ms, "p"), 3)
  expect_equal(metrics_named("Analysis_kri0001", ms, "p"), "p/kri0001")
  expect_equal(metrics_named("Analysis_kri0001", ms, "q"), "q/kri0001")
  expect_equal(metrics_named("Analysis_qtl0001", ms, "p"), "q/qtl0001")
})

test_that("a level filter links every metric at that level", {
  rep <- list(pkg = "p", filterLevel = "Country", reads = "Reporting_Results")
  ms <- list(met("cou0001", level = "Country"), met("kri0001"))
  expect_equal(link_report(rep, "", "", ms, 2), list(how = "level", keys = "p/cou0001"))
})

test_that("reports match their example pages", {
  rep <- function(id) list(id = id)
  pages <- c("examples/Example_SiteReport.html", "examples/Example_CountryReport.html", "examples/Example_HepExplorer.html",
             "dev/examples/Example_PrematureDeaths.html", "report_studykri_AA-1.html", "articles/index.html")
  f <- function(id, src = character()) find_example(rep(id), pages, src, "https://x/")
  expect_equal(f("report_kri_site")$url, "https://x/examples/Example_SiteReport.html")
  expect_equal(f("hep_explorer")$url, "https://x/examples/Example_HepExplorer.html")
  expect_equal(f("report_prematuredeath")$status, "dev")
  expect_equal(f("StudyKRI")$url, "https://x/report_studykri_AA-1.html")
  expect_equal(f("report_ipmonitoring", "a/Example_IPMonitoring.Rmd")$status, "source")
  expect_equal(f("safety_census")$status, "none")
})

test_that("release status compares the file with the latest release", {
  tree <- data.frame(path = c("a", "b"), sha = c("1", "2"))
  expect_equal(release_status("1", "a", tree), "released")
  expect_equal(release_status("9", "b", tree), "changed")
  expect_equal(release_status("1", "c", tree), "new")
  expect_equal(release_status("1", "a", NULL), "unreleased")
})

test_that("a catalog that loses a lot of content is refused", {
  expect_error(check_not_shrunk(55, 215), "keeping the last one")
  expect_true(check_not_shrunk(210, 215))
  expect_true(check_not_shrunk(5, 0))
})

test_that("the committed catalog is complete enough to draw the site", {
  cat_ <- jsonlite::read_json(file.path("..", "..", "data", "catalog.json"))
  stages <- vapply(cat_$components, `[[`, "", "stage")
  expect_true(all(c("mapping", "metric", "reporting", "report") %in% stages))
  keys <- vapply(cat_$components, `[[`, "", "key")
  expect_false(anyDuplicated(keys) > 0)
  linked <- unlist(lapply(cat_$components, `[[`, "metrics"))
  expect_true(all(linked %in% keys))
})
