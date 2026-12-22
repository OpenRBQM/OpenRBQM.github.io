# Rebuild data/catalog.json. Usage: Rscript scripts/harvest_catalog.R [clone-cache-dir]
# Set GITHUB_PAT to avoid the anonymous API limit.
suppressPackageStartupMessages({ source("R/github.R"); source("R/catalog.R") })
args <- commandArgs(trailingOnly = TRUE)
problems <- character()
cat_ <- withCallingHandlers(
  build_catalog(if (length(args)) args[1] else tempfile("catalog")),
  warning = function(w) { problems <<- c(problems, conditionMessage(w)); invokeRestart("muffleWarning") }
)
cat_$problems <- I(problems)
for (p in problems) message("::warning::", p)   # shows on the GitHub Actions summary
if (file.exists("data/catalog.json")) {
  old <- jsonlite::read_json("data/catalog.json")
  check_not_shrunk(length(cat_$components), length(old$components))
}
# Write to a temp file first: a failed run leaves the last good catalog alone.
tmp <- tempfile(tmpdir = "data", fileext = ".json")
jsonlite::write_json(cat_, tmp, auto_unbox = TRUE, null = "null", na = "null", pretty = TRUE)
invisible(file.rename(tmp, "data/catalog.json"))
n <- table(vapply(cat_$components, `[[`, "", "stage"))
message(paste(names(n), n, sep = ": ", collapse = ", "))
