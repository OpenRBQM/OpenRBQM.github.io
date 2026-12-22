# Build the component catalog from the metadata the gsm packages already ship.
#
# Nothing in here names a metric, a report or a package to include. A public repo joins the catalog by having YAML files in
# inst/workflow/, which is where {workr} looks for them anyway.
#
# Parsing functions take text or paths and return lists, so they test offline.

library(yaml)

# -- Settings ------------------------------------------------------------------

catalog_orgs        <- c("OpenRBQM", "Gilead-Public", "Gilead-BioStats", "IMPALA-Consortium")
catalog_extra_repos <- character()                 # "owner/repo" for a public package outside those
catalog_exclude     <- c(
  "gsm",                                             # deprecated March 2025
  "OpenRBQM.github.io", "openrbqm",                  # this site and the older book
  "ctas", "ctasapp", "ctasval"                       # IMPALA tools, not gsm packages
)

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# -- Parsing -------------------------------------------------------------------

#' Read a file as UTF-8 whatever the session locale is.
read_utf8 <- function(path) {
  txt <- rawToChar(readBin(path, "raw", file.info(path)$size))
  Encoding(txt) <- "UTF-8"
  txt
}

#' Which stage of the pipeline a workflow belongs to, from its folder name.
workflow_stage <- function(path) {
  switch(substr(basename(dirname(path)), 1, 1),
    "1" = "mapping", "2" = "metric", "3" = "reporting", "4" = "report", "other")
}

leaf_strings <- function(x) as.character(unlist(x, use.names = FALSE))

domain_tokens <- function(x) {
  hits <- regmatches(x, gregexpr("\\b(Raw|Mapped|Reporting)_[A-Za-z][A-Za-z0-9_]*", x, perl = TRUE))
  unique(as.character(unlist(hits)))
}

#' Turn "-2,-1,2,3" (or a YAML vector) into numbers.
parse_numbers <- function(x) {
  if (is.null(x)) return(numeric())
  n <- suppressWarnings(as.numeric(trimws(unlist(strsplit(as.character(unlist(x)), ",")))))
  if (anyNA(n)) numeric() else n
}

#' One workflow file -> one catalog record.
parse_workflow <- function(txt, path, pkg) {
  wf    <- yaml::yaml.load(txt, handlers = list(expr = function(x) x))
  meta  <- wf$meta %||% list()
  steps <- wf$steps %||% list()
  stage <- workflow_stage(path)
  id    <- as.character(meta$ID %||% tools::file_path_sans_ext(basename(path)))
  outs  <- unlist(lapply(steps, function(s) as.character(s$output %||% "")))

  # Declared inputs come from `spec`. Some workflows have no spec, so data named
  # in a step's parameters and not made by an earlier step counts too.
  declared <- names(wf$spec)
  used     <- setdiff(domain_tokens(leaf_strings(lapply(steps, `[[`, "params"))), outs)
  used     <- setdiff(used, paste0(c("Mapped_", "Reporting_"), id))
  reads    <- as.character(unique(c(declared, used)))

  known <- c("Type", "ID", "Name", "Metric", "Description", "GroupLevel", "Abbreviation",
             "Numerator", "Denominator", "Model", "Score", "AnalysisType", "Threshold", "Flag",
             "AccrualThreshold", "AccrualMetric", "Active", "Priority", "Output",
             "RiskScoreWeight", "GenerateRiskSignal", "lSettings")
  other <- meta[setdiff(names(meta), known)]
  other <- other[vapply(other, function(v) is.atomic(v) && length(v) == 1, logical(1))]
  queries <- paste(leaf_strings(lapply(steps, `[[`, "params")), collapse = " ")
  level_hit <- regmatches(queries, regexec("GroupLevel\\s*={1,2}\\s*'([A-Za-z]+)'", queries))[[1]]

  list(
    # A package can map and report on the same ID (gsm.ctas has two "PD"s).
    key = paste(pkg, paste0(switch(stage, mapping = "Mapped_", reporting = "Reporting_", ""), id), sep = "/"),
    pkg = pkg, id = id, stage = stage,
    path = path,
    name = meta$Metric %||% meta$Name %||% gsub("_", " ", sub("^report_", "", id, ignore.case = TRUE)),
    description = meta$Description,
    level = meta$GroupLevel, abbr = meta$Abbreviation,
    numerator = meta$Numerator, denominator = meta$Denominator,
    model = meta$Model, score = meta$Score, type = meta$AnalysisType,
    threshold = I(parse_numbers(meta$Threshold)), flag = I(parse_numbers(meta$Flag)),
    accrual = meta$AccrualThreshold, accrualMetric = meta$AccrualMetric,
    active = if (is.null(meta$Active)) TRUE else isTRUE(meta$Active),
    settings = lapply(other, as.character),
    reads = I(reads), undeclared = I(setdiff(used, declared)),
    writes = switch(stage, mapping = paste0("Mapped_", id), reporting = paste0("Reporting_", id),
                    metric = paste0("Analysis_", id), NULL),
    steps = lapply(steps, function(s) list(output = s$output, fn = s$name %||% s$names)),
    filterLevel = if (length(level_hit) == 2) level_hit[2] else NULL,
    metaFields = I(as.character(names(meta)))
  )
}

# -- Linking -------------------------------------------------------------------

#' Metric keys named in a piece of text. "kri0020" also matches kri0020a..f.
metrics_named <- function(txt, metrics, pkg) {
  tokens <- unique(unlist(regmatches(txt, gregexpr("[A-Za-z]+[0-9]{4}[a-z]?(-[0-9]+)?", txt))))
  # "kri0020a-f" names the whole range.
  for (g in unique(unlist(regmatches(txt, gregexpr("[A-Za-z]+[0-9]{4}[a-z]-[a-z]\\b", txt, perl = TRUE))))) {
    n <- nchar(g); ends <- match(c(substr(g, n - 2, n - 2), substr(g, n, n)), letters)
    tokens <- c(tokens, paste0(substr(g, 1, n - 3), letters[seq(ends[1], ends[2])]))
  }
  hit <- list()
  for (m in metrics) {
    if (!grepl("[0-9]{4}", m$id)) next
    if (m$id %in% tokens || sub("[a-z]$", "", m$id) %in% setdiff(tokens, m$id)) hit <- c(hit, list(m))
  }
  own <- vapply(hit, function(m) m$pkg == pkg, logical(1))
  ids <- vapply(hit, `[[`, "", "id")
  # An ID can exist in several packages; the report's own package wins.
  # Otherwise the first in catalog order does, and it is never listed twice.
  keep <- own | (!ids %in% ids[own] & !duplicated(ids))
  vapply(hit[keep], `[[`, "", "key")
}

#' Which metrics a report shows, and how we know.
link_report <- function(rep, yaml_txt, code_txt, metrics, n_reports) {
  own <- Filter(function(m) m$pkg == rep$pkg, metrics)
  keys <- function(x) vapply(x, `[[`, "", "key")
  if (!is.null(rep$filterLevel)) {
    return(list(how = "level", keys = keys(Filter(function(m) identical(m$level, rep$filterLevel), own))))
  }
  # "NOT IN (...)" means the IDs in the query split the results; they don't limit them.
  if (!grepl("NOT IN", yaml_txt, fixed = TRUE)) {
    declared <- metrics_named(yaml_txt, metrics, rep$pkg)
    k <- union(declared, metrics_named(code_txt, metrics, rep$pkg))
    if (length(k)) return(list(how = if (setequal(k, declared)) "workflow" else "code", keys = k))
  }
  if (n_reports == 1 && length(own) && any(grepl("^Reporting_", unlist(rep$reads)))) {
    return(list(how = "only", keys = keys(own)))
  }
  list(how = "none", keys = character())
}

#' Comparable form of a file, function or workflow name:
#' "Example_SiteReport" and "report_kri_site" both become "site".
name_keys <- function(x) {
  x <- tools::file_path_sans_ext(basename(x))
  p <- gsub("([a-z0-9])([A-Z])", "\\1_\\2", x)
  p <- gsub("([A-Z]+)([A-Z][a-z])", "\\1_\\2", p)
  p <- tolower(unlist(strsplit(p, "[^A-Za-z0-9]+")))
  p <- setdiff(p, c("example", "report", "safety", "kri", ""))
  p <- sub("s$", "", p)
  unique(c(paste(p, collapse = ""), paste(sort(p), collapse = "")))
}

#' Match a report to an example page: published, dev site only, or source only.
find_example <- function(rep, pages, sources, homepage) {
  want <- name_keys(rep$id)
  pick <- function(x) x[vapply(x, function(f) any(name_keys(f) %in% want), logical(1))]
  pages <- pages[grepl("[.]html$", pages) & grepl("(^|/)(examples/|report)", pages, ignore.case = TRUE)]
  rel <- pick(pages[grepl("^(examples/|articles/)?[^/]+$", pages)])
  dev <- pick(pages[grepl("^dev/(examples/|articles/)?[^/]+$", pages)])
  if (!length(rel)) {  # pages rendered once per study, e.g. report_studykri_AA-1.html
    flat <- function(f) gsub("[^a-z0-9]", "", tolower(tools::file_path_sans_ext(basename(f))))
    root <- pages[grepl("^[^/]+$", pages)]
    rel <- root[startsWith(sub("^report", "", flat(root)), sub("^report", "", flat(rep$id)))]
  }
  if (length(rel)) return(list(status = "published", url = paste0(homepage, rel[1])))
  if (length(dev)) return(list(status = "dev", url = paste0(homepage, dev[1])))
  if (length(pick(sources))) return(list(status = "source", url = NULL))
  list(status = "none", url = NULL)
}

#' released: same file in the latest release. changed: edited since.
#' new: not in a release yet. unreleased: the package has no release.
release_status <- function(sha, path, release_tree) {
  if (is.null(release_tree)) return("unreleased")
  i <- match(path, release_tree$path)
  if (is.na(i)) "new" else if (release_tree$sha[i] == sha) "released" else "changed"
}

# -- GitHub --------------------------------------------------------------------

api <- function(path) {
  r <- gh_get(paste0("https://api.github.com/", path))
  if (httr::status_code(r) == 404 || httr::status_code(r) == 409) return(NULL)
  if (httr::status_code(r) != 200) stop("GitHub API ", httr::status_code(r), " for ", path, call. = FALSE)
  jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"), simplifyVector = TRUE)
}

get_tree <- function(repo, ref) {
  t <- api(sprintf("repos/%s/git/trees/%s?recursive=1", repo, utils::URLencode(ref, reserved = TRUE)))
  if (is.null(t)) return(NULL)
  if (isTRUE(t$truncated)) warning("File list truncated for ", repo, "@", ref, call. = FALSE)
  t$tree[t$tree$type == "blob", c("path", "sha")]
}

clone_repo <- function(repo, branch, dir) {
  dest <- file.path(dir, basename(repo))
  if (!dir.exists(dest)) {
    ok <- system2("git", c("clone", "-q", "--depth", "1", "--branch", branch,
                           paste0("https://github.com/", repo), shQuote(dest)))
    if (ok != 0) stop("Could not clone ", repo, call. = FALSE)
  }
  dest
}

# -- Catalog -------------------------------------------------------------------

#' Records for one checked-out package. Needs no network.
read_package <- function(dir, pkg) {
  files <- sort(list.files(dir, "[.]ya?ml$", recursive = TRUE))
  files <- files[grepl("^inst/workflow/", files)]
  lapply(files, function(f) {
    txt <- read_utf8(file.path(dir, f))
    rec <- tryCatch(parse_workflow(txt, f, pkg), error = function(e) {
      warning(pkg, "/", f, " could not be read: ", conditionMessage(e), call. = FALSE)
      NULL
    })
    if (!is.null(rec)) rec$yaml <- txt
    rec
  }) |> Filter(f = Negate(is.null))
}

#' Stop rather than publish a catalog that has lost a big share of its content,
#' which nearly always means a fetch or parsing fault, not a real removal.
check_not_shrunk <- function(n_new, n_old, tolerance = 0.2) {
  if (n_old > 0 && n_new < n_old * (1 - tolerance)) {
    stop("Catalog fell from ", n_old, " to ", n_new, " components; keeping the last one.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Join reports to metrics across every package.
link_catalog <- function(records, dirs) {
  metrics <- Filter(function(r) r$stage == "metric", records)
  n_rep <- table(vapply(Filter(function(r) r$stage == "report", records), `[[`, "", "pkg"))
  lapply(records, function(r) {
    if (r$stage != "report") return(r)
    fns  <- unlist(lapply(r$steps, `[[`, "fn"))
    fns  <- fns[startsWith(fns, paste0(r$pkg, "::Report_"))]
    code <- file.path(dirs[[r$pkg]], "R", paste0(sub(".*::", "", fns), ".R"))
    code <- paste(vapply(code[file.exists(code)], read_utf8, ""), collapse = "\n")
    links <- link_report(r, r$yaml, code, metrics, n_rep[[r$pkg]])
    r$metrics <- I(links$keys); r$metricsHow <- links$how
    r
  })
}

build_catalog <- function(cache = tempfile("catalog")) {
  dir.create(cache, showWarnings = FALSE, recursive = TRUE)
  repos <- do.call(rbind, lapply(catalog_orgs, function(o) {
    r <- get_repos(o); r[!r$archived, c("full_name", "name", "description", "default_branch", "homepage")]
  }))
  extra <- lapply(catalog_extra_repos, function(x) {
    r <- api(paste0("repos/", x))
    if (is.null(r) || isTRUE(r$private)) stop(x, " is not a public repo", call. = FALSE)
    data.frame(full_name = r$full_name, name = r$name, description = r$description %||% NA,
               default_branch = r$default_branch, homepage = r$homepage %||% NA)
  })
  repos <- rbind(repos, do.call(rbind, extra))
  repos <- repos[!repos$name %in% catalog_exclude, ]

  packages <- list(); records <- list(); releases <- list(); dirs <- list()
  for (i in seq_len(nrow(repos))) {
    r <- repos[i, ]
    tree <- get_tree(r$full_name, r$default_branch)
    # R packages, plus the JavaScript members of the family (gsm.viz, gsm.dash).
    is_pkg <- !is.null(tree) && ("DESCRIPTION" %in% tree$path ||
      (startsWith(r$name, "gsm.") && "package.json" %in% tree$path))
    has_wf <- !is.null(tree) && any(grepl("^inst/workflow/.*[.]ya?ml$", tree$path))
    if (!is_pkg && !has_wf) next
    rel  <- api(sprintf("repos/%s/releases?per_page=5", r$full_name))
    rel  <- if (is.data.frame(rel)) rel[!rel$draft & !rel$prerelease & grepl("^v?[0-9]", rel$tag_name), ] else NULL
    last <- if (NROW(rel)) rel$tag_name[1] else NULL
    home <- if (!is.na(r$homepage) && nzchar(r$homepage)) sub("/*$", "/", r$homepage) else if (has_wf) {
      sprintf("https://%s.github.io/%s/", tolower(dirname(r$full_name)), r$name)
    }
    if (NROW(rel)) releases <- c(releases, lapply(seq_len(nrow(rel)), function(j) {
      list(pkg = r$name, tag = rel$tag_name[j], date = substr(rel$published_at[j], 1, 10), url = rel$html_url[j])
    }))
    recs <- list()
    if (has_wf) {
      message("Reading ", r$full_name)
      dirs[[r$name]] <- clone_repo(r$full_name, r$default_branch, cache)
      rel_tree <- if (!is.null(last)) get_tree(r$full_name, last)
      pages    <- get_tree(r$full_name, "gh-pages")$path %||% character()
      sources  <- grep("^(pkgdown/menus/examples|inst/examples)/.*[.][Rrq]md$", tree$path, value = TRUE)
      recs <- lapply(read_package(dirs[[r$name]], r$name), function(rec) {
        rec$url <- sprintf("https://github.com/%s/blob/%s/%s", r$full_name, r$default_branch, rec$path)
        rec$status <- release_status(tree$sha[match(rec$path, tree$path)], rec$path, rel_tree)
        if (rec$stage == "report") rec$example <- find_example(rec, pages, sources, home %||% "")
        rec
      })
      records <- c(records, recs)
    }
    title <- if (is.na(r$description) && "DESCRIPTION" %in% tree$path) {
      raw <- gh_get(sprintf("https://raw.githubusercontent.com/%s/%s/DESCRIPTION", r$full_name, r$default_branch))
      dcf <- read.dcf(textConnection(httr::content(raw, as = "text", encoding = "UTF-8")))
      gsub("\\s+", " ", dcf[1, "Title"])
    } else NA
    packages <- c(packages, list(list(
      name = r$name, repo = r$full_name, home = home,
      title = if (!is.na(r$description)) r$description else if (!is.na(title)) title else NULL,
      release = last, released = if (NROW(rel)) substr(rel$published_at[1], 1, 10),
      workflows = length(recs)
    )))
  }
  records <- link_catalog(records, dirs)
  releases <- releases[order(vapply(releases, `[[`, "", "date"), decreasing = TRUE)]
  list(generated = format(Sys.time(), "%Y-%m-%dT%H:%MZ", tz = "UTC"),
       packages = packages[order(tolower(vapply(packages, `[[`, "", "name")))],
       components = lapply(records, function(r) { r$filterLevel <- NULL; r$yaml <- NULL; r }),
       releases = utils::head(releases, 24))
}
