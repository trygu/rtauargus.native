# Check manual-review requirements that R CMD check does not enforce.
check_cran_manual <- function(root = ".") {
  root <- normalizePath(root, mustWork = TRUE)
  namespace <- parse(file.path(root, "NAMESPACE"))
  exports <- unlist(lapply(namespace, function(x) {
    if (is.call(x) && identical(x[[1L]], as.name("export")))
      vapply(as.list(x)[-1L], as.character, character(1))
  }))
  problems <- character()
  add <- function(path, text) {
    problems <<- c(problems, paste0(basename(path), ": ", text))
  }
  installers <- c("install.packages", "install_github", "install_git",
                  "install_version", "install_local", "pkg_install")
  check_code <- function(path, code_file = path) {
    expressions <- tryCatch(parse(code_file), error = function(e) {
      add(path, conditionMessage(e))
      NULL
    })
    if (length(intersect(all.names(expressions), installers)))
      add(path, "package installation in executable code")
  }
  description <- read.dcf(file.path(root, "DESCRIPTION"))
  if (grepl("from R$", description[1L, "Title"], ignore.case = TRUE))
    add("DESCRIPTION", "redundant 'from R' in the title")

  scratch <- tempfile("cran_manual_")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  documented <- character()
  topics <- list.files(file.path(root, "man"), "[.]Rd$", full.names = TRUE)
  for (path in topics) {
    rd <- tools::parse_Rd(path)
    tags <- vapply(rd, function(x) attr(x, "Rd_tag"), character(1))
    aliases <- unlist(rd[tags == "\\alias"])
    documented <- c(documented, aliases)
    is_data <- "data" %in% unlist(rd[tags == "\\docType"])
    public <- any(aliases %in% exports)
    if (public && !is_data && !"\\value" %in% tags)
      add(path, "missing return-value documentation")
    if ("\\examples" %in% tags) {
      if (!public && !is_data) add(path, "examples for an unexported topic")
      example <- file.path(scratch, "example.R")
      tools::Rd2ex(rd, out = example, commentDontrun = FALSE, commentDonttest = FALSE)
      check_code(path, example)
      unlink(example)
    }
  }
  for (name in setdiff(exports, documented)) add("NAMESPACE", paste("undocumented export", name))
  for (path in list.files(file.path(root, "R"), "[.][Rr]$", full.names = TRUE))
    check_code(path)
  vignettes <- list.files(file.path(root, "vignettes"), "[.](Rmd|Rnw)$", full.names = TRUE)
  for (path in vignettes) {
    code <- file.path(scratch, "vignette.R")
    knitr::purl(path, output = code, quiet = TRUE)
    check_code(path, code)
  }
  if (length(problems)) stop(paste(problems, collapse = "\n"), call. = FALSE)
  cat("CRAN manual checks passed for", length(topics), "help topics\n")
  invisible(TRUE)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) > 1L) stop("usage: Rscript tools/check-cran-manual.R [package-directory]")
  check_cran_manual(if (length(args)) args[[1L]] else ".")
}
