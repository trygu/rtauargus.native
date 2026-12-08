# internal state of the package (e.g. how the Tau-Argus location was found)
rtauargus_state <- new.env(parent = emptyenv())

.onLoad <- function(libname, pkgname) {

  # options du package : initialisees au chargement seulement
  #   si n'existent pas deja dans les options de R
  # op.rtauargus defini dans options.R

  # tauargus_exe: TAUARGUS_EXE environment variable, .Renviron or automatic
  # search (see locate_tauargus_exe())

  op <- options()
  defaults <- op.rtauargus
  toset <- !(names(defaults) %in% names(op))

  if ("rtauargus.tauargus_exe" %in% names(defaults)[toset]) {
    loc <- locate_tauargus_exe()
    rtauargus_state$exe_source <- attr(loc, "source")
    rtauargus_state$exe_stale_msg <- stale_tauargus_message(loc, show_used = FALSE)
    defaults[["rtauargus.tauargus_exe"]] <- as.character(loc)
  } else {
    rtauargus_state$exe_source <- "option"
    rtauargus_state$exe_stale_msg <- NULL
  }

  if (any(toset)) options(defaults[toset])

  invisible()

}

.onAttach <- function(libname, pkgname) {

  packageStartupMessage(
    '\n',
    'Tau-Argus : native headless engine (tauargus-engine)\n',
    '\n',
    '  Batches are executed in-process by the bundled native engine;\n',
    '  no TauArgus.exe installation is required.\n\n',
    '  To display all the options of the package :\n',
    '    rtauargus_options()',
    '\n'
  )

}

.onUnload <- function(libpath) {

  options(purrr::map(op.rtauargus, ~ NULL))
  packageStartupMessage('rtauargus : package options disabled')

}
