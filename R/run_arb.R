# Fonction extrayant les informations contenues dans un fichier batch (arb)
# Structure de la liste en sortie (tous les items pas forcément présents)
# $ openmicrodata     [chr]
# $ openmetadata      [chr]
# $ specifytable      [list]
#  ..$ explanatory    [list]
#  ..$ response       [chr]
#  ..$ shadow         [chr]
#  ..$ cost           [chr]
# $ apriori           [list]
#  ..$ file           [chr]
#  ..$ sep            [chr]
#  ..$ ignore_err     [chr]
#  ..$ exp_triv       [chr]
# $ safetyrule        [chr]
# $ suppress          [chr]
# $ writetable        [list]
#  ..$ output_types   [chr]
#  ..$ output_options [chr]
#  ..$ output_names   [chr]
# $ gointeractive     [logi]
# $ tab_id            [chr]

#' @importFrom purrr map_at
#' @importFrom dplyr %>%

# Décompose commandes avec plusieurs arguments ----------------------------

#' @importFrom purrr map
#' @importFrom purrr map_at
#' @importFrom purrr transpose
#' @importFrom dplyr %>%

specif_decompose <- function(specif){

  ## extrait les infos contenus dans instructions <SPECIFYTABLE> d'un batch
  ## pour par exemple les utiliser dans reimport des données
  ## param specif : un vecteur de commandes <SPECIFYTABLE>

  # menage debut fin
  specif <- sub("^<SPECIFYTABLE> +", "", trimws(specif))

  # variable comptage
  specif <- sub("<freq>", "Freq", specif)

  # separe differentes parties
  specif <- paste0(specif, "|") # pour dernière valeur vide (cf. ?strsplit)
  specif_split <- strsplit(specif, "|", fixed = TRUE)

  # reclasse par type de variable
  type_var <- c("explanatory", "response", "shadow", "cost")
  res <- transpose(specif_split, type_var)

  # supprime guillements et espaces (sauf dans explanatory)
  res <-
    res %>%
    map_at(
      c("response", "shadow", "cost"),
      ~ gsub("(\"| )", "", .x)
    )

  # separe variables dans explanatory
  res %>%
    map_at(
      "explanatory",
      ~ .x %>%
        stringr::str_match_all('[^" ]+') %>%
        map(~ .[ , 1])
    )

}

write_decompose <- function(write_cmd){

  ## extrait les infos contenus dans instructions <WRITETABLE> d'un batch
  ## pour par exemple les utiliser dans reimport des données
  ## param write_cmd : un vecteur de commandes <WRITETABLE>

  res <- NULL

  infos_writetable <-
    stringr::str_match(
      write_cmd,
      "\\((\\d+),([1-6]+),(.*),\"(.+)\"\\)"
    )

  res$output_types   <- infos_writetable[ , 3]
  res$output_options <- infos_writetable[ , 4]
  res$output_names   <- infos_writetable[ , 5]

  res

}

apriori_decompose <- function(apriori_cmd){

  res <- NULL

  infos_apriori <-
    stringr::str_match(
      apriori_cmd,
      "(.+),\\d{1,2},\"(.+)\",(\\d),(\\d)"
    )

  if (!length(infos_apriori)) return(NULL)

  res$file       <- infos_apriori[ , 2] %>% rm_cmd() %>% unquote()
  res$sep        <- infos_apriori[ , 3]
  res$ignore_err <- infos_apriori[ , 4]
  res$exp_triv   <- infos_apriori[ , 5]

  res

}

#Affiche le logbook complet dans la console si verbose = TRUE, sinon que les erreurs

display_console <- function (
    verbose = FALSE,
    logbook_file = NULL
){

  if(is.null(logbook_file)){
    stop("logbook_file not filled in ")
  }
  logbook<-(readLines(logbook_file))
  logbook<-unname(sapply(logbook,
                         function(l){
                           substring(l, gregexpr(":[0-9]{2} : ", l)[[1]][1][1]+6)
                         }))

  logbook_df<-data.frame(logbook)

  start_batch<-(grep("Start of batch procedure", x=logbook, value=FALSE))

  dernier_lancement<-utils::tail(start_batch, n=1)

  dernier_logbook<-logbook_df[dernier_lancement:nrow(logbook_df),]


  if(verbose){
    writeLines(dernier_logbook)
  }else{

    dernier_logbook_df<-data.frame(dernier_logbook)

    debut_error<-(grep("Error ", x=dernier_logbook, value=FALSE))
    debut_error<- data.frame(debut_error)

    if (!nrow(debut_error)==0){
      error <- dernier_logbook_df[debut_error[1,]:nrow(dernier_logbook_df),]
      error_df<-data.frame(error)
      debut_error2<-(grep("Error ", x=error, value=FALSE))
      debut_error2<- data.frame(debut_error2)

      fin_possible1<-(grep("End of TauArgus run", x=error, value=FALSE))
      fin_possible2<-(grep("<", x=error, value=FALSE))
      fin_error<-min(fin_possible1, fin_possible2)

      error_message<-error_df[debut_error2[1,]:fin_error-1,]
      error_message<-error_df[debut_error2[1,]:fin_error-1,]

      message(paste(error_message, collapse = "\n"))
    }
  }
}

# Autres fonctions utiles -------------------------------------------------

rm_cmd <- function(cmd) sub("^ *<.+> *", "", cmd)

unquote <- function(s) sub("^[\"'](.+)[\"']$", "\\1", s)

#' Runs a Tau-Argus batch
#'
#' Executes the instructions contained in an .arb file for Tau-Argus. \cr
#' (Exécute les instructions contenues dans un fichier .arb pour Tau-Argus.)
#'
#' Only the argument `arb_filename` is required, because all
#' necessary information is present in this file.
#'
#' The batch is executed in-process by the bundled native engine
#' (`tauargus-engine`): no Tau-Argus installation or executable is
#' required on the workstation.
#'
#' The location of the TauArgus.exe program is read from the
#' `TAUARGUS_EXE` environment variable (see [set_tauargus_exe()]) or the
#' `rtauargus.tauargus_exe` option, but the native engine runs batches in
#' process, so the argument `tauargus_exe` is kept for backward
#' compatibility and is no longer used.
#'
#' Checks are made before the actual launching of the engine:
#' existence of the asc and rda files, of the folders where
#' write the results, the variables to be used (crossings, response variable) in the
#' metadata (rda file). \cr
#'
#' (Seul l’argument `arb_filename` est obligatoire, car toutes les
#' informations nécessaires sont présentes dans ce fichier.
#' Le batch est execute par le moteur natif empaqueté (`tauargus-engine`)
#' en cours de processus : aucune installation de Tau-Argus ni executable
#' n'est requise sur le poste de travail.
#'
#' L'emplacement du programme TauArgus.exe est lu dans la variable
#' d'environnement `TAUARGUS_EXE` (voir [set_tauargus_exe()]) ou dans
#' l'option `rtauargus.tauargus_exe`, mais le moteur natif execute les
#' batches en cours de processus : l'argument `tauargus_exe` est conserve
#' pour compatibilite et n'est plus utilise.
#'
#' Des vérifications sont effectuées avant le lancement effectif du moteur :
#' existence des fichiers asc et rda, des dossiers où
#' écrire les résultats, des variables à utiliser (croisements, variable de
#' réponse) dans les métadonnées (fichier rda).)
#'
#' @param arb_filename name of the batch file to execute. \cr
#' (nom du fichier batch à exécuter.)
#' @param is_tabular boolean, if the data is already tabulated or not \cr
#' (booléen, si les données sont déja tabulées ou non)
#' @param missing_dir what to do if the folders where the results will be written
#' results do not exist ("stop" to trigger an error, "create" to
#' create the missing folders). \cr
#' (action si les dossiers où seront écrits les
#'   résultats n'existent pas ("stop" pour déclencher une erreur, "create" pour
#'   créer les dossiers manquants).)
#' @param tauargus_exe kept for backward compatibility; not used by the
#' native engine. \cr
#' (conserve pour compatibilite ; non utilise par le moteur natif.)
#' @param logbook kept for backward compatibility; the native engine does
#' not write a logbook file. \cr
#' (conserve pour compatibilite ; le moteur natif ne produit pas de
#' fichier logbook.)
#' @param show_batch_console to display the batch progress in the
#' console. \cr
#' (pour afficher le déroulement du batch dans la
#'   console.)
#' @param verbose kept for backward compatibility; no longer used. \cr
#' (conserve pour compatibilite ; non utilise.)
#' @param import to import in R the files produced, `TRUE` by
#' default. \cr
#' (pour importer dans R les fichiers produits, `TRUE` par
#'   défaut.)
#' @param ... not used (kept for backward compatibility). \cr
#' (non utilise, conserve pour compatibilite.)
#'
#' @return \itemize{
#' \item{a list of data.frame containing the results if
#' `import = TRUE` (via the \code{link{import}} function)} ;
#' \item{`NULL` otherwise}.
#' }
#'
#' @inheritSection micro_asc_rda See also
#'
#' @examples
#' work_dir <- tempfile("tauargus_example_")
#' dir.create(work_dir)
#' tab <- data.frame(
#'   region = rep(c("01", "02", "Total"), each = 3),
#'   size = rep(c("small", "large", "Total"), 3),
#'   value = c(100, 50, 150, 30, 20, 50, 130, 70, 200),
#'   freq = c(10, 5, 15, 2, 5, 7, 12, 10, 22)
#' )
#' tab$primary <- tab$freq > 0 & tab$freq < 3
#' paths <- tab_rda(
#'   tabular = tab,
#'   tab_filename = file.path(work_dir, "example.tab"),
#'   rda_filename = file.path(work_dir, "example.rda"),
#'   hst_filename = file.path(work_dir, "example.hst"),
#'   explanatory_vars = c("region", "size"),
#'   secret_var = "primary", value = "value", freq = "freq",
#'   totcode = "Total"
#' )
#' batch <- tab_arb(
#'   arb_filename = file.path(work_dir, "example.arb"),
#'   tab_filename = paths$tab_filename,
#'   rda_filename = paths$rda_filename,
#'   hst_filename = paths$hst_filename,
#'   explanatory_vars = c("region", "size"), value = "value",
#'   safety_rules = "MAN(10)", suppress = "MOD(1,5,1,0,0)",
#'   output_names = file.path(work_dir, "protected.csv"),
#'   output_type = "4"
#' )
#' result <- run_arb(batch$arb_filename, import = TRUE, verbose = FALSE)
#' str(result)
#' unlink(work_dir, recursive = TRUE)
#' @aliases run_tauargus
#'
#' @importFrom dplyr %>%
#'
#' @export

run_arb <- function(
    arb_filename,
    is_tabular = getOption("rtauargus.is_tabular"),
    missing_dir = getOption("rtauargus.missing_dir"),
    tauargus_exe = getOption("rtauargus.tauargus_exe"),
    logbook = NULL,
    show_batch_console = getOption("rtauargus.show_batch_console"),
    verbose = TRUE,
    import = getOption("rtauargus.import"),
    ...
){

  # valeur par défaut du package si option vide ................

  if(is.null(missing_dir)) missing_dir <- op.rtauargus$rtauargus.missing_dir
  if(is.null(logbook)) logbook <- "logbook.txt"
  if(is.null(show_batch_console)){
    show_batch_console <- op.rtauargus$rtauargus.show_batch_console
  }
  if(is.null(import)) import <- op.rtauargus$rtauargus.import

  # NB: le batch est execute par le moteur natif tauargus-engine :
  # plus besoin de l'executable TauArgus.exe (le parametre
  # tauargus_exe est conserve pour compatibilite et n'est plus utilise).

  # lecture contenu fichier arb pour vérifications .............

  if (!file.exists(arb_filename)){
    stop(
      "Batch file cannot be found : ", arb_filename
    )
  }
  infos_arb <- arb_contents(arb_filename)

  # présence des fichiers (input) ..............................
  if(is_tabular!= TRUE){
    if (!file.exists(infos_arb$openmicrodata)){
      stop(
        "Microdata file cannot be found (.asc): ", infos_arb$openmicrodata
      )
    }
  }
  if(!file.exists(infos_arb$openmetadata)){
    stop(
      "Metadata file cannot be found (.rda) : ", infos_arb$openmetadata, "\n",
      "(Use `tab_rda` or `micro_asc_rda` to create a rda file)"
    )
  }
  if(!is.null(infos_arb$apriori)){
    hst <- infos_arb$apriori$file
    if(any(manq <- !file.exists(hst))){
      stop(
        "Apriori file cannot be found (.hst): ",
        paste(unique(hst[manq]), collapse = "\n")
      )
    }
  }

  # gestion dossiers manquants (output) ........................

  output_names <- infos_arb$writetable$output_names

  ouput_dirs <- dirname(output_names)
  if(any(manq <- !dir.exists(ouput_dirs))){
    missd <- unique(ouput_dirs[manq])
    if(missing_dir == "stop"){
      stop(
        "\nDirectory cannot be found :\n  ",
        paste(missd, collapse = "\n  "),
        "\n(use missing_dir = \"create\" ?)"
      )
    }else if(missing_dir == "create"){
      warning(
        "Directory created :\n    ",
        paste(missd, collapse = "\n    ")
      )
      purrr::walk(missd, dir.create, recursive = TRUE)
    } else {
      stop("'missing_dir' incorrect. allowed values : \"stop\", \"create\".")
    }
  }

  # coherence explanatory_vars et variables rda ...............

  used_vars <-
    with(
      infos_arb$specifytable,
      c(explanatory, response, shadow, cost)
    ) %>%
    unlist() %>%
    unique()
  used_vars <- used_vars[!used_vars %in% c("Freq", "")]
  # les codes sentinelles -1/-2/-3 (couts speciaux, shadow) sont traites
  # comme tels par le moteur (engine_run.R) ; ce ne sont pas des variables.
  used_vars <- used_vars[!used_vars %in% c("-1", "-2", "-3")]

  rda_vars <- vars_micro_rda(infos_arb$openmetadata)

  vars_manq <- setdiff(used_vars, rda_vars)
  if(length(vars_manq)){
    stop(
      "Variable(s) specified(s) missing(s) in the metadata file (rda) :\n    ",
      paste(vars_manq, collapse = "\n    ")
    )
  }

  # appel .....................................................
  #
  # le batch est execute par le moteur natif tauargus-engine, en cours de
  # processus. L'avancement du batch est signale par des messages R
  # (affiches si show_batch_console = TRUE). Le fichier logbook n'est
  # plus produit (les parametres logbook, verbose et ... sont conserves
  # pour compatibilite et ne sont plus utilises).

  arb_full <- normalizePath(arb_filename)

  if (show_batch_console) {
    run_engine_batch(arb_full)
  } else {
    suppressMessages(run_engine_batch(arb_full))
  }

  if(import) import(arb_filename) else invisible(NULL)

}
